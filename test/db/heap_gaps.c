/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * heap_gaps --
 *	A heap can have pages that do not exist below pages with records.
 *	Until the file is written and they come back as empty pages, a missing
 *	page must not look like the end of the file.
 *
 *	Each case runs its steps in a fixed order, so nothing here depends on
 *	timing.  Most records take more than half a page, so that each one is
 *	on a page of its own.
 *
 *	handle	append, DB->truncate and append again with one handle
 *	region	a gap that an appender left by moving to the next region
 *	abort	a page that an abort took back, below a committed one
 *	snap	a gap, seen by a snapshot that is older than a DB->truncate
 *	low	a committed record on a page above the cache's last page number
 *	crash	an append that has to start over in a region that an abort took
 *		back, and finds the page that it had chosen gone too
 *
 * usage: heap_gaps <home> <case>
 * Exit 0 = PASS.
 */
#include "db_config.h"
#include "db_int.h"
#include "dbinc/db_page.h"
#include "dbinc/mp.h"
#include <pthread.h>

#define	RECMAX	300			/* More than half a small page. */
#define	RSIZE	8			/* Data pages in a region. */
#define	REGION(n)	((db_pgno_t)(1 + ((n) - 1) * (RSIZE + 1)))

static DB_ENV *env;
static DB *db;
static const char *home;
static u_int32_t openflags, pgsize, regsize, reclen;
static int failed;

#define	CK(e) do {							\
	int r_ = (e);							\
	if (r_ != 0) {							\
		fprintf(stderr, "line %d: %s: %s\n",			\
		    __LINE__, #e, db_strerror(r_));			\
		exit(2);						\
	}								\
} while (0)

static void
expect(const char *what, long got, long want)
{
	if (got != want) {
		printf("FAIL: %s: %ld, expected %ld\n", what, got, want);
		failed = 1;
	}
}

static DB *
heap_open(void)
{
	DB *dbp;

	CK(db_create(&dbp, env, 0));
	CK(dbp->set_pagesize(dbp, pgsize));
	if (regsize != 0)
		CK(dbp->set_heap_regionsize(dbp, regsize));
	CK(dbp->open(dbp, NULL, "heap.db", NULL,
	    DB_HEAP, DB_CREATE | DB_THREAD | DB_AUTO_COMMIT | openflags, 0));
	return (dbp);
}

static void
env_open(u_int32_t flags)
{
	CK(db_env_create(&env, 0));
	env->set_errfile(env, stderr);
	CK(env->set_cachesize(env, 0, 4 * 1024 * 1024, 1));
	CK(env->set_lk_max_locks(env, 20000));
	CK(env->set_lk_max_objects(env, 20000));
	CK(env->open(env, home, DB_CREATE | DB_INIT_LOCK | DB_INIT_LOG |
	    DB_INIT_MPOOL | DB_INIT_TXN | DB_THREAD | flags, 0));
	db = heap_open();
}

static db_pgno_t
append(DB *dbp, DB_TXN *txn)
{
	DB_HEAP_RID rid;
	DBT k, d;
	char v[RECMAX];

	memset(&k, 0, sizeof(k));
	memset(&d, 0, sizeof(d));
	memset(v, 'x', sizeof(v));
	k.data = &rid;
	k.ulen = sizeof(rid);
	k.flags = DB_DBT_USERMEM;
	d.data = v;
	d.size = reclen;
	CK(dbp->put(dbp, txn, &k, &d, DB_APPEND));
	return (rid.pgno);
}

/*
 * Append while this region's page is latched, as another appender does to
 * change the space map: the record goes into the next region.
 */
static db_pgno_t
append_past_region(DB_TXN *txn, db_pgno_t region)
{
	db_pgno_t ret;
	void *page;

	CK(__memp_fget(db->mpf, &region, NULL, NULL, DB_MPOOL_DIRTY, &page));
	ret = append(db, txn);
	CK(__memp_fput(db->mpf, NULL, page, DB_PRIORITY_UNCHANGED));
	return (ret);
}

/* Count the records in one direction; -1 for an error. */
static long
scan(DB_TXN *txn, u_int32_t first, u_int32_t next)
{
	DBC *dbc;
	DBT k, d;
	long n;
	int ret;

	memset(&k, 0, sizeof(k));
	memset(&d, 0, sizeof(d));
	CK(db->cursor(db, txn, &dbc, 0));
	n = 0;
	for (ret = dbc->get(dbc, &k, &d, first);
	    ret == 0; ret = dbc->get(dbc, &k, &d, next))
		n++;
	CK(dbc->close(dbc));
	if (ret != DB_NOTFOUND) {
		printf("scan: %s\n", db_strerror(ret));
		return (-1);
	}
	return (n);
}

static void
check(long want)
{
	DB_HEAP_STAT *sp;

	expect("DB_FIRST, DB_NEXT", scan(NULL, DB_FIRST, DB_NEXT), want);
	expect("DB_LAST, DB_PREV", scan(NULL, DB_LAST, DB_PREV), want);
	CK(db->stat(db, NULL, &sp, 0));
	expect("DB->stat", (long)sp->heap_nrecs, want);
	free(sp);
}

static void
close_and_verify(void)
{
	DB *v;
	char path[1024];
	int ret;

	CK(db->close(db, 0));
	CK(env->close(env, 0));
	CK(db_create(&v, NULL, 0));
	v->set_errfile(v, stderr);
	(void)snprintf(path, sizeof(path), "%s/heap.db", home);
	ret = v->verify(v, path, NULL, NULL, 0);
	expect("DB->verify", ret, 0);
}

/* DB->truncate finds all the records, and what it leaves is a valid file. */
static void
truncate_and_verify(long want)
{
	DB_TXN *txn;
	u_int32_t n;

	CK(env->txn_begin(env, NULL, &txn, 0));
	CK(db->truncate(db, txn, &n, 0));
	CK(txn->abort(txn));
	check(want);
	CK(db->truncate(db, NULL, &n, 0));
	expect("DB->truncate", (long)n, want);
	check(0);
	(void)append(db, NULL);
	check(1);
	close_and_verify();
}

static void *
appender(void *arg)
{
	*(db_pgno_t *)arg = append(db, NULL);
	return (NULL);
}

static uintmax_t
lock_waits(void)
{
	DB_LOCK_STAT *sp;
	uintmax_t n;

	CK(env->lock_stat(env, &sp, 0));
	n = sp->st_lock_wait;
	free(sp);
	return (n);
}

/* Wait until one more thread waits for a lock. */
static void
next_wait(uintmax_t *np)
{
	int i;

	for (i = 0; lock_waits() == *np; i++) {
		if (i == 30000) {
			printf("FAIL: nothing waits for a lock\n");
			exit(1);
		}
		(void)usleep(1000);
	}
	++*np;
}

/* Get the metadata page's write lock for a transaction. */
static void *
lock_meta(void *arg)
{
	DB_LOCK lock;
	DB_LOCK_ILOCK obj;
	DB_TXN *txn;
	DBT o;

	txn = arg;
	memset(&obj, 0, sizeof(obj));
	memcpy(obj.fileid, db->fileid, DB_FILE_ID_LEN);
	obj.pgno = PGNO_BASE_MD;
	obj.type = DB_PAGE_LOCK;
	memset(&o, 0, sizeof(o));
	o.data = &obj;
	o.size = sizeof(obj);
	CK(env->lock_get(env, txn->id(txn), 0, &o, DB_LOCK_WRITE, &lock));
	return (NULL);
}

/* One thread, no aborts, the default page and region size. */
static void
case_handle(void)
{
	u_int32_t n;
	int i;

	for (i = 0; i < 2000; i++)
		(void)append(db, NULL);
	CK(db->truncate(db, NULL, &n, 0));
	expect("DB->truncate", (long)n, 2000);
	for (i = 0; i < 100; i++)
		(void)append(db, NULL);
	check(100);
	truncate_and_verify(100);
}

static void
case_region(void)
{
	db_pgno_t a, b;

	a = append(db, NULL);
	b = append_past_region(NULL, REGION(1));
	printf("records on pages %lu and %lu\n", (u_long)a, (u_long)b);
	expect("page of the second record", (long)b, (long)REGION(2) + 1);
	check(2);
	truncate_and_verify(2);
}

static void
case_abort(void)
{
	DB_TXN *txn;
	pthread_t t;
	uintmax_t waits;
	db_pgno_t a, b, c;

	/*
	 * The second append is to the page after the one that the open
	 * transaction created, and waits for that transaction's lock on the
	 * metadata page.
	 */
	a = append(db, NULL);
	CK(env->txn_begin(env, NULL, &txn, 0));
	b = append(db, txn);
	waits = lock_waits();
	if (pthread_create(&t, NULL, appender, &c) != 0)
		exit(2);
	next_wait(&waits);
	CK(txn->abort(txn));
	(void)pthread_join(t, NULL);
	printf("records on pages %lu and %lu, page %lu taken back\n",
	    (u_long)a, (u_long)c, (u_long)b);
	expect("page of the last record", (long)c, (long)b + 1);
	check(2);
	truncate_and_verify(2);
}

static void
case_snap(void)
{
	DB_TXN *txn;
	u_int32_t n;

	(void)append(db, NULL);
	(void)append_past_region(NULL, REGION(1));
	CK(env->txn_begin(env, NULL, &txn, DB_TXN_SNAPSHOT));
	expect("snapshot", scan(txn, DB_FIRST, DB_NEXT), 2);
	CK(db->truncate(db, NULL, &n, 0));
	expect("DB->truncate", (long)n, 2);
	expect("snapshot, DB_NEXT", scan(txn, DB_FIRST, DB_NEXT), 2);
	expect("snapshot, DB_PREV", scan(txn, DB_LAST, DB_PREV), 2);
	CK(txn->commit(txn, 0));
	check(0);
}

static void
case_low(void)
{
	DB_HEAP_RID rid;
	DB_MPOOLFILE *mpf;
	DB_TXN *txn;
	DBT k;
	db_pgno_t a, b, c, last, pgno;
	void *page;

	mpf = db->mpf;

	/*
	 * Write out a page that a transaction created in the next region, so
	 * that the pages before it can be read as empty ones.  Then abort.
	 */
	(void)append(db, NULL);
	b = append(db, NULL);
	CK(env->txn_begin(env, NULL, &txn, 0));
	(void)append_past_region(txn, REGION(1));
	CK(mpf->sync(mpf));
	for (pgno = b + 1; pgno <= b + 3; pgno++) {
		CK(__memp_fget(mpf, &pgno, NULL, NULL, 0, &page));
		CK(__memp_fput(mpf, NULL, page, DB_PRIORITY_UNCHANGED));
	}
	CK(txn->abort(txn));

	/* A delete sends the next append back to the first region. */
	memset(&k, 0, sizeof(k));
	memset(&rid, 0, sizeof(rid));
	rid.pgno = b;
	k.data = &rid;
	k.size = sizeof(rid);
	CK(db->del(db, NULL, &k, 0));
	a = append(db, NULL);
	c = append(db, NULL);
	CK(mpf->get_last_pgno(mpf, &last));
	printf("records on pages %lu and %lu, last page %lu\n",
	    (u_long)a, (u_long)c, (u_long)last);
	expect("the cache's last page is not below the last record's",
	    last >= c, 1);
	check(3);
}

static void
case_crash(void)
{
	DB_TXN *t1, *t3;
	pthread_t t, l;
	uintmax_t waits;
	db_pgno_t c;

	(void)append(db, NULL);

	/*
	 * t1 creates the second region and its first data page.  An appender
	 * chooses the next page and waits for t1's metadata lock.  t3 queues
	 * for that lock behind it.
	 */
	CK(env->txn_begin(env, NULL, &t1, 0));
	expect("t1's page", (long)append_past_region(t1, REGION(1)),
	    (long)REGION(2) + 1);
	waits = lock_waits();
	if (pthread_create(&t, NULL, appender, &c) != 0)
		exit(2);
	next_wait(&waits);
	CK(env->txn_begin(env, NULL, &t3, 0));
	if (pthread_create(&l, NULL, lock_meta, t3) != 0)
		exit(2);
	next_wait(&waits);

	/*
	 * After the abort the appender sees that the region is gone, lets go
	 * of the lock, and waits behind t3 to create the region.
	 */
	CK(t1->abort(t1));
	(void)pthread_join(l, NULL);
	next_wait(&waits);

	/*
	 * t3 creates the region and the appender's page, and aborts too.  Its
	 * last append leaves the handle's position on a region's first page,
	 * where it was, so the appender tries the same page again.
	 */
	expect("t3's first page", (long)append(db, t3), (long)REGION(2) + 1);
	expect("t3's second page", (long)append(db, t3), (long)REGION(2) + 2);
	expect("t3's third page",
	    (long)append_past_region(t3, REGION(2)), (long)REGION(3) + 1);
	CK(t3->abort(t3));
	(void)pthread_join(t, NULL);
	printf("the appender used page %lu\n", (u_long)c);
	check(2);
	close_and_verify();
}

int
main(int argc, char *argv[])
{
	static const struct {
		const char *name;
		void (*fn)(void);
	} cases[] = {
		{ "handle", case_handle },
		{ "region", case_region },
		{ "abort", case_abort },
		{ "snap", case_snap },
		{ "low", case_low },
		{ "crash", case_crash },
	};
	size_t i;

	if (argc != 3)
		return (2);
	(void)setvbuf(stdout, NULL, _IOLBF, 0);
	home = argv[1];
	for (i = 0; i < sizeof(cases) / sizeof(cases[0]); i++)
		if (strcmp(argv[2], cases[i].name) == 0)
			break;
	if (i == sizeof(cases) / sizeof(cases[0]))
		return (2);
	pgsize = i == 0 ? 4096 : 512;
	regsize = i == 0 ? 0 : RSIZE;
	reclen = i == 0 ? 100 : RECMAX;
	openflags = strcmp(argv[2], "snap") == 0 ? DB_MULTIVERSION : 0;
	env_open(0);
	cases[i].fn();
	printf("%s: %s\n", argv[2], failed ? "FAIL" : "PASS");
	return (failed);
}
