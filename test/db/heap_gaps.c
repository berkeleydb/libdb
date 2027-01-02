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
 *	other	append with another handle, and in another process, that last
 *		appended before DB->truncate; then recover from the log
 *	again	an append that starts over and ends up on an earlier page
 *	rollback a region that an abort took back while the next one was about
 *		to be created
 *	hole	a file with an empty page in place of a region page, as
 *		earlier releases could leave it
 *	delete	pages with free slots between the records
 *	bulk	bulk reads over such pages and over region pages
 *	kill	the process dies in a transaction that has truncated the heap
 *	redo	the process dies after a DB->truncate that has committed
 *	redo2	the same, and all the pages but the metadata page are written
 *	busy	DB->truncate while another transaction has a page locked
 *	partial	the same, when pages have changes that are not in the file
 *	undo	the same, when nothing has been written since the first append
 *	undomv	the same with DB_MULTIVERSION
 *	undond	the same in a database that is not logged
 *	reread	another thread reads a region page while DB->truncate waits
 *	gone	recovery redoes appends to a region that a later DB->truncate
 *		has removed from the file
 *	return	the same when all the pages are written, so that the metadata
 *		page is newer than the truncate
 *	notdur	DB->truncate of a database that is not logged
 *
 * usage: heap_gaps <home> <case>
 * Exit 0 = PASS.
 */
#include "db_config.h"
#include "db_int.h"
#include "dbinc/db_page.h"
#include "dbinc/mp.h"
#include <sys/wait.h>
#include <pthread.h>

#define	RECMAX	300			/* More than half a small page. */
#define	RSIZE	8			/* Data pages in a region. */
#define	REGION(n)	((db_pgno_t)(1 + ((n) - 1) * (RSIZE + 1)))

static DB_ENV *env;
static DB *db;
static const char *home;
static u_int32_t cachesize = 4 * 1024 * 1024;
static u_int32_t dbflags, openflags, pgsize, regsize, reclen;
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
	if (dbflags != 0)
		CK(dbp->set_flags(dbp, dbflags));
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
	CK(env->set_cachesize(env, 0, cachesize, 1));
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

/* Count the records with bulk reads. */
static long
scan_bulk(void)
{
	DBC *dbc;
	DBT k, d;
	void *p, *kp, *dp;
	size_t klen, dlen;
	long n;
	int ret;
	static u_int32_t buf[2048];

	memset(&k, 0, sizeof(k));
	memset(&d, 0, sizeof(d));
	d.data = buf;
	d.ulen = sizeof(buf);
	d.flags = DB_DBT_USERMEM;
	CK(db->cursor(db, NULL, &dbc, 0));
	n = 0;
	while ((ret = dbc->get(dbc, &k, &d, DB_NEXT | DB_MULTIPLE_KEY)) == 0)
		for (DB_MULTIPLE_INIT(p, &d);;) {
			DB_MULTIPLE_KEY_NEXT(p, &d, kp, klen, dp, dlen);
			if (p == NULL)
				break;
			n++;
		}
	CK(dbc->close(dbc));
	return (ret == DB_NOTFOUND ? n : -1);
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

/*
 * Run fn in a child that attaches to the environment, tell it when to go on
 * through the pipe, and have it exit without closing anything.
 */
static pid_t
child(void (*fn)(int), int *fdp)
{
	pid_t pid;
	int fd[2];

	if (pipe(fd) != 0 || (pid = fork()) == -1)
		exit(2);
	if (pid == 0) {
		(void)close(fd[1]);
		fn(fd[0]);
		_exit(failed);
	}
	(void)close(fd[0]);
	*fdp = fd[1];
	return (pid);
}

static void
await(pid_t pid, int want)
{
	int st;

	if (waitpid(pid, &st, 0) != pid)
		exit(2);
	expect("child's exit status", st, want);
}

/* Append, wait for the other process to truncate, and append again. */
static void
stale_child(int fd)
{
	char c;

	env_open(0);
	(void)append(db, NULL);
	(void)kill(getppid(), SIGUSR1);
	if (read(fd, &c, 1) != 1)
		exit(2);
	expect("the other process's page",
	    append(db, NULL) < REGION(2), 1);
}

static void
case_other(void)
{
	DB *db2;
	sigset_t set;
	pid_t pid;
	u_int32_t n;
	int fd, i, sig;
	char path[1024];

	db2 = heap_open();
	for (i = 0; i < 3 * RSIZE + 2; i++)
		(void)append(db2, NULL);
	(void)sigemptyset(&set);
	(void)sigaddset(&set, SIGUSR1);
	(void)sigaddset(&set, SIGCHLD);
	(void)sigprocmask(SIG_BLOCK, &set, NULL);
	pid = child(stale_child, &fd);
	if (sigwait(&set, &sig) != 0 || sig != SIGUSR1)
		exit(2);
	CK(db->truncate(db, NULL, &n, 0));
	expect("DB->truncate", (long)n, i + 1);

	expect("the other handle's page", append(db2, NULL) < REGION(2), 1);
	if (write(fd, "", 1) != 1)
		exit(2);
	await(pid, 0);
	check(2);
	CK(env->log_flush(env, NULL));

	/* Start from the log alone. */
	CK(db2->close(db2, 0));
	CK(db->close(db, 0));
	CK(env->close(env, 0));
	(void)snprintf(path, sizeof(path), "%s/heap.db", home);
	(void)unlink(path);
	env_open(DB_RECOVER_FATAL);
	check(2);
	close_and_verify();
}

static void
case_again(void)
{
	DB_TXN *txn;
	pthread_t t;
	uintmax_t waits;
	db_pgno_t c;

	/*
	 * An appender waits to create the fourth page of a new region, after
	 * the three that a transaction made.  The transaction goes on to the
	 * next region, which puts the handle back at a region's first page, and
	 * aborts.  The appender makes the region again, and uses its second
	 * page.  Nothing may be left of its first choice.
	 */
	(void)append(db, NULL);
	CK(env->txn_begin(env, NULL, &txn, 0));
	(void)append_past_region(txn, REGION(1));
	(void)append(db, txn);
	expect("third page", (long)append(db, txn), (long)REGION(2) + 3);
	waits = lock_waits();
	if (pthread_create(&t, NULL, appender, &c) != 0)
		exit(2);
	next_wait(&waits);
	expect("next region", (long)append_past_region(txn, REGION(2)),
	    (long)REGION(3) + 1);
	CK(txn->abort(txn));
	(void)pthread_join(t, NULL);
	printf("the appender used page %lu\n", (u_long)c);
	expect("an earlier page than it chose first", c < REGION(2) + 4, 1);
	check(2);
	close_and_verify();
}

static void
case_rollback(void)
{
	DB_TXN *txn;
	pthread_t t;
	uintmax_t waits;
	db_pgno_t c, r2;
	void *page;

	r2 = REGION(2);
	(void)append(db, NULL);

	/*
	 * A transaction creates the second region.  While that region's page is
	 * latched another append moves on to the third, and waits for the
	 * metadata lock to create it.  The abort then takes back the second.
	 */
	CK(env->txn_begin(env, NULL, &txn, 0));
	expect("first page",
	    (long)append_past_region(txn, REGION(1)), (long)r2 + 1);
	waits = lock_waits();
	CK(__memp_fget(db->mpf, &r2, NULL, NULL, DB_MPOOL_DIRTY, &page));
	if (pthread_create(&t, NULL, appender, &c) != 0)
		exit(2);
	next_wait(&waits);
	CK(__memp_fput(db->mpf, NULL, page, DB_PRIORITY_UNCHANGED));
	CK(txn->abort(txn));
	(void)pthread_join(t, NULL);
	expect("second record before the third region", c < REGION(3), 1);
	check(2);
	close_and_verify();
}

/* A backup has all the records. */
static void
backup(long want)
{
	DB *b, *save;
	char dir[1024], path[1024];

	(void)snprintf(dir, sizeof(dir), "%s/backup", home);
	(void)snprintf(path, sizeof(path), "%s/backup/heap.db", home);
	(void)mkdir(dir, 0755);
	CK(db->sync(db, 0));
	CK(env->dbbackup(env, "heap.db", dir, 0));
	CK(db_create(&b, NULL, 0));
	expect("DB->verify of the backup",
	    b->verify(b, path, NULL, NULL, 0), 0);
	CK(db_create(&b, NULL, 0));
	CK(b->open(b, NULL, path, NULL, DB_HEAP, DB_RDONLY, 0));
	save = db;
	db = b;
	expect("records in the backup", scan(NULL, DB_FIRST, DB_NEXT), want);
	db = save;
	CK(b->close(b, 0));
}

static void
case_hole(void)
{
	db_pgno_t pgno;
	void *page;
	int i;

	(void)append(db, NULL);
	(void)append_past_region(NULL, REGION(1));
	expect("the third region's page", (long)append_past_region(NULL, REGION(2)),
	    (long)REGION(3) + 1);
	for (pgno = REGION(2); pgno <= REGION(2) + 1; pgno++) {
		CK(__memp_fget(db->mpf,
		    &pgno, NULL, NULL, DB_MPOOL_FREE, &page));
	}
	backup(2);
	check(2);
	close_and_verify();

	/* Now there are empty pages.  Later appends use the region again. */
	env_open(0);
	backup(2);
	for (i = 0; i < 2 * RSIZE; i++)
		(void)append(db, NULL);
	check(i + 2);
	close_and_verify();
}

/*
 * Truncate in a transaction, and die: before it ends, or after it and a few
 * more appends have committed.  By then none of their pages are written, or,
 * if "written" is set, all but the metadata page.
 */
static void
truncate_child(int after, int written)
{
	char page[512], path[1024];
	DB_TXN *txn;
	u_int32_t n;
	int fd, i;

	env_open(0);
	for (i = 0; i < 3 * RSIZE; i++)
		(void)append(db, NULL);
	CK(env->txn_checkpoint(env, 0, 0, DB_FORCE));
	(void)snprintf(path, sizeof(path), "%s/heap.db", home);
	if ((fd = open(path, O_RDWR)) == -1 ||
	    pread(fd, page, pgsize, 0) != (ssize_t)pgsize)
		exit(2);
	CK(env->txn_begin(env, NULL, &txn, 0));
	CK(db->truncate(db, txn, &n, 0));
	if (after != 0) {
		CK(txn->commit(txn, 0));
		while (after-- > 0)
			(void)append(db, NULL);
	}
	if (written) {
		CK(db->sync(db, 0));
		if (pwrite(fd, page, pgsize, 0) != (ssize_t)pgsize)
			exit(2);
	}
	(void)kill(getpid(), SIGKILL);
}

static void
truncate_and_die(int after, int written, long want)
{
	pid_t pid;

	CK(db->close(db, 0));
	CK(env->close(env, 0));
	if ((pid = fork()) == -1)
		exit(2);
	if (pid == 0) {
		truncate_child(after, written);
		_exit(2);
	}
	await(pid, SIGKILL);
	env_open(DB_RECOVER);
	check(want);
	close_and_verify();
}

static void
case_kill(void)
{
	truncate_and_die(0, 0, 3 * RSIZE);
}

static void
case_redo(void)
{
	truncate_and_die(RSIZE + 2, 0, RSIZE + 2);
}

static void
case_redo2(void)
{
	truncate_and_die(RSIZE + 2, 1, RSIZE + 2);
}

static void
case_delete(void)
{
	DB_HEAP_RID rid;
	DBT k;
	int i, n;

	/* Ten records on each page; delete the first six of the first page. */
	reclen = 30;
	for (i = n = 0; i < 40; i++)
		(void)append(db, NULL);
	memset(&k, 0, sizeof(k));
	memset(&rid, 0, sizeof(rid));
	rid.pgno = REGION(1) + 1;
	k.data = &rid;
	k.size = sizeof(rid);
	for (; rid.indx < 6; rid.indx++, n++)
		CK(db->del(db, NULL, &k, 0));
	check(i - n);
}

static void
case_bulk(void)
{
	case_delete();
	expect("DB_MULTIPLE_KEY", scan_bulk(), 34);
	reclen = RECMAX;
	while (append(db, NULL) < REGION(3))
		;
	expect("DB_MULTIPLE_KEY over region pages",
	    scan_bulk(), scan(NULL, DB_FIRST, DB_NEXT));
}

static void
failed_truncate(int written)
{
	DB_HEAP_RID rid;
	DB_TXN *t1, *t2;
	DBT k;
	db_pgno_t later;
	u_int32_t n;
	int i, ret;

	/*
	 * The first page is on disk with five records, and has five more, which
	 * are only in the cache unless "written" is set.
	 */
	reclen = 30;
	for (i = 0; i < 5; i++)
		(void)append(db, NULL);
	memset(&rid, 0, sizeof(rid));
	later = append_past_region(NULL, REGION(1));
	CK(env->txn_checkpoint(env, 0, 0, DB_FORCE));

	/* A delete in the first region sends the next appends back to it. */
	rid.pgno = REGION(1) + 1;
	memset(&k, 0, sizeof(k));
	k.data = &rid;
	k.size = sizeof(rid);
	CK(db->del(db, NULL, &k, 0));
	for (i = 0; i < 5; i++)
		expect("page", (long)append(db, NULL), (long)rid.pgno);
	rid.pgno = later;
	if (written)
		CK(env->txn_checkpoint(env, 0, 0, DB_FORCE));
	check(10);

	/* Another transaction has a lock on a later page. */
	CK(env->txn_begin(env, NULL, &t1, 0));
	CK(db->del(db, t1, &k, 0));
	CK(env->txn_begin(env, NULL, &t2, DB_TXN_NOWAIT));
	ret = db->truncate(db, t2, &n, 0);
	expect("DB->truncate fails",
	    ret == DB_LOCK_NOTGRANTED || ret == DB_LOCK_DEADLOCK, 1);
	CK(t2->abort(t2));
	CK(t1->abort(t1));
	check(10);
	close_and_verify();
}

static void
case_busy(void)
{
	failed_truncate(1);
}

static void
case_partial(void)
{
	failed_truncate(0);
}

/* Write the file after "written" of 40 small records, or not if it is 0. */
static void
undo(int written)
{
	DB_TXN *t1, *t2;
	u_int32_t n;
	int i, ret;

	reclen = 30;
	for (i = 1; i <= 40; i++) {
		(void)append(db, NULL);
		if (i == written)
			CK(db->sync(db, 0));
	}
	CK(env->txn_begin(env, NULL, &t1, 0));
	(void)append(db, t1);
	CK(env->txn_begin(env, NULL, &t2, DB_TXN_NOWAIT));
	ret = db->truncate(db, t2, &n, 0);
	expect("DB->truncate fails",
	    ret == DB_LOCK_NOTGRANTED || ret == DB_LOCK_DEADLOCK, 1);
	CK(t2->abort(t2));
	CK(t1->commit(t1, 0));
	check(41);
	close_and_verify();
}

static void
case_undo(void)
{
	undo(0);
}

static void
case_undond(void)
{
	undo(25);
}

static void *
truncator(void *arg)
{
	u_int32_t n;

	*(int *)arg = db->truncate(db, NULL, &n, 0);
	return (NULL);
}

static void
case_reread(void)
{
	DB_HEAP_RID rid;
	DB_TXN *txn;
	DBT k;
	db_pgno_t region;
	pthread_t t;
	uintmax_t waits;
	void *page;
	int i, ret;

	/* The truncate waits for a page of the third region. */
	memset(&rid, 0, sizeof(rid));
	for (i = 0; i < 2 * RSIZE + 3; i++)
		rid.pgno = append(db, NULL);
	CK(env->txn_checkpoint(env, 0, 0, DB_FORCE));
	CK(env->txn_begin(env, NULL, &txn, 0));
	memset(&k, 0, sizeof(k));
	k.data = &rid;
	k.size = sizeof(rid);
	CK(db->del(db, txn, &k, 0));
	waits = lock_waits();
	if (pthread_create(&t, NULL, truncator, &ret) != 0)
		exit(2);
	next_wait(&waits);

	/* Appenders look at region pages without a lock. */
	region = REGION(2);
	CK(__memp_fget(db->mpf, &region, NULL, NULL, 0, &page));
	CK(__memp_fput(db->mpf, NULL, page, DB_PRIORITY_UNCHANGED));
	CK(txn->commit(txn, 0));
	(void)pthread_join(t, NULL);
	expect("DB->truncate", ret, 0);

	/* The second region is made again. */
	for (i = 0; i < RSIZE + 2; i++)
		(void)append(db, NULL);
	check(i);
	close_and_verify();
}

/*
 * A checkpoint when the file has "before" pages, appends up to page "last", a
 * DB->truncate that commits, and three more appends.  Then the process dies,
 * after it has written all its pages if "written" is set.
 */
static void
truncate_after_checkpoint(db_pgno_t before, db_pgno_t last, int written)
{
	DB_TXN *txn;
	pid_t pid;
	u_int32_t n;
	int i;

	CK(db->close(db, 0));
	CK(env->close(env, 0));
	if ((pid = fork()) == -1)
		exit(2);
	if (pid == 0) {
		env_open(0);
		while (append(db, NULL) < before)
			;
		CK(env->txn_checkpoint(env, 0, 0, DB_FORCE));
		CK(env->txn_begin(env, NULL, &txn, 0));
		while (append(db, txn) < last)
			;
		CK(txn->commit(txn, 0));
		CK(db->truncate(db, NULL, &n, 0));
		for (i = 0; i < 3; i++)
			(void)append(db, NULL);
		if (written)
			CK(db->sync(db, 0));
		(void)kill(getpid(), SIGKILL);
		_exit(2);
	}
	await(pid, SIGKILL);
	env_open(DB_RECOVER);
	check(3);
	close_and_verify();
}

static void
case_gone(void)
{
	truncate_after_checkpoint(REGION(2) + 1, REGION(2) + 3, 0);
}

/*
 * The removed pages do not fit in the cache, so recovery writes some of those
 * that it makes again.
 */
static void
case_return(void)
{
	cachesize = 1024 * 1024;
	truncate_after_checkpoint(REGION(1) + 1, 1500, 1);
}

static void
case_notdur(void)
{
	int i;

	for (i = 0; i < 3 * RSIZE; i++)
		(void)append(db, NULL);
	truncate_and_verify(i);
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
		{ "delete", case_delete },
		{ "bulk", case_bulk },
		{ "low", case_low },
		{ "crash", case_crash },
		{ "other", case_other },
		{ "again", case_again },
		{ "rollback", case_rollback },
		{ "hole", case_hole },
		{ "kill", case_kill },
		{ "redo", case_redo },
		{ "redo2", case_redo2 },
		{ "busy", case_busy },
		{ "partial", case_partial },
		{ "undo", case_undo },
		{ "undomv", case_undo },
		{ "undond", case_undond },
		{ "reread", case_reread },
		{ "gone", case_gone },
		{ "return", case_return },
		{ "notdur", case_notdur },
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
	pgsize = 512;
	regsize = RSIZE;
	reclen = RECMAX;
	if (strcmp(argv[2], "handle") == 0 || strcmp(argv[2], "return") == 0) {
		pgsize = 4096;
		regsize = 0;
		reclen = i == 0 ? 100 : RECMAX;
	}
	if (strcmp(argv[2], "snap") == 0 || strcmp(argv[2], "undomv") == 0)
		openflags = DB_MULTIVERSION;
	if (strcmp(argv[2], "notdur") == 0 || strcmp(argv[2], "undond") == 0)
		dbflags = DB_TXN_NOT_DURABLE;
	env_open(0);
	cases[i].fn();
	printf("%s: %s\n", argv[2], failed ? "FAIL" : "PASS");
	return (failed);
}
