/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * si_sweep.c -- the sweep of SIREAD markers must keep up with a load of
 * serializable readers, and its cost must follow the number of markers.
 *
 * A committed DB_TXN_SERIALIZABLE reader leaves a marker on each page it read,
 * and each marker keeps a lock object, a locker and a transaction detail.
 * txn_begin sweeps them.  Each case runs in its own process:
 *
 *   load		default limits, one read per transaction: must finish
 *   clear		the same after lock_stat(DB_STAT_CLEAR)
 *   abort		the same, and every transaction aborts
 *   mixed		the same, and one in ten aborts: markers stay bounded
 *   parts		the same with 1,920 lock partitions (a 192 CPU default)
 *   onepart		four threads with one lock partition
 *   tablesize		the sweep's cost must not follow set_lk_max_objects
 *   openreader		nor may an open older reader cause a sweep per begin
 *   applock		application locks of mode DB_LOCK_SIREAD are not markers
 *
 * The cost is the number of lock partition mutex acquisitions, which the
 * library counts, and not time.
 */
#include "db_config.h"

#include "db_int.h"

#include <pthread.h>

#define	HOME		"TESTDIR_si_sweep"
#define	NREC		20000u		/* with 512-byte pages: > 3,000 leaves */
#define	NTXN		20000u
#define	NCOST		2000u		/* transactions in a cost window */
#define	NSCAN		4000u		/* records the open reader reads */
#define	NTHREAD		4

static DB *dbp;
static DB_ENV *dbenv;
static const char *name;

#define	CHK(e) do {							\
	int __r;							\
	if ((__r = (e)) != 0) {						\
		printf("VERDICT si_sweep %s FAIL %s: %s\n",		\
		    name, #e, db_strerror(__r));			\
		fflush(stdout);						\
		_exit(1);						\
	}								\
} while (0)

#define	REQUIRE(cond, what) do {					\
	if (!(cond)) {							\
		printf("VERDICT si_sweep %s FAIL %s\n", name, what);	\
		fflush(stdout);						\
		_exit(1);						\
	}								\
} while (0)

/* Read record n in txn. */
static void
get(txn, n)
	DB_TXN *txn;
	u_int32_t n;
{
	DBT key, data;
	char buf[128], kbuf[16];

	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	(void)snprintf(kbuf, sizeof(kbuf), "%08lu", (u_long)n);
	key.data = kbuf;
	key.size = 8;
	data.data = buf;
	data.ulen = sizeof(buf);
	data.flags = DB_DBT_USERMEM;
	CHK(dbp->get(dbp, txn, &key, &data, 0));
}

/* Run n one-read serializable transactions; one in abort_every aborts. */
static void
readers(n, abort_every)
	u_int32_t n, abort_every;
{
	DB_TXN *txn;
	u_int32_t i;

	for (i = 0; i < n; i++) {
		CHK(dbenv->txn_begin(dbenv, NULL, &txn, DB_TXN_SERIALIZABLE));
		get(txn, (i * 7919u) % NREC);
		if (abort_every != 0 && i % abort_every == 0)
			CHK(txn->abort(txn));
		else
			CHK(txn->commit(txn, 0));
	}
}

static void *
thread(arg)
	void *arg;
{
	COMPQUIET(arg, NULL);
	readers(NTXN, 0);
	return (NULL);
}

/* Open the environment and load the database.  Zero means the default. */
static void
setup(parts, maxobj)
	u_int32_t parts, maxobj;
{
	DB_TXN *txn;
	DBT key, data;
	u_int32_t i;
	char kbuf[16], vbuf[64];

	CHK(db_env_create(&dbenv, 0));
	dbenv->set_errfile(dbenv, stdout);
	CHK(dbenv->set_cachesize(dbenv, 0, 64 * 1024 * 1024, 1));
	if (parts != 0)
		CHK(dbenv->set_lk_partitions(dbenv, parts));
	if (maxobj != 0)
		CHK(dbenv->set_lk_max_objects(dbenv, maxobj));
	CHK(dbenv->set_flags(dbenv, DB_TXN_NOSYNC, 1));
	CHK(dbenv->open(dbenv, HOME, DB_CREATE | DB_INIT_LOCK | DB_INIT_LOG |
	    DB_INIT_MPOOL | DB_INIT_TXN | DB_THREAD, 0600));
	CHK(db_create(&dbp, dbenv, 0));
	CHK(dbp->set_pagesize(dbp, 512));
	CHK(dbp->open(dbp, NULL, "a.db", NULL, DB_BTREE,
	    DB_CREATE | DB_AUTO_COMMIT | DB_MULTIVERSION | DB_THREAD, 0600));

	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	memset(vbuf, 'v', sizeof(vbuf));
	key.data = kbuf;
	key.size = 8;
	data.data = vbuf;
	data.size = sizeof(vbuf);
	CHK(dbenv->txn_begin(dbenv, NULL, &txn, 0));
	for (i = 0; i < NREC; i++) {
		(void)snprintf(kbuf, sizeof(kbuf), "%08lu", (u_long)i);
		CHK(dbp->put(dbp, txn, &key, &data, 0));
		if (i % 100 == 99) {
			CHK(txn->commit(txn, 0));
			CHK(dbenv->txn_begin(dbenv, NULL, &txn, 0));
		}
	}
	CHK(txn->commit(txn, 0));
	CHK(dbenv->txn_checkpoint(dbenv, 0, 0, DB_FORCE));
}

/*
 * Mix application locks of mode DB_LOCK_SIREAD, taken by a locker of its own
 * and by an aborting serializable transaction, with real markers.
 */
static void
applocks()
{
	DBT obj;
	DB_LOCK lock;
	DB_TXN *txn;
	u_int32_t i, id;
	char name_buf[16];

	CHK(dbenv->lock_id(dbenv, &id));
	memset(&obj, 0, sizeof(obj));
	obj.data = name_buf;
	for (i = 0; i < NCOST; i++) {
		(void)snprintf(
		    name_buf, sizeof(name_buf), "app%lu", (u_long)i % 50);
		obj.size = (u_int32_t)strlen(name_buf);
		CHK(dbenv->lock_get(
		    dbenv, id, 0, &obj, DB_LOCK_SIREAD, &lock));
		readers(3, 2);
		CHK(dbenv->lock_put(dbenv, &lock));

		CHK(dbenv->txn_begin(dbenv, NULL, &txn, DB_TXN_SERIALIZABLE));
		CHK(dbenv->lock_get(dbenv,
		    txn->id(txn), 0, &obj, DB_LOCK_SIREAD, &lock));
		get(txn, i % NREC);
		CHK(txn->abort(txn));
	}
	CHK(dbenv->lock_id_free(dbenv, id));
}

/* Return a lock statistic: lockers in use, or partition mutex requests. */
static u_int32_t
nlockers()
{
	DB_LOCK_STAT *sp;
	u_int32_t n;

	CHK(dbenv->lock_stat(dbenv, &sp, 0));
	n = sp->st_nlockers;
	free(sp);
	return (n);
}

static uintmax_t
requests()
{
	DB_LOCK_STAT *sp;
	uintmax_t n;

	CHK(dbenv->lock_stat(dbenv, &sp, 0));
	n = sp->st_part_wait + sp->st_part_nowait;
	free(sp);
	return (n);
}

int
main(argc, argv)
	int argc;
	char *argv[];
{
	DB_LOCK_STAT *sp;
	DB_TXN *old;
	pthread_t tid[NTHREAD];
	uintmax_t n, per;
	u_int32_t i, maxobj, objects, peak;

	name = argc > 1 ? argv[1] : "";
	maxobj = argc > 2 ? (u_int32_t)atoi(argv[2]) : 0;

	if (strcmp(name, "load") == 0) {
		setup(0, 0);
		readers(NTXN, 0);
	} else if (strcmp(name, "clear") == 0) {
		setup(0, maxobj);
		CHK(dbenv->lock_stat(dbenv, &sp, DB_STAT_CLEAR));
		objects = sp->st_objects;
		free(sp);
		CHK(dbenv->lock_stat(dbenv, &sp, 0));
		printf("  allocated objects %lu, after the clear %lu\n",
		    (u_long)objects, (u_long)sp->st_objects);
		REQUIRE(sp->st_objects == objects,
		    "DB_STAT_CLEAR changed st_objects");
		free(sp);
		readers(NTXN, 0);
	} else if (strcmp(name, "abort") == 0) {
		setup(0, 0);
		readers(NTXN, 1);
	} else if (strcmp(name, "mixed") == 0) {
		setup(0, 0);
		for (peak = i = 0; i < NTXN / 50; i++) {
			readers(50, 10);
			if ((objects = nlockers()) > peak)
				peak = objects;
		}
		printf("  most lockers in use: %lu\n", (u_long)peak);
		REQUIRE(peak < 500, "the sweep fell behind");
	} else if (strcmp(name, "applock") == 0) {
		setup(2, 0);
		applocks();
	} else if (strcmp(name, "parts") == 0) {
		setup(1920, 0);
		readers(NTXN, 0);
	} else if (strcmp(name, "onepart") == 0) {
		setup(1, maxobj);
		for (i = 0; i < NTHREAD; i++)
			REQUIRE(pthread_create(
			    &tid[i], NULL, thread, NULL) == 0, "pthread_create");
		for (i = 0; i < NTHREAD; i++)
			(void)pthread_join(tid[i], NULL);
	} else if (strcmp(name, "tablesize") == 0 ||
	    strcmp(name, "openreader") == 0) {
		/* Set the partitions: they decide what one sweep costs. */
		setup(40, maxobj);
		if (name[0] == 'o') {
			CHK(dbenv->txn_begin(
			    dbenv, NULL, &old, DB_TXN_SERIALIZABLE));
			for (i = 0; i < NSCAN; i++)
				get(old, i);
		}
		readers(NCOST, 0);
		n = requests();
		readers(NCOST, 0);
		per = (requests() - n) / NCOST;
		printf("  max objects %lu: %ju partition mutex requests a "
		    "transaction\n", (u_long)maxobj, per);
		/*
		 * A read takes a few.  A sweep takes one for each of the 40
		 * partitions, which is under one a transaction when it runs
		 * once in 100, and 40 when it runs on every begin.
		 */
		REQUIRE(per < 20, "the sweep costs too much");
	} else {
		printf("usage: si_sweep case [max objects]\n");
		return (2);
	}

	printf("VERDICT si_sweep %s PASS\n", name);
	fflush(stdout);
	/* An open reader would make the close fail, and is not the subject. */
	_exit(0);
}
