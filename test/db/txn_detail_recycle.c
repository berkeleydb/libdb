/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * txn_detail_recycle.c -- transaction begin and commit must not search the
 * region allocator's free list after old page versions are purged.
 *
 * Each committed writer to a DB_MULTIVERSION database leaves a transaction
 * detail in the region until its last old page version goes away.  A
 * checkpoint then purges the versions, which releases all of those details at
 * once.  If they go back to the region allocator they leave holes that every
 * later begin and commit searches while holding the environment's region mutex.
 *
 *	search	Count the allocator calls made by transactions that run after
 *		such a purge.  There must be none: begin has to find a recycled
 *		detail.
 *	reuse	Fill a small region with details, purge them, and then take
 *		locks until the region is full.  Recycled details must not keep
 *		that memory from the lock table.  The runner compares the count
 *		with the one from "fresh", which parks no details.
 *
 * Usage: txn_detail_recycle search|reuse|fresh home
 */
#include <sys/types.h>

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "db.h"

/*
 * Writers whose details are parked.  Purging their page versions destroys a
 * mutex for each, and FreeBSD's thread library walks every shared mutex in the
 * process to do that, so a few thousand would take minutes there.
 */
#define	NWRITER	1000
#define	NAFTER	200		/* Transactions measured afterwards. */

static unsigned long allocs;	/* Last allocation count printed. */
static int seen;		/* Set when the count was printed. */

#define	CHK(call) do {							\
	int r_;								\
	if ((r_ = (call)) != 0) {					\
		printf("FAIL: %s: %s\n", #call, db_strerror(r_));	\
		exit(1);						\
	}								\
} while (0)

/* The allocator's counters are only available as text. */
static void
msgcall(const DB_ENV *dbenv, const char *msg)
{
	const char *p;

	(void)dbenv;
	if (!seen && (p = strstr(msg, "Region allocations: ")) != NULL &&
	    sscanf(p, "Region allocations: %lu", &allocs) == 1)
		seen = 1;
}

static unsigned long
region_allocs(DB_ENV *dbenv)
{
	seen = 0;
	CHK(dbenv->stat_print(dbenv, DB_STAT_ALL));
	if (!seen) {
		printf("SKIP: the library prints no allocator counters\n");
		exit(77);
	}
	return (allocs);
}

static DB_ENV *
env_open(const char *home, int small)
{
	DB_ENV *dbenv;

	CHK(db_env_create(&dbenv, 0));
	dbenv->set_errfile(dbenv, stderr);
	dbenv->set_msgcall(dbenv, msgcall);
	CHK(dbenv->set_cachesize(dbenv, 0, 64 * 1024 * 1024, 1));
	CHK(dbenv->set_flags(dbenv, DB_TXN_NOSYNC, 1));
	if (small)
		CHK(dbenv->set_memory_max(dbenv, 0, 3 * 1024 * 1024));
	CHK(dbenv->open(dbenv, home, DB_CREATE | DB_INIT_LOCK | DB_INIT_LOG |
	    DB_INIT_MPOOL | DB_INIT_TXN | DB_THREAD, 0600));
	return (dbenv);
}

/*
 * park_and_purge --
 *	Commit NWRITER writers while a snapshot reader keeps their old page
 *	versions, then end the reader and checkpoint so they are all purged.
 *	Returns how many committed before the region filled up.
 */
static int
park_and_purge(DB_ENV *dbenv, DB *dbp)
{
	DBT key, data;
	DB_TXN *reader, *txn;
	int i, ret;
	char k[16], v[16];

	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	CHK(dbenv->txn_begin(dbenv, NULL, &reader, DB_TXN_SNAPSHOT));
	key.data = "k0";
	key.size = 3;
	data.flags = DB_DBT_MALLOC;
	if ((ret = dbp->get(dbp, reader, &key, &data, 0)) != 0 &&
	    ret != DB_NOTFOUND)
		CHK(ret);
	free(data.data);
	memset(&data, 0, sizeof(data));

	for (i = 0; i < NWRITER; i++) {
		if (dbenv->txn_begin(dbenv, NULL, &txn, 0) != 0)
			break;
		key.data = k;
		key.size = (u_int32_t)snprintf(k, sizeof(k), "k%d", i % 97) + 1;
		data.data = v;
		data.size = (u_int32_t)snprintf(v, sizeof(v), "v%d", i) + 1;
		if (dbp->put(dbp, txn, &key, &data, 0) != 0) {
			CHK(txn->abort(txn));
			break;
		}
		CHK(txn->commit(txn, 0));
	}
	CHK(reader->commit(reader, 0));
	CHK(dbenv->txn_checkpoint(dbenv, 0, 0, DB_FORCE));
	CHK(dbenv->txn_checkpoint(dbenv, 0, 0, DB_FORCE));
	return (i);
}

/* Take locks on distinct objects until the region is full; return how many. */
static int
fill_locks(DB_ENV *dbenv)
{
	DBT obj;
	DB_LOCK lock;
	DB_LOCKREQ req;
	u_int32_t id;
	int n;

	CHK(dbenv->lock_id(dbenv, &id));
	memset(&obj, 0, sizeof(obj));
	obj.data = &n;
	obj.size = sizeof(n);
	for (n = 0; n < 1000000; n++)
		if (dbenv->lock_get(dbenv,
		    id, DB_LOCK_NOWAIT, &obj, DB_LOCK_READ, &lock) != 0)
			break;
	memset(&req, 0, sizeof(req));
	req.op = DB_LOCK_PUT_ALL;
	CHK(dbenv->lock_vec(dbenv, id, 0, &req, 1, NULL));
	CHK(dbenv->lock_id_free(dbenv, id));
	return (n);
}

int
main(int argc, char *argv[])
{
	DB *dbp;
	DB_ENV *dbenv;
	DB_TXN *txn;
	DB_TXN_STAT *sp;
	unsigned long before, used;
	int i, parked, search;

	if (argc != 3)
		return (2);
	search = strcmp(argv[1], "search") == 0;
	dbenv = env_open(argv[2], !search);
	CHK(db_create(&dbp, dbenv, 0));
	CHK(dbp->open(dbp, NULL, "mv.db", NULL, DB_BTREE,
	    DB_CREATE | DB_AUTO_COMMIT | DB_MULTIVERSION | DB_THREAD, 0600));

	if (strcmp(argv[1], "fresh") == 0) {
		printf("LOCKS %d\n", fill_locks(dbenv));
		return (0);
	}
	parked = park_and_purge(dbenv, dbp);
	CHK(dbenv->txn_stat(dbenv, &sp, 0));
	printf("  parked %d details at most %lu at once, %lu left\n",
	    parked, (u_long)sp->st_maxnsnapshot, (u_long)sp->st_nsnapshot);
	if (sp->st_maxnsnapshot < NAFTER) {
		printf("FAIL: too few details were parked to test anything\n");
		return (1);
	}
	free(sp);

	if (search) {
		before = region_allocs(dbenv);
		for (i = 0; i < NAFTER; i++) {
			CHK(dbenv->txn_begin(dbenv, NULL, &txn, 0));
			CHK(txn->commit(txn, 0));
		}
		used = region_allocs(dbenv) - before;
		printf("  %d transactions made %lu region allocations\n",
		    NAFTER, used);
		if (used >= NAFTER) {
			printf("FAIL: begin still uses the region allocator\n");
			return (1);
		}
	} else
		printf("LOCKS %d\n", fill_locks(dbenv));

	CHK(dbp->close(dbp, 0));
	CHK(dbenv->close(dbenv, 0));
	printf("OK\n");
	return (0);
}
