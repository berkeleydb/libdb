/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * txn_child_mvcc_mtx.c -- a nested transaction must not lose a mutex.
 *
 * Transactions that write a DB_MULTIVERSION database take their version mutex
 * from a cache in the region.  A child that takes one and doesn't return it
 * costs the environment a mutex for each child, until nothing can be allocated.
 *
 * Runs NCYCLE transactions twice and compares the mutexes in use after each
 * half.  The first half fills the cache.
 *
 * Usage: txn_child_mvcc_mtx home case
 *	none	   no child, for comparison
 *	commit	   the child commits
 *	abort	   the child aborts
 *	grandchild the child has a child
 *	family	   the child belongs to a DB_TXN_FAMILY transaction, writes, and
 *		   has a child.  The first is an outermost transaction itself.
 *	write	   two children write the database, and their parent doesn't
 *	siread	   a serializable child reads the database, so that its detail
 *		   outlives it
 */
#include "db_config.h"

#include <sys/types.h>

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "db.h"

#define	NCYCLE	400
#define	SLACK	16		/* Less than one mutex in 25 cycles. */

#define	CHK(call) do {							\
	int r_;								\
	if ((r_ = (call)) != 0) {					\
		printf("FAIL: %s: %s\n", #call, db_strerror(r_));	\
		exit(1);						\
	}								\
} while (0)

static DB_ENV *dbenv;
static DB *dbp;

static void
put(DB_TXN *txn)
{
	static int n;
	DBT key, data;

	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	key.data = "k";
	key.size = 1;
	data.data = &n;
	data.size = sizeof(n);
	++n;
	CHK(dbp->put(dbp, txn, &key, &data, 0));
}

static void
get(DB_TXN *txn)
{
	DBT key, data;
	int v;

	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	key.data = "k";
	key.size = 1;
	data.data = &v;
	data.ulen = sizeof(v);
	data.flags = DB_DBT_USERMEM;
	CHK(dbp->get(dbp, txn, &key, &data, 0));
}

static void
cycle(const char *name)
{
	DB_TXN *child, *grandchild, *parent;
	u_int32_t flags;

	if (strcmp(name, "family") == 0)
		flags = DB_TXN_FAMILY;
	else if (strcmp(name, "siread") == 0)
		flags = DB_TXN_SERIALIZABLE;
	else
		flags = 0;
	CHK(dbenv->txn_begin(dbenv, NULL, &parent, flags));
	if (strcmp(name, "family") != 0 && strcmp(name, "write") != 0)
		put(parent);
	if (strcmp(name, "none") != 0) {
		CHK(dbenv->txn_begin(dbenv, parent, &child,
		    strcmp(name, "siread") == 0 ? DB_TXN_SERIALIZABLE : 0));
		if (strcmp(name, "family") == 0 || strcmp(name, "write") == 0)
			put(child);
		if (strcmp(name, "siread") == 0)
			get(child);
		if (strcmp(name, "grandchild") == 0 ||
		    strcmp(name, "family") == 0) {
			CHK(dbenv->txn_begin(dbenv, child, &grandchild, 0));
			CHK(grandchild->commit(grandchild, 0));
		}
		if (strcmp(name, "abort") == 0)
			CHK(child->abort(child));
		else
			CHK(child->commit(child, 0));
		/* The first child's write let the cache have a mutex again. */
		if (strcmp(name, "write") == 0) {
			CHK(dbenv->txn_begin(dbenv, parent, &child, 0));
			put(child);
			CHK(child->commit(child, 0));
		}
	}
	CHK(parent->commit(parent, 0));
}

/* Run half of the transactions, and return the mutexes in use after them. */
static long
half(const char *name)
{
	DB_MUTEX_STAT *sp;
	long inuse;
	int i;

	for (i = 0; i < NCYCLE; i++)
		cycle(name);
	/* A checkpoint frees the old page versions and the read markers. */
	CHK(dbenv->txn_checkpoint(dbenv, 0, 0, DB_FORCE));
	CHK(dbenv->txn_checkpoint(dbenv, 0, 0, DB_FORCE));
	CHK(dbenv->mutex_stat(dbenv, &sp, 0));
	inuse = (long)sp->st_mutex_inuse;
	free(sp);
	return (inuse);
}

int
main(int argc, char *argv[])
{
	DB_TXN_STAT *tsp;
	long first, second;

	if (argc != 3)
		return (2);
#ifndef HAVE_STATISTICS
	return (77);
#endif
	CHK(db_env_create(&dbenv, 0));
	dbenv->set_errfile(dbenv, stdout);
	CHK(dbenv->set_flags(dbenv, DB_TXN_NOSYNC, 1));
	CHK(dbenv->open(dbenv, argv[1], DB_CREATE | DB_INIT_LOCK | DB_INIT_LOG |
	    DB_INIT_MPOOL | DB_INIT_TXN | DB_THREAD, 0600));
	CHK(db_create(&dbp, dbenv, 0));
	CHK(dbp->open(dbp, NULL, "mv.db", NULL, DB_BTREE,
	    DB_CREATE | DB_AUTO_COMMIT | DB_MULTIVERSION | DB_THREAD, 0600));

	first = half(argv[2]);
	second = half(argv[2]);
	printf("%s: %ld mutexes in use after %d transactions, %ld after %d\n",
	    argv[2], first, NCYCLE, second, 2 * NCYCLE);

	/* Without kept details this case would test nothing. */
	if (strcmp(argv[2], "siread") == 0) {
		CHK(dbenv->txn_stat(dbenv, &tsp, 0));
		printf("siread: at most %lu details kept at once\n",
		    (u_long)tsp->st_maxnsnapshot);
		if (tsp->st_maxnsnapshot <= SLACK)
			return (1);
		free(tsp);
	}

	CHK(dbp->close(dbp, 0));
	CHK(dbenv->close(dbenv, 0));
	return (second - first > SLACK ? 1 : 0);
}
