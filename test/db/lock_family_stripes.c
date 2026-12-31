/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * lock_family_stripes.c -- freeing a locker id, nesting a transaction and
 * opening a database must latch only the locker stripes they touch, and
 * transaction families must stay correct while the deadlock detector runs.
 *
 *	count	Count the locker stripe acquisitions made by each operation.
 *	stress	Threads nest transactions three deep and lock keys at each
 *		level, some of them in deadlock cycles made of child
 *		transactions, while another thread runs the detector in a loop.
 *		Every cycle must be broken, and at the end no locker or lock
 *		may be left over.
 *
 *	orphan	Open a database in a DB_TXN_FAMILY transaction and end the
 *		transaction.  The handle's locker must leave the family then:
 *		its links would otherwise point into a locker that the next
 *		transaction reuses, and closing the handle would cut that
 *		transaction's own children off.
 *
 * Usage: lock_family_stripes count|stress|orphan home
 */
#include "db_config.h"

#include "db_int.h"
#include "dbinc/lock.h"
#include "dbinc/mutex_int.h"

#include <pthread.h>

#define	NOPS		200
#define	MAX_PER_OP	12	/* Generous: the whole table is 64. */
#define	NFAMILY		8	/* Threads with private keys. */
#define	NPAIR		4	/* Pairs of threads that deadlock. */
#define	SECONDS		5

static DB_ENV *dbenv;
static DB *dbp;
static volatile int stop;
static volatile u_int32_t progress[NFAMILY + 2 * NPAIR];
static u_int32_t deadlocks[NFAMILY + 2 * NPAIR];

#define	CHK(call) do {							\
	int r_;								\
	if ((r_ = (call)) != 0) {					\
		printf("FAIL: %s: %s\n", #call, db_strerror(r_));	\
		exit(1);						\
	}								\
} while (0)

#ifdef HAVE_STATISTICS
static uintmax_t
stripe_count(void)
{
	DB_LOCKREGION *region;
	DB_MUTEX *mutexp;
	ENV *env;
	uintmax_t n;
	int i;

	env = dbenv->env;
	region = env->lk_handle->reginfo.primary;
	for (n = 0, i = 0; i < LOCK_LOCKER_STRIPES; i++) {
		mutexp = MUTEXP_SET(env, region->mtx_locker_stripe[i]);
		n += (uintmax_t)mutexp->mutex_set_wait +
		    mutexp->mutex_set_nowait +
		    mutexp->mutex_set_rd_wait + mutexp->mutex_set_rd_nowait;
	}
	return (n);
}
#endif

static int
count_ops(void)
{
#ifdef HAVE_STATISTICS
	static const char *name[] =
	    { "lock_id + lock_id_free", "nested begin + commit",
	    "DB->open + DB->close" };
	DB *d;
	DB_TXN *parent, *child;
	uintmax_t before, per;
	u_int32_t id;
	int bad, i, op;

	for (bad = 0, op = 0; op < 3; op++) {
		CHK(dbenv->txn_begin(dbenv, NULL, &parent, 0));
		before = stripe_count();
		for (i = 0; i < NOPS; i++)
			switch (op) {
			case 0:
				CHK(dbenv->lock_id(dbenv, &id));
				CHK(dbenv->lock_id_free(dbenv, id));
				break;
			case 1:
				CHK(dbenv->txn_begin(
				    dbenv, parent, &child, 0));
				CHK(child->commit(child, 0));
				break;
			default:
				CHK(db_create(&d, dbenv, 0));
				CHK(d->open(d, NULL, "family.db",
				    NULL, DB_BTREE, 0, 0));
				CHK(d->close(d, 0));
				break;
			}
		per = (stripe_count() - before) / NOPS;
		CHK(parent->commit(parent, 0));
		printf("  %s: %lu stripe latches\n", name[op], (u_long)per);
		if (per > MAX_PER_OP) {
			printf("FAIL: more than %d\n", MAX_PER_OP);
			bad = 1;
		}
	}
	return (bad);
#else
	printf("SKIP: the library was built without statistics\n");
	exit(77);
#endif
}

static int
put_key(DB_TXN *txn, int k)
{
	DBT key, data;

	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	key.data = data.data = &k;
	key.size = data.size = sizeof(k);
	return (dbp->put(dbp, txn, &key, &data, 0));
}

/* Nest three deep, locking a key at each level; commit or abort the middle. */
static void *
family(void *arg)
{
	DB_TXN *txn[3];
	int i, id, ret;

	id = (int)(uintptr_t)arg;
	while (!stop) {
		for (ret = 0, i = 0; i < 3 && ret == 0; i++) {
			CHK(dbenv->txn_begin(dbenv,
			    i == 0 ? NULL : txn[i - 1], &txn[i], 0));
			ret = put_key(txn[i], 1000 * (id + 1) + 200 * i);
		}
		if (ret != 0 && ret != DB_LOCK_DEADLOCK)
			CHK(ret);
		while (i-- > 0)
			if (ret == 0 && (i != 1 || progress[id] % 2 == 0))
				CHK(txn[i]->commit(txn[i], 0));
			else
				CHK(txn[i]->abort(txn[i]));
		progress[id]++;
	}
	return (NULL);
}

/*
 * Lock one key in a child, and then ask for the partner's key in the next
 * child.  The first child's lock passes to the parent, so the cycle is between
 * families and the detector finds it only through the family links.
 */
static void *
cycler(void *arg)
{
	DB_TXN *child, *parent;
	int id, pair, ret, side;

	id = (int)(uintptr_t)arg;
	pair = (id - NFAMILY) / 2;
	side = (id - NFAMILY) % 2;
	while (!stop) {
		CHK(dbenv->txn_begin(dbenv, NULL, &parent, 0));
		CHK(dbenv->txn_begin(dbenv, parent, &child, 0));
		ret = put_key(child, 100000 * (pair + 1) + 50000 * side);
		if (ret == 0) {
			CHK(child->commit(child, 0));
			CHK(dbenv->txn_begin(dbenv, parent, &child, 0));
			__os_yield(NULL, 0, 200);
			ret = put_key(child,
			    100000 * (pair + 1) + 50000 * !side);
		}
		if (ret == 0) {
			CHK(child->commit(child, 0));
			CHK(parent->commit(parent, 0));
		} else {
			if (ret != DB_LOCK_DEADLOCK)
				CHK(ret);
			deadlocks[id]++;
			CHK(child->abort(child));
			CHK(parent->abort(parent));
		}
		progress[id]++;
	}
	return (NULL);
}

static void *
detector(void *arg)
{
	int rejected;

	COMPQUIET(arg, NULL);
	while (!stop)
		CHK(dbenv->lock_detect(
		    dbenv, 0, DB_LOCK_DEFAULT, &rejected));
	return (NULL);
}

static int
stress(void)
{
	DB_LOCK_STAT *sp;
	pthread_t tid[NFAMILY + 2 * NPAIR + 1];
	u_int32_t last[NFAMILY + 2 * NPAIR], lockers, locks, found, total;
	int i, n, s;

	n = NFAMILY + 2 * NPAIR;
	CHK(dbenv->lock_stat(dbenv, &sp, 0));
	lockers = sp->st_nlockers;
	locks = sp->st_nlocks;
	free(sp);
	for (i = 0; i < n; i++)
		if (pthread_create(&tid[i], NULL, i < NFAMILY ? family : cycler,
		    (void *)(uintptr_t)i) != 0)
			return (1);
	if (pthread_create(&tid[n], NULL, detector, NULL) != 0)
		return (1);
	memset(last, 0, sizeof(last));
	for (s = 0; s < SECONDS; s++) {
		__os_yield(NULL, 1, 0);
		for (i = 0; i < n; i++) {
			if (progress[i] == last[i]) {
				/* A slow machine gets a second chance. */
				__os_yield(NULL, 20, 0);
				if (progress[i] == last[i]) {
					printf("FAIL: thread %d is stuck\n", i);
					fflush(stdout);
					_exit(1);
				}
			}
			last[i] = progress[i];
		}
	}
	stop = 1;
	for (i = 0; i <= n; i++)
		(void)pthread_join(tid[i], NULL);
	for (found = total = 0, i = 0; i < n; i++) {
		found += deadlocks[i];
		total += progress[i];
	}
	CHK(dbenv->lock_stat(dbenv, &sp, 0));
	printf("  %lu families, %lu deadlocks, lockers %lu -> %lu, "
	    "locks %lu -> %lu\n", (u_long)total, (u_long)found, (u_long)lockers,
	    (u_long)sp->st_nlockers, (u_long)locks, (u_long)sp->st_nlocks);
	if (found == 0) {
		printf("FAIL: no deadlock was made, so nothing was tested\n");
		return (1);
	}
	if (sp->st_nlockers != lockers || sp->st_nlocks != locks) {
		printf("FAIL: lockers or locks were left over\n");
		return (1);
	}
	free(sp);
	return (0);
}

static int
orphan(void)
{
	DB *d;
	DB_LOCKER *old;
	DB_TXN *child, *txn;
	int i;

	CHK(dbenv->txn_begin(dbenv, NULL, &txn, DB_TXN_FAMILY));
	old = txn->locker;
	CHK(db_create(&d, dbenv, 0));
	CHK(d->open(d, txn, "family.db", NULL, DB_BTREE, 0, 0));
	if (SH_LIST_EMPTY(&old->child_locker)) {
		printf("FAIL: the handle did not join the family\n");
		return (1);
	}
	CHK(txn->commit(txn, 0));

	/* Begin transactions until one reuses the family's locker. */
	for (i = 0; i < 100000; i++) {
		CHK(dbenv->txn_begin(dbenv, NULL, &txn, 0));
		if (txn->locker == old)
			break;
		CHK(txn->commit(txn, 0));
	}
	if (txn->locker != old) {
		printf("FAIL: the family's locker was never reused\n");
		return (1);
	}
	CHK(dbenv->txn_begin(dbenv, txn, &child, 0));
	CHK(d->close(d, 0));
	i = SH_LIST_EMPTY(&old->child_locker);
	CHK(child->commit(child, 0));
	CHK(txn->commit(txn, 0));
	if (i) {
		printf("FAIL: closing the handle cut off another "
		    "transaction's child\n");
		return (1);
	}
	return (0);
}

int
main(int argc, char *argv[])
{
	DB_TXN *txn;
	int i, ret;

	if (argc != 3)
		return (2);
	CHK(db_env_create(&dbenv, 0));
	dbenv->set_errfile(dbenv, stderr);
	CHK(dbenv->set_lk_detect(dbenv, DB_LOCK_DEFAULT));
	CHK(dbenv->set_flags(dbenv, DB_TXN_NOSYNC, 1));
	CHK(dbenv->open(dbenv, argv[2], DB_CREATE | DB_INIT_LOCK | DB_INIT_LOG |
	    DB_INIT_MPOOL | DB_INIT_TXN | DB_THREAD, 0600));
	CHK(db_create(&dbp, dbenv, 0));
	CHK(dbp->set_pagesize(dbp, 512));
	CHK(dbp->open(dbp, NULL, "family.db", NULL, DB_BTREE,
	    DB_CREATE | DB_AUTO_COMMIT | DB_THREAD, 0600));
	/* Enough keys that the threads' own keys are on different pages. */
	CHK(dbenv->txn_begin(dbenv, NULL, &txn, 0));
	for (i = 0; i < 600000; i += 50)
		CHK(put_key(txn, i));
	CHK(txn->commit(txn, 0));

	ret = strcmp(argv[1], "count") == 0 ? count_ops() :
	    strcmp(argv[1], "orphan") == 0 ? orphan() : stress();

	CHK(dbp->close(dbp, 0));
	CHK(dbenv->close(dbenv, 0));
	if (ret == 0)
		printf("OK\n");
	return (ret);
}
