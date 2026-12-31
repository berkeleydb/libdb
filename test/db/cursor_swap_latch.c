/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * cursor_swap_latch.c -- a cursor step must not move a cursor's position while
 * another thread is adjusting cursors, and must not take the handle's mutex.
 *
 * Each step of a cursor runs on a copy, which then swaps its position into the
 * original.  __db_walk_cursors() visits every open cursor to adjust it for an
 * insert or delete.  If the swap happens during a visit, the walk can adjust
 * one position twice and miss the other.
 *
 * A thread steps a cursor with DB_SET_RANGE and stops inside the database's
 * comparison function, where the copy exists and the swap is still to come.
 * This thread then walks the cursors itself.  When the walk reaches one of the
 * two, it lets the step continue and gives it a second to finish the swap,
 * which must not happen until the walk leaves that partition.
 *
 *	same	The stepping thread opened the cursor.
 *	moved	Another thread opened the cursor, in another partition.
 *	count	Count the acquisitions of the handle's mutex by 100 steps.
 *
 * Usage: cursor_swap_latch same|moved|count home
 */
#include "db_config.h"

#include "db_int.h"
#include "dbinc/db_page.h"
#include "dbinc/db_am.h"
#include "dbinc/mutex_int.h"

#include <pthread.h>

#define	NKEY	100

static DB *dbp;
static DBC *dbc;
static volatile int armed, inside, go, opened;
static int first_part, parts_seen, swapped, mode_same;

#define	CHK(call) do {							\
	int r_;								\
	if ((r_ = (call)) != 0) {					\
		printf("FAIL: %s: %s\n", #call, db_strerror(r_));	\
		exit(1);						\
	}								\
} while (0)

/* Wait for a flag for up to "ms" milliseconds; return if it was set. */
static int
wait_for(volatile int *flag, int ms)
{
	for (; !*flag && ms > 0; ms--)
		__os_yield(NULL, 0, 1000);
	return (*flag);
}

static int
compare(DB *db, const DBT *a, const DBT *b)
{
	COMPQUIET(db, NULL);
	if (armed) {
		armed = 0;
		inside = 1;
		(void)wait_for(&go, 20000);
	}
	return (memcmp(a->data, b->data, 4));
}

static void *
stepper(void *arg)
{
	DBT key, data;

	COMPQUIET(arg, NULL);
	if (mode_same)
		CHK(dbp->cursor(dbp, NULL, &dbc, DB_READ_UNCOMMITTED));
	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	key.data = "k010";
	key.size = 4;
	key.flags = data.flags = DB_DBT_MALLOC;
	key.flags = 0;
	CHK(dbc->get(dbc, &key, &data, DB_SET));
	opened = 1;
	armed = 1;
	key.data = "k050";
	CHK(dbc->get(dbc, &key, &data, DB_SET_RANGE));
	return (NULL);
}

static int
visit(DBC *d, DBC *my_dbc,
    u_int32_t *countp, db_pgno_t pgno, u_int32_t indx, void *arg)
{
	DBC_INTERNAL *before;

	COMPQUIET(my_dbc, NULL);
	COMPQUIET(pgno, 0);
	COMPQUIET(indx, 0);
	COMPQUIET(arg, NULL);

	++*countp;
	if (*countp == 1)
		first_part = (int)d->part;
	else if ((int)d->part != first_part)
		parts_seen = 2;
	if (go)
		return (0);

	/* Let the step run on while this walk holds the partition's mutex. */
	before = dbc->internal;
	go = 1;
	__os_yield(NULL, 1, 0);
	if (dbc->internal != before)
		swapped = 1;
	return (0);
}

static void
count_steps(void)
{
#ifdef HAVE_STATISTICS
	DBT key, data;
	DB_MUTEX *mutexp;
	uintmax_t before, after;
	int i;

	mutexp = MUTEXP_SET(dbp->env, dbp->mutex);
	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	CHK(dbp->cursor(dbp, NULL, &dbc, 0));
	CHK(dbc->get(dbc, &key, &data, DB_FIRST));
	before = (uintmax_t)mutexp->mutex_set_wait + mutexp->mutex_set_nowait;
	for (i = 1; i < NKEY; i++)
		CHK(dbc->get(dbc, &key, &data, DB_NEXT));
	after = (uintmax_t)mutexp->mutex_set_wait + mutexp->mutex_set_nowait;
	CHK(dbc->close(dbc));
	printf("  %d steps took the handle's mutex %lu times\n",
	    NKEY - 1, (u_long)(after - before));
	if (after != before) {
		printf("FAIL: cursor steps serialize on the handle's mutex\n");
		exit(1);
	}
#else
	printf("SKIP: the library was built without statistics\n");
	exit(77);
#endif
}

int
main(int argc, char *argv[])
{
	DB_ENV *dbenv;
	DBT key, data;
	pthread_t tid;
	u_int32_t i, count, want;
	char k[8];

	if (argc != 3)
		return (2);
	CHK(db_env_create(&dbenv, 0));
	dbenv->set_errfile(dbenv, stderr);
	CHK(dbenv->open(dbenv, argv[2], DB_CREATE | DB_INIT_LOCK | DB_INIT_LOG |
	    DB_INIT_MPOOL | DB_INIT_TXN | DB_THREAD, 0600));
	CHK(db_create(&dbp, dbenv, 0));
	CHK(dbp->set_bt_compare(dbp, compare));
	CHK(dbp->open(dbp, NULL, "swap.db", NULL, DB_BTREE,
	    DB_CREATE | DB_AUTO_COMMIT | DB_THREAD | DB_READ_UNCOMMITTED,
	    0600));
	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	for (i = 0; i < NKEY; i++) {
		key.data = data.data = k;
		key.size = data.size =
		    (u_int32_t)snprintf(k, sizeof(k), "k%03lu", (u_long)i);
		CHK(dbp->put(dbp, NULL, &key, &data, 0));
	}

	if (strcmp(argv[1], "count") == 0) {
		count_steps();
		goto done;
	}
	mode_same = strcmp(argv[1], "same") == 0;
	if (!mode_same) {
		/*
		 * A thread's partition is a hash of its id, so instead of
		 * looking for two threads that differ, move the cursor.
		 */
		CHK(dbp->cursor(dbp, NULL, &dbc, DB_READ_UNCOMMITTED));
		want = (dbc->part + 1) % DB_CURSOR_NPART;
		CQ_LOCK(dbp->env, DB_CURSOR_PART(dbc));
		TAILQ_REMOVE(&DB_CURSOR_PART(dbc)->active_queue, dbc, links);
		CQ_UNLOCK(dbp->env, DB_CURSOR_PART(dbc));
		dbc->part = want;
		CQ_LOCK(dbp->env, DB_CURSOR_PART(dbc));
		TAILQ_INSERT_TAIL(
		    &DB_CURSOR_PART(dbc)->active_queue, dbc, links);
		CQ_UNLOCK(dbp->env, DB_CURSOR_PART(dbc));
	}
	if (pthread_create(&tid, NULL, stepper, NULL) != 0)
		return (1);
	if (!wait_for(&inside, 20000)) {
		printf("FAIL: the step never reached the comparison\n");
		return (1);
	}
	CHK(__db_walk_cursors(dbp, NULL, visit, &count, 0, 0, NULL));
	(void)pthread_join(tid, NULL);
	printf("  the walk visited %lu cursors\n", (u_long)count);
	if (count != 2) {
		printf("FAIL: expected the cursor and its copy\n");
		return (1);
	}
	if (swapped || parts_seen == 2) {
		printf("FAIL: %s\n", swapped ?
		    "the position moved while the walk held the queue" :
		    "the cursor and its copy are in different partitions");
		return (1);
	}
	CHK(dbc->close(dbc));

done:	CHK(dbp->close(dbp, 0));
	CHK(dbenv->close(dbenv, 0));
	printf("OK\n");
	return (0);
}
