/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * bt_split_restart --
 *	Regression test for https://github.com/berkeleydb/libdb/issues/280:
 *	concurrent puts into one btree must never insert a key on a leaf that
 *	does not cover it.
 *
 *	When a put finds its leaf full, __bamc_put splits the tree and then
 *	searches again for the insert position.  It used to start that second
 *	search at the parent of the page it had split, as an optimisation.
 *	The parent is unlocked by then, so another thread can split it first:
 *	the parent then keeps only the left part of its old key range, and a
 *	descent from it reaches the last leaf under it even when the key now
 *	belongs under the new right sibling.  The key was inserted there.  A
 *	normal lookup descends from the root to the correct leaf, does not find
 *	the key, and returns DB_NOTFOUND; a cursor walk still sees it; and
 *	DB->verify reports "last item on page sorted greater than parent
 *	entry".  cursorcache_adjust part B saw it as an intermittent
 *	"writer get: DB_NOTFOUND" in CI.
 *
 *	The workload is the one that found it: NWRITERS threads put and
 *	immediately get keys from a set of NKEYS on 512-byte pages, so leaves
 *	and their parents split constantly.  Each round uses a fresh database,
 *	checks that every put is visible to the writer's own get, and runs
 *	DB->verify.  On an unfixed library about one round in 25 corrupts on a
 *	4-CPU host and one in 300 on a 16- or 32-CPU host, so the default ROUNDS
 *	catch it on either; the ROUNDS environment variable changes it.
 *
 * usage: bt_split_restart <home>
 * Exit 0 = PASS.
 */
#include <sys/types.h>

#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include "db.h"

#define	NWRITERS	8
#define	NKEYS		400
#define	ITERS		4000
#define	PAGESIZE	512
#define	DEF_ROUNDS	1000

static volatile int failed;

/*
 * A panic leaves the other writers blocked on latches nobody will release,
 * so end the process at once rather than wait for the runner's timeout.
 */
static void
on_event(DB_ENV *env, u_int32_t event, void *info)
{
	(void)env;
	(void)info;
	if (event == DB_EVENT_PANIC) {
		fprintf(stderr, "FAIL: environment panic\n");
		printf("bt_split_restart: FAIL (panic)\n");
		fflush(NULL);
		_exit(1);
	}
}

static void
set_dbt(DBT *d, void *data, u_int32_t size)
{
	memset(d, 0, sizeof(*d));
	d->data = data;
	d->size = size;
}

/* Put k, then get it back on the same thread; any miss is a failure. */
static void *
writer(void *arg)
{
	DB *db;
	DBT key, data;
	char kbuf[16], vbuf[16], got[16];
	int i, k, ret;

	db = arg;
	for (i = 0; i < ITERS && !failed; i++) {
		k = (int)(((unsigned)i * 37 +
		    (unsigned)(uintptr_t)pthread_self()) % NKEYS);
		(void)snprintf(kbuf, sizeof(kbuf), "k%06d", k);
		(void)snprintf(vbuf, sizeof(vbuf), "%06d.%06d", k, i);
		set_dbt(&key, kbuf, (u_int32_t)strlen(kbuf) + 1);
		set_dbt(&data, vbuf, (u_int32_t)strlen(vbuf) + 1);
		if ((ret = db->put(db, NULL, &key, &data, 0)) != 0) {
			fprintf(stderr, "FAIL: put %s: %s\n",
			    kbuf, db_strerror(ret));
			failed = 1;
			break;
		}
		set_dbt(&data, got, 0);
		data.ulen = sizeof(got);
		data.flags = DB_DBT_USERMEM;
		if ((ret = db->get(db, NULL, &key, &data, 0)) != 0) {
			fprintf(stderr, "FAIL: get of %s just put: %s\n",
			    kbuf, db_strerror(ret));
			failed = 1;
			break;
		}
	}
	return (NULL);
}

static int
one_round(DB_ENV *env, int round)
{
	DB *db, *vdb;
	pthread_t tid[NWRITERS];
	char name[32];
	int i, ret;

	(void)snprintf(name, sizeof(name), "r%d.db", round);
	if ((ret = db_create(&db, env, 0)) != 0 ||
	    (ret = db->set_pagesize(db, PAGESIZE)) != 0 ||
	    (ret = db->open(db, NULL, name, NULL, DB_BTREE,
	    DB_CREATE | DB_THREAD, 0644)) != 0) {
		fprintf(stderr, "FAIL: open %s: %s\n", name, db_strerror(ret));
		return (1);
	}
	for (i = 0; i < NWRITERS; i++)
		if (pthread_create(&tid[i], NULL, writer, db) != 0) {
			fprintf(stderr, "FAIL: pthread_create\n");
			exit(1);
		}
	for (i = 0; i < NWRITERS; i++)
		(void)pthread_join(tid[i], NULL);
	if ((ret = db->close(db, 0)) != 0) {
		fprintf(stderr, "FAIL: close %s: %s\n", name, db_strerror(ret));
		return (1);
	}

	if ((ret = db_create(&vdb, env, 0)) != 0)
		return (1);
	if ((ret = vdb->verify(vdb, name, NULL, NULL, 0)) != 0) {
		fprintf(stderr, "FAIL: round %d: DB->verify: %s\n",
		    round, db_strerror(ret));
		return (1);
	}
	if (failed) {
		fprintf(stderr, "FAIL: round %d\n", round);
		return (1);
	}
	(void)env->dbremove(env, NULL, name, NULL, 0);
	return (0);
}

int
main(int argc, char **argv)
{
	DB_ENV *env;
	const char *s;
	int r, ret, rounds;

	if (argc != 2) {
		fprintf(stderr, "usage: bt_split_restart <home>\n");
		return (2);
	}
	rounds = (s = getenv("ROUNDS")) != NULL ? atoi(s) : DEF_ROUNDS;
	if ((ret = db_env_create(&env, 0)) != 0)
		return (1);
	env->set_errfile(env, stderr);
	(void)env->set_event_notify(env, on_event);
	if ((ret = env->open(env, argv[1], DB_CREATE | DB_INIT_LOCK |
	    DB_INIT_MPOOL | DB_THREAD, 0644)) != 0) {
		fprintf(stderr, "FAIL: env open: %s\n", db_strerror(ret));
		return (1);
	}
	for (r = 0; r < rounds; r++)
		if (one_round(env, r) != 0) {
			(void)env->close(env, 0);
			printf("bt_split_restart: FAIL in round %d of %d\n",
			    r, rounds);
			return (1);
		}
	if ((ret = env->close(env, 0)) != 0)
		return (1);
	printf("bt_split_restart: PASS (%d rounds, %d writers)\n",
	    rounds, NWRITERS);
	return (0);
}
