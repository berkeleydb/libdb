/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * cursorcache_exitclean --
 *	Regression driver for https://github.com/berkeleydb/libdb/issues/281:
 *	a process that closes every environment and handle it opened must end
 *	with no heap memory still allocated by the library.
 *
 *	The per-thread cursor cache keeps a process-global registry of open
 *	handles.  Closing a handle unlinked its registry node but kept the
 *	node on a static free list for the next open, so the last node of a
 *	process was never freed, and valgrind reported it as "still
 *	reachable" from __db_cursor_cache_register.  db_dump showed it.
 *
 *	The driver opens a transactional environment and a btree twice in a
 *	row, reads through cursors on the main thread and on worker threads
 *	that exit while the handle is open (which exercises the cache's
 *	thread-exit path), and closes everything.  The runner checks the
 *	result under valgrind: zero bytes in use at exit.
 *
 * usage: cursorcache_exitclean <home>
 * Exit 0 = the workload ran; the leak verdict is the runner's.
 */
#include <sys/types.h>

#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "db.h"

#define	NKEYS		50
#define	NTHREADS	4

#define	CHK(call) do {							\
	int _r = (call);						\
	if (_r != 0) {							\
		fprintf(stderr, "FAIL: %s:%d: %s: %s\n",		\
		    __FILE__, __LINE__, #call, db_strerror(_r));	\
		exit(1);						\
	}								\
} while (0)

/* Read every key through a fresh cursor and one DB->get per key. */
static void
read_all(DB *dbp)
{
	DBC *dbc;
	DBT key, data;
	char kbuf[16];
	int i, n, ret;

	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	key.flags = data.flags = DB_DBT_REALLOC;
	CHK(dbp->cursor(dbp, NULL, &dbc, 0));
	for (n = 0; (ret = dbc->get(dbc, &key, &data, DB_NEXT)) == 0; n++)
		;
	if (ret != DB_NOTFOUND || n != NKEYS) {
		fprintf(stderr, "FAIL: cursor walk saw %d keys (%s)\n",
		    n, db_strerror(ret));
		exit(1);
	}
	CHK(dbc->close(dbc));
	free(key.data);
	memset(&key, 0, sizeof(key));
	for (i = 0; i < NKEYS; i++) {
		key.size = (u_int32_t)snprintf(kbuf, sizeof(kbuf), "k%04d", i);
		key.data = kbuf;
		CHK(dbp->get(dbp, NULL, &key, &data, 0));
	}
	free(data.data);
}

static void *
worker(void *arg)
{
	read_all(arg);
	return (NULL);
}

static void
one_pass(const char *home)
{
	DB_ENV *env;
	DB *dbp;
	DBT key, data;
	pthread_t tid[NTHREADS];
	char kbuf[16];
	int i;

	CHK(db_env_create(&env, 0));
	env->set_errfile(env, stderr);
	CHK(env->open(env, home, DB_CREATE | DB_INIT_LOCK | DB_INIT_LOG |
	    DB_INIT_MPOOL | DB_INIT_TXN | DB_THREAD, 0644));
	CHK(db_create(&dbp, env, 0));
	CHK(dbp->open(dbp, NULL, "c.db", NULL, DB_BTREE,
	    DB_CREATE | DB_AUTO_COMMIT | DB_THREAD, 0644));

	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	for (i = 0; i < NKEYS; i++) {
		key.size = (u_int32_t)snprintf(kbuf, sizeof(kbuf), "k%04d", i);
		key.data = kbuf;
		data.data = kbuf;
		data.size = key.size;
		CHK(dbp->put(dbp, NULL, &key, &data, DB_AUTO_COMMIT));
	}
	read_all(dbp);
	for (i = 0; i < NTHREADS; i++)
		if (pthread_create(&tid[i], NULL, worker, dbp) != 0) {
			fprintf(stderr, "FAIL: pthread_create\n");
			exit(1);
		}
	for (i = 0; i < NTHREADS; i++)
		(void)pthread_join(tid[i], NULL);

	CHK(dbp->close(dbp, 0));
	CHK(env->close(env, 0));
}

int
main(int argc, char **argv)
{
	if (argc != 2) {
		fprintf(stderr, "usage: cursorcache_exitclean <home>\n");
		return (2);
	}
	one_pass(argv[1]);
	one_pass(argv[1]);
	printf("cursorcache_exitclean: workload done\n");
	return (0);
}
