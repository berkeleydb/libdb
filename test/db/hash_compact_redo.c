/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * hash_compact_redo --
 *	Redo of a hash DB->compact with DB_FREE_SPACE must give the same
 *	database as the compact did.
 *
 *	The compact moves bucket pages to lower page numbers.  A page that it
 *	empties and keeps, as an empty bucket, gives up its links to the rest
 *	of the bucket.  Redo left the links in place, so the pages of the moved
 *	bucket were in two buckets: their records were returned twice, and
 *	later updates of one bucket destroyed records of the other.
 *
 * cases:
 *	kill	the process dies after the compact, and recovery redoes it
 *	backup	the log is rolled forward over a copy of the database that was
 *		made before the compact.  Nothing crashes.
 *
 * usage: hash_compact_redo <home> <case>
 * Exit 0 = PASS.
 */
#include <sys/types.h>
#include <sys/wait.h>

#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include "db.h"

#define	NRECS		5000
#define	KEEP		4		/* One record in KEEP stays. */
#define	PAGESIZE	512
#define	DATASIZE	120
#define	CACHESIZE	(64 * 1024 * 1024)
#define	DBFILE		"h.db"

#define	CK(call) do {							\
	int r_ = (call);						\
	if (r_ != 0) {							\
		fprintf(stderr, "FAIL: %s:%d: %s: %s\n",		\
		    __FILE__, __LINE__, #call, db_strerror(r_));	\
		_exit(1);						\
	}								\
} while (0)

static DB *db;
static DB_ENV *env;
static const char *home;

static void
env_open(u_int32_t flags)
{
	CK(db_env_create(&env, 0));
	env->set_errfile(env, stderr);
	CK(env->set_flags(env, DB_TXN_NOSYNC, 1));
	/* No page may leave the cache on its own, or redo skips that page. */
	CK(env->set_cachesize(env, 0, CACHESIZE, 1));
	CK(env->open(env, home, DB_CREATE | DB_INIT_LOCK |
	    DB_INIT_LOG | DB_INIT_MPOOL | DB_INIT_TXN | flags, 0600));
	CK(db_create(&db, env, 0));
	CK(db->set_pagesize(db, PAGESIZE));
	CK(db->open(db, NULL, DBFILE,
	    NULL, DB_HASH, DB_CREATE | DB_AUTO_COMMIT, 0600));
}

static void
record(int i, DBT *key, DBT *data)
{
	static char dbuf[DATASIZE], kbuf[20];

	memset(key, 0, sizeof(*key));
	memset(data, 0, sizeof(*data));
	memset(dbuf, 0, sizeof(dbuf));
	(void)snprintf(kbuf, sizeof(kbuf), "k%09d", i);
	(void)snprintf(dbuf, sizeof(dbuf), "record %d", i);
	key->data = kbuf;
	key->size = 10;
	data->data = dbuf;
	data->size = sizeof(dbuf);
}

static void
copy(const char *pattern, const char *to)
{
	char cmd[2048];

	(void)snprintf(cmd, sizeof(cmd), "cp %s/%s %s/", home, pattern, to);
	CK(system(cmd));
}

/* Fill the database, delete most of it, and compact it. */
static void
work(const char *backup)
{
	DB_COMPACT stats;
	DBT data, key;
	int i;

	env_open(0);
	for (i = 0; i < NRECS; i++) {
		record(i, &key, &data);
		CK(db->put(db, NULL, &key, &data, 0));
	}
	for (i = 0; i < NRECS; i++)
		if (i % KEEP != 0) {
			record(i, &key, &data);
			CK(db->del(db, NULL, &key, 0));
		}
	CK(env->txn_checkpoint(env, 0, 0, DB_FORCE));
	if (backup != NULL)
		copy(DBFILE, backup);

	memset(&stats, 0, sizeof(stats));
	CK(db->compact(db, NULL, NULL, NULL, &stats, DB_FREE_SPACE, NULL));
	if (stats.compact_pages_truncated == 0) {
		fprintf(stderr, "FAIL: the compact had nothing to do\n");
		_exit(1);
	}
	CK(env->log_flush(env, NULL));
}

/* Every record that was kept is there once, and nothing else is. */
static void
check(void)
{
	static int seen[NRECS];
	DBC *dbc;
	DB *vdb;
	DBT data, key;
	char path[1024];
	int fail, i, ret;

	fail = 0;
	CK(db->cursor(db, NULL, &dbc, 0));
	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	while ((ret = dbc->get(dbc, &key, &data, DB_NEXT)) == 0) {
		if (sscanf(data.data, "record %d", &i) != 1 ||
		    i < 0 || i >= NRECS) {
			fprintf(stderr, "FAIL: unknown record\n");
			_exit(1);
		}
		seen[i]++;
	}
	if (ret != DB_NOTFOUND)
		CK(ret);
	CK(dbc->close(dbc));
	for (i = 0; i < NRECS; i++)
		if (seen[i] != (i % KEEP == 0)) {
			fprintf(stderr, "FAIL: record %d is there %d times\n",
			    i, seen[i]);
			fail = 1;
		}
	CK(db->close(db, 0));
	CK(env->close(env, 0));

	(void)snprintf(path, sizeof(path), "%s/%s", home, DBFILE);
	CK(db_create(&vdb, NULL, 0));
	vdb->set_errfile(vdb, stderr);
	CK(vdb->verify(vdb, path, NULL, NULL, 0));
	if (fail)
		_exit(1);
}

static void
case_kill(void)
{
	pid_t pid;
	int status;

	if ((pid = fork()) == 0) {
		work(NULL);
		(void)kill(getpid(), SIGKILL);
	}
	if (pid < 0 || waitpid(pid, &status, 0) != pid ||
	    !WIFSIGNALED(status) || WTERMSIG(status) != SIGKILL) {
		fprintf(stderr, "FAIL: the child did not run to the end\n");
		_exit(1);
	}
	env_open(DB_RECOVER);
	check();
}

static void
case_backup(const char *backup)
{
	work(backup);
	CK(db->close(db, 0));
	CK(env->close(env, 0));
	copy("log.*", backup);

	home = backup;
	env_open(DB_RECOVER_FATAL);
	check();
}

int
main(int argc, char *argv[])
{
	if (argc == 3 && strcmp(argv[2], "kill") == 0) {
		home = argv[1];
		case_kill();
	} else if (argc == 4 && strcmp(argv[2], "backup") == 0) {
		home = argv[1];
		case_backup(argv[3]);
	} else {
		fprintf(stderr, "usage: hash_compact_redo <home> kill\n");
		fprintf(stderr,
		    "       hash_compact_redo <home> backup <copy>\n");
		return (2);
	}
	return (0);
}
