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
 *	With few records on a page, buckets have several overflow pages.  When
 *	the compact then gives up the last bucket, it has to move the records
 *	of more than one of them, and it crashed at the second.
 *
 * cases:
 *	kill	the process dies after the compact, and recovery redoes it
 *	backup	the log is rolled forward over a copy of the database that was
 *		made before the compact.  Nothing crashes.
 *	close	nothing but the compact
 *	undo	the process dies in the transaction that does the compact, and
 *		recovery undoes it
 *	abort	the transaction that does the compact is aborted
 *
 * usage: hash_compact_redo <home> <case> <page size> <record size> [<copy>]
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
#define	RUN		15		/* Records to a bucket if crowded. */
#define	MAXDATA		1024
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
static int crowded;			/* Use crowd(). */
static int keep = 4;			/* One record in keep stays. */
static u_int32_t datasize, pagesize;

/*
 * A hash function that puts RUN of the records that stay in the same bucket.
 * In a transaction of the caller, the compact of a bucket does not give the
 * buckets before it more room, so without this no bucket that it gives up
 * has more than one overflow page.
 */
static u_int32_t
crowd(DB *dbp, const void *key, u_int32_t len)
{
	char buf[20];
	u_int32_t n;

	(void)dbp;
	memset(buf, 0, sizeof(buf));
	memcpy(buf, (const char *)key + 1, len - 1);
	n = (u_int32_t)atoi(buf);
	if (n % (u_int32_t)keep == 0)
		n = n / (u_int32_t)keep / RUN;
	n *= 2654435761U;
	n ^= n >> 15;
	n *= 0x5bd1e995U;
	return (n ^ n >> 13);
}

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
	CK(db->set_pagesize(db, pagesize));
	if (crowded)
		CK(db->set_h_hash(db, crowd));
	CK(db->open(db, NULL, DBFILE,
	    NULL, DB_HASH, DB_CREATE | DB_AUTO_COMMIT, 0600));
}

static void
record(int i, DBT *key, DBT *data)
{
	static char dbuf[MAXDATA], kbuf[20];

	memset(key, 0, sizeof(*key));
	memset(data, 0, sizeof(*data));
	memset(dbuf, 0, sizeof(dbuf));
	(void)snprintf(kbuf, sizeof(kbuf), "k%09d", i);
	(void)snprintf(dbuf, sizeof(dbuf), "record %d", i);
	key->data = kbuf;
	key->size = 10;
	data->data = dbuf;
	data->size = datasize;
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
work(const char *backup, DB_TXN **txnp)
{
	DB_COMPACT stats;
	DB_TXN *txn;
	DBT data, key;
	int i;

	env_open(0);
	for (i = 0; i < NRECS; i++) {
		record(i, &key, &data);
		CK(db->put(db, NULL, &key, &data, 0));
	}
	for (i = 0; i < NRECS; i++)
		if (i % keep != 0) {
			record(i, &key, &data);
			CK(db->del(db, NULL, &key, 0));
		}
	CK(env->txn_checkpoint(env, 0, 0, DB_FORCE));
	if (backup != NULL)
		copy(DBFILE, backup);

	txn = NULL;
	if (txnp != NULL) {
		CK(env->txn_begin(env, NULL, &txn, 0));
		*txnp = txn;
	}
	memset(&stats, 0, sizeof(stats));
	CK(db->compact(db, txn, NULL, NULL, &stats, DB_FREE_SPACE, NULL));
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
		if (seen[i] != (i % keep == 0)) {
			fprintf(stderr, "FAIL: record %d is there %d times\n",
			    i, seen[i]);
			fail = 1;
		}
	CK(db->close(db, 0));
	CK(env->close(env, 0));

	(void)snprintf(path, sizeof(path), "%s/%s", home, DBFILE);
	CK(db_create(&vdb, NULL, 0));
	vdb->set_errfile(vdb, stderr);
	if (crowded)
		CK(vdb->set_h_hash(vdb, crowd));
	CK(vdb->verify(vdb, path, NULL, NULL, 0));
	if (fail)
		_exit(1);
}

static void
case_kill(int in_txn)
{
	DB_TXN *txn;
	pid_t pid;
	int status;

	if ((pid = fork()) == 0) {
		work(NULL, in_txn ? &txn : NULL);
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
	work(backup, NULL);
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
	DB_TXN *txn;
	const char *name;

	if (argc < 5) {
		fprintf(stderr, "usage: hash_compact_redo %s\n",
		    "<home> <case> <page size> <record size> [<copy>]");
		return (2);
	}
	home = argv[1];
	name = argv[2];
	pagesize = (u_int32_t)atoi(argv[3]);
	datasize = (u_int32_t)atoi(argv[4]);
	if (datasize > MAXDATA)
		return (2);
	if (strcmp(name, "undo") == 0 || strcmp(name, "abort") == 0) {
		crowded = 1;
		keep = 2;
	}

	if (strcmp(name, "kill") == 0)
		case_kill(0);
	else if (strcmp(name, "undo") == 0)
		case_kill(1);
	else if (strcmp(name, "backup") == 0 && argc == 6)
		case_backup(argv[5]);
	else if (strcmp(name, "close") == 0) {
		work(NULL, NULL);
		check();
	} else if (strcmp(name, "abort") == 0) {
		work(NULL, &txn);
		CK(txn->abort(txn));
		check();
	} else
		return (2);
	return (0);
}
