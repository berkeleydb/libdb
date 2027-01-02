/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * txn_remove_nosync --
 *	A transaction that removes a database may not lose the file when it is
 *	rolled back itself.
 *
 *	The file is unlinked at the end of the commit.  With DB_TXN_NOSYNC or
 *	DB_TXN_WRITE_NOSYNC the commit record was not on disk at that point, so
 *	a crash rolled the transaction back, but the file was gone.
 *
 *	One transaction copies the records of a database to another one and
 *	removes the first.  The process dies right after the n-th unlink, or
 *	after the commit.  The log then loses what was not flushed, as in a
 *	power failure.  After recovery the records must be in one of the two
 *	databases.
 *
 * usage: txn_remove_nosync <home> <case> <n>
 *	n is the number of the unlink, or 0 to die after the commit.
 * Exit 0 = PASS, 3 = there are fewer than n unlinks.
 */
#include <sys/types.h>
#include <sys/stat.h>
#include <sys/wait.h>

#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include "db.h"

#define	NRECS		200
#define	OLD		"old.db"
#define	NEW		"new.db"
#define	RENAMED		"renamed.db"
#define	LOGFILE		"log.0000000001"

#define	CK(call) do {							\
	int r_ = (call);						\
	if (r_ != 0) {							\
		fprintf(stderr, "FAIL: %s:%d: %s: %s\n",		\
		    __FILE__, __LINE__, #call, db_strerror(r_));	\
		_exit(1);						\
	}								\
} while (0)

static const struct testcase {
	const char *name;
	DBTYPE type;
	u_int32_t commit;		/* Flags of the commit. */
	u_int32_t envflag;		/* Flag of the environment. */
	enum { REMOVE, RENAME } op;
	enum { NO, COMMITTED, OPEN, ABORTED } child;
} cases[] = {
	{ "sync", DB_BTREE, DB_TXN_SYNC, 0, REMOVE, NO },
	{ "nosync", DB_BTREE, DB_TXN_NOSYNC, 0, REMOVE, NO },
	{ "write_nosync", DB_BTREE, DB_TXN_WRITE_NOSYNC, 0, REMOVE, NO },
	{ "env_nosync", DB_BTREE, 0, DB_TXN_NOSYNC, REMOVE, NO },
	{ "env_write_nosync",
	    DB_BTREE, 0, DB_TXN_WRITE_NOSYNC, REMOVE, NO },
	{ "child", DB_BTREE, DB_TXN_NOSYNC, 0, REMOVE, COMMITTED },
	{ "open_child", DB_BTREE, DB_TXN_NOSYNC, 0, REMOVE, OPEN },
	{ "aborted_child", DB_BTREE, DB_TXN_NOSYNC, 0, REMOVE, ABORTED },
	{ "queue", DB_QUEUE, DB_TXN_NOSYNC, 0, REMOVE, NO },
	{ "rename", DB_BTREE, DB_TXN_NOSYNC, 0, RENAME, NO },
};

static const struct testcase *tc;
static DB_ENV *env;
static char logpath[1024], syncpath[1024];
static const char *home;
static int armed, nunlink, stop;

static void
copy_file(const char *from, const char *to)
{
	char buf[65536];
	ssize_t n;
	int in, out;

	if ((in = open(from, O_RDONLY)) < 0 ||
	    (out = open(to, O_CREAT | O_TRUNC | O_WRONLY, 0600)) < 0)
		_exit(1);
	while ((n = read(in, buf, sizeof(buf))) > 0)
		if (write(out, buf, (size_t)n) != n)
			_exit(1);
	if (n < 0 || close(in) != 0 || close(out) != 0)
		_exit(1);
}

/*
 * Keep a copy of the log as it is on disk.  Its size says nothing, because
 * the library makes a log file longer before it writes the records.
 */
static int
note_fsync(int fd)
{
	struct stat file, log;

	if (fsync(fd) != 0)
		return (errno);
	if (armed && fstat(fd, &file) == 0 && stat(logpath, &log) == 0 &&
	    file.st_ino == log.st_ino && file.st_dev == log.st_dev)
		copy_file(logpath, syncpath);
	return (0);
}

static int
unlink_and_die(const char *path)
{
	int ret;

	ret = unlink(path) == 0 ? 0 : errno;
	if (armed && ++nunlink == stop)
		(void)kill(getpid(), SIGKILL);
	return (ret);
}

static void
env_open(u_int32_t flags)
{
	CK(db_env_create(&env, 0));
	env->set_errfile(env, stderr);
	if (tc->envflag != 0)
		CK(env->set_flags(env, tc->envflag, 1));
	CK(env->open(env, home, DB_CREATE | DB_INIT_LOCK |
	    DB_INIT_LOG | DB_INIT_MPOOL | DB_INIT_TXN | flags, 0600));
}

static DB *
db_open(const char *name)
{
	DB *db;

	CK(db_create(&db, env, 0));
	CK(db->set_pagesize(db, 512));
	if (tc->type == DB_QUEUE) {
		CK(db->set_re_len(db, 40));
		CK(db->set_q_extentsize(db, 1));
	}
	CK(db->open(db, NULL, name,
	    NULL, tc->type, DB_CREATE | DB_AUTO_COMMIT, 0600));
	return (db);
}

static void
fill(DB *db, DB_TXN *txn)
{
	DBT data, key;
	db_recno_t i;

	for (i = 1; i <= NRECS; i++) {
		memset(&key, 0, sizeof(key));
		memset(&data, 0, sizeof(data));
		key.data = data.data = &i;
		key.size = data.size = sizeof(i);
		CK(db->put(db, txn, &key, &data, 0));
	}
}

static void
child(void)
{
	DB *db, *newdb;
	DB_TXN *kid, *txn;

	CK(db_env_set_func_fsync(note_fsync));
	CK(db_env_set_func_unlink(unlink_and_die));

	env_open(0);
	db = db_open(OLD);
	fill(db, NULL);
	CK(db->close(db, 0));
	newdb = db_open(NEW);
	CK(env->txn_checkpoint(env, 0, 0, DB_FORCE));
	copy_file(logpath, syncpath);
	armed = 1;

	CK(env->txn_begin(env, NULL, &txn, 0));
	if (tc->op == REMOVE)
		fill(newdb, txn);
	kid = NULL;
	if (tc->child != NO)
		CK(env->txn_begin(env, txn, &kid, 0));
	if (tc->op == RENAME)
		CK(env->dbrename(env, txn, OLD, NULL, RENAMED, 0));
	else
		CK(env->dbremove(env, kid == NULL ? txn : kid, OLD, NULL, 0));
	if (tc->child == COMMITTED)
		CK(kid->commit(kid, 0));
	if (tc->child == ABORTED)
		CK(kid->abort(kid));
	CK(txn->commit(txn, tc->commit));
	if (stop != 0)
		_exit(3);
	(void)kill(getpid(), SIGKILL);
}

/* Return the number of records, or -1 if there is no such database. */
static int
count(const char *name)
{
	DB *db;
	DBC *dbc;
	DBT data, key;
	char path[1024];
	int n, ret;

	(void)snprintf(path, sizeof(path), "%s/%s", home, name);
	if (access(path, F_OK) != 0)
		return (-1);
	db = db_open(name);
	CK(db->cursor(db, NULL, &dbc, 0));
	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	for (n = 0; (ret = dbc->get(dbc, &key, &data, DB_NEXT)) == 0;)
		n++;
	if (ret != DB_NOTFOUND)
		CK(ret);
	CK(dbc->close(dbc));
	CK(db->close(db, 0));
	return (n);
}

static int
check(void)
{
	int new, old, renamed, ok;

	env_open(DB_RECOVER);
	old = count(OLD);
	new = count(NEW);
	renamed = count(RENAMED);
	CK(env->close(env, 0));

	if (tc->op == RENAME)
		ok = (old == NRECS && renamed == -1) ||
		    (old == -1 && renamed == NRECS);
	else if (tc->child == ABORTED)
		ok = old == NRECS && (new == 0 || new == NRECS);
	else
		ok = (old == NRECS && new == 0) || (old == -1 && new == NRECS);
	if (!ok)
		fprintf(stderr,
		    "FAIL: %s: %d records, %s: %d records, %s: %d records\n",
		    OLD, old, NEW, new, RENAMED, renamed);
	return (ok ? 0 : 1);
}

int
main(int argc, char *argv[])
{
	pid_t pid;
	size_t i;
	int status;

	if (argc != 4)
		return (2);
	home = argv[1];
	stop = atoi(argv[3]);
	for (i = 0; i < sizeof(cases) / sizeof(cases[0]); i++)
		if (strcmp(argv[2], cases[i].name) == 0)
			tc = &cases[i];
	if (tc == NULL) {
		fprintf(stderr, "unknown case %s\n", argv[2]);
		return (2);
	}
	(void)snprintf(logpath, sizeof(logpath), "%s/%s", home, LOGFILE);
	(void)snprintf(syncpath, sizeof(syncpath), "%s/synced", home);

	if ((pid = fork()) == 0)
		child();
	if (pid < 0 || waitpid(pid, &status, 0) != pid)
		return (1);
	if (WIFEXITED(status))
		return (WEXITSTATUS(status));
	if (WTERMSIG(status) != SIGKILL) {
		fprintf(stderr, "FAIL: signal %d\n", WTERMSIG(status));
		return (1);
	}

	/* The power goes out: the log keeps what was flushed. */
	copy_file(syncpath, logpath);
	return (check());
}
