/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * rep_client_truncate --
 *	A replication client may not shorten a database file before the log
 *	records that say so are on disk.
 *
 *	A DB->compact with DB_FREE_SPACE on the master gives pages back to the
 *	file system, and the client does the same when it applies the
 *	transaction.  With bulk transfer, the client has those log records only
 *	in memory at that point.  If it dies right then, the records are gone,
 *	and its file ends too early for the log that is left.
 *
 *	Master and client are two environments in one process.  The messages
 *	between them wait in a list, so the order of events is always the same.
 *	The process dies right after the client shortens the file for the n-th
 *	time.  Then recovery runs in the client's environment.
 *
 *	The same goes for a client that removes or renames a file.  There, one
 *	transaction on the master copies the records to another database and
 *	removes the first one, or it renames a database.  The client must end
 *	up with all of the transaction or with nothing of it.
 *
 *	And it goes for a DB->truncate of a heap, which shortens the file too.
 *	That transaction also copies the records first.
 *
 * usage: rep_client_truncate <home> btree|hash|remove|rename|heap <n>
 * Exit 0 = PASS, 3 = the client changes files fewer than n times.
 */
#include <sys/types.h>
#include <sys/stat.h>
#include <sys/wait.h>

#include <errno.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include "db.h"

#define	NRECS		1000
#define	KEEP		4		/* One record in KEEP stays. */
#define	PAGESIZE	512
#define	DATASIZE	120
#define	DBFILE		"t.db"
#define	NEWFILE		"new.db"	/* The copy, or the new name. */
#define	MASTER		1		/* Environment ids. */
#define	CLIENT		2

#define	CK(call) do {							\
	int r_ = (call);						\
	if (r_ != 0) {							\
		fprintf(stderr, "FAIL: %s:%d: %s: %s\n",		\
		    __FILE__, __LINE__, #call, db_strerror(r_));	\
		_exit(1);						\
	}								\
} while (0)

struct message {
	struct message *next;
	int to;
	DBT control, rec;
};

static DB_ENV *envs[3];
static struct message *first, **last = &first;
static char homes[3][1024];
static int die_at, nchange;

/* These three stand in for the system calls in the library. */
static int
changed(int ret)
{
	if (ret != 0)
		ret = errno;
	if (die_at != 0 && ++nchange == die_at)
		(void)kill(getpid(), SIGKILL);
	return (ret);
}

static int
truncate_and_die(int fd, off_t size)
{
	return (changed(ftruncate(fd, size)));
}

static int
unlink_and_die(const char *path)
{
	return (changed(unlink(path)));
}

static int
rename_and_die(const char *from, const char *to)
{
	return (changed(rename(from, to)));
}

static void
copy_dbt(DBT *to, const DBT *from)
{
	memset(to, 0, sizeof(*to));
	if ((to->data = malloc(from->size + 1)) == NULL)
		_exit(1);
	if (from->size != 0)
		memcpy(to->data, from->data, from->size);
	to->size = from->size;
}

static int
send_message(DB_ENV *env, const DBT *control, const DBT *rec,
    const DB_LSN *lsnp, int eid, u_int32_t flags)
{
	struct message *m;
	int to;

	(void)lsnp;
	(void)flags;
	to = env == envs[MASTER] ? CLIENT : MASTER;
	if (eid != to && eid != DB_EID_BROADCAST)
		return (0);
	if ((m = calloc(1, sizeof(*m))) == NULL)
		_exit(1);
	m->to = to;
	copy_dbt(&m->control, control);
	copy_dbt(&m->rec, rec);
	*last = m;
	last = &m->next;
	return (0);
}

static struct message *
next_message(void)
{
	struct message *m;

	if ((m = first) != NULL && (first = m->next) == NULL)
		last = &first;
	return (m);
}

static void
free_message(struct message *m)
{
	free(m->control.data);
	free(m->rec.data);
	free(m);
}

static void
drop_messages(void)
{
	struct message *m;

	while ((m = next_message()) != NULL)
		free_message(m);
}

/* Deliver messages until there are none. */
static void
deliver(void)
{
	struct message *m;
	DB_LSN lsn;
	int ret;

	while ((m = next_message()) != NULL) {
		ret = envs[m->to]->rep_process_message(envs[m->to],
		    &m->control, &m->rec, MASTER + CLIENT - m->to, &lsn);
		switch (ret) {
		case DB_REP_IGNORE:
		case DB_REP_ISPERM:
		case DB_REP_NEWSITE:
		case DB_REP_NOTPERM:
			break;
		default:
			CK(ret);
		}
		free_message(m);
	}
}

static void
env_open(int id, u_int32_t flags)
{
	DB_ENV *env;

	CK(db_env_create(&env, 0));
	env->set_errfile(env, stderr);
	env->set_errpfx(env, id == MASTER ? "master" : "client");
	CK(env->set_flags(env, DB_TXN_NOSYNC, 1));
	if (flags & DB_INIT_REP) {
		envs[id] = env;
		CK(env->rep_set_transport(env, id, send_message));
		CK(env->rep_set_timeout(env, DB_REP_CHECKPOINT_DELAY, 0));
		CK(env->rep_set_config(env, DB_REP_CONF_BULK, 1));
	}
	CK(env->open(env, homes[id], DB_CREATE | DB_INIT_LOCK | DB_INIT_LOG |
	    DB_INIT_MPOOL | DB_INIT_TXN | flags, 0600));
	envs[id] = env;
}

static DB *
db_open(const char *name, DBTYPE type)
{
	DB *db;

	CK(db_create(&db, envs[MASTER], 0));
	CK(db->set_pagesize(db, PAGESIZE));
	CK(db->open(db, NULL, name,
	    NULL, type, DB_CREATE | DB_AUTO_COMMIT, 0600));
	return (db);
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

/* Fill a heap.  It has no deleted records, and its keys are of no interest. */
static void
load_heap(DB *db)
{
	DBT data, key;
	DB_HEAP_RID rid;
	int i;

	for (i = 0; i < NRECS; i++) {
		record(i, &key, &data);
		memset(&key, 0, sizeof(key));
		key.data = &rid;
		key.ulen = sizeof(rid);
		key.flags = DB_DBT_USERMEM;
		CK(db->put(db, NULL, &key, &data, DB_APPEND));
	}
}

/* Copy the database and remove or truncate it, or rename it. */
static void
remove_or_rename(DB *db, DB *newdb)
{
	DB_ENV *env;
	DB_TXN *txn;
	DBT data, key;
	DBTYPE type;
	u_int32_t removed;
	int i;

	env = envs[MASTER];
	CK(db->get_type(db, &type));
	if (type != DB_HEAP)
		CK(db->close(db, 0));
	CK(env->txn_begin(env, NULL, &txn, 0));
	if (newdb == NULL)
		CK(env->dbrename(env, txn, DBFILE, NULL, NEWFILE, 0));
	else {
		for (i = 0; i < NRECS; i += KEEP) {
			record(i, &key, &data);
			CK(newdb->put(newdb, txn, &key, &data, 0));
		}
		if (type == DB_HEAP)
			CK(db->truncate(db, txn, &removed, 0));
		else
			CK(env->dbremove(env, txn, DBFILE, NULL, 0));
	}
	CK(txn->commit(txn, 0));
}

static void
child(const char *what, int n)
{
	DB *db, *newdb;
	DB_COMPACT stats;
	DB_ENV *env;
	DBT data, key;
	DBTYPE type;
	char cmd[3200];
	int copies, i;

	type = strcmp(what, "hash") == 0 ? DB_HASH :
	    strcmp(what, "heap") == 0 ? DB_HEAP : DB_BTREE;
	copies = type == DB_HEAP || strcmp(what, "remove") == 0;
	CK(db_env_set_func_ftruncate(truncate_and_die));
	CK(db_env_set_func_unlink(unlink_and_die));
	CK(db_env_set_func_rename(rename_and_die));

	/* Load the database, with no client yet. */
	env_open(MASTER, DB_INIT_REP);
	env = envs[MASTER];
	CK(env->rep_start(env, NULL, DB_REP_MASTER));
	db = db_open(DBFILE, type);
	if (type == DB_HEAP)
		load_heap(db);
	else
		for (i = 0; i < NRECS; i++) {
			record(i, &key, &data);
			CK(db->put(db, NULL, &key, &data, 0));
		}
	for (i = 0; type != DB_HEAP && i < NRECS; i++)
		if (i % KEEP != 0) {
			record(i, &key, &data);
			CK(db->del(db, NULL, &key, 0));
		}
	CK(db->close(db, 0));
	if (copies) {
		db = db_open(NEWFILE, DB_BTREE);
		CK(db->close(db, 0));
	}
	CK(env->txn_checkpoint(env, 0, 0, DB_FORCE));
	CK(env->close(env, 0));

	/* The client starts from a copy of the master. */
	drop_messages();
	(void)snprintf(cmd, sizeof(cmd), "cp %s/*.db %s/log.* %s/",
	    homes[MASTER], homes[MASTER], homes[CLIENT]);
	CK(system(cmd));
	(void)snprintf(cmd, sizeof(cmd),
	    "cp %s/__db.rep.system %s/", homes[MASTER], homes[CLIENT]);
	CK(system(cmd));
	env_open(MASTER, DB_INIT_REP | DB_RECOVER);
	env_open(CLIENT, DB_INIT_REP | DB_RECOVER);
	env = envs[MASTER];
	CK(env->rep_start(env, NULL, DB_REP_MASTER));
	CK(envs[CLIENT]->rep_start(envs[CLIENT], NULL, DB_REP_CLIENT));
	deliver();

	/*
	 * When a client starts, the master refuses to remove or rename a
	 * database for 30 seconds.  Start the master again to end that.
	 */
	CK(env->close(env, 0));
	env_open(MASTER, DB_INIT_REP | DB_RECOVER);
	env = envs[MASTER];
	CK(env->rep_start(env, NULL, DB_REP_MASTER));
	deliver();

	db = db_open(DBFILE, type);
	newdb = copies ? db_open(NEWFILE, DB_BTREE) : NULL;
	deliver();
	CK(envs[CLIENT]->log_flush(envs[CLIENT], NULL));
	CK(envs[CLIENT]->memp_sync(envs[CLIENT], NULL));

	if (copies || strcmp(what, "rename") == 0)
		remove_or_rename(db, newdb);
	else {
		memset(&stats, 0, sizeof(stats));
		CK(db->compact(db,
		    NULL, NULL, NULL, &stats, DB_FREE_SPACE, NULL));
	}
	die_at = n;
	deliver();
	_exit(3);
}

/* Count the records of a heap with a scan. */
static int
count_heap(DB *db)
{
	DBC *dbc;
	DBT data, key;
	int n, ret;

	CK(db->cursor(db, NULL, &dbc, 0));
	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	for (n = 0; (ret = dbc->get(dbc, &key, &data, DB_NEXT)) == 0; n++)
		;
	if (ret != DB_NOTFOUND)
		fprintf(stderr, "FAIL: scan: %s\n", db_strerror(ret));
	CK(dbc->close(dbc));
	return (n);
}

/*
 * Count the records that were kept, and verify the file.  Return -1 if there
 * is no such database.
 */
static int
count(DB_ENV *env, const char *name)
{
	DB *db;
	DBT data, key;
	DBTYPE type;
	char path[1100];
	int i, n, ret;

	(void)snprintf(path, sizeof(path), "%s/%s", homes[CLIENT], name);
	if (access(path, F_OK) != 0)
		return (-1);

	CK(db_create(&db, env, 0));
	CK(db->open(db, NULL, name, NULL, DB_UNKNOWN, DB_AUTO_COMMIT, 0));
	CK(db->get_type(db, &type));
	n = type == DB_HEAP ? count_heap(db) : 0;
	for (i = 0; type != DB_HEAP && i < NRECS; i += KEEP) {
		record(i, &key, &data);
		memset(&data, 0, sizeof(data));
		if ((ret = db->get(db, NULL, &key, &data, 0)) == 0)
			n++;
		else if (ret != DB_NOTFOUND)
			fprintf(stderr, "FAIL: %s: record %d: %s\n",
			    name, i, db_strerror(ret));
	}
	CK(db->close(db, 0));
	CK(env->memp_sync(env, NULL));
	CK(db_create(&db, NULL, 0));
	CK(db->verify(db, path, NULL, NULL, 0));
	return (n);
}

/* The client alone: every record that was kept is there. */
static void
check(const char *what)
{
	DB_ENV *env;
	int all, new, ok, old;

	env_open(CLIENT, DB_RECOVER);
	env = envs[CLIENT];
	old = count(env, DBFILE);
	new = count(env, NEWFILE);
	CK(env->close(env, 0));

	all = NRECS / KEEP;
	if (strcmp(what, "remove") == 0)
		ok = (old == all && new == 0) || (old == -1 && new == all);
	else if (strcmp(what, "rename") == 0)
		ok = (old == all && new == -1) || (old == -1 && new == all);
	else if (strcmp(what, "heap") == 0)
		ok = (old == NRECS && new == 0) || (old == 0 && new == all);
	else
		ok = old == all;
	if (!ok) {
		fprintf(stderr,
		    "FAIL: %s has %d and %s has %d of %d records\n",
		    DBFILE, old, NEWFILE, new, all);
		_exit(1);
	}
}

int
main(int argc, char *argv[])
{
	pid_t pid;
	int status;

	if (argc != 4 || atoi(argv[3]) < 1) {
		fprintf(stderr,
		    "usage: rep_client_truncate <home> <what> <n>\n");
		return (2);
	}
	(void)snprintf(homes[MASTER], sizeof(homes[0]), "%s/master", argv[1]);
	(void)snprintf(homes[CLIENT], sizeof(homes[0]), "%s/client", argv[1]);
	(void)mkdir(homes[MASTER], 0700);
	(void)mkdir(homes[CLIENT], 0700);

	if ((pid = fork()) == 0)
		child(argv[2], atoi(argv[3]));
	if (pid < 0 || waitpid(pid, &status, 0) != pid)
		return (1);
	if (WIFEXITED(status))
		return (WEXITSTATUS(status));
	if (WTERMSIG(status) != SIGKILL) {
		fprintf(stderr, "FAIL: signal %d\n", WTERMSIG(status));
		return (1);
	}
	check(argv[2]);
	return (0);
}
