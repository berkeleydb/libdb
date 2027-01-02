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
 * usage: rep_client_truncate <home> btree|hash <n>
 * Exit 0 = PASS, 3 = the client shortens the file fewer than n times.
 */
#include <sys/types.h>
#include <sys/stat.h>
#include <sys/wait.h>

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
static int die_at, ntruncate;

/* Stands in for ftruncate(2) in the library. */
static int
truncate_and_die(int fd, off_t size)
{
	int ret;

	ret = ftruncate(fd, size);
	if (die_at != 0 && ++ntruncate == die_at)
		(void)kill(getpid(), SIGKILL);
	return (ret);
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

/* Deliver messages until there are none. */
static void
deliver(void)
{
	struct message *m;
	DB_LSN lsn;
	int ret;

	while ((m = first) != NULL) {
		if ((first = m->next) == NULL)
			last = &first;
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
		free(m->control.data);
		free(m->rec.data);
		free(m);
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
	if (flags == DB_INIT_REP) {
		envs[id] = env;
		CK(env->rep_set_transport(env, id, send_message));
		CK(env->rep_set_timeout(env, DB_REP_CHECKPOINT_DELAY, 0));
		CK(env->rep_set_config(env, DB_REP_CONF_BULK, 1));
	}
	CK(env->open(env, homes[id], DB_CREATE | DB_INIT_LOCK | DB_INIT_LOG |
	    DB_INIT_MPOOL | DB_INIT_TXN | flags, 0600));
	envs[id] = env;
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
child(DBTYPE type, int n)
{
	DB *db;
	DB_COMPACT stats;
	DB_ENV *env;
	DBT data, key;
	int i;

	CK(db_env_set_func_ftruncate(truncate_and_die));
	env_open(MASTER, DB_INIT_REP);
	env_open(CLIENT, DB_INIT_REP);
	env = envs[MASTER];
	CK(env->rep_start(env, NULL, DB_REP_MASTER));
	CK(envs[CLIENT]->rep_start(envs[CLIENT], NULL, DB_REP_CLIENT));
	deliver();

	CK(db_create(&db, env, 0));
	CK(db->set_pagesize(db, PAGESIZE));
	CK(db->open(db, NULL, DBFILE,
	    NULL, type, DB_CREATE | DB_AUTO_COMMIT, 0600));
	for (i = 0; i < NRECS; i++) {
		record(i, &key, &data);
		CK(db->put(db, NULL, &key, &data, 0));
		deliver();
	}
	for (i = 0; i < NRECS; i++)
		if (i % KEEP != 0) {
			record(i, &key, &data);
			CK(db->del(db, NULL, &key, 0));
			deliver();
		}

	/* Put all of it on the client's disk. */
	CK(env->txn_checkpoint(env, 0, 0, DB_FORCE));
	deliver();
	CK(envs[CLIENT]->log_flush(envs[CLIENT], NULL));
	CK(envs[CLIENT]->memp_sync(envs[CLIENT], NULL));

	memset(&stats, 0, sizeof(stats));
	CK(db->compact(db, NULL, NULL, NULL, &stats, DB_FREE_SPACE, NULL));
	die_at = n;
	deliver();
	_exit(3);
}

/* The client alone: every record that was kept is there. */
static void
check(void)
{
	DB *db;
	DB_ENV *env;
	DBT data, key;
	char path[1100];
	int i, lost, ret;

	env_open(CLIENT, DB_RECOVER);
	env = envs[CLIENT];
	CK(db_create(&db, env, 0));
	CK(db->open(db, NULL, DBFILE, NULL, DB_UNKNOWN, DB_AUTO_COMMIT, 0));
	for (i = lost = 0; i < NRECS; i += KEEP) {
		record(i, &key, &data);
		memset(&data, 0, sizeof(data));
		if ((ret = db->get(db, NULL, &key, &data, 0)) != 0 &&
		    lost++ == 0)
			fprintf(stderr, "FAIL: record %d: %s\n",
			    i, db_strerror(ret));
	}
	if (lost != 0)
		fprintf(stderr, "FAIL: %d of %d records are lost\n",
		    lost, NRECS / KEEP);
	CK(db->close(db, 0));
	CK(env->close(env, 0));

	(void)snprintf(path, sizeof(path), "%s/%s", homes[CLIENT], DBFILE);
	CK(db_create(&db, NULL, 0));
	CK(db->verify(db, path, NULL, NULL, 0));
	if (lost != 0)
		_exit(1);
}

int
main(int argc, char *argv[])
{
	pid_t pid;
	int status;

	if (argc != 4 || atoi(argv[3]) < 1) {
		fprintf(stderr,
		    "usage: rep_client_truncate <home> btree|hash <n>\n");
		return (2);
	}
	(void)snprintf(homes[MASTER], sizeof(homes[0]), "%s/master", argv[1]);
	(void)snprintf(homes[CLIENT], sizeof(homes[0]), "%s/client", argv[1]);
	(void)mkdir(homes[MASTER], 0700);
	(void)mkdir(homes[CLIENT], 0700);

	if ((pid = fork()) == 0)
		child(strcmp(argv[2], "hash") == 0 ?
		    DB_HASH : DB_BTREE, atoi(argv[3]));
	if (pid < 0 || waitpid(pid, &status, 0) != pid)
		return (1);
	if (WIFEXITED(status))
		return (WEXITSTATUS(status));
	if (WTERMSIG(status) != SIGKILL) {
		fprintf(stderr, "FAIL: signal %d\n", WTERMSIG(status));
		return (1);
	}
	check();
	return (0);
}
