/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * inmem_recover --
 *	Recovery must be able to replay the creation of a named in-memory
 *	database.
 *
 *	A child creates one in a transactional environment, writes to it,
 *	flushes the log and exits without closing anything, as a crash would.
 *	The parent then opens the environment with DB_RECOVER.  The database
 *	itself is gone, as it lived in the cache, but its log records are
 *	replayed, and recovery has to finish.  The test does this twice: with
 *	the creation and the writes committed, so that recovery redoes them,
 *	and with both in a transaction that never commits, so that recovery
 *	undoes records for a database whose creation it also undoes.
 *
 *	Creating such a database logs a registration of its handle before the
 *	open completes.  When __dbreg_id_to_db() refused to return a handle
 *	that was not yet open, the records after the registration could not be
 *	replayed, and recovery panicked with "Recovery function for LSN ...
 *	failed on forward pass".
 *
 * usage: inmem_recover <home-committed> <home-uncommitted>
 * Exit 0 = PASS.
 */
#include <sys/types.h>
#include <sys/wait.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include "db.h"

#define	ENVF	(DB_CREATE | DB_INIT_LOCK | DB_INIT_LOG | DB_INIT_MPOOL | DB_INIT_TXN)

/* Create and fill the database, in one transaction if "commit" is 0. */
static int
writer(const char *home, int commit)
{
	DB_ENV *e;
	DB *d;
	DB_TXN *txn;
	DBT k, v;
	char kb[16];
	int i, ret;

	if ((ret = db_env_create(&e, 0)) != 0)
		return (10);
	e->set_errfile(e, stderr);
	if ((ret = e->open(e, home, ENVF, 0)) != 0)
		return (11);
	txn = NULL;
	if (!commit && (ret = e->txn_begin(e, NULL, &txn, 0)) != 0)
		return (16);
	if ((ret = db_create(&d, e, 0)) != 0)
		return (12);
	if ((ret = d->open(d, txn, NULL, "mem", DB_BTREE,
	    DB_CREATE | (commit ? DB_AUTO_COMMIT : 0), 0)) != 0)
		return (13);
	for (i = 0; i < 200; i++) {
		memset(&k, 0, sizeof(k));
		memset(&v, 0, sizeof(v));
		(void)snprintf(kb, sizeof(kb), "k%06d", i);
		k.data = kb; k.size = (u_int32_t)strlen(kb);
		v.data = kb; v.size = (u_int32_t)strlen(kb);
		if ((ret = d->put(d, txn, &k, &v, 0)) != 0)
			return (14);
	}
	if ((ret = e->log_flush(e, NULL)) != 0)
		return (15);
	_exit(0);
}

/* Crash a writer in "home", then run recovery there.  Returns 0 if it works. */
static int
crash_and_recover(const char *home, int commit)
{
	DB_ENV *e;
	pid_t pid;
	int ret, status;

	if ((pid = fork()) == 0)
		_exit(writer(home, commit));
	if (waitpid(pid, &status, 0) != pid || !WIFEXITED(status) ||
	    WEXITSTATUS(status) != 0) {
		printf("  FAIL: the writer failed (status 0x%x)\n", status);
		return (1);
	}
	if ((ret = db_env_create(&e, 0)) != 0)
		return (1);
	e->set_errfile(e, stderr);
	if ((ret = e->open(e, home, ENVF | DB_RECOVER, 0)) != 0) {
		printf("  FAIL: recovery with the creation %s returned %s\n",
		    commit ? "committed" : "uncommitted", db_strerror(ret));
		return (1);
	}
	(void)e->close(e, 0);
	printf("  ok: recovery with the creation %s\n",
	    commit ? "committed" : "uncommitted");
	return (0);
}

int
main(int argc, char **argv)
{
	int failed;

	if (argc != 3) {
		fprintf(stderr,
		    "usage: inmem_recover <home-committed> <home-uncommitted>\n");
		return (2);
	}
	failed = crash_and_recover(argv[1], 1);
	failed |= crash_and_recover(argv[2], 0);
	if (failed) {
		printf("inmem_recover: FAIL\n");
		return (1);
	}
	printf("inmem_recover: PASS\n");
	return (0);
}
