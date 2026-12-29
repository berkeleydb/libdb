/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * crypto_freezer.c --
 *	Helper for run_crypto_freezer.sh: make a multiversion environment
 *	freeze buffers, and look for record bytes in the freezer files.
 *
 * usage: crypto_freezer HOME crypto|plain btree|heap
 *	    [tamper|freeze|thaw|threads|swap]
 *
 * A snapshot transaction keeps the first version of every page alive while
 * every record is rewritten twice in a cache far smaller than the versions,
 * so the cache has to move old versions out to HOME/__db.freezer.* files.
 * The helper then searches those files for the marker every record starts
 * with, and reads every record back through the snapshot (which thaws the
 * frozen versions) to check that it still sees the first generation.
 *
 * With "tamper" it first changes one byte of every page in the freezer files,
 * the way someone with write access to the home directory could.
 *
 * With "freeze" it does the same and leaves the environment's regions behind.
 * It flushes the database before the snapshot's walk, which then fills the
 * cache with the first generation and so freezes the newest versions.  A clean
 * buffer is frozen as the cache holds it; a dirty one is written first, which
 * converts it in place, and is frozen in that form.  With "thaw", a second
 * process joins that environment and reads the newest version of every record
 * (the third generation), which thaws the versions the first process froze.
 * frozen= and thawed= then count this process's own, and snap_ok says that it
 * read every record.
 *
 * With "swap" the database is in the byte order that is not the host's, so
 * every page is also byte-swapped on its way out of and into the cache.
 *
 * With "threads", four threads walk the database again and again, each walk
 * in a snapshot of its own, while the main thread holds the first snapshot
 * and rewrites every record five times: buffers of one hash bucket are frozen
 * and thawed by several threads at once.  Every record of every walk must be
 * a whole record of some generation.
 *
 * It prints one line of facts; the runner judges them:
 *	frozen=N thawed=N files=N hits=N wrong=N panic=0|1 snap_ok=0|1
 * where wrong counts the records the snapshot returned with other contents
 * than the first generation's, and snap_ok says that it returned all of them.
 */
#include <sys/types.h>

#include <dirent.h>
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "db.h"

#define	PASSWD	"crypto-freezer"
#define	MARKER	"FREEZER-PLAINTEXT-MARKER"
#define	NREC	400
#define	DATALEN	200
#define	PGSIZE	1024
#define	TAMPER	(PGSIZE - 100)	/* In a leaf page: inside a record. */

static DB_HEAP_RID rids[NREC];
static int heap;

static DB *walk_dbp;			/* For the walker threads. */
static volatile int walk_stop;
static int walk_bad[4];

/* Fill buf with generation `gen' of a record. */
static void
record(buf, gen)
	char *buf;
	int gen;
{
	memset(buf, 'a' + gen, DATALEN);
	memcpy(buf, MARKER, sizeof(MARKER) - 1);
}

#define	CHK(call) do {							\
	if ((ret = (call)) != 0) {					\
		fprintf(stderr, "%s: %s\n", #call, db_strerror(ret));	\
		exit(2);						\
	}								\
} while (0)

/* Write generation `gen' of every record, one transaction per record. */
static void
write_all(dbp, gen)
	DB *dbp;
	int gen;
{
	DBT key, data;
	int i, ret;
	char buf[DATALEN];

	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	key.data = &i;
	key.size = sizeof(i);
	data.data = buf;
	data.size = sizeof(buf);
	record(buf, gen);
	for (i = 0; i < NREC; i++) {
		if (heap) {
			key.data = &rids[i];
			key.size = key.ulen = sizeof(rids[i]);
			key.flags = DB_DBT_USERMEM;
		}
		CHK(dbp->put(dbp,
		    NULL, &key, &data, heap && gen == 0 ? DB_APPEND : 0));
	}
}

/*
 * Count the records from the cursor's current one to the last, and those that
 * are not generation `gen'.  Returns whether all of them came back right.  A
 * refused page ends the walk early; for changed freezer files that is the
 * right outcome.
 */
static int
rest(dbc, keyp, datap, gen, wrongp)
	DBC *dbc;
	DBT *keyp, *datap;
	int gen, *wrongp;
{
	int n, ret;
	char want[DATALEN];

	n = *wrongp = 0;
	record(want, gen);
	do {
		++n;
		if (datap->size != DATALEN ||
		    memcmp(datap->data, want, DATALEN) != 0)
			++*wrongp;
	} while ((ret = dbc->get(dbc, keyp, datap, DB_NEXT)) == 0);
	return (ret == DB_NOTFOUND && n == NREC && *wrongp == 0);
}

/*
 * A walker thread: read every record in a snapshot, until told to stop.  A
 * record is good if it is the marker followed by one generation's letter.
 */
static void *
walker(arg)
	void *arg;
{
	DBC *dbc;
	DBT key, data;
	DB_ENV *dbenv;
	DB_TXN *txn;
	int *badp, i, n, ret;
	char *p;

	badp = arg;
	dbenv = walk_dbp->get_env(walk_dbp);
	while (!walk_stop) {
		memset(&key, 0, sizeof(key));
		memset(&data, 0, sizeof(data));
		if (dbenv->txn_begin(dbenv, NULL, &txn, DB_TXN_SNAPSHOT) != 0 ||
		    walk_dbp->cursor(walk_dbp, txn, &dbc, 0) != 0) {
			++*badp;
			break;
		}
		for (n = 0;
		    (ret = dbc->get(dbc, &key, &data, DB_NEXT)) == 0; n++) {
			p = data.data;
			if (data.size != DATALEN ||
			    memcmp(p, MARKER, sizeof(MARKER) - 1) != 0)
				++*badp;
			else
				for (i = sizeof(MARKER); i < DATALEN; i++)
					if (p[i] != p[sizeof(MARKER) - 1]) {
						++*badp;
						break;
					}
		}
		if (ret != DB_NOTFOUND || n != NREC)
			++*badp;
		(void)dbc->close(dbc);
		(void)txn->abort(txn);
	}
	return (NULL);
}

/*
 * The numbers of buffers the environment has frozen and thawed.  Returns
 * whether it has panicked: every call into a panicked environment returns
 * DB_RUNRECOVERY.
 */
static int
counts(dbenv, frozenp, thawedp)
	DB_ENV *dbenv;
	u_long *frozenp, *thawedp;
{
	DB_MPOOL_STAT *sp;
	int ret;

	sp = NULL;
	*frozenp = *thawedp = 0;
	if ((ret = dbenv->memp_stat(dbenv, &sp, NULL, 0)) == 0 && sp != NULL) {
		*frozenp = (u_long)sp->st_mvcc_frozen;
		*thawedp = (u_long)sp->st_mvcc_thawed;
	}
	free(sp);
	return (ret == DB_RUNRECOVERY);
}

/*
 * Count the freezer files in home, and those that contain the marker.  If
 * asked to, change one byte of every page after the file's header page.
 */
static void
scan(home, tamper, filesp, hitsp)
	const char *home;
	int tamper, *filesp, *hitsp;
{
	DIR *dirp;
	FILE *fp;
	struct dirent *dp;
	size_t i, len;
	char path[1024], *buf;

	*filesp = *hitsp = 0;
	if ((dirp = opendir(home)) == NULL || (buf = malloc(1 << 22)) == NULL)
		exit(2);
	while ((dp = readdir(dirp)) != NULL) {
		if (strncmp(dp->d_name, "__db.freezer.", 13) != 0)
			continue;
		++*filesp;
		snprintf(path, sizeof(path), "%s/%s", home, dp->d_name);
		if ((fp = fopen(path, "r+")) == NULL)
			exit(2);
		len = fread(buf, 1, 1 << 22, fp);
		if (tamper) {
			for (i = PGSIZE + TAMPER; i < len; i += PGSIZE)
				buf[i] ^= 0x01;
			rewind(fp);
			if (fwrite(buf, 1, len, fp) != len)
				exit(2);
		}
		(void)fclose(fp);
		for (i = 0; i + sizeof(MARKER) - 1 <= len; i++)
			if (memcmp(buf + i, MARKER, sizeof(MARKER) - 1) == 0) {
				++*hitsp;
				break;
			}
	}
	(void)closedir(dirp);
	free(buf);
}

int
main(argc, argv)
	int argc;
	char *argv[];
{
	DB *dbp;
	DBC *dbc;
	DBT key, data;
	DB_ENV *dbenv;
	DB_TXN *snap;
	pthread_t tids[4];
	u_long frozen, frozen0, thawed, thawed0;
	int crypto, files, hits, panic, snap_ok, tamper, thaw, wrong;
	int freeze, i, one, ret, swap, threads;

	if (argc != 4 && argc != 5) {
		fprintf(stderr, "usage: %s %s\n", argv[0],
		    "HOME crypto|plain btree|heap [tamper|freeze|thaw|threads|swap]");
		return (2);
	}
	crypto = strcmp(argv[2], "crypto") == 0;
	heap = strcmp(argv[3], "heap") == 0;
	tamper = argc == 5 && strcmp(argv[4], "tamper") == 0;
	thaw = argc == 5 && strcmp(argv[4], "thaw") == 0;
	freeze = argc == 5 && strcmp(argv[4], "freeze") == 0;
	swap = argc == 5 && strcmp(argv[4], "swap") == 0;
	threads = argc == 5 && strcmp(argv[4], "threads") == 0;

	CHK(db_env_create(&dbenv, 0));
	dbenv->set_errfile(dbenv, stderr);
	if (crypto)
		CHK(dbenv->set_encrypt(dbenv, PASSWD, DB_ENCRYPT_AES));
	CHK(dbenv->set_cachesize(dbenv, 0, 256 * 1024, 1));
	/* Every frozen buffer header takes a mutex of its own. */
	CHK(dbenv->mutex_set_max(dbenv, 100000));
	/* Transactions that own a version outlive their commit. */
	CHK(dbenv->set_tx_max(dbenv, 8 * NREC));
	CHK(dbenv->open(dbenv, argv[1], DB_CREATE | DB_INIT_LOCK |
	    DB_INIT_LOG | DB_INIT_MPOOL | DB_INIT_TXN | DB_THREAD, 0));
	CHK(db_create(&dbp, dbenv, 0));
	CHK(dbp->set_pagesize(dbp, PGSIZE));
	one = 1;
	if (swap)
		CHK(dbp->set_lorder(dbp, *(char *)&one == 1 ? 4321 : 1234));
	if (crypto)
		CHK(dbp->set_flags(dbp, DB_ENCRYPT));
	CHK(dbp->open(dbp, NULL, "t.db", NULL, heap ? DB_HEAP : DB_BTREE,
	    DB_CREATE | DB_AUTO_COMMIT | DB_MULTIVERSION | DB_THREAD, 0));
	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	frozen0 = thawed0 = 0;
	wrong = 0;

	if (thaw) {
		/* Read what another process left frozen, newest versions. */
		scan(argv[1], 0, &files, &hits);
		(void)counts(dbenv, &frozen0, &thawed0);
		CHK(dbp->cursor(dbp, NULL, &dbc, 0));
		snap_ok = dbc->get(dbc, &key, &data, DB_FIRST) == 0 &&
		    rest(dbc, &key, &data, 2, &wrong);
		(void)dbc->close(dbc);
	} else {
		write_all(dbp, 0);

		/* The snapshot is taken by the transaction's first read. */
		CHK(dbenv->txn_begin(dbenv, NULL, &snap, DB_TXN_SNAPSHOT));
		CHK(dbp->cursor(dbp, snap, &dbc, 0));
		CHK(dbc->get(dbc, &key, &data, DB_FIRST));

		if (threads) {
			walk_dbp = dbp;
			for (i = 0; i < 4; i++)
				if (pthread_create(&tids[i],
				    NULL, walker, &walk_bad[i]) != 0)
					exit(2);
		}
		write_all(dbp, 1);
		write_all(dbp, 2);
		if (threads) {
			write_all(dbp, 3);
			write_all(dbp, 4);
			write_all(dbp, 5);
		}

		if (freeze)
			CHK(dbp->sync(dbp, 0));
		scan(argv[1], tamper, &files, &hits);

		/* The snapshot still sees the first generation. */
		snap_ok = rest(dbc, &key, &data, 0, &wrong);
		(void)dbc->close(dbc);
		(void)snap->abort(snap);
		if (threads) {
			walk_stop = 1;
			for (i = 0; i < 4; i++) {
				(void)pthread_join(tids[i], NULL);
				wrong += walk_bad[i];
			}
			if (wrong != 0)
				snap_ok = 0;
		}
	}

	panic = counts(dbenv, &frozen, &thawed);
	printf("frozen=%lu thawed=%lu files=%d hits=%d wrong=%d ",
	    frozen - frozen0, thawed - thawed0, files, hits, wrong);
	printf("panic=%d snap_ok=%d\n", panic, snap_ok);
	(void)dbp->close(dbp, 0);
	(void)dbenv->close(dbenv, 0);
	return (0);
}
