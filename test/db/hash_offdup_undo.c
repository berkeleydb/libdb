/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * hash_offdup_undo --
 *	Regression test for https://github.com/berkeleydb/libdb/issues/282:
 *	undoing or redoing the conversion of a small on-page hash datum to an
 *	off-page duplicate set must restore the page exactly.
 *
 *	__ham_move_offpage replaces a pair's data item with an 8-byte
 *	HOFFDUP and logs a __ham_replace record with off = -1, an old item
 *	that leaves out the 1-byte H_KEYDATA/H_DUPLICATE header and a new item
 *	that includes it.  __ham_replace_recover added the header back only
 *	for the case where the old item was the larger one.  When the old item
 *	is smaller than the HOFFDUP (a singleton datum of 1 to 7 bytes, such as
 *	a 4-byte integer), abort shrank the HOFFDUP by 5 bytes instead of 3, so
 *	the restored datum was written 2 bytes into the pair's key and
 *	overwrote the key's type byte (db_verify: "item N has bad type").
 *	Redo grew the item by 5 bytes instead of 3, leaving the recovered page
 *	2 bytes shorter of free space than the page the operation produced.
 *
 *	The conversion is reached when a second duplicate is added to a
 *	singleton on a page with exactly d + 7 bytes free (d = the new datum's
 *	size): __ham_check_move decides the item fits in place, and
 *	__ham_add_dup, which needs one more byte, converts the pair to an
 *	off-page set.  A constant hash function keeps every key in bucket 0,
 *	so the test can fill that page to the exact byte.
 *
 *	Checks:
 *	  1. abort: after a transaction converts the pair and aborts, the page
 *	     verifies, and the key has exactly its original datum;
 *	  2. redo: after the converting transaction commits, the database is
 *	     rebuilt from the log alone (DB_RECOVER_FATAL with the file
 *	     removed), and the rebuilt bucket page has the same free space as
 *	     the page the live operation produced, and it verifies.
 *
 * usage: hash_offdup_undo <home>
 * Exit 0 = PASS.
 */
#include <sys/types.h>
#include <sys/stat.h>

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include "db.h"

#define	PAGESIZE	512
#define	FILLKEYLEN	8
#define	PAIRCOST(klen)	((klen) + 1 + 5 + 2 * 2)	/* key, datum, inp. */
#define	TARGETKEY	"target"
#define	OLDVAL		0x040b02d9U	/* Bytes d9 02 0b 04, as in #282. */
#define	NEWVAL		0x0000002aU

static int nfail;

#define	CHK(call) do {							\
	int _r = (call);						\
	if (_r != 0) {							\
		fprintf(stderr, "FAIL: %s:%d: %s: %s\n",		\
		    __FILE__, __LINE__, #call, db_strerror(_r));	\
		exit(1);						\
	}								\
} while (0)

/* Every key hashes to bucket 0. */
static u_int32_t
hash_zero(DB *dbp, const void *k, u_int32_t len)
{
	(void)dbp;
	(void)k;
	(void)len;
	return (0);
}

static void
set_dbt(DBT *d, void *data, u_int32_t size)
{
	memset(d, 0, sizeof(*d));
	d->data = data;
	d->size = size;
}

static int
open_db(DB_ENV *env, DB **dbpp, u_int32_t flags)
{
	DB *dbp;
	int ret;

	if ((ret = db_create(&dbp, env, 0)) != 0)
		return (ret);
	if ((ret = dbp->set_pagesize(dbp, PAGESIZE)) != 0 ||
	    (ret = dbp->set_flags(dbp, DB_DUPSORT)) != 0 ||
	    (ret = dbp->set_h_hash(dbp, hash_zero)) != 0 ||
	    (ret = dbp->set_h_ffactor(dbp, 1000)) != 0 ||
	    (ret = dbp->open(dbp, NULL, "h.db", NULL, DB_HASH,
	    flags | DB_AUTO_COMMIT, 0644)) != 0) {
		(void)dbp->close(dbp, 0);
		return (ret);
	}
	*dbpp = dbp;
	return (0);
}

static int
open_env(const char *home, DB_ENV **envp, u_int32_t extra)
{
	DB_ENV *env;
	int ret;

	if ((ret = db_env_create(&env, 0)) != 0)
		return (ret);
	env->set_errfile(env, stderr);
	if ((ret = env->set_flags(env, DB_AUTO_COMMIT, 1)) != 0 ||
	    (ret = env->open(env, home, DB_CREATE | DB_INIT_LOCK |
	    DB_INIT_LOG | DB_INIT_MPOOL | DB_INIT_TXN | extra, 0644)) != 0) {
		(void)env->close(env, 0);
		return (ret);
	}
	*envp = env;
	return (0);
}

/*
 * Bucket 0's first page: the free space and the number of entries, read
 * through the mpool.  Returns the free space.
 */
static int
bucket_free(DB *dbp, u_int32_t *nentp)
{
	DB_MPOOLFILE *mpf;
	db_pgno_t pgno;
	u_int8_t *p;
	u_int16_t hoff, nent;

	mpf = dbp->get_mpf(dbp);
	pgno = 1;
	CHK(mpf->get(mpf, &pgno, NULL, 0, &p));
	memcpy(&nent, p + 20, sizeof(nent));
	memcpy(&hoff, p + 22, sizeof(hoff));
	if (p[25] != 13) {
		fprintf(stderr, "FAIL: page 1 is type %d, not P_HASH\n", p[25]);
		exit(1);
	}
	CHK(mpf->put(mpf, p, DB_PRIORITY_UNCHANGED, 0));
	if (nentp != NULL)
		*nentp = nent;
	return ((int)hoff - (26 + 2 * (int)nent));
}

/* The type byte of the item at index indx on bucket 0's page. */
static int
item_type(DB *dbp, int indx)
{
	DB_MPOOLFILE *mpf;
	db_pgno_t pgno;
	u_int8_t *p;
	u_int16_t off;
	int t;

	mpf = dbp->get_mpf(dbp);
	pgno = 1;
	CHK(mpf->get(mpf, &pgno, NULL, 0, &p));
	memcpy(&off, p + 26 + 2 * indx, sizeof(off));
	t = p[off];
	CHK(mpf->put(mpf, p, DB_PRIORITY_UNCHANGED, 0));
	return (t);
}

/*
 * Build the fixture: the target singleton plus filler singletons that leave
 * bucket 0's page with exactly sizeof(NEWVAL) + 7 bytes free.  A pair with a
 * k-byte key and a 4-byte datum costs PAIRCOST(k) bytes, so the filler uses
 * 8-byte keys until one last key of the right length closes the gap.
 */
static void
fill_page(DB *dbp)
{
	DBT key, data;
	char kbuf[64];
	u_int32_t v;
	int gap, i, klen, want;

	want = (int)sizeof(u_int32_t) + 7;
	v = OLDVAL;
	set_dbt(&key, TARGETKEY, sizeof(TARGETKEY) - 1);
	set_dbt(&data, &v, sizeof(v));
	CHK(dbp->put(dbp, NULL, &key, &data, DB_NODUPDATA));
	for (i = 0; (gap = bucket_free(dbp, NULL) - want) != 0; i++) {
		klen = gap - PAIRCOST(0);
		if (klen > (int)sizeof(kbuf) - 1)
			klen = FILLKEYLEN;
		if (klen < 1) {
			fprintf(stderr, "FAIL: cannot close a %d-byte gap\n",
			    gap);
			exit(1);
		}
		memset(kbuf, 'f', (size_t)klen);
		kbuf[klen - 1] = (char)('A' + i % 26);
		if (klen > 1)
			kbuf[klen - 2] = (char)('A' + i / 26);
		v = (u_int32_t)i;
		set_dbt(&key, kbuf, (u_int32_t)klen);
		set_dbt(&data, &v, sizeof(v));
		CHK(dbp->put(dbp, NULL, &key, &data, DB_NODUPDATA));
	}
}

/* Index of the target key on bucket 0's page, or -1. */
static int
target_index(DB *dbp)
{
	DB_MPOOLFILE *mpf;
	db_pgno_t pgno;
	u_int8_t *p;
	u_int16_t end, nent, off;
	int i, found;

	mpf = dbp->get_mpf(dbp);
	pgno = 1;
	CHK(mpf->get(mpf, &pgno, NULL, 0, &p));
	memcpy(&nent, p + 20, sizeof(nent));
	found = -1;
	for (i = 0; i < nent; i += 2) {
		memcpy(&off, p + 26 + 2 * i, sizeof(off));
		if (i == 0)
			end = PAGESIZE;
		else
			memcpy(&end, p + 26 + 2 * (i - 1), sizeof(end));
		if (end - off == (int)sizeof(TARGETKEY) &&
		    memcmp(p + off + 1, TARGETKEY, sizeof(TARGETKEY) - 1) == 0)
			found = i;
	}
	CHK(mpf->put(mpf, p, DB_PRIORITY_UNCHANGED, 0));
	return (found);
}

/* Add the second duplicate in txn; it must convert to an off-page set. */
static void
convert(DB_ENV *env, DB *dbp, DB_TXN **txnp)
{
	DBT key, data;
	u_int32_t v;
	int ti;

	v = NEWVAL;
	CHK(env->txn_begin(env, NULL, txnp, 0));
	set_dbt(&key, TARGETKEY, sizeof(TARGETKEY) - 1);
	set_dbt(&data, &v, sizeof(v));
	CHK(dbp->put(dbp, *txnp, &key, &data, DB_NODUPDATA));
	if ((ti = target_index(dbp)) < 0 || item_type(dbp, ti + 1) != 4) {
		fprintf(stderr, "FAIL: the put did not convert to an "
		    "off-page duplicate set (index %d)\n", ti);
		exit(1);
	}
}

/* Run DB->verify on the closed file; 0 means it verified. */
static int
verify(DB_ENV *env, const char *what)
{
	DB *v;
	int ret;

	CHK(db_create(&v, env, 0));
	CHK(v->set_h_hash(v, hash_zero));
	if ((ret = v->verify(v, "h.db", NULL, NULL, 0)) != 0) {
		printf("  %s: DB->verify: %s  <-- CORRUPT\n",
		    what, db_strerror(ret));
		nfail++;
	}
	return (ret);
}

/* The target must hold exactly the datum want. */
static void
check_target(DB *dbp, u_int32_t want, const char *what)
{
	DBC *dbc;
	DBT key, data;
	db_recno_t cnt;
	u_int32_t v;
	int ret;

	set_dbt(&key, TARGETKEY, sizeof(TARGETKEY) - 1);
	memset(&data, 0, sizeof(data));
	CHK(dbp->cursor(dbp, NULL, &dbc, 0));
	if ((ret = dbc->get(dbc, &key, &data, DB_SET)) != 0) {
		printf("  %s: get %s: %s  <-- WRONG\n",
		    what, TARGETKEY, db_strerror(ret));
		nfail++;
	} else {
		memcpy(&v, data.data, sizeof(v));
		CHK(dbc->count(dbc, &cnt, 0));
		if (data.size != sizeof(v) || v != want || cnt != 1) {
			printf("  %s: %s = %#x (size %u, count %lu), want "
			    "%#x  <-- WRONG\n", what, TARGETKEY, v,
			    data.size, (unsigned long)cnt, want);
			nfail++;
		}
	}
	CHK(dbc->close(dbc));
}

static void
arm_abort(const char *home)
{
	DB_ENV *env;
	DB *dbp;
	DB_TXN *txn;
	int bad, ti, tkey;

	CHK(open_env(home, &env, 0));
	CHK(open_db(env, &dbp, DB_CREATE));
	fill_page(dbp);
	convert(env, dbp, &txn);
	CHK(txn->abort(txn));
	ti = target_index(dbp);
	tkey = ti < 0 ? -1 : item_type(dbp, ti);
	bad = ti < 0 || tkey != 1 || item_type(dbp, ti + 1) != 1;
	printf("abort: target at index %d, key type %d, datum type %d\n",
	    ti, tkey, ti < 0 ? -1 : item_type(dbp, ti + 1));
	if (bad) {
		printf("  abort: the undo did not restore the pair  "
		    "<-- CORRUPT\n");
		nfail++;
	} else
		check_target(dbp, OLDVAL, "abort");
	CHK(dbp->close(dbp, 0));
	(void)verify(env, "abort");
	CHK(env->close(env, 0));
}

static void
arm_redo(const char *home)
{
	DB_ENV *env;
	DB *dbp;
	DB_TXN *txn;
	char path[512];
	int live, rec;

	CHK(open_env(home, &env, 0));
	CHK(open_db(env, &dbp, DB_CREATE));
	fill_page(dbp);
	convert(env, dbp, &txn);
	CHK(txn->commit(txn, 0));
	live = bucket_free(dbp, NULL);
	CHK(dbp->close(dbp, 0));
	CHK(env->close(env, 0));

	(void)snprintf(path, sizeof(path), "%s/h.db", home);
	if (unlink(path) != 0) {
		printf("  unlink %s: %s\n", path, strerror(errno));
		exit(1);
	}
	CHK(open_env(home, &env, DB_RECOVER_FATAL));
	CHK(open_db(env, &dbp, 0));
	rec = bucket_free(dbp, NULL);
	printf("redo: bucket free space live %d, rebuilt from the log %d\n",
	    live, rec);
	if (rec != live) {
		printf("  redo: the rebuilt page differs  <-- WRONG\n");
		nfail++;
	}
	CHK(dbp->close(dbp, 0));
	(void)verify(env, "redo");
	CHK(env->close(env, 0));
}

/* An empty directory for one arm; the runner empties the home. */
static void
arm_dir(const char *home, const char *arm, char *buf, size_t len)
{
	(void)snprintf(buf, len, "%s/%s", home, arm);
	if (mkdir(buf, 0755) != 0 && errno != EEXIST) {
		fprintf(stderr, "FAIL: mkdir %s: %s\n", buf, strerror(errno));
		exit(1);
	}
}

int
main(int argc, char **argv)
{
	char dir[1024];

	if (argc != 2) {
		fprintf(stderr, "usage: hash_offdup_undo <home>\n");
		return (2);
	}
	arm_dir(argv[1], "abort", dir, sizeof(dir));
	arm_abort(dir);
	arm_dir(argv[1], "redo", dir, sizeof(dir));
	arm_redo(dir);
	if (nfail != 0) {
		printf("hash_offdup_undo: FAIL (%d)\n", nfail);
		return (1);
	}
	printf("hash_offdup_undo: PASS\n");
	return (0);
}
