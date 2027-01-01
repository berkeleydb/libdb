/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * api_scale -- how each public libdb call scales with threads or processes.
 *
 * usage: api_scale <home> load
 *	  api_scale <home> run <op>[,<op>...]|all <secs> <t1>[,<t2>...] [proc]
 *	  api_scale - list
 *
 * Each op is one API call (or the smallest transaction around it) run in a
 * loop by N workers for <secs>.  The workers never touch the same record
 * unless the op's name says "hot", so what stops an op from scaling is the
 * library and not the workload.  "proc" runs each worker as a process with
 * its own handles on the shared environment, instead of as a thread.
 *
 * Only the API that Berkeley DB 5.3 has is used, except under DB_CALVER, so
 * the same source builds against 5.3.28.
 *
 * To put workers on two NUMA nodes, run two instances on one <home>, each
 * bound to its node: AS_BASE is this instance's first worker number, AS_TOTAL
 * the workers of both, and AS_START the epoch second at which both start.
 *
 * Output, one TSV line for each cell:
 *	op mode workers ops_per_s aborts_per_op lockpart_wait lockregion_wait
 *	logregion_wait txnregion_wait mpoolhash_wait mutexregion_wait
 * The waits are the library's own counters, for each 1000 operations.
 */
#include <sys/types.h>
#include <sys/mman.h>
#include <sys/time.h>
#include <sys/wait.h>
#include <errno.h>
#include <time.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include <db.h>

#define	NREC	1000000u		/* main btree and hash */
#define	NSMALL	200000u			/* mv, primary, recno */
#define	NDUPKEY	20000u			/* keys with 10 duplicates each */
#define	VALSZ	100
#define	MAXW	256
#define	BULK	64
#define	NPAGE	4096u			/* pages in the raw mpool file */

typedef struct {
	volatile uint64_t ops, aborts;
	char pad[112];
} slot_t;

typedef struct {
	volatile int go, stop, ready;
	char pad[116];
	slot_t s[MAXW];
} shared_t;

typedef struct {
	int id, n;
	uint64_t rng, seq;
	u_int32_t locker;
	db_mutex_t mtx;
	DB *own;
	DBC *c;
	DB_LOGC *logc;
	DB_LSN lsn;
	unsigned char val[8192], buf[65536];
} w_t;

static shared_t *sh;
static DB_ENV *env;
static DB *bt, *ha, *mv, *du, *pri, *sec1, *sec2, *qu, *re, *hp, *sq;
static DB_SEQUENCE *seq0, *seqc;
static DB_MPOOLFILE *mpf;
static db_mutex_t gmtx;
static const char *home;
static int base, total;
static time_t start;

static void
die(const char *what, int ret)
{
	fprintf(stderr, "api_scale: %s: %s\n", what, db_strerror(ret));
	exit(1);
}
#define	CK(e)	do { int r_ = (e); if (r_ != 0) die(#e, r_); } while (0)

static uint64_t
rnd(w_t *w)
{
	uint64_t x = w->rng;

	x ^= x << 13; x ^= x >> 7; x ^= x << 17;
	return (w->rng = x);
}

static void
be64(unsigned char *k, uint64_t v)
{
	int i;

	for (i = 7; i >= 0; i--, v >>= 8)
		k[i] = (unsigned char)v;
}

static void
dset(DBT *d, void *p, u_int32_t n)
{
	memset(d, 0, sizeof(*d));
	d->data = p;
	d->size = n;
}

static void
dout(DBT *d, void *p, u_int32_t n)
{
	memset(d, 0, sizeof(*d));
	d->data = p;
	d->ulen = n;
	d->flags = DB_DBT_USERMEM;
}

/* A random record that belongs to this worker alone. */
static uint64_t
mine(w_t *w, uint64_t nrec)
{
	uint64_t r = rnd(w) % (nrec / (uint64_t)w->n);

	return (r * (uint64_t)w->n + (uint64_t)w->id);
}

/* End a transaction: commit, or abort if the operation failed. */
static int
fin(DB_TXN *t, int ret)
{
	if (ret == 0)
		return (t->commit(t, 0));
	(void)t->abort(t);
	return (ret);
}

/* ---- reads ------------------------------------------------------------ */
static int
getk(DB *db, DB_TXN *t, w_t *w, uint64_t id, u_int32_t fl)
{
	DBT k, d;
	unsigned char kb[8];

	be64(kb, id);
	dset(&k, kb, 8);
	dout(&d, w->buf, sizeof(w->buf));
	return (db->get(db, t, &k, &d, fl));
}
static int op_get(w_t *w) { return (getk(bt, NULL, w, rnd(w) % NREC, 0)); }
static int op_get_hot(w_t *w) { return (getk(bt, NULL, w, 7, 0)); }
static int op_get_own(w_t *w) { return (getk(w->own, NULL, w, rnd(w) % NREC, 0)); }
static int op_hget(w_t *w) { return (getk(ha, NULL, w, rnd(w) % NREC, 0)); }

static int
txget(DB *db, w_t *w, uint64_t n, u_int32_t tfl, u_int32_t gfl)
{
	DB_TXN *t;
	int ret;

	if ((ret = env->txn_begin(env, NULL, &t, tfl)) != 0)
		return (ret);
	return (fin(t, getk(db, t, w, rnd(w) % n, gfl)));
}
static int op_txget(w_t *w) { return (txget(bt, w, NREC, 0, 0)); }
static int op_txhget(w_t *w) { return (txget(ha, w, NREC, 0, 0)); }
static int op_txget_rc(w_t *w) { return (txget(bt, w, NREC, DB_READ_COMMITTED, 0)); }
static int op_txget_ru(w_t *w) { return (txget(mv, w, NSMALL, DB_READ_UNCOMMITTED, 0)); }
static int op_txget_si(w_t *w) { return (txget(mv, w, NSMALL, DB_TXN_SNAPSHOT, 0)); }
#ifdef DB_CALVER
static int op_txget_ssi(w_t *w) { return (txget(mv, w, NSMALL, DB_TXN_SERIALIZABLE, 0)); }
#endif

/* 16 reads in one transaction: separates the get from the begin and commit. */
static int
op_txget16(w_t *w)
{
	DB_TXN *t;
	int i, ret;

	if ((ret = env->txn_begin(env, NULL, &t, 0)) != 0)
		return (ret);
	for (i = 0; i < 16 && ret == 0; i++)
		ret = getk(bt, t, w, rnd(w) % NREC, 0);
	return (fin(t, ret));
}

static int
op_exists(w_t *w)
{
	DBT k;
	unsigned char kb[8];

	be64(kb, rnd(w) % NREC);
	dset(&k, kb, 8);
	return (bt->exists(bt, NULL, &k, 0));
}

static int
op_recget(w_t *w)
{
	DBT k, d;
	db_recno_t r = (db_recno_t)(rnd(w) % NSMALL) + 1;

	dset(&k, &r, sizeof(r));
	dout(&d, w->buf, sizeof(w->buf));
	return (re->get(re, NULL, &k, &d, 0));
}

static int
op_pget(w_t *w)
{
	DBT k, p, d;
	unsigned char pb[8];
	u_int32_t s = (u_int32_t)(rnd(w) % NSMALL);

	dset(&k, &s, sizeof(s));
	dout(&p, pb, sizeof(pb));
	dout(&d, w->buf, sizeof(w->buf));
	return (sec1->pget(sec1, NULL, &k, &p, &d, 0));
}

static int
op_key_range(w_t *w)
{
	DB_KEY_RANGE kr;
	DBT k;
	unsigned char kb[8];

	be64(kb, rnd(w) % NREC);
	dset(&k, kb, 8);
	return (bt->key_range(bt, NULL, &k, &kr, 0));
}

static int
op_stat_fast(w_t *w)
{
	DB_BTREE_STAT *sp;
	int ret;

	(void)w;
	if ((ret = bt->stat(bt, NULL, &sp, DB_FAST_STAT)) == 0)
		free(sp);
	return (ret);
}

#ifdef DB_CALVER
static int
op_get_multiple(w_t *w)
{
	DBT k[BULK], d[BULK];
	static __thread unsigned char kb[BULK][8], vb[BULK][VALSZ + 28];
	int i, rets[BULK];

	for (i = 0; i < BULK; i++) {
		be64(kb[i], rnd(w) % NREC);
		dset(&k[i], kb[i], 8);
		dout(&d[i], vb[i], sizeof(vb[i]));
	}
	return (db_get_multiple(bt, NULL, k, d, rets, BULK, 0));
}
#endif

/* ---- cursors ---------------------------------------------------------- */
static int
op_curs_open(w_t *w)
{
	DBC *c;
	int ret;

	(void)w;
	if ((ret = bt->cursor(bt, NULL, &c, 0)) != 0)
		return (ret);
	return (c->close(c));
}

static int
op_curs_dup(w_t *w)
{
	DBC *c;
	int ret;

	if ((ret = w->c->dup(w->c, &c, DB_POSITION)) != 0)
		return (ret);
	return (c->close(c));
}

/* One DB_NEXT on a long-lived cursor. */
static int
op_curs_next(w_t *w)
{
	DBT k, d;
	unsigned char kb[8];
	int ret;

	dout(&k, kb, sizeof(kb));
	dout(&d, w->buf, sizeof(w->buf));
	if ((ret = w->c->get(w->c, &k, &d, DB_NEXT)) == DB_NOTFOUND)
		ret = w->c->get(w->c, &k, &d, DB_FIRST);
	return (ret);
}

/* Open, position, read 50, close. */
static int
op_scan50(w_t *w)
{
	DBC *c;
	DBT k, d;
	unsigned char kb[8];
	int i, ret, t_ret;

	if ((ret = bt->cursor(bt, NULL, &c, 0)) != 0)
		return (ret);
	be64(kb, rnd(w) % (NREC - 100));
	dset(&k, kb, 8);
	k.ulen = 8;
	k.flags = DB_DBT_USERMEM;
	dout(&d, w->buf, sizeof(w->buf));
	ret = c->get(c, &k, &d, DB_SET_RANGE);
	for (i = 1; i < 50 && ret == 0; i++)
		ret = c->get(c, &k, &d, DB_NEXT);
	if ((t_ret = c->close(c)) != 0 && ret == 0)
		ret = t_ret;
	return (ret);
}

/* The same through one bulk buffer. */
static int
op_scan_bulk(w_t *w)
{
	DBC *c;
	DBT k, d;
	unsigned char kb[8];
	int ret, t_ret;

	if ((ret = bt->cursor(bt, NULL, &c, 0)) != 0)
		return (ret);
	be64(kb, rnd(w) % (NREC - 1000));
	dset(&k, kb, 8);
	k.ulen = 8;
	k.flags = DB_DBT_USERMEM;
	dout(&d, w->buf, sizeof(w->buf));
	ret = c->get(c, &k, &d, DB_SET_RANGE | DB_MULTIPLE_KEY);
	if ((t_ret = c->close(c)) != 0 && ret == 0)
		ret = t_ret;
	return (ret);
}

static int
op_dup_count(w_t *w)
{
	DBC *c;
	DBT k, d;
	unsigned char kb[8];
	db_recno_t n;
	int ret, t_ret;

	if ((ret = du->cursor(du, NULL, &c, 0)) != 0)
		return (ret);
	be64(kb, rnd(w) % NDUPKEY);
	dset(&k, kb, 8);
	dout(&d, w->buf, sizeof(w->buf));
	if ((ret = c->get(c, &k, &d, DB_SET)) == 0)
		ret = c->count(c, &n, 0);
	if ((t_ret = c->close(c)) != 0 && ret == 0)
		ret = t_ret;
	return (ret);
}

static int
op_join(w_t *w)
{
	DBC *l[3], *j;
	DBT k, d;
	unsigned char kb[8];
	u_int32_t s = (u_int32_t)(rnd(w) % NSMALL), g = s % 1000;
	int ret, t_ret;

	l[0] = l[1] = l[2] = j = NULL;
	if ((ret = sec1->cursor(sec1, NULL, &l[0], 0)) != 0 ||
	    (ret = sec2->cursor(sec2, NULL, &l[1], 0)) != 0)
		goto err;
	dset(&k, &s, sizeof(s));
	dout(&d, w->buf, sizeof(w->buf));
	if ((ret = l[0]->get(l[0], &k, &d, DB_SET)) != 0)
		goto err;
	dset(&k, &g, sizeof(g));
	if ((ret = l[1]->get(l[1], &k, &d, DB_SET)) != 0 ||
	    (ret = pri->join(pri, l, &j, 0)) != 0)
		goto err;
	dout(&k, kb, sizeof(kb));
	ret = j->get(j, &k, &d, 0);
err:	if (j != NULL && (t_ret = j->close(j)) != 0 && ret == 0)
		ret = t_ret;
	if (l[1] != NULL && (t_ret = l[1]->close(l[1])) != 0 && ret == 0)
		ret = t_ret;
	if (l[0] != NULL && (t_ret = l[0]->close(l[0])) != 0 && ret == 0)
		ret = t_ret;
	return (ret);
}

/* ---- writes ----------------------------------------------------------- */
static int
putk(DB *db, w_t *w, uint64_t id, u_int32_t fl)
{
	DBT k, d;
	DB_TXN *t;
	unsigned char kb[8];
	int ret;

	be64(kb, id);
	dset(&k, kb, 8);
	dset(&d, w->val, VALSZ);
	if ((ret = env->txn_begin(env, NULL, &t, 0)) != 0)
		return (ret);
	return (fin(t, db->put(db, t, &k, &d, fl)));
}
static int op_put(w_t *w) { return (putk(bt, w, mine(w, NREC), 0)); }
static int op_hput(w_t *w) { return (putk(ha, w, mine(w, NREC), 0)); }
static int op_mvput(w_t *w) { return (putk(mv, w, mine(w, NSMALL), 0)); }
/* Each worker appends to its own key range: its own leaf page. */
static uint64_t
tail(w_t *w)
{
	return ((1ULL << 62) | ((uint64_t)w->id << 54) | ++w->seq);
}
static int op_ins_tail(w_t *w) { return (putk(bt, w, tail(w), 0)); }
static int op_ins_rand(w_t *w) { return (putk(bt, w, rnd(w) | (1ULL << 63), 0)); }
static int op_hins(w_t *w) { return (putk(ha, w, rnd(w) | (1ULL << 63), 0)); }

/* Inserts into a database no other worker uses. */
static int op_ins_own(w_t *w) { return (putk(w->own, w, ++w->seq, 0)); }

static int
op_delput(w_t *w)
{
	DBT k, d;
	DB_TXN *t;
	unsigned char kb[8];
	int ret;

	be64(kb, mine(w, NREC));
	dset(&k, kb, 8);
	dset(&d, w->val, VALSZ);
	if ((ret = env->txn_begin(env, NULL, &t, 0)) != 0)
		return (ret);
	if ((ret = bt->del(bt, t, &k, 0)) == DB_NOTFOUND)
		ret = 0;
	if (ret == 0)
		ret = bt->put(bt, t, &k, &d, 0);
	return (fin(t, ret));
}

static int
op_put_sec(w_t *w)
{
	DBT k, d;
	DB_TXN *t;
	unsigned char kb[8], v[VALSZ];
	uint64_t id = mine(w, NSMALL);
	u_int32_t s = (u_int32_t)id, g = s % 1000;
	int ret;

	memcpy(v, w->val, VALSZ);
	memcpy(v, &s, sizeof(s));
	memcpy(v + 4, &g, sizeof(g));
	be64(kb, id);
	dset(&k, kb, 8);
	dset(&d, v, VALSZ);
	if ((ret = env->txn_begin(env, NULL, &t, 0)) != 0)
		return (ret);
	return (fin(t, pri->put(pri, t, &k, &d, 0)));
}

/* 64 records in one DB_MULTIPLE_KEY put. */
static int
op_put_bulk(w_t *w)
{
	DBT k, d;
	DB_TXN *t;
	void *p;
	unsigned char kb[8];
	int i, ret;

	dout(&k, w->buf, sizeof(w->buf));
	memset(&d, 0, sizeof(d));
	DB_MULTIPLE_WRITE_INIT(p, &k);
	for (i = 0; i < BULK; i++) {
		be64(kb, tail(w));
		DB_MULTIPLE_KEY_WRITE_NEXT(p, &k, kb, 8, w->val, VALSZ);
		if (p == NULL)
			return (EINVAL);
	}
	if ((ret = env->txn_begin(env, NULL, &t, 0)) != 0)
		return (ret);
	return (fin(t, bt->put(bt, t, &k, &d, DB_MULTIPLE_KEY)));
}

static int
append(DB *db, w_t *w, u_int32_t klen)
{
	DBT k, d;
	DB_TXN *t;
	unsigned char kb[16];
	int ret;

	dout(&k, kb, klen);
	dset(&d, w->val, VALSZ);
	if ((ret = env->txn_begin(env, NULL, &t, 0)) != 0)
		return (ret);
	return (fin(t, db->put(db, t, &k, &d, DB_APPEND)));
}
static int op_qappend(w_t *w) { return (append(qu, w, sizeof(db_recno_t))); }
static int op_rappend(w_t *w) { return (append(re, w, sizeof(db_recno_t))); }
static int op_heapapp(w_t *w) { return (append(hp, w, sizeof(DB_HEAP_RID))); }

/* Append one and consume one: a queue used as a queue. */
static int
op_qconsume(w_t *w)
{
	DBT k, d;
	DB_TXN *t;
	db_recno_t r;
	int ret;

	if ((ret = append(qu, w, sizeof(db_recno_t))) != 0 ||
	    (ret = env->txn_begin(env, NULL, &t, 0)) != 0)
		return (ret);
	dout(&k, &r, sizeof(r));
	dout(&d, w->buf, sizeof(w->buf));
	/* Every remaining record can be another worker's, not yet committed. */
	if ((ret = qu->get(qu, t, &k, &d, DB_CONSUME)) == DB_NOTFOUND)
		ret = 0;
	return (fin(t, ret));
}

static int
op_recput(w_t *w)
{
	DBT k, d;
	DB_TXN *t;
	db_recno_t r = (db_recno_t)mine(w, NSMALL) + 1;
	int ret;

	dset(&k, &r, sizeof(r));
	dset(&d, w->val, VALSZ);
	if ((ret = env->txn_begin(env, NULL, &t, 0)) != 0)
		return (ret);
	return (fin(t, re->put(re, t, &k, &d, 0)));
}

/* ---- subsystems used directly ----------------------------------------- */
static int
op_txn_empty(w_t *w)
{
	DB_TXN *t;
	int ret;

	(void)w;
	if ((ret = env->txn_begin(env, NULL, &t, 0)) != 0)
		return (ret);
	return (t->commit(t, 0));
}

static int
op_txn_nest(w_t *w)
{
	DB_TXN *t, *c;
	int ret;

	(void)w;
	if ((ret = env->txn_begin(env, NULL, &t, 0)) != 0)
		return (ret);
	if ((ret = env->txn_begin(env, t, &c, 0)) == 0)
		ret = c->commit(c, 0);
	return (fin(t, ret));
}

static int
op_txn_putabort(w_t *w)
{
	DBT k, d;
	DB_TXN *t;
	unsigned char kb[8];
	int ret;

	be64(kb, mine(w, NREC));
	dset(&k, kb, 8);
	dset(&d, w->val, VALSZ);
	if ((ret = env->txn_begin(env, NULL, &t, 0)) != 0)
		return (ret);
	ret = bt->put(bt, t, &k, &d, 0);
	if (ret != 0) {
		(void)t->abort(t);
		return (ret);
	}
	return (t->abort(t));
}

static int
lk(w_t *w, u_int32_t obj, db_lockmode_t m)
{
	DBT o;
	DB_LOCK l;
	int ret;

	dset(&o, &obj, sizeof(obj));
	if ((ret = env->lock_get(env, w->locker, 0, &o, m, &l)) != 0)
		return (ret);
	return (env->lock_put(env, &l));
}
static int op_lock(w_t *w)
{ return (lk(w, (u_int32_t)mine(w, 1 << 20), DB_LOCK_WRITE)); }
static int op_lock_hotread(w_t *w) { return (lk(w, 0xffffffff, DB_LOCK_READ)); }

static int
op_lock_id(w_t *w)
{
	u_int32_t id;
	int ret;

	(void)w;
	if ((ret = env->lock_id(env, &id)) != 0)
		return (ret);
	return (env->lock_id_free(env, id));
}

static int
op_log_put(w_t *w)
{
	DBT d;
	DB_LSN l;

	dset(&d, w->val, 100);
	return (env->log_put(env, &l, &d, 0));
}

static int
op_log_read(w_t *w)
{
	DBT d;
	int ret;

	memset(&d, 0, sizeof(d));
	if ((ret = w->logc->get(w->logc, &w->lsn, &d, DB_PREV)) == DB_NOTFOUND)
		ret = w->logc->get(w->logc, &w->lsn, &d, DB_LAST);
	return (ret);
}

static int
pg(db_pgno_t p, u_int32_t fl)
{
	void *a;
	int ret;

	if ((ret = mpf->get(mpf, &p, NULL, fl | DB_MPOOL_CREATE, &a)) != 0)
		return (ret);
	return (mpf->put(mpf, a, DB_PRIORITY_UNCHANGED, 0));
}
static int op_memp(w_t *w) { return (pg((db_pgno_t)mine(w, NPAGE), 0)); }
static int op_memp_hot(w_t *w) { (void)w; return (pg(1, 0)); }
static int op_memp_dirty(w_t *w)
{ return (pg((db_pgno_t)mine(w, NPAGE), DB_MPOOL_DIRTY)); }

static int
mtx(db_mutex_t m)
{
	int ret;

	if ((ret = env->mutex_lock(env, m)) != 0)
		return (ret);
	return (env->mutex_unlock(env, m));
}
static int op_mutex(w_t *w) { return (mtx(w->mtx)); }
static int op_mutex_hot(w_t *w) { (void)w; return (mtx(gmtx)); }

static int
op_seq(w_t *w)
{
	db_seq_t v;

	(void)w;
	return (seq0->get(seq0, NULL, 1, &v, DB_TXN_NOSYNC));
}
static int
op_seq_cached(w_t *w)
{
	db_seq_t v;

	(void)w;
	return (seqc->get(seqc, NULL, 1, &v, DB_TXN_NOSYNC));
}

static int
op_db_open(w_t *w)
{
	DB *db;
	int ret, t_ret;

	(void)w;
	if ((ret = db_create(&db, env, 0)) != 0)
		return (ret);
	ret = db->open(db, NULL, "main.db", NULL, DB_BTREE, DB_THREAD, 0);
	if ((t_ret = db->close(db, DB_NOSYNC)) != 0 && ret == 0)
		ret = t_ret;
	return (ret);
}

/*
 * A maintenance call by worker 0, 100 times a second, while the rest run
 * transactional puts.
 */
static int
op_put_ckp(w_t *w)
{
	if (w->id == 0 && w->n > 1) {
		(void)env->txn_checkpoint(env, 0, 0, DB_FORCE);
		usleep(10000);
		return (-1);
	}
	return (op_put(w));
}
static int
op_put_dd(w_t *w)
{
	int rej;

	if (w->id == 0 && w->n > 1) {
		(void)env->lock_detect(env, 0, DB_LOCK_DEFAULT, &rej);
		usleep(10000);
		return (-1);
	}
	return (op_put(w));
}
static int
op_put_stat(w_t *w)
{
	DB_LOCK_STAT *sp;

	if (w->id == 0 && w->n > 1) {
		if (env->lock_stat(env, &sp, 0) == 0)
			free(sp);
		usleep(10000);
		return (-1);
	}
	return (op_put(w));
}

#define	F_OWNRO		0x01		/* own handle on main.db */
#define	F_OWNRW		0x02		/* own database */
#define	F_CURS		0x04		/* long-lived cursor on main.db */
#define	F_LOCKER	0x08
#define	F_LOGC		0x10
#define	F_MTX		0x20
static const struct {
	const char *name;
	int (*fn)(w_t *);
	int fl;
} ops[] = {
	{ "get", op_get, 0 }, { "get_hot", op_get_hot, 0 },
	{ "get_own", op_get_own, F_OWNRO }, { "hget", op_hget, 0 },
	{ "exists", op_exists, 0 }, { "recget", op_recget, 0 },
	{ "pget", op_pget, 0 }, { "key_range", op_key_range, 0 },
	{ "stat_fast", op_stat_fast, 0 },
#ifdef DB_CALVER
	{ "get_multiple", op_get_multiple, 0 },
#endif
	{ "curs_open", op_curs_open, 0 }, { "curs_dup", op_curs_dup, F_CURS },
	{ "curs_next", op_curs_next, F_CURS }, { "scan50", op_scan50, 0 },
	{ "scan_bulk", op_scan_bulk, 0 }, { "dup_count", op_dup_count, 0 },
	{ "join", op_join, 0 },
	{ "txget", op_txget, 0 }, { "txget16", op_txget16, 0 },
	{ "txhget", op_txhget, 0 }, { "txget_rc", op_txget_rc, 0 },
	{ "txget_ru", op_txget_ru, 0 }, { "txget_si", op_txget_si, 0 },
#ifdef DB_CALVER
	{ "txget_ssi", op_txget_ssi, 0 },
#endif
	{ "put", op_put, 0 }, { "hput", op_hput, 0 }, { "mvput", op_mvput, 0 },
	{ "ins_tail", op_ins_tail, 0 }, { "ins_rand", op_ins_rand, 0 },
	{ "ins_own", op_ins_own, F_OWNRW }, { "hins", op_hins, 0 },
	{ "delput", op_delput, 0 }, { "put_sec", op_put_sec, 0 },
	{ "put_bulk", op_put_bulk, 0 }, { "recput", op_recput, 0 },
	{ "rappend", op_rappend, 0 }, { "qappend", op_qappend, 0 },
	{ "qconsume", op_qconsume, 0 }, { "heapapp", op_heapapp, 0 },
	{ "txn_empty", op_txn_empty, 0 }, { "txn_nest", op_txn_nest, 0 },
	{ "txn_putabort", op_txn_putabort, 0 },
	{ "lock", op_lock, F_LOCKER }, { "lock_hotread", op_lock_hotread, F_LOCKER },
	{ "lock_id", op_lock_id, 0 },
	{ "log_put", op_log_put, 0 }, { "log_read", op_log_read, F_LOGC },
	{ "memp", op_memp, 0 }, { "memp_hot", op_memp_hot, 0 },
	{ "memp_dirty", op_memp_dirty, 0 },
	{ "mutex", op_mutex, F_MTX }, { "mutex_hot", op_mutex_hot, 0 },
	{ "seq", op_seq, 0 }, { "seq_cached", op_seq_cached, 0 },
	{ "db_open", op_db_open, 0 },
	{ "put_ckp", op_put_ckp, 0 }, { "put_dd", op_put_dd, 0 },
	{ "put_stat", op_put_stat, 0 },
};
#define	NOPS	((int)(sizeof(ops) / sizeof(ops[0])))

/* ---- setup ------------------------------------------------------------ */
static int
skey1(DB *s, const DBT *k, const DBT *d, DBT *r)
{
	(void)s; (void)k;
	dset(r, d->data, 4);
	return (0);
}
static int
skey2(DB *s, const DBT *k, const DBT *d, DBT *r)
{
	(void)s; (void)k;
	dset(r, (u_int8_t *)d->data + 4, 4);
	return (0);
}

static DB *
odb(const char *f, DBTYPE ty, u_int32_t fl, u_int32_t dbfl)
{
	DB *db;

	CK(db_create(&db, env, 0));
	if (dbfl != 0)
		CK(db->set_flags(db, dbfl));
	if (ty == DB_QUEUE)
		CK(db->set_re_len(db, VALSZ));
	if (ty == DB_HASH)
		CK(db->set_h_nelem(db, NREC));
	CK(db->open(db, NULL, f, NULL, ty,
	    DB_CREATE | DB_THREAD | DB_AUTO_COMMIT | fl, 0644));
	return (db);
}

static void
oseq(DB_SEQUENCE **sp, const char *name, u_int32_t cache)
{
	DBT k;
	char n[16];

	snprintf(n, sizeof(n), "%s", name);
	dset(&k, n, (u_int32_t)strlen(n));
	CK(db_sequence_create(sp, sq, 0));
	(void)(*sp)->initial_value(*sp, 1);
	if (cache != 0)
		CK((*sp)->set_cachesize(*sp, cache));
	CK((*sp)->open(*sp, NULL, &k, DB_CREATE | DB_THREAD | DB_AUTO_COMMIT));
}

static void
open_all(void)
{
	u_int32_t gb = getenv("AS_CACHE_GB") ? (u_int32_t)atoi(getenv("AS_CACHE_GB")) : 8;

	CK(db_env_create(&env, 0));
	env->set_errfile(env, stderr);
	CK(env->set_cachesize(env, gb, 0, 4));
	CK(env->set_lk_max_locks(env, 1000000));
	CK(env->set_lk_max_objects(env, 1000000));
	CK(env->set_lk_max_lockers(env, 100000));
	CK(env->set_lg_bsize(env, 64 * 1024 * 1024));
	CK(env->set_lg_max(env, 512 * 1024 * 1024));
	CK(env->set_tx_max(env, 4096));
	CK(env->set_lk_detect(env, DB_LOCK_DEFAULT));
	if (getenv("AS_SYNC") == NULL)
		CK(env->set_flags(env, DB_TXN_NOSYNC, 1));
	CK(env->log_set_config(env, DB_LOG_AUTO_REMOVE, 1));
	CK(env->open(env, home, DB_CREATE | DB_INIT_MPOOL | DB_INIT_LOCK |
	    DB_INIT_LOG | DB_INIT_TXN | DB_THREAD, 0644));
	bt = odb("main.db", DB_BTREE, 0, 0);
	ha = odb("hash.db", DB_HASH, 0, 0);
	mv = odb("mv.db", DB_BTREE, DB_MULTIVERSION | DB_READ_UNCOMMITTED, 0);
	du = odb("dup.db", DB_BTREE, 0, DB_DUPSORT);
	pri = odb("pri.db", DB_BTREE, 0, 0);
	sec1 = odb("sec1.db", DB_BTREE, 0, DB_DUPSORT);
	sec2 = odb("sec2.db", DB_BTREE, 0, DB_DUPSORT);
	CK(pri->associate(pri, NULL, sec1, skey1, 0));
	CK(pri->associate(pri, NULL, sec2, skey2, 0));
	qu = odb("queue.db", DB_QUEUE, 0, 0);
	re = odb("recno.db", DB_RECNO, 0, 0);
	hp = odb("heap.db", DB_HEAP, 0, 0);
	sq = odb("seq.db", DB_BTREE, 0, 0);
	oseq(&seq0, "s0", 0);
	oseq(&seqc, "sc", 1000);
	CK(env->memp_fcreate(env, &mpf, 0));
	CK(mpf->open(mpf, "raw.pages", DB_CREATE, 0644, 4096));
	CK(env->mutex_alloc(env, 0, &gmtx));
}

static void
load(void)
{
	static w_t w;
	DB_TXN *t;
	DBT k, d;
	db_pgno_t p;
	unsigned char kb[8], dv[8];
	uint64_t i;
	u_int32_t s, g;
	void *a;

	w.rng = 88172645463325252ULL;
	memset(w.val, 'v', sizeof(w.val));
	CK(env->txn_begin(env, NULL, &t, 0));
	for (i = 0; i < NREC; i++) {
		be64(kb, i);
		dset(&k, kb, 8);
		dset(&d, w.val, VALSZ);
		CK(bt->put(bt, t, &k, &d, 0));
		CK(ha->put(ha, t, &k, &d, 0));
		if (i < NSMALL && getenv("AS_NOSEC") != NULL)
			CK(mv->put(mv, t, &k, &d, 0));
		else if (i < NSMALL) {
			CK(mv->put(mv, t, &k, &d, 0));
			s = (u_int32_t)i;
			g = s % 1000;
			memcpy(w.val, &s, 4);
			memcpy(w.val + 4, &g, 4);
			CK(pri->put(pri, t, &k, &d, 0));
			memset(w.val, 'v', 8);
		}
		if (i < NDUPKEY * 10) {
			be64(kb, i / 10);
			be64(dv, i);
			dset(&d, dv, 8);
			CK(du->put(du, t, &k, &d, 0));
		}
		if (i % 2000 == 1999) {
			CK(t->commit(t, 0));
			CK(env->txn_begin(env, NULL, &t, 0));
		}
	}
	CK(t->commit(t, 0));
	for (i = 0; i < NSMALL; i++)
		CK(append(re, &w, sizeof(db_recno_t)));
	for (i = 0; i < 10000; i++)
		CK(append(qu, &w, sizeof(db_recno_t)));
	for (p = 0; p < NPAGE; p++) {
		CK(mpf->get(mpf, &p, NULL, DB_MPOOL_CREATE | DB_MPOOL_DIRTY, &a));
		memset(a, 0, 4096);
		CK(mpf->put(mpf, a, DB_PRIORITY_UNCHANGED, 0));
	}
	CK(env->txn_checkpoint(env, 0, 0, DB_FORCE));
}

static void
close_all(void)
{
	(void)seq0->close(seq0, 0);
	(void)seqc->close(seqc, 0);
	(void)mpf->close(mpf, 0);
	(void)sec1->close(sec1, 0);
	(void)sec2->close(sec2, 0);
	(void)bt->close(bt, 0); (void)ha->close(ha, 0); (void)mv->close(mv, 0);
	(void)du->close(du, 0); (void)pri->close(pri, 0); (void)qu->close(qu, 0);
	(void)re->close(re, 0); (void)hp->close(hp, 0); (void)sq->close(sq, 0);
	(void)env->close(env, 0);
}

/* Read a database once, so that the run starts with it in the cache. */
static void
warm(DB *db)
{
	static unsigned char b[1 << 20];
	DBC *c;
	DBT k, d;

	memset(&k, 0, sizeof(k));
	k.flags = DB_DBT_REALLOC;
	dout(&d, b, sizeof(b));
	CK(db->cursor(db, NULL, &c, 0));
	while (c->get(c, &k, &d, DB_NEXT | DB_MULTIPLE_KEY) == 0)
		;
	(void)c->close(c);
	free(k.data);
}

/* ---- workers ---------------------------------------------------------- */
typedef struct { int id, n, op; } arg_t;

static void *
worker(void *ap)
{
	arg_t *a = ap;
	w_t *w;
	slot_t *s = &sh->s[a->id];
	DBT k, d;
	unsigned char kb[8];
	char f[64];
	int fl = ops[a->op].fl, ret;
	int (*fn)(w_t *) = ops[a->op].fn;

	if ((w = calloc(1, sizeof(*w))) == NULL)
		die("calloc", ENOMEM);
	w->id = a->id + base;
	w->n = total != 0 ? total : a->n;
	/* The time keeps a later cell from inserting an earlier cell's keys. */
	w->rng = 0x9e3779b97f4a7c15ULL * (uint64_t)(w->id + 1) ^
	    0xd1b54a32d192ed03ULL * (uint64_t)time(NULL);
	w->seq = (uint64_t)time(NULL) << 22;
	memset(w->val, 'v', sizeof(w->val));
	if (fl & F_OWNRO)
		w->own = odb("main.db", DB_BTREE, 0, 0);
	if (fl & F_OWNRW) {
		snprintf(f, sizeof(f), "own%d.db", w->id);
		w->own = odb(f, DB_BTREE, 0, 0);
	}
	if (fl & F_CURS) {
		CK(bt->cursor(bt, NULL, &w->c, 0));
		be64(kb, mine(w, NREC));
		dset(&k, kb, 8);
		dout(&d, w->buf, sizeof(w->buf));
		CK(w->c->get(w->c, &k, &d, DB_SET));
	}
	if (fl & F_LOCKER)
		CK(env->lock_id(env, &w->locker));
	if (fl & F_LOGC)
		CK(env->log_cursor(env, &w->logc, 0));
	if (fl & F_MTX)
		CK(env->mutex_alloc(env, 0, &w->mtx));

	(void)__sync_fetch_and_add(&sh->ready, 1);
	while (!sh->go)
		usleep(100);
	while (!sh->stop) {
		if ((ret = fn(w)) == 0)
			s->ops++;
		else if (ret == DB_LOCK_DEADLOCK || ret == DB_LOCK_NOTGRANTED
#ifdef DB_CALVER
		    || ret == DB_SNAPSHOT_CONFLICT || ret == DB_SNAPSHOT_UNSAFE
#endif
		    )
			s->aborts++;
		else if (ret != -1)		/* -1: a maintenance call */
			die(ops[a->op].name, ret);
	}
	if (w->c != NULL)
		(void)w->c->close(w->c);
	if (w->logc != NULL)
		(void)w->logc->close(w->logc, 0);
	if (fl & F_LOCKER)
		(void)env->lock_id_free(env, w->locker);
	if (fl & F_MTX)
		(void)env->mutex_free(env, w->mtx);
	if (w->own != NULL)
		(void)w->own->close(w->own, 0);
	free(w);
	return (NULL);
}

typedef struct { double part, lreg, log, txn, hash, mtx; } waits_t;

static void
waits(waits_t *o)
{
	DB_LOCK_STAT *l;
	DB_LOG_STAT *g;
	DB_TXN_STAT *t;
	DB_MPOOL_STAT *m;
	DB_MUTEX_STAT *x;

	CK(env->lock_stat(env, &l, DB_STAT_CLEAR));
	CK(env->log_stat(env, &g, DB_STAT_CLEAR));
	CK(env->txn_stat(env, &t, DB_STAT_CLEAR));
	CK(env->memp_stat(env, &m, NULL, DB_STAT_CLEAR));
	CK(env->mutex_stat(env, &x, DB_STAT_CLEAR));
	o->part = (double)l->st_part_wait;
	o->lreg = (double)l->st_region_wait;
	o->log = (double)g->st_region_wait;
	o->txn = (double)t->st_region_wait;
	o->hash = (double)m->st_hash_wait;
	o->mtx = (double)x->st_region_wait;
	free(l); free(g); free(t); free(m); free(x);
}

static double
now(void)
{
	struct timeval tv;

	(void)gettimeofday(&tv, NULL);
	return ((double)tv.tv_sec + (double)tv.tv_usec / 1e6);
}

static void
cell(int op, int n, int secs, int proc)
{
	static pthread_t th[MAXW];
	static arg_t a[MAXW];
	waits_t q;
	pid_t pid[MAXW];
	uint64_t o0, o1, ab;
	double t0, el, k;
	int i, st;

	memset((void *)sh, 0, sizeof(*sh));
	for (i = 0; i < n; i++) {
		a[i].id = i;
		a[i].n = n;
		a[i].op = op;
		if (!proc) {
			if (pthread_create(&th[i], NULL, worker, &a[i]) != 0)
				die("pthread_create", errno);
		} else if ((pid[i] = fork()) == 0) {
			/* A child must not use the parent's handles. */
			open_all();
			(void)worker(&a[i]);
			close_all();
			_exit(0);
		}
	}
	while (sh->ready < n)
		usleep(1000);
	while (time(NULL) < start)
		usleep(1000);
	sh->go = 1;
	usleep(300000);				/* past the start-up burst */
	if (!proc && total == 0)
		waits(&q);
	for (o0 = 0, i = 0; i < n; i++)
		o0 += sh->s[i].ops;
	t0 = now();
	sleep((unsigned)secs);
	for (o1 = ab = 0, i = 0; i < n; i++) {
		o1 += sh->s[i].ops;
		ab += sh->s[i].aborts;
	}
	el = now() - t0;
	if (!proc && total == 0)
		waits(&q);
	else
		memset(&q, 0, sizeof(q));
	sh->stop = 1;
	for (i = 0; i < n; i++)
		if (!proc)
			(void)pthread_join(th[i], NULL);
		else if (waitpid(pid[i], &st, 0) == pid[i] && st != 0)
			die("child", EINVAL);
	/* Start every cell with a clean cache and few log files. */
	if (total == 0)
		CK(env->txn_checkpoint(env, 0, 0, DB_FORCE));
	k = (double)(o1 - o0) / 1000;
	if (k == 0)
		k = 1;
	printf("%s\t%s\t%d\t%.0f\t%.4f\t%.2f\t%.2f\t%.2f\t%.2f\t%.2f\t%.2f\n",
	    ops[op].name, proc ? "proc" : "thr", n, (double)(o1 - o0) / el,
	    (double)ab / (k * 1000), q.part / k, q.lreg / k, q.log / k,
	    q.txn / k, q.hash / k, q.mtx / k);
	fflush(stdout);
}

int
main(int argc, char *argv[])
{
	char *ol, *tl, *p, *sv;
	int i, proc, secs, tn[32], nt = 0, op;

	if (argc == 3 && strcmp(argv[2], "list") == 0) {
		for (i = 0; i < NOPS; i++)
			printf("%s\n", ops[i].name);
		return (0);
	}
	if (argc < 3 || (strcmp(argv[2], "load") != 0 && argc < 6)) {
		fprintf(stderr, "usage: api_scale <home> load | "
		    "<home> run <ops|all> <secs> <t,t,..> [proc] | - list\n");
		return (1);
	}
	home = argv[1];
	if ((sh = mmap(NULL, sizeof(*sh), PROT_READ | PROT_WRITE,
	    MAP_SHARED | MAP_ANONYMOUS, -1, 0)) == MAP_FAILED)
		die("mmap", errno);
	if (strcmp(argv[2], "load") == 0) {
		open_all();
		load();
		close_all();
		return (0);
	}
	base = getenv("AS_BASE") ? atoi(getenv("AS_BASE")) : 0;
	total = getenv("AS_TOTAL") ? atoi(getenv("AS_TOTAL")) : 0;
	start = getenv("AS_START") ? (time_t)atol(getenv("AS_START")) : 0;
	secs = atoi(argv[4]);
	for (tl = strtok_r(argv[5], ",", &sv); tl != NULL && nt < 32;
	    tl = strtok_r(NULL, ",", &sv))
		if ((tn[nt] = atoi(tl)) < 1 || tn[nt++] > MAXW)
			return (1);
	proc = argc > 6 && strcmp(argv[6], "proc") == 0;
	open_all();
	warm(bt); warm(ha); warm(mv); warm(pri);
	for (op = 0; op < NOPS; op++) {
		if (strcmp(argv[3], "all") != 0) {
			if ((ol = strdup(argv[3])) == NULL)
				return (1);
			for (p = strtok_r(ol, ",", &sv); p != NULL;
			    p = strtok_r(NULL, ",", &sv))
				if (strcmp(p, ops[op].name) == 0)
					break;
			free(ol);
			if (p == NULL)
				continue;
		}
		for (i = 0; i < nt; i++)
			cell(op, tn[i], secs, proc);
	}
	close_all();
	return (0);
}
