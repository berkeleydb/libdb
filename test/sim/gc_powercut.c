/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * gc_powercut -- cut the power while commits wait for another thread's flush.
 *
 * usage: gc_powercut [<seed> [<threads> [<rounds> [<minimum waiters>]]]]
 *
 * The other group commit tests give their threads neighboring keys.  A page
 * lock is held until the commit is durable, so there most commits run one at a
 * time and few of them ever wait for another thread's flush.  Here each thread
 * has leaf pages of its own, and a flush takes long enough for the others to
 * queue behind it.
 *
 * Every pwrite is remembered, with the bytes it replaced, until an fsync of the
 * same file that started after it has returned.  A power cut keeps an arbitrary
 * part of the remembered writes: of a log write any of its 512-byte sectors, of
 * a write to another file all or nothing.  No write or fsync returns after the
 * cut.  The next round recovers in a new process, looks for every commit that
 * was acknowledged, and goes on with the same environment.
 *
 * A synchronous commit that succeeds although its own thread flushed nothing
 * relied on another thread's flush.  Those are the waiters that are counted:
 * without them the run has shown nothing about group commit, and it fails.
 *
 * Not modeled: writes that do not use pwrite (the byte that sets a new file's
 * size, the first page of a new database), and file creation and removal.  They
 * survive every cut.
 *
 * Exit status: 0 every acknowledged commit survived, 1 it did not or the run
 * failed, 2 too few waiters to tell.  With planted bug 10 (see sim_inject.h) in
 * the build, 0 means that the loss was found and 1 that it was missed.
 */
#include <sys/types.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <sys/wait.h>

#include <errno.h>
#include <glob.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include "db.h"
#include "sim_inject.h"

#define	HOME	"TESTDIR_gc_powercut"
#define	DBFILE	"a.db"

#define	MAXTHREAD	64
#define	MAXWRITE	65536	/* Writes not yet covered by an fsync. */
#define	MAXFILE		64
#define	SECTOR		512
#define	NVAL		40	/* 32-bit words in a record. */
#define	FLUSH_US	200

/* How a child ended. */
#define	EX_CUT		42	/* The power was cut. */
#define	EX_DAMAGED	3	/* A commit is lost, or recovery failed. */

/* Shared with the children: it outlives each of them. */
static struct shared {
	volatile u_int32_t acked[MAXTHREAD];	/* 1..acked[i] are durable. */
	volatile u_int32_t total;		/* Synchronous commits. */
	volatile u_int32_t waiters;		/* Those without a flush. */
	u_int32_t unsynced, dropped;		/* Writes at the cuts. */
} *sh;

static struct file {
	dev_t dev;
	ino_t ino;
	int fd, is_log;
} files[MAXFILE];

static struct write {
	u_int64_t seq;
	struct file *f;
	off_t off;
	size_t len;
	char *before, *after;
} writes[MAXWRITE];

static pthread_mutex_t power = PTHREAD_MUTEX_INITIALIZER;
static int nfiles, nwrites;
static u_int64_t rng, seq;
static __thread int flushed;		/* This thread flushed the log. */

static DB_ENV *env;
static DB *db;
static int nthreads, stop_at;

static void
die(what, ret, status)
	const char *what;
	int ret, status;
{
	fprintf(stderr, "gc_powercut: %s: %s\n", what, db_strerror(ret));
	fflush(stderr);
	_exit(status);
}
#define	CHECK(e, status) do {						\
	int t_ret;							\
	if ((t_ret = (e)) != 0)						\
		die(#e, t_ret, status);					\
} while (0)

static u_int64_t
rnd()
{
	rng ^= rng << 13;
	rng ^= rng >> 7;
	rng ^= rng << 17;
	return (rng);
}

/*
 * file_of --
 *	Return the entry of the file behind a descriptor.  The library can close
 * the descriptor and reuse its number, so an entry has its own.
 */
static struct file *
file_of(fd)
	int fd;
{
	struct file *f;
	struct stat sb, lb;
	glob_t g;
	size_t i;

	if (fstat(fd, &sb) != 0)
		die("fstat", errno, 1);
	for (f = files; f < files + nfiles; f++)
		if (f->dev == sb.st_dev && f->ino == sb.st_ino)
			return (f);
	if (nfiles == MAXFILE)
		die("too many files", ENOMEM, 1);
	f = &files[nfiles++];
	f->dev = sb.st_dev;
	f->ino = sb.st_ino;
	if ((f->fd = dup(fd)) < 0)
		die("dup", errno, 1);
	f->is_log = 0;
	if (glob(HOME "/log.*", 0, NULL, &g) == 0) {
		for (i = 0; i < g.gl_pathc; i++)
			if (stat(g.gl_pathv[i], &lb) == 0 &&
			    lb.st_dev == sb.st_dev && lb.st_ino == sb.st_ino)
				f->is_log = 1;
		globfree(&g);
	}
	return (f);
}

static ssize_t
sim_pwrite(fd, buf, len, off)
	int fd;
	const void *buf;
	size_t len;
	off_t off;
{
	struct write *w;
	ssize_t n;

	(void)pthread_mutex_lock(&power);
	if (nwrites == MAXWRITE)
		die("too many unsynced writes", ENOMEM, 1);
	w = &writes[nwrites++];
	w->seq = seq++;
	w->f = file_of(fd);
	w->off = off;
	w->len = len;
	if ((w->before = calloc(1, len)) == NULL ||
	    (w->after = malloc(len)) == NULL)
		die("malloc", ENOMEM, 1);
	memcpy(w->after, buf, len);
	/* What lies past the end of the file reads as zeros. */
	if (pread(fd, w->before, len, off) < 0)
		die("pread", errno, 1);
	n = pwrite(fd, buf, len, off);
	(void)pthread_mutex_unlock(&power);
	return (n);
}

static int
sim_fsync(fd)
	int fd;
{
	struct file *f;
	u_int64_t upto;
	int i, n;

	(void)pthread_mutex_lock(&power);
	f = file_of(fd);
	upto = seq;
	(void)pthread_mutex_unlock(&power);

	(void)usleep(FLUSH_US);

	(void)pthread_mutex_lock(&power);
	for (i = n = 0; i < nwrites; i++)
		if (writes[i].f == f && writes[i].seq < upto) {
			free(writes[i].before);
			free(writes[i].after);
		} else
			writes[n++] = writes[i];
	nwrites = n;
	if (f->is_log)
		flushed = 1;
	(void)pthread_mutex_unlock(&power);
	return (0);
}

static void
put_back(w, buf, off, len)
	struct write *w;
	const char *buf;
	size_t off, len;
{
	if (pwrite(w->f->fd,
	    buf + off, len, w->off + (off_t)off) != (ssize_t)len)
		die("pwrite", errno, 1);
}

/*
 * power_cut --
 *	Keep an arbitrary part of the writes that no fsync covers, and exit.
 */
static void
power_cut()
{
	struct write *w;
	size_t len, off;
	enum { NONE, ALL, SOME_WRITES, SOME_SECTORS } keep;

	/* Never released: nothing reaches the disk from here on. */
	(void)pthread_mutex_lock(&power);

	sh->unsynced += (u_int32_t)nwrites;
	for (w = writes + nwrites; w-- > writes;)
		put_back(w, w->before, 0, w->len);

	keep = rnd() % 4;
	for (w = writes; w < writes + nwrites; w++) {
		if (keep == NONE || (keep == SOME_WRITES && rnd() % 2 == 0)) {
			sh->dropped++;
			continue;
		}
		if (keep != SOME_SECTORS || !w->f->is_log) {
			put_back(w, w->after, 0, w->len);
			continue;
		}
		for (off = 0; off < w->len; off += len) {
			len = SECTOR - (size_t)(w->off + (off_t)off) % SECTOR;
			if (len > w->len - off)
				len = w->len - off;
			if (rnd() % 2 == 0)
				put_back(w, w->after, off, len);
			else
				sh->dropped++;
		}
	}
	_exit(EX_CUT);
}

/* The record of a thread's commit number i.  The thread is its key's prefix. */
static void
mkrec(id, i, key, val)
	int id;
	u_int32_t i, *val;
	u_int8_t *key;
{
	int j;

	key[0] = (u_int8_t)id;
	for (j = 1; j <= 4; j++)
		key[j] = (u_int8_t)(i >> (32 - 8 * j));
	for (j = 0; j < NVAL; j++)
		val[j] = i * 2654435761u + (u_int32_t)j;
}

static int
put(txn, id, i)
	DB_TXN *txn;
	int id;
	u_int32_t i;
{
	DBT key, data;
	u_int32_t val[NVAL];
	u_int8_t kbuf[5];

	mkrec(id, i, kbuf, val);
	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	key.data = kbuf;
	key.size = sizeof(kbuf);
	data.data = val;
	data.size = sizeof(val);
	return (db->put(db, txn, &key, &data, 0));
}

static void *
committer(arg)
	void *arg;
{
	DB_TXN *txn;
	u_int32_t i;
	int id, ret;

	id = (int)(intptr_t)arg;
	for (i = sh->acked[id] + 1;; i++) {
		CHECK(env->txn_begin(env, NULL, &txn, 0), 1);
		while ((ret = put(txn, id, i)) == DB_LOCK_DEADLOCK) {
			CHECK(txn->abort(txn), 1);
			CHECK(env->txn_begin(env, NULL, &txn, 0), 1);
		}
		if (ret != 0)
			die("put", ret, 1);

		/* The thread's next synchronous commit covers these. */
		if (i % 3 == 0) {
			CHECK(txn->commit(txn,
			    i % 2 == 0 ? DB_TXN_WRITE_NOSYNC : DB_TXN_NOSYNC),
			    1);
			continue;
		}

		flushed = 0;
		CHECK(txn->commit(txn, DB_TXN_SYNC), 1);
		sh->acked[id] = i;
		if (!flushed)
			(void)__sync_add_and_fetch(&sh->waiters, 1);
		if (__sync_add_and_fetch(&sh->total, 1) == (u_int32_t)stop_at)
			power_cut();
	}
	/* NOTREACHED */
	return (NULL);
}

static void
env_open(recover)
	int recover;
{
	CHECK(db_env_create(&env, 0), 1);
	env->set_errfile(env, stderr);
	CHECK(env->set_lg_bsize(env, 64 * 1024), 1);
	CHECK(env->set_lg_max(env, 1024 * 1024), 1);
	CHECK(env->set_lk_detect(env, DB_LOCK_DEFAULT), 1);
	CHECK(env->open(env, HOME, DB_CREATE | DB_INIT_LOCK | DB_INIT_LOG |
	    DB_INIT_MPOOL | DB_INIT_TXN | DB_THREAD |
	    (recover ? DB_RECOVER : 0), 0644), recover ? EX_DAMAGED : 1);
	CHECK(db_create(&db, env, 0), 1);
	CHECK(db->open(db, NULL, DBFILE, NULL, DB_BTREE,
	    DB_CREATE | DB_AUTO_COMMIT | DB_THREAD, 0644),
	    recover ? EX_DAMAGED : 1);
}

/* Return how many acknowledged commits are missing or wrong. */
static int
lost()
{
	DBT key, data;
	u_int32_t got[NVAL], i, val[NVAL];
	u_int8_t kbuf[5];
	int id, n, ret;

	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	key.data = kbuf;
	key.size = sizeof(kbuf);
	data.data = got;
	data.ulen = sizeof(got);
	data.flags = DB_DBT_USERMEM;
	for (n = id = 0; id < nthreads; id++)
		for (i = 1; i <= sh->acked[id]; i++) {
			mkrec(id, i, kbuf, val);
			if ((ret = db->get(db, NULL, &key, &data, 0)) == 0 &&
			    data.size == sizeof(val) &&
			    memcmp(got, val, sizeof(val)) == 0)
				continue;
			if (n++ < 3)
				fprintf(stderr,
				    "thread %d commit %lu of %lu: %s\n",
				    id, (u_long)i, (u_long)sh->acked[id],
				    ret == 0 ? "wrong data" : db_strerror(ret));
		}
	return (n);
}

/* One round: recover, check, and commit until the power goes. */
static void
run_round(round)
	int round;
{
	pthread_t t;
	DB_TXN *txn;
	int i, id;

	CHECK(db_env_set_func_pwrite(sim_pwrite), 1);
	CHECK(db_env_set_func_fsync(sim_fsync), 1);
	env_open(round > 0);
	if (lost() != 0)
		_exit(EX_DAMAGED);

	/* Give each thread leaf pages of its own. */
	if (round == 0)
		for (id = 0; id < nthreads; id++) {
			CHECK(env->txn_begin(env, NULL, &txn, 0), 1);
			for (i = 0; i < 100; i++)
				CHECK(put(txn,
				    id, 0xf0000000u + (u_int32_t)i), 1);
			CHECK(txn->commit(txn, DB_TXN_SYNC), 1);
		}

	for (i = 0; i < nthreads; i++)
		CHECK(pthread_create(
		    &t, NULL, committer, (void *)(intptr_t)i), 1);
	for (;;)
		(void)pause();
}

/* Recover once more, and check the database as well as the commits. */
static void
last_check()
{
	DB *vdb;
	int n;

	env_open(1);
	n = lost();
	CHECK(db->close(db, 0), 1);
	CHECK(db_create(&vdb, env, 0), 1);
	CHECK(vdb->verify(vdb, DBFILE, NULL, NULL, 0), EX_DAMAGED);
	CHECK(env->close(env, 0), 1);
	_exit(n == 0 ? 0 : EX_DAMAGED);
}

/* Empty the directory an earlier run left. */
static void
clean_home()
{
	glob_t g;
	size_t i;

	if (mkdir(HOME, 0755) != 0 && errno != EEXIST)
		die(HOME, errno, 1);
	if (glob(HOME "/*", 0, NULL, &g) == 0) {
		for (i = 0; i < g.gl_pathc; i++)
			(void)unlink(g.gl_pathv[i]);
		globfree(&g);
	}
}

int
main(argc, argv)
	int argc;
	char *argv[];
{
	pid_t pid;
	u_int64_t seed;
	int damaged, minwait, rounds, round, st, want;

	seed = argc > 1 ? strtoull(argv[1], NULL, 0) : 1;
	nthreads = argc > 2 ? atoi(argv[2]) : 8;
	rounds = argc > 3 ? atoi(argv[3]) : 4;
	minwait = argc > 4 ? atoi(argv[4]) : 500;
	if (nthreads < 1 || nthreads > MAXTHREAD || rounds < 1) {
		fprintf(stderr, "usage: gc_powercut "
		    "[seed [threads [rounds [minimum waiters]]]]\n");
		return (1);
	}
	if ((sh = mmap(NULL, sizeof(*sh), PROT_READ | PROT_WRITE,
	    MAP_SHARED | MAP_ANONYMOUS, -1, 0)) == MAP_FAILED)
		die("mmap", errno, 1);
	rng = (seed * 0x9e3779b97f4a7c15ULL) | 1;
	clean_home();

	/* The round after the last cut only checks. */
	for (damaged = round = 0; round <= rounds && !damaged; round++) {
		stop_at = (int)sh->total + 200 + (int)(rnd() % 2000);
		if ((pid = fork()) == 0) {
			if (round == rounds)
				last_check();
			run_round(round);
		}
		want = round == rounds ? 0 : EX_CUT;
		if (pid == -1 || waitpid(pid, &st, 0) != pid)
			die("fork", errno, 1);
		if (WIFEXITED(st) && WEXITSTATUS(st) == EX_DAMAGED)
			damaged = 1;
		else if (!WIFEXITED(st) || WEXITSTATUS(st) != want) {
			printf("gc_powercut: FAIL -- round %d ended with "
			    "status %#x (seed %#llx)\n",
			    round, st, (unsigned long long)seed);
			return (1);
		}
	}

	printf("gc_powercut: %lu commits, %lu waiters, %d threads, "
	    "%lu writes not synced at the cuts, %lu pieces dropped\n",
	    (u_long)sh->total, (u_long)sh->waiters, nthreads,
	    (u_long)sh->unsynced, (u_long)sh->dropped);
#if DB_DST_BUG(10)
	if (damaged) {
		printf("gc_powercut: CAUGHT NOWAIT -- %s (seed %#llx)\n",
		    "an acknowledged commit did not survive",
		    (unsigned long long)seed);
		return (0);
	}
	printf("gc_powercut: MISSED NOWAIT (seed %#llx)\n",
	    (unsigned long long)seed);
	return (1);
#else
	if (damaged) {
		printf("gc_powercut: FAIL -- an acknowledged commit did not "
		    "survive round %d (seed %#llx)\n",
		    round - 1, (unsigned long long)seed);
		return (1);
	}
	if (sh->waiters < (u_int32_t)minwait) {
		printf("gc_powercut: VACUOUS -- fewer than %d waiters "
		    "(seed %#llx)\n", minwait, (unsigned long long)seed);
		return (2);
	}
	printf("gc_powercut: PASS -- every acknowledged commit survived %d "
	    "power cuts (seed %#llx)\n", rounds, (unsigned long long)seed);
	return (0);
#endif
}
