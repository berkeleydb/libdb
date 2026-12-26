/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * mp_dead_evict --
 *	The cache must discard the buffers of dead files before it writes a
 *	live file's dirty pages.
 *
 *	A file is dead once it is removed, or once a temporary or unnamed
 *	in-memory database is closed.  Its buffers can never be read again and
 *	are dropped without I/O.  The CLOCK eviction sweep ignored that: it
 *	chose by warmth alone, and a just-created page has the lowest warmth.
 *	So in a small cache holding the dirty pages of closed in-memory
 *	databases, creating another one evicted the new database's own meta
 *	page, which is dirty and so had to be written.  Writing it needs a
 *	backing file: one temporary file created, written, and unlinked for
 *	every open.  Opening and closing unnamed in-memory databases ran at
 *	about a tenth of the Berkeley DB 5.3.28 rate.
 *
 *	The test opens and closes unnamed in-memory databases in a private
 *	environment with a small cache and counts the pages written.  Nothing
 *	in the workload needs a write, so the count must be zero.  It also
 *	checks that pages were evicted at all: without evictions the new code
 *	is not reached and a zero would mean nothing.
 *	Which page the old sweep took depended on where the allocator placed
 *	each database's cache-file record, so the test runs the loop from
 *	several heap layouts; before the fix most layouts wrote one page for
 *	nearly every open.
 *
 * usage: mp_dead_evict <home>
 * Exit 0 = PASS.
 */
#include <sys/types.h>
#include <sys/stat.h>

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "db.h"

#define	OPENS	2000
#define	LAYOUTS	8

/*
 * Open and close OPENS unnamed in-memory databases.  Returns the pages
 * written, and adds the pages evicted to *evictedp.
 */
static long
one_layout(const char *home, DBTYPE type, long *evictedp)
{
	DB_ENV *env;
	DB *db;
	DB_MPOOL_STAT *sp;
	long out;
	int i, ret;

	if ((ret = db_env_create(&env, 0)) != 0)
		return (-1);
	env->set_errfile(env, stderr);
	/* Small enough that the opens below must evict. */
	if ((ret = env->set_cachesize(env, 0, 256 * 1024, 1)) != 0)
		return (-1);
	if ((ret = env->open(env, home,
	    DB_CREATE | DB_INIT_MPOOL | DB_PRIVATE, 0644)) != 0) {
		fprintf(stderr, "FAIL: env open: %s\n", db_strerror(ret));
		return (-1);
	}
	for (i = 0; i < OPENS; i++) {
		if ((ret = db_create(&db, env, 0)) != 0 ||
		    (ret = db->open(db,
		    NULL, NULL, NULL, type, DB_CREATE, 0644)) != 0 ||
		    (ret = db->close(db, 0)) != 0) {
			fprintf(stderr, "FAIL: open/close %d: %s\n",
			    i, db_strerror(ret));
			(void)env->close(env, 0);
			return (-1);
		}
		/* Start counting once the cache is full of dead pages. */
		if (i == OPENS / 10) {
			if (env->memp_stat(env, &sp, NULL, DB_STAT_CLEAR) != 0)
				return (-1);
			free(sp);
		}
	}
	if (env->memp_stat(env, &sp, NULL, 0) != 0)
		return (-1);
	out = (long)sp->st_page_out;
	*evictedp += (long)(sp->st_ro_evict + sp->st_rw_evict);
	free(sp);
	if (env->close(env, 0) != 0)
		return (-1);
	return (out);
}

int
main(int argc, char **argv)
{
	static const DBTYPE types[] = { DB_BTREE, DB_HASH, DB_RECNO };
	static const char *names[] = { "btree", "hash", "recno" };
	static void *pad[3 * LAYOUTS];
	long evicted, out, total;
	size_t t;
	int l;

	if (argc != 2) {
		fprintf(stderr, "usage: mp_dead_evict <home>\n");
		return (2);
	}
	evicted = total = 0;
	for (t = 0; t < sizeof(types) / sizeof(types[0]); t++)
		for (l = 0; l < LAYOUTS; l++) {
			/*
			 * Shift the heap between layouts so the environment's
			 * allocations land at different addresses.  The
			 * pointers are kept so that the compiler cannot drop
			 * the allocations.
			 */
			if ((pad[t * LAYOUTS + l] =
			    malloc((size_t)(40 + 24 * l))) == NULL)
				return (1);
			if ((out = one_layout(argv[1],
			    types[t], &evicted)) < 0)
				return (1);
			if (out != 0)
				printf("  %s layout %d: %ld pages written "
				    "for %d opens\n", names[t], l, out,
				    OPENS - OPENS / 10 - 1);
			total += out;
		}
	for (t = 0; t < sizeof(pad) / sizeof(pad[0]); t++)
		free(pad[t]);
	if (total != 0) {
		printf("mp_dead_evict: FAIL (%ld pages written; none needed)\n",
		    total);
		return (1);
	}
	if (evicted == 0) {
		printf("mp_dead_evict: FAIL (no page was evicted, so the "
		    "test did not reach the eviction it is about)\n");
		return (1);
	}
	printf("mp_dead_evict: PASS (%d layouts x %d opens x 3 types, "
	    "%ld pages evicted, 0 written)\n", LAYOUTS, OPENS, evicted);
	return (0);
}
