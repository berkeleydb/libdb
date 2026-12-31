/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * rep_vote_table.c -- the table of election votes grows when a vote says that
 * the group has more sites than the table has room for.  The votes counted
 * before that must survive: otherwise a site that repeats its vote is counted
 * twice, or a site finds its own vote already there and gives up its election.
 *
 * Site 2 votes and says that there is 1 site, site 3 votes and says that there
 * are 8, which grows the table, and then each repeats its vote.  The first two
 * votes ask this site to hold an election.  The repeated ones must be ignored.
 *
 * Usage: rep_vote_table <home>
 */

#include "db_config.h"

#include "db_int.h"
#include "dbinc/rep.h"

static int
send_fn(dbenv, control, rec, lsnp, eid, flags)
	DB_ENV *dbenv;
	const DBT *control, *rec;
	const DB_LSN *lsnp;
	int eid;
	u_int32_t flags;
{
	COMPQUIET(dbenv, NULL);
	COMPQUIET(control, NULL);
	COMPQUIET(rec, NULL);
	COMPQUIET(lsnp, NULL);
	COMPQUIET(eid, 0);
	COMPQUIET(flags, 0);
	return (0);
}

/* Messages are big-endian words. */
static void
put32(p, v)
	u_int8_t *p;
	u_int32_t v;
{
	p[0] = (u_int8_t)(v >> 24);
	p[1] = (u_int8_t)(v >> 16);
	p[2] = (u_int8_t)(v >> 8);
	p[3] = (u_int8_t)v;
}

/* Process a VOTE1 from site eid that says the group has nsites sites. */
static int
vote(dbenv, eid, nsites)
	DB_ENV *dbenv;
	int eid;
	u_int32_t nsites;
{
	DB_LSN lsn;
	DBT control, rec;
	u_int8_t cbuf[__REP_CONTROL_SIZE], vbuf[__REP_VOTE_INFO_SIZE];

	memset(cbuf, 0, sizeof(cbuf));
	put32(cbuf, DB_REPVERSION);
	put32(cbuf + 4, DB_LOGVERSION);
	put32(cbuf + 16, REP_VOTE1);
	put32(cbuf + 20, 5);			/* Generation. */

	memset(vbuf, 0, sizeof(vbuf));
	put32(vbuf, 10);			/* Election generation. */
	put32(vbuf + 4, nsites);
	put32(vbuf + 8, 5);			/* Votes needed. */
	put32(vbuf + 12, 100);			/* Priority. */
	put32(vbuf + 20, (u_int32_t)eid);	/* Tiebreaker. */

	DB_INIT_DBT(control, cbuf, sizeof(cbuf));
	DB_INIT_DBT(rec, vbuf, sizeof(vbuf));
	return (dbenv->rep_process_message(dbenv, &control, &rec, eid, &lsn));
}

int
main(argc, argv)
	int argc;
	char *argv[];
{
	static const struct {
		int eid, want;
		u_int32_t nsites;
	} v[] = {
		{ 2, DB_REP_HOLDELECTION, 1 },
		{ 3, DB_REP_HOLDELECTION, 8 },
		{ 2, 0, 8 },
		{ 3, 0, 8 },
	};
	DB_ENV *dbenv;
	u_int32_t i;
	int fail, ret;

	if (argc != 2) {
		fprintf(stderr, "usage: rep_vote_table home\n");
		return (2);
	}
	if ((ret = db_env_create(&dbenv, 0)) != 0) {
		fprintf(stderr, "db_env_create: %s\n", db_strerror(ret));
		return (2);
	}
	dbenv->set_errfile(dbenv, stderr);
	if ((ret = dbenv->rep_set_transport(dbenv, 1, send_fn)) != 0 ||
	    (ret = dbenv->open(dbenv, argv[1], DB_CREATE | DB_INIT_LOCK |
	    DB_INIT_LOG | DB_INIT_MPOOL | DB_INIT_REP | DB_INIT_TXN |
	    DB_THREAD, 0)) != 0 ||
	    (ret = dbenv->rep_start(dbenv, NULL, DB_REP_CLIENT)) != 0) {
		dbenv->err(dbenv, ret, "environment setup");
		return (2);
	}

	fail = 0;
	for (i = 0; i < sizeof(v) / sizeof(v[0]); i++)
		if ((ret = vote(dbenv, v[i].eid, v[i].nsites)) != v[i].want) {
			printf("vote %lu, from site %d: returned %d, not %d\n",
			    (u_long)i + 1, v[i].eid, ret, v[i].want);
			fail = 1;
		}
	if ((ret = dbenv->close(dbenv, 0)) != 0) {
		fprintf(stderr, "DB_ENV->close: %s\n", db_strerror(ret));
		fail = 1;
	}
	return (fail);
}
