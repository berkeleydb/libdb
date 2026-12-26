/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 */

/*
 * pagesize_roundtrip --
 *	Every record put into a database must come back from DB->get and from
 *	a cursor walk, at every page size.
 *
 *	A page offset is 16 bits, and the largest page is 65536 bytes, one
 *	more than 16 bits hold.  The offset of the end of such a page is
 *	stored as 0, and a check that compares an item's offset with it must
 *	not read that 0 as "before every item".  A check on the item a cursor
 *	returns did: on a hash database with 64KB pages DB->get found every
 *	record and a cursor walk returned none (DB_PAGE_NOTFOUND on its first
 *	step), so db_dump printed an empty database.
 *
 *	For btree, hash, recno, queue and heap, and for the page sizes given,
 *	the test puts NREC records, closes, reopens, and requires that
 *	DB->get finds each one, that a forward and a backward walk each return
 *	exactly NREC, and that DB->verify passes.
 *
 * usage: pagesize_roundtrip <dir> <pagesize> [pagesize ...]
 */
#include <sys/types.h>

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include <db.h>

#define	NREC	300

static int one __P((const char *, DBTYPE, const char *, u_int32_t));
static int walk __P((DB *, u_int32_t, const char *, const char *, u_int32_t));

static DB_HEAP_RID rids[NREC];

/* Count the records a cursor returns going one way. */
static int
walk(dbp, flag, tname, way, pgsize)
	DB *dbp;
	u_int32_t flag, pgsize;
	const char *tname, *way;
{
	DBC *dbc;
	DBT key, data;
	int n, ret;

	if ((ret = dbp->cursor(dbp, NULL, &dbc, 0)) != 0) {
		printf("  FAIL: %s %lu: cursor: %s\n",
		    tname, (u_long)pgsize, db_strerror(ret));
		return (1);
	}
	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	for (n = 0; (ret = dbc->get(dbc, &key, &data, flag)) == 0;)
		++n;
	(void)dbc->close(dbc);
	if (ret != DB_NOTFOUND || n != NREC) {
		printf("  FAIL: %s %lu: %s walk returned %d of %d records (%s)\n",
		    tname, (u_long)pgsize, way, n, NREC,
		    ret == DB_NOTFOUND ? "then the end" : db_strerror(ret));
		return (1);
	}
	return (0);
}

static int
one(dir, type, tname, pgsize)
	const char *dir, *tname;
	DBTYPE type;
	u_int32_t pgsize;
{
	DB *dbp;
	DBT key, data;
	db_recno_t recno;
	char kbuf[32], path[1024], vbuf[64];
	int fail, i, missing, ret;

	(void)snprintf(path, sizeof(path),
	    "%s/%s-%lu.db", dir, tname, (u_long)pgsize);
	(void)unlink(path);
	if ((ret = db_create(&dbp, NULL, 0)) != 0 ||
	    (ret = dbp->set_pagesize(dbp, pgsize)) != 0 ||
	    (type == DB_QUEUE && (ret = dbp->set_re_len(dbp, 40)) != 0) ||
	    (ret = dbp->open(dbp,
	    NULL, path, NULL, type, DB_CREATE, 0644)) != 0) {
		printf("  FAIL: %s %lu: create: %s\n",
		    tname, (u_long)pgsize, db_strerror(ret));
		return (1);
	}
	for (i = 0; i < NREC; i++) {
		memset(&key, 0, sizeof(key));
		memset(&data, 0, sizeof(data));
		(void)snprintf(kbuf, sizeof(kbuf), "key%06d", i);
		memset(vbuf, 0, sizeof(vbuf));
		(void)snprintf(vbuf, sizeof(vbuf), "value%06d", i);
		data.data = vbuf;
		data.size = 40;
		switch (type) {
		case DB_RECNO:
		case DB_QUEUE:
			recno = (db_recno_t)i + 1;
			key.data = &recno;
			key.size = sizeof(recno);
			ret = dbp->put(dbp, NULL, &key, &data, 0);
			break;
		case DB_HEAP:
			key.data = &rids[i];
			key.ulen = sizeof(rids[i]);
			key.flags = DB_DBT_USERMEM;
			ret = dbp->put(dbp, NULL, &key, &data, DB_APPEND);
			break;
		default:
			key.data = kbuf;
			key.size = (u_int32_t)strlen(kbuf);
			ret = dbp->put(dbp, NULL, &key, &data, 0);
			break;
		}
		if (ret != 0) {
			printf("  FAIL: %s %lu: put %d: %s\n",
			    tname, (u_long)pgsize, i, db_strerror(ret));
			(void)dbp->close(dbp, 0);
			return (1);
		}
	}
	if ((ret = dbp->close(dbp, 0)) != 0) {
		printf("  FAIL: %s %lu: close: %s\n",
		    tname, (u_long)pgsize, db_strerror(ret));
		return (1);
	}

	/* Read it back through a new handle. */
	if ((ret = db_create(&dbp, NULL, 0)) != 0 || (ret = dbp->open(dbp,
	    NULL, path, NULL, DB_UNKNOWN, DB_RDONLY, 0)) != 0) {
		printf("  FAIL: %s %lu: reopen: %s\n",
		    tname, (u_long)pgsize, db_strerror(ret));
		return (1);
	}
	fail = missing = 0;
	for (i = 0; i < NREC; i++) {
		memset(&key, 0, sizeof(key));
		memset(&data, 0, sizeof(data));
		(void)snprintf(kbuf, sizeof(kbuf), "key%06d", i);
		switch (type) {
		case DB_RECNO:
		case DB_QUEUE:
			recno = (db_recno_t)i + 1;
			key.data = &recno;
			key.size = sizeof(recno);
			break;
		case DB_HEAP:
			key.data = &rids[i];
			key.size = sizeof(rids[i]);
			break;
		default:
			key.data = kbuf;
			key.size = (u_int32_t)strlen(kbuf);
			break;
		}
		if (dbp->get(dbp, NULL, &key, &data, 0) != 0)
			++missing;
	}
	if (missing != 0) {
		printf("  FAIL: %s %lu: DB->get missed %d of %d records\n",
		    tname, (u_long)pgsize, missing, NREC);
		fail = 1;
	}
	fail |= walk(dbp, DB_NEXT, tname, "forward", pgsize);
	fail |= walk(dbp, DB_PREV, tname, "backward", pgsize);
	(void)dbp->close(dbp, 0);

	if ((ret = db_create(&dbp, NULL, 0)) != 0 ||
	    (ret = dbp->verify(dbp, path, NULL, NULL, 0)) != 0) {
		printf("  FAIL: %s %lu: verify: %s\n",
		    tname, (u_long)pgsize, db_strerror(ret));
		fail = 1;
	}
	if (!fail)
		printf("  ok: %s %lu: %d records by get, by a forward and a "
		    "backward walk; verified\n", tname, (u_long)pgsize, NREC);
	return (fail);
}

int
main(argc, argv)
	int argc;
	char *argv[];
{
	static const struct {
		DBTYPE type;
		const char *name;
	} t[] = {
		{ DB_BTREE, "btree" }, { DB_HASH, "hash" },
		{ DB_RECNO, "recno" }, { DB_QUEUE, "queue" },
		{ DB_HEAP, "heap" }
	};
	size_t j;
	int fail, i;

	if (argc < 3) {
		fprintf(stderr,
		    "usage: pagesize_roundtrip dir pagesize [pagesize ...]\n");
		return (2);
	}
	fail = 0;
	for (i = 2; i < argc; i++)
		for (j = 0; j < sizeof(t) / sizeof(t[0]); j++)
			fail |= one(argv[1],
			    t[j].type, t[j].name, (u_int32_t)atol(argv[i]));
	return (fail);
}
