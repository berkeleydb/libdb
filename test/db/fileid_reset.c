/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 */

/*
 * fileid_reset --
 *	Open a database and a copy of it in one environment, at the same time,
 *	and count the records each returns.
 *
 *	The buffer pool identifies a file by the id on its first page.  Two
 *	files with the same id are one file to it, so a copy whose id was not
 *	reset shares the original's pages: a record added to the original
 *	through the cache then shows up in the "copy".  The test adds one
 *	record to the original and requires the copy not to have it.
 *
 * usage: fileid_reset <home> <original> <copy>
 * Prints "<records in the original> <records in the copy>".
 */
#include <sys/types.h>

#include <stdio.h>
#include <string.h>

#include <db.h>

static long count __P((DB *));

static long
count(dbp)
	DB *dbp;
{
	DBC *dbc;
	DBT key, data;
	long n;

	if (dbp->cursor(dbp, NULL, &dbc, 0) != 0)
		return (-1);
	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	for (n = 0; dbc->get(dbc, &key, &data, DB_NEXT) == 0;)
		++n;
	(void)dbc->close(dbc);
	return (n);
}

int
main(argc, argv)
	int argc;
	char *argv[];
{
	DB *copy, *orig;
	DB_ENV *dbenv;
	DBT key, data;
	int ret;

	if (argc != 4) {
		fprintf(stderr, "usage: fileid_reset home original copy\n");
		return (2);
	}
	if ((ret = db_env_create(&dbenv, 0)) != 0)
		return (2);
	dbenv->set_errfile(dbenv, stderr);
	if ((ret = dbenv->open(dbenv, argv[1],
	    DB_CREATE | DB_INIT_MPOOL | DB_PRIVATE, 0644)) != 0 ||
	    (ret = db_create(&orig, dbenv, 0)) != 0 ||
	    (ret = orig->open(orig,
	    NULL, argv[2], NULL, DB_UNKNOWN, 0, 0)) != 0 ||
	    (ret = db_create(&copy, dbenv, 0)) != 0 ||
	    (ret = copy->open(copy,
	    NULL, argv[3], NULL, DB_UNKNOWN, 0, 0)) != 0) {
		fprintf(stderr, "open: %s\n", db_strerror(ret));
		return (2);
	}

	/* One more record in the original, while both are open. */
	memset(&key, 0, sizeof(key));
	memset(&data, 0, sizeof(data));
	key.data = "k3";
	key.size = 2;
	data.data = "v3";
	data.size = 2;
	if ((ret = orig->put(orig, NULL, &key, &data, 0)) != 0) {
		fprintf(stderr, "put: %s\n", db_strerror(ret));
		return (2);
	}

	printf("%ld %ld\n", count(orig), count(copy));
	(void)copy->close(copy, 0);
	(void)orig->close(orig, 0);
	(void)dbenv->close(dbenv, 0);
	return (0);
}
