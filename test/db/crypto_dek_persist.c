/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * crypto_dek_persist --
 *	Data in an environment encrypted with a key file must still be
 *	readable after the environment's regions have been re-created.
 *
 *	With DB_ENV->set_encrypt_keyfile() the pages and the log are encrypted
 *	with a random data key, wrapped under the key in the key file.  The
 *	wrapped data key was kept only in the region.  Recovery,
 *	DB_ENV->remove() and a DB_PRIVATE environment's close all discard the
 *	region, and the next open made a new data key, which could not read
 *	anything written before: the databases and the log failed their
 *	checksums, with the right key file in hand, and the old data key was
 *	gone for good.
 *
 *	Each case writes a record, re-creates the regions one way, and reads
 *	the record back:
 *	    join     close and reopen; the regions survive (the control)
 *	    recover  reopen with DB_RECOVER
 *	    remove   DB_ENV->remove(), then reopen
 *	    private  a DB_PRIVATE environment, closed and reopened
 *	    backup   DB_ENV->backup() to a new directory, opened with
 *		     DB_RECOVER
 *	    wrongkey reopen with DB_RECOVER and a different key file: this
 *		     must be refused, and must not replace the data key
 *	    oldenv   the key file is deleted while the regions exist, as in
 *		     an environment made by a release that had no key file,
 *		     then DB_RECOVER: the key must be saved from the regions
 *		     before recovery removes them
 *	    lostkey  the regions are removed and then the key file is deleted,
 *		     then DB_RECOVER: this must be refused, and must not start
 *		     the environment on a new data key
 *
 * usage: crypto_dek_persist <keyfile> <otherkeyfile> <dir>
 * Exit 0 = PASS.
 */
#include <sys/types.h>
#include <sys/stat.h>

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include "db.h"

#define	ENVF	(DB_CREATE | DB_INIT_LOCK | DB_INIT_LOG | DB_INIT_MPOOL | DB_INIT_TXN)

static int
open_env(DB_ENV **ep, const char *home, const char *keyfile, u_int32_t extra)
{
	DB_ENV *e;
	int ret;

	*ep = NULL;
	if ((ret = db_env_create(&e, 0)) != 0)
		return (ret);
	e->set_errfile(e, stderr);
	if ((ret = e->set_encrypt_keyfile(e, keyfile, DB_ENCRYPT_AES)) != 0 ||
	    (ret = e->open(e, home, ENVF | extra, 0)) != 0) {
		(void)e->close(e, 0);
		return (ret);
	}
	*ep = e;
	return (0);
}

static int
put_one(DB_ENV *e)
{
	DB *d;
	DBT k, v;
	int ret;

	if ((ret = db_create(&d, e, 0)) != 0)
		return (ret);
	if ((ret = d->set_flags(d, DB_ENCRYPT)) != 0 ||
	    (ret = d->open(d, NULL, "t.db", NULL, DB_BTREE,
	    DB_CREATE | DB_AUTO_COMMIT, 0644)) != 0) {
		(void)d->close(d, 0);
		return (ret);
	}
	memset(&k, 0, sizeof(k));
	memset(&v, 0, sizeof(v));
	k.data = "key"; k.size = 3;
	v.data = "value"; v.size = 5;
	ret = d->put(d, NULL, &k, &v, 0);
	(void)d->close(d, 0);
	return (ret);
}

static int
get_one(DB_ENV *e)
{
	DB *d;
	DBT k, v;
	int ret;

	if ((ret = db_create(&d, e, 0)) != 0)
		return (ret);
	if ((ret = d->set_flags(d, DB_ENCRYPT)) != 0 ||
	    (ret = d->open(d, NULL, "t.db", NULL, DB_BTREE,
	    DB_AUTO_COMMIT, 0644)) != 0) {
		(void)d->close(d, 0);
		return (ret);
	}
	memset(&k, 0, sizeof(k));
	memset(&v, 0, sizeof(v));
	k.data = "key"; k.size = 3;
	ret = d->get(d, NULL, &k, &v, 0);
	if (ret == 0 && (v.size != 5 || memcmp(v.data, "value", 5) != 0))
		ret = DB_NOTFOUND;
	(void)d->close(d, 0);
	return (ret);
}

static int
one(const char *what, const char *dir, const char *keyfile, const char *other)
{
	DB_ENV *e;
	u_int32_t f1, f2;
	int ret;
	char home[1024], keys[1024], target[1024];

	(void)snprintf(home, sizeof(home), "%s/%s", dir, what);
	(void)snprintf(keys, sizeof(keys), "%s/__db_keys", home);
	(void)snprintf(target, sizeof(target), "%s/%s.copy", dir, what);
	(void)mkdir(home, 0700);

	f1 = strcmp(what, "private") == 0 ? DB_PRIVATE : 0;
	f2 = f1 | (strcmp(what, "recover") == 0 ||
	    strcmp(what, "backup") == 0 || strcmp(what, "lostkey") == 0 ||
	    strcmp(what, "oldenv") == 0 ||
	    strcmp(what, "wrongkey") == 0 ? DB_RECOVER : 0);

	if ((ret = open_env(&e, home, keyfile, f1)) != 0 ||
	    (ret = put_one(e)) != 0) {
		printf("  FAIL %-8s setup: %s\n", what, db_strerror(ret));
		return (1);
	}
	if (strcmp(what, "backup") == 0 &&
	    (ret = e->backup(e, target, DB_CREATE)) != 0) {
		printf("  FAIL %-8s DB_ENV->backup: %s\n",
		    what, db_strerror(ret));
		return (1);
	}
	(void)e->close(e, 0);

	if (strcmp(what, "oldenv") == 0)
		(void)unlink(keys);

	if (strcmp(what, "remove") == 0 || strcmp(what, "lostkey") == 0) {
		if ((ret = db_env_create(&e, 0)) != 0 ||
		    (ret = e->set_encrypt_keyfile(e,
		    keyfile, DB_ENCRYPT_AES)) != 0 ||
		    (ret = e->remove(e, home, 0)) != 0) {
			printf("  FAIL %-8s DB_ENV->remove: %s\n",
			    what, db_strerror(ret));
			return (1);
		}
	}

	if (strcmp(what, "wrongkey") == 0) {
		/* A different key must be refused, and change nothing. */
		if (open_env(&e, home, other, f2) == 0) {
			(void)e->close(e, 0);
			printf("  FAIL %-8s a different key file was accepted\n",
			    what);
			return (1);
		}
	}

	if (strcmp(what, "lostkey") == 0) {
		/*
		 * Without the saved data key nothing can be read.  The open
		 * must say so, and must not make a new data key: that would
		 * leave a key file that reads none of the data.
		 */
		(void)unlink(keys);
		if (open_env(&e, home, keyfile, f2) == 0) {
			(void)e->close(e, 0);
			printf("  FAIL %-8s opened without its data key\n",
			    what);
			return (1);
		}
		if (access(keys, F_OK) == 0) {
			printf("  FAIL %-8s a new data key was made\n", what);
			return (1);
		}
		printf("  ok   %-8s refused, and no new data key made\n", what);
		return (0);
	}

	if ((ret = open_env(&e,
	    strcmp(what, "backup") == 0 ? target : home, keyfile, f2)) != 0) {
		printf("  FAIL %-8s the environment does not reopen: %s\n",
		    what, db_strerror(ret));
		return (1);
	}
	ret = get_one(e);
	(void)e->close(e, 0);
	if (ret != 0) {
		printf("  FAIL %-8s the record cannot be read back: %s\n",
		    what, db_strerror(ret));
		return (1);
	}
	printf("  ok   %-8s the record reads back\n", what);
	return (0);
}

int
main(int argc, char **argv)
{
	static const char *what[] = { "join", "recover", "remove",
	    "private", "backup", "wrongkey", "oldenv", "lostkey" };
	size_t i;
	int lost;

	if (argc != 4) {
		fprintf(stderr,
		    "usage: crypto_dek_persist keyfile otherkeyfile dir\n");
		return (2);
	}
	lost = 0;
	for (i = 0; i < sizeof(what) / sizeof(what[0]); i++)
		lost += one(what[i], argv[3], argv[1], argv[2]);
	if (lost != 0) {
		printf("crypto_dek_persist: FAIL (%d of %d cases)\n",
		    lost, (int)(sizeof(what) / sizeof(what[0])));
		return (1);
	}
	printf("crypto_dek_persist: PASS\n");
	return (0);
}
