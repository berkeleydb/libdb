#!/bin/sh
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_fileid_reset.sh -- DB_ENV->fileid_reset() must work on a valid database.
#
# A database file carries a unique id on its first page, and two files with
# the same id cannot be open in one environment.  After copying a file, the
# copy's id is reset with DB_ENV->fileid_reset() (db_load -r fileid).
#
# __env_fileid_reset() handed the page-out routine a cookie whose size it
# never set, taken from an uninitialised DBT on its stack.  Once the routine
# began to refuse a cookie smaller than a DB_PGINFO, the reset failed with
# EINVAL whenever those stack bytes held a small number: every time in
# db_load as built, and not at all in some other callers.
#
# The cases, each with db_load, the caller in which it fails:
#
#   btree hash recno queue
#              load a small database, copy the file, reset the copy's id;
#              the reset must succeed and the two ids must then differ
#   separate   the original and the copy, open at once in one environment,
#              must be two files to the buffer pool: a record added to the
#              original must not appear in the copy.  With the ids still
#              equal the pool takes them for one file, and it does.
#
# Usage (from the build dir):  sh ../test/db/run_fileid_reset.sh
# Env: BUILD (default .), TIMEOUT (default 60).

set -u

_HERE=$(cd "$(dirname "$0")" && pwd)
. "$_HERE/runner_lib.sh"
rl_default_build
HOME_DIR=${HOME_DIR:-$BUILD/FILEID_RESET_TESTDIR}
TIMEOUT=${TIMEOUT:-60}
LOAD="$BUILD/db_load"
[ -x "$LOAD" ] || { echo "FAIL: $LOAD missing"; exit 1; }
rl_find_lib
rl_compile "$_HERE/fileid_reset.c" "$BUILD/fileid_reset" ||
    { echo "FAIL: could not compile fileid_reset.c"; exit 1; }

rl_fresh_home "$HOME_DIR"
cd "$HOME_DIR" || exit 1

# The 20-byte id is at offset 52 of the first page (DBMETA.uid).
fileid() {
	dd if="$1" bs=1 skip=52 count=20 2>/dev/null | od -An -tx1 | tr -d ' \n'
}

fail=0
for t in btree hash recno queue; do
	case $t in
	btree|hash)	printf 'k1\nv1\nk2\nv2\n' > in.$t ;;
	*)		printf 'v1\nv2\n' > in.$t ;;
	esac
	x=""
	[ $t = queue ] && x="-c re_len=8"
	if ! run_with_timeout "$TIMEOUT" "$LOAD" -T -t $t $x -h . -f in.$t \
	    $t.db > $t.load 2>&1; then
		echo "  FAIL: $t: could not load: $(head -1 $t.load | cut -c1-70)"
		fail=1
		continue
	fi
	cp $t.db $t-copy.db
	before=$(fileid $t-copy.db)
	run_with_timeout "$TIMEOUT" "$LOAD" -r fileid -h . $t-copy.db \
	    > $t.reset 2>&1
	rc=$?
	after=$(fileid $t-copy.db)
	if [ "$rc" -ne 0 ]; then
		echo "  FAIL: $t: the reset failed (exit $rc): $(head -1 $t.reset |
		    cut -c1-60)"
		fail=1
	elif grep -q 'ERROR: AddressSanitizer' $t.reset; then
		echo "  FAIL: $t: $(grep -m1 'ERROR: AddressSanitizer' $t.reset |
		    cut -c1-80)"
		fail=1
	elif [ "$before" != "$(fileid $t.db)" ] || [ "$after" = "$before" ]; then
		echo "  FAIL: $t: the copy's file id did not change"
		fail=1
	else
		echo "  ok: $t: reset, the copy has a new file id"
	fi
done

# The original gets a third record while both are open; the copy must not.
counts=$(run_with_timeout "$TIMEOUT" "$BUILD/fileid_reset" . btree.db \
    btree-copy.db 2> separate.err)
if [ "$counts" = "3 2" ]; then
	echo "  ok: separate: the original has 3 records, the copy still 2"
else
	echo "  FAIL: separate: records in the original and the copy:" \
	    "'$counts' (3 2 expected) $(head -1 separate.err | cut -c1-50)"
	fail=1
fi

if [ "$fail" -ne 0 ]; then
	echo "run_fileid_reset.sh: FAIL"
	exit 1
fi
echo "run_fileid_reset.sh: PASS"
