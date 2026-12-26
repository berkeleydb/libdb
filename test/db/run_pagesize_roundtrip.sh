#!/bin/sh
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_pagesize_roundtrip.sh -- records put into a database come back from
# DB->get and from a cursor walk, for every access method at every page size.
#
# The largest page, 65536 bytes, is one more than a 16-bit page offset holds,
# so the offset of its end is stored as 0.  A check on the item a cursor
# returns compared an item's offset with that 0 and refused the first item of
# every 64KB hash page: DB->get found each record, a cursor walk returned
# none, and db_dump printed an empty database with no error message.
#
# The cases: btree, hash, recno, queue and heap at 512, 4096, 32768 and 65536
# bytes.  Each puts 300 records, reopens, and requires every record from
# DB->get, exactly 300 from a forward and from a backward walk, and a clean
# DB->verify.  Then db_dump of the 64KB hash file must print its 300 records.
#
# Usage (from the build dir):  sh ../test/db/run_pagesize_roundtrip.sh
# Env: BUILD (default .), TIMEOUT (default 120).

set -u

_HERE=$(cd "$(dirname "$0")" && pwd)
. "$_HERE/runner_lib.sh"
rl_default_build
HOME_DIR=${HOME_DIR:-$BUILD/PAGESIZE_ROUNDTRIP_TESTDIR}
TIMEOUT=${TIMEOUT:-120}
DUMP="$BUILD/db_dump"
[ -x "$DUMP" ] || { echo "FAIL: $DUMP missing"; exit 1; }

rl_find_lib
rl_compile "$_HERE/pagesize_roundtrip.c" "$BUILD/pagesize_roundtrip" ||
    { echo "FAIL: could not compile pagesize_roundtrip.c"; exit 1; }
rl_fresh_home "$HOME_DIR"

fail=0
run_with_timeout "$TIMEOUT" "$BUILD/pagesize_roundtrip" "$HOME_DIR" \
    512 4096 32768 65536 > "$HOME_DIR/out" 2>&1
rc=$?
grep -E '^  (ok|FAIL)' "$HOME_DIR/out"
if [ "$rc" -ge 124 ]; then
	echo "  FAIL: the helper crashed or hung (exit $rc)"; fail=1
elif grep -q 'ERROR: AddressSanitizer' "$HOME_DIR/out"; then
	echo "  FAIL: $(grep -m1 'ERROR: AddressSanitizer' "$HOME_DIR/out" |
	    cut -c1-90)"
	fail=1
elif [ "$rc" -ne 0 ] || [ "$(grep -c '^  ok' "$HOME_DIR/out")" -ne 20 ]; then
	fail=1
fi

# What a user sees: the dump of the 64KB hash file.
n=$(run_with_timeout "$TIMEOUT" "$DUMP" -p "$HOME_DIR/hash-65536.db" \
    2> "$HOME_DIR/dump.err" | grep -c '^ key')
if [ "$n" = 300 ]; then
	echo "  ok: db_dump of the 64KB hash file prints 300 records"
else
	echo "  FAIL: db_dump of the 64KB hash file prints $n of 300 records"
	fail=1
fi

if [ "$fail" -ne 0 ]; then
	echo "run_pagesize_roundtrip.sh: FAIL"
	exit 1
fi
echo "run_pagesize_roundtrip.sh: PASS"
