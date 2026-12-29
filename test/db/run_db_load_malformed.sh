#!/bin/sh
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_db_load_malformed.sh -- db_load must refuse a malformed dump with an
# error, not write outside a buffer.
#
# db_load reads dump files that come from somewhere else.  Each input below
# has one malformed field that db_load used to trust:
#
#   recno-longkey    a print-format record-number key longer than the
#                    32-byte buffer it was copied into
#   nparts-zero      nparts=0, which indexed the partition-key array at -1
#   nparts-badkey    a partition key that does not parse, after which the
#                    cleanup freed entries that were never set
#   subdb-backslash  a database name ending in a backslash, whose escape
#                    was read past the end of the string
#
# and one input is well formed (recno-good): a print-format dump of a recno
# database with keys.  Loading it stored each 4-byte record number through
# a pointer to an 8-byte integer.  It must load, and dump back unchanged.
#
# A plain build survives some of these by luck, so the check that counts is
# the one under AddressSanitizer; the runner also fails on a crash.
#
# Usage (from the build dir):  sh ../test/db/run_db_load_malformed.sh
# Env: BUILD (default .), TIMEOUT (default 60).

set -u

_HERE=$(cd "$(dirname "$0")" && pwd)
. "$_HERE/runner_lib.sh"
rl_default_build
HOME_DIR=${HOME_DIR:-$BUILD/DB_LOAD_MALFORMED_TESTDIR}
TIMEOUT=${TIMEOUT:-60}
LOAD="$BUILD/db_load"
DUMP="$BUILD/db_dump"
[ -x "$LOAD" ] || { echo "FAIL: $LOAD missing"; exit 1; }
[ -x "$DUMP" ] || { echo "FAIL: $DUMP missing"; exit 1; }

rl_fresh_home "$HOME_DIR"
cd "$HOME_DIR" || exit 1

{
	printf 'VERSION=3\nformat=print\ntype=recno\nkeys=1\nHEADER=END\n '
	i=0; while [ $i -lt 400 ]; do printf '1'; i=$((i + 1)); done
	printf '\n v\nDATA=END\n'
} > recno-longkey.dump
printf 'VERSION=3\nformat=bytevalue\ntype=btree\nnparts=0\nHEADER=END\nDATA=END\n' \
    > nparts-zero.dump
printf 'VERSION=3\nformat=bytevalue\ntype=btree\nnparts=4\n zz\nHEADER=END\nDATA=END\n' \
    > nparts-badkey.dump
printf 'VERSION=3\nformat=print\ntype=btree\ndatabase=abc\\\nHEADER=END\nDATA=END\n' \
    > subdb-backslash.dump
printf 'VERSION=3\nformat=print\ntype=recno\nkeys=1\nHEADER=END\n 1\n one\n 2\n two\nDATA=END\n' \
    > recno-good.dump

fail=0

# A malformed input must be refused: a nonzero exit that is not a signal,
# a message, and no AddressSanitizer report.  (Other sanitizers' reports are
# not this test's business: UBSan under clang reports every call through a
# DB method pointer, in any program.)
for f in recno-longkey nparts-zero nparts-badkey subdb-backslash; do
	run_with_timeout "$TIMEOUT" "$LOAD" -f "$f.dump" "$f.db" > "$f.log" 2>&1
	rc=$?
	if [ "$rc" -eq 0 ]; then
		echo "  FAIL: $f was loaded without an error"; fail=1
	elif [ "$rc" -ge 124 ]; then
		echo "  FAIL: $f crashed or hung db_load (exit $rc)"; fail=1
	elif grep -q 'ERROR: AddressSanitizer' "$f.log"; then
		echo "  FAIL: $f: $(grep -m1 'ERROR: AddressSanitizer' "$f.log" | cut -c1-90)"
		fail=1
	elif ! grep -q 'db_load: ' "$f.log"; then
		echo "  FAIL: $f was refused without a message"; fail=1
	else
		echo "  ok: $f refused: $(grep -m1 'db_load: ' "$f.log" | cut -c1-70)"
	fi
done

# The well-formed input must load and dump back unchanged.
f=recno-good
run_with_timeout "$TIMEOUT" "$LOAD" -f "$f.dump" "$f.db" > "$f.log" 2>&1
rc=$?
if [ "$rc" -ne 0 ]; then
	echo "  FAIL: $f did not load (exit $rc): $(grep -m1 -E 'Sanitizer|db_load: ' "$f.log" | cut -c1-90)"
	fail=1
else
	"$DUMP" -p -k "$f.db" 2> "$f.dump.err" | sed -n '/^HEADER=END$/,$p' > "$f.out"
	sed -n '/^HEADER=END$/,$p' "$f.dump" > "$f.want"
	if cmp -s "$f.out" "$f.want"; then
		echo "  ok: $f loaded and dumped back unchanged"
	else
		echo "  FAIL: $f dumped back differently:"
		sed 's/^/    /' "$f.out" | head -8
		fail=1
	fi
fi

if [ "$fail" -ne 0 ]; then
	echo "run_db_load_malformed.sh: FAIL"
	exit 1
fi
echo "run_db_load_malformed.sh: PASS"
