#!/bin/sh
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_txn_detail_recycle.sh -- transaction begin and commit must not search the
# region allocator's free list after old page versions are purged, and recycled
# transaction details must not keep memory from the lock table.  See
# txn_detail_recycle.c.
#
# Usage (from the build dir):  sh ../test/db/run_txn_detail_recycle.sh
# Env: BUILD (default .), TIMEOUT (default 120).

_HERE=$(cd "$(dirname "$0")" && pwd)
. "$_HERE/runner_lib.sh"
rl_default_build
HOME_DIR=${HOME_DIR:-$BUILD/TXN_DETAIL_RECYCLE_TESTDIR}
TIMEOUT=${TIMEOUT:-120}
ME=run_txn_detail_recycle.sh

rl_find_lib
rl_compile "$_HERE/txn_detail_recycle.c" "$BUILD/txn_detail_recycle" || exit 1

locks=""
for c in search fresh reuse; do
	rl_fresh_home "$HOME_DIR"
	run_with_timeout "$TIMEOUT" "$BUILD/txn_detail_recycle" \
	    "$c" "$HOME_DIR" > "$BUILD/txn_detail_recycle.out" 2>&1
	rc=$?
	sed "s/^/  $c: /" "$BUILD/txn_detail_recycle.out"
	[ "$rc" -eq 77 ] && {
		echo "$ME: SKIP the library was built without statistics"
		exit 0
	}
	[ "$rc" -eq 0 ] || { echo "$ME: FAIL $c (exit $rc)"; exit 1; }
	locks="$locks $(sed -n 's/^LOCKS //p' "$BUILD/txn_detail_recycle.out")"
done

# Allow a tenth for what the parked details themselves made the region allocate.
# shellcheck disable=SC2086
set -- $locks
if [ $# -ne 2 ] || [ "$2" -lt $(($1 - $1 / 10)) ]; then
	echo "$ME: FAIL recycled details keep memory from the lock table:$locks"
	exit 1
fi
echo "$ME: PASS"
