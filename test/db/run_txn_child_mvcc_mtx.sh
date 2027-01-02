#!/bin/sh
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_txn_child_mvcc_mtx.sh -- a nested transaction must not lose a mutex when
# its family writes a DB_MULTIVERSION database.  See txn_child_mvcc_mtx.c.
#
# Usage (from the build dir):  sh ../test/db/run_txn_child_mvcc_mtx.sh
# Env: BUILD (default .), TIMEOUT (default 120).

_HERE=$(cd "$(dirname "$0")" && pwd)
. "$_HERE/runner_lib.sh"
rl_default_build
HOME_DIR=${HOME_DIR:-$BUILD/TXN_CHILD_MVCC_MTX_TESTDIR}
TIMEOUT=${TIMEOUT:-120}
ME=run_txn_child_mvcc_mtx.sh

rl_find_lib
rl_compile "$_HERE/txn_child_mvcc_mtx.c" "$BUILD/txn_child_mvcc_mtx" || {
	echo "$ME: FAIL compile"
	exit 1
}

failed=""
for c in none commit abort grandchild family write siread; do
	rl_fresh_home "$HOME_DIR"
	run_with_timeout "$TIMEOUT" "$BUILD/txn_child_mvcc_mtx" "$HOME_DIR" "$c"
	rc=$?
	[ "$rc" -eq 77 ] && {
		echo "$ME: SKIP the library was built without statistics"
		exit 0
	}
	[ "$rc" -eq 0 ] || failed="$failed $c"
done
[ -z "$failed" ] || {
	echo "$ME: FAIL$failed"
	exit 1
}
echo "$ME: PASS"
