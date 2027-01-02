#!/bin/sh -
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_txn_remove_nosync.sh --
#	Build and run txn_remove_nosync.c: a crash after a transaction that
#	removed a database, and that was committed without a sync, must not
#	roll the transaction back and lose the file all the same.
#
#	Usage (from the build directory):
#		sh ../test/db/run_txn_remove_nosync.sh
#	Env: BUILD (default .), TIMEOUT (default 60, for each crash).

set -u

_HERE=$(cd "$(dirname "$0")" && pwd)
. "$_HERE/runner_lib.sh"
rl_default_build
HOME_DIR=${HOME_DIR:-$BUILD/TXN_REMOVE_NOSYNC_TESTDIR}
TIMEOUT=${TIMEOUT:-60}

rl_find_lib
rl_compile "$_HERE/txn_remove_nosync.c" "$BUILD/txn_remove_nosync" || {
	echo "run_txn_remove_nosync.sh: FAIL (compile)"
	exit 1
}

fail=0
ran=0
for c in sync nosync write_nosync env_nosync env_write_nosync \
    child open_child aborted_child queue rename; do
	# 0: after the commit.  Otherwise right after that unlink.
	for n in 0 1 2 3; do
		rl_fresh_home "$HOME_DIR"
		run_with_timeout "$TIMEOUT" \
		    "$BUILD/txn_remove_nosync" "$HOME_DIR" "$c" "$n"
		rc=$?
		# 3: there are not that many unlinks.
		[ "$rc" -eq 3 ] && continue
		ran=$((ran + 1))
		if [ "$rc" -ne 0 ]; then
			echo "  $c, unlink $n: FAIL (exit $rc)"
			fail=1
		fi
	done
done

if [ "$fail" -eq 0 ] && [ "$ran" -ge 20 ]; then
	echo "run_txn_remove_nosync.sh: PASS ($ran crashes)"
else
	echo "run_txn_remove_nosync.sh: FAIL ($ran crashes)"
	exit 1
fi
