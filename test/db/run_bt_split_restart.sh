#!/bin/sh -
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_bt_split_restart.sh --
#	Build and run bt_split_restart.c: concurrent btree puts must never
#	insert a key on a leaf that does not cover it, which happened when the
#	search after a split started at the split page's unlocked parent
#	(GitHub issue #280).
#
#	Usage (from the build directory):  sh ../test/db/run_bt_split_restart.sh
#	Env: BUILD (default .), TIMEOUT (default 900), ROUNDS (default 1000).

set -e

. "$(cd "$(dirname "$0")" && pwd)/runner_lib.sh"
rl_default_build
_HERE=$(cd "$(dirname "$0")" && pwd)
SRC=${SRC:-$_HERE/bt_split_restart.c}
HOME_DIR=${HOME_DIR:-$BUILD/BT_SPLIT_RESTART_TESTDIR}
TIMEOUT=${TIMEOUT:-900}

rl_find_lib
rl_compile "$SRC" "$BUILD/bt_split_restart"
rl_fresh_home "$HOME_DIR"

echo "Running bt_split_restart (timeout ${TIMEOUT}s)"
if run_with_timeout "$TIMEOUT" "$BUILD/bt_split_restart" "$HOME_DIR"; then
	echo "run_bt_split_restart.sh: PASS"
	exit 0
else
	rc=$?
	echo "run_bt_split_restart.sh: FAIL (rc=$rc)"
	exit $rc
fi
