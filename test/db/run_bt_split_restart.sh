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
#	The same workload also caught KNOWN-ISSUES S7: a buffer unpinned
#	before its latch was released could be evicted, and its mutex
#	destroyed, while the releasing thread was still waking a waiter.  A
#	second run links mutex_yield_shim.c, which yields before every
#	pthread_mutex_lock and so widens that window.  It needs the linker's
#	--wrap, so it is skipped where that is missing.  Before the fix, on an
#	8-CPU Linux host, one plain run panicked about one time in 25 and one
#	yield run about one time in four, so a single pass of this runner
#	does not reliably fail on an unfixed library; loop it to look for S7.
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

# The yield arm.  Build it only where the link works, so a toolchain without
# --wrap skips this arm rather than failing the runner.
YIELD=""
if "${CC:-cc}" -g -O1 ${CFLAGS:-} -I"$BUILD" "$SRC" \
    "$_HERE/mutex_yield_shim.c" "$LIB" -lpthread $LIBRPATH $EXTRALIBS \
    -Wl,--wrap=pthread_mutex_lock -o "$BUILD/bt_split_restart_yield" \
    2>/dev/null; then
	YIELD="$BUILD/bt_split_restart_yield"
else
	echo "bt_split_restart: SKIP the yield arm (no -Wl,--wrap)"
fi

for prog in "$BUILD/bt_split_restart" $YIELD; do
	rl_fresh_home "$HOME_DIR"
	echo "Running $(basename "$prog") (timeout ${TIMEOUT}s)"
	if run_with_timeout "$TIMEOUT" "$prog" "$HOME_DIR"; then
		:
	else
		rc=$?
		echo "run_bt_split_restart.sh: FAIL (rc=$rc, $(basename "$prog"))"
		exit $rc
	fi
done
echo "run_bt_split_restart.sh: PASS"
exit 0
