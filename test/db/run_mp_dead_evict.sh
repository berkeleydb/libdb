#!/bin/sh -
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_mp_dead_evict.sh --
#	Build and run mp_dead_evict.c: opening and closing unnamed in-memory
#	databases in a small private cache must write no pages, because the
#	cache must discard the buffers of closed (dead) databases before it
#	evicts, and so writes, a page of the database being created.
#
#	Usage (from the build directory):  sh ../test/db/run_mp_dead_evict.sh
#	Env: BUILD (default .), TIMEOUT (default 300).

set -e

. "$(cd "$(dirname "$0")" && pwd)/runner_lib.sh"
rl_default_build
_HERE=$(cd "$(dirname "$0")" && pwd)
SRC=${SRC:-$_HERE/mp_dead_evict.c}
HOME_DIR=${HOME_DIR:-$BUILD/MP_DEAD_EVICT_TESTDIR}
TIMEOUT=${TIMEOUT:-300}

rl_find_lib
rl_compile "$SRC" "$BUILD/mp_dead_evict"
rl_fresh_home "$HOME_DIR"

echo "Running mp_dead_evict (timeout ${TIMEOUT}s)"
if run_with_timeout "$TIMEOUT" "$BUILD/mp_dead_evict" "$HOME_DIR"; then
	echo "run_mp_dead_evict.sh: PASS"
	exit 0
else
	rc=$?
	echo "run_mp_dead_evict.sh: FAIL (rc=$rc)"
	exit $rc
fi
