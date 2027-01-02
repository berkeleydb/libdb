#!/bin/sh
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_heap_gaps.sh -- a heap keeps its records, and all of them can be found,
# when pages below them do not exist.  See heap_gaps.c.
#
# Usage (from the build dir):  sh ../test/db/run_heap_gaps.sh
# Env: BUILD (default .), TIMEOUT (default 120).

_HERE=$(cd "$(dirname "$0")" && pwd)
. "$_HERE/runner_lib.sh"
rl_default_build
HOME_DIR=${HOME_DIR:-$BUILD/HEAP_GAPS_TESTDIR}
TIMEOUT=${TIMEOUT:-120}
ME=run_heap_gaps.sh

rl_find_lib
# The test latches a region page, so it needs the source tree's headers.
CFLAGS="${CFLAGS:-} -I$_HERE/../../src"
rl_compile "$_HERE/heap_gaps.c" "$BUILD/heap_gaps" || exit 1

fail=0
for c in handle region abort snap low crash other rollback hole kill delete bulk notdur redo redo2 busy partial again \
    undo undomv undond reread gone return; do
	rl_fresh_home "$HOME_DIR"
	run_with_timeout "$TIMEOUT" "$BUILD/heap_gaps" \
	    "$HOME_DIR" "$c" > "$BUILD/heap_gaps.out" 2>&1
	rc=$?
	sed "s/^/  $c: /" "$BUILD/heap_gaps.out"
	[ "$rc" -eq 0 ] || { echo "  $c: exit status $rc"; fail=1; }
done
[ "$fail" -eq 0 ] || { echo "$ME: FAIL"; exit 1; }
echo "$ME: PASS"
