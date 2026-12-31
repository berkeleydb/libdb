#!/bin/sh
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_cursor_swap_latch.sh -- a cursor step must not move a cursor's position
# while another thread is adjusting cursors, and must not take the handle's
# mutex.  See cursor_swap_latch.c.
#
# Usage (from the build dir):  sh ../test/db/run_cursor_swap_latch.sh
# Env: BUILD (default .), TIMEOUT (default 120).

_HERE=$(cd "$(dirname "$0")" && pwd)
. "$_HERE/runner_lib.sh"
rl_default_build
HOME_DIR=${HOME_DIR:-$BUILD/CURSOR_SWAP_LATCH_TESTDIR}
TIMEOUT=${TIMEOUT:-120}
ME=run_cursor_swap_latch.sh

rl_find_lib
# The test reads internal structures, so it needs the source tree's headers.
CFLAGS="${CFLAGS:-} -I$_HERE/../../src"
rl_compile "$_HERE/cursor_swap_latch.c" "$BUILD/cursor_swap_latch" || exit 1

fail=0
for c in same moved count; do
	rl_fresh_home "$HOME_DIR"
	run_with_timeout "$TIMEOUT" "$BUILD/cursor_swap_latch" \
	    "$c" "$HOME_DIR" > "$BUILD/cursor_swap_latch.out" 2>&1
	rc=$?
	sed "s/^/  $c: /" "$BUILD/cursor_swap_latch.out"
	[ "$rc" -eq 0 ] || [ "$rc" -eq 77 ] || fail=1
done
[ "$fail" -eq 0 ] || { echo "$ME: FAIL"; exit 1; }
echo "$ME: PASS"
