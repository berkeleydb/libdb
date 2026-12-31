#!/bin/sh
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_lock_family_stripes.sh -- freeing a locker id, nesting a transaction and
# opening a database must latch only the locker stripes they touch.  See
# lock_family_stripes.c.
#
# Usage (from the build dir):  sh ../test/db/run_lock_family_stripes.sh
# Env: BUILD (default .), TIMEOUT (default 120).

_HERE=$(cd "$(dirname "$0")" && pwd)
. "$_HERE/runner_lib.sh"
rl_default_build
HOME_DIR=${HOME_DIR:-$BUILD/LOCK_FAMILY_STRIPES_TESTDIR}
TIMEOUT=${TIMEOUT:-120}
ME=run_lock_family_stripes.sh

rl_find_lib
# The test reads internal structures, so it needs the source tree's headers.
CFLAGS="${CFLAGS:-} -I$_HERE/../../src"
rl_compile "$_HERE/lock_family_stripes.c" "$BUILD/lock_family_stripes" || exit 1

fail=0
for c in count orphan stress; do
	rl_fresh_home "$HOME_DIR"
	run_with_timeout "$TIMEOUT" "$BUILD/lock_family_stripes" \
	    "$c" "$HOME_DIR" > "$BUILD/lock_family_stripes.out" 2>&1
	rc=$?
	sed "s/^/  $c: /" "$BUILD/lock_family_stripes.out"
	[ "$rc" -eq 0 ] || [ "$rc" -eq 77 ] || fail=1
done
[ "$fail" -eq 0 ] || { echo "$ME: FAIL"; exit 1; }
echo "$ME: PASS"
