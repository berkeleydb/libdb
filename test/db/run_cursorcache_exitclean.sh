#!/bin/sh -
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_cursorcache_exitclean.sh --
#	Build cursorcache_exitclean.c and run it under valgrind: a process
#	that closes every environment and handle it opened must end with zero
#	heap bytes in use (GitHub issue #281).  SKIPs when valgrind is not
#	installed, or when the cursor cache is turned off by the environment.
#
#	Usage (from the build directory):  sh ../test/db/run_cursorcache_exitclean.sh
#	Env: BUILD (default .), TIMEOUT (default 600).

set -e

. "$(cd "$(dirname "$0")" && pwd)/runner_lib.sh"
rl_default_build
_HERE=$(cd "$(dirname "$0")" && pwd)
SRC=${SRC:-$_HERE/cursorcache_exitclean.c}
HOME_DIR=${HOME_DIR:-$BUILD/CURSORCACHE_EXITCLEAN_TESTDIR}
TIMEOUT=${TIMEOUT:-600}

if ! command -v valgrind >/dev/null 2>&1; then
	echo "run_cursorcache_exitclean.sh: SKIP valgrind is not installed"
	exit 0
fi
if [ -n "${DB_NO_CURSOR_CACHE:-}" ]; then
	echo "run_cursorcache_exitclean.sh: SKIP DB_NO_CURSOR_CACHE is set"
	exit 0
fi

rl_find_lib
rl_compile "$SRC" "$BUILD/cursorcache_exitclean"
rl_fresh_home "$HOME_DIR"

LOG="$BUILD/cursorcache_exitclean.vg"
echo "Running cursorcache_exitclean under valgrind (timeout ${TIMEOUT}s)"
if ! run_with_timeout "$TIMEOUT" valgrind --leak-check=full \
    --show-leak-kinds=all --error-exitcode=99 --log-file="$LOG" \
    "$BUILD/cursorcache_exitclean" "$HOME_DIR"; then
	cat "$LOG"
	echo "run_cursorcache_exitclean.sh: FAIL (workload or valgrind error)"
	exit 1
fi

# "in use at exit: 0 bytes in 0 blocks" is the pass condition; any other
# figure is memory the library left allocated.
inuse=$(sed -n 's/.*in use at exit: \([0-9,]*\) bytes.*/\1/p' "$LOG" | tr -d ,)
if [ -z "$inuse" ]; then
	cat "$LOG"
	echo "run_cursorcache_exitclean.sh: FAIL (no valgrind heap summary)"
	exit 1
fi
if [ "$inuse" -ne 0 ]; then
	cat "$LOG"
	echo "run_cursorcache_exitclean.sh: FAIL ($inuse bytes in use at exit)"
	exit 1
fi
echo "run_cursorcache_exitclean.sh: PASS"
