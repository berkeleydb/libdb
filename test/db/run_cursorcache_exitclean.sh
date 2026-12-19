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

# FreeBSD's libthr allocates a private object for every process-shared mutex
# and condition variable, and frees it only when the object is destroyed.
# libdb does not destroy region mutexes at close (another process may still
# use them), so those blocks are the threads library's, not libdb's.
SUPP="$BUILD/cursorcache_exitclean.supp"
cat > "$SUPP" <<'EOF_SUPP'
{
   libthr-pshared-mutex
   Memcheck:Leak
   match-leak-kinds: reachable
   fun:malloc
   obj:*/libthr.so*
   ...
   fun:pthread_mutex_init
}
{
   libthr-pshared-cond
   Memcheck:Leak
   match-leak-kinds: reachable
   fun:malloc
   obj:*/libthr.so*
   ...
   fun:pthread_cond_init
}
EOF_SUPP

LOG="$BUILD/cursorcache_exitclean.vg"
echo "Running cursorcache_exitclean under valgrind (timeout ${TIMEOUT}s)"
if ! run_with_timeout "$TIMEOUT" valgrind --leak-check=full \
    --show-leak-kinds=all --error-exitcode=99 --suppressions="$SUPP" \
    --log-file="$LOG" "$BUILD/cursorcache_exitclean" "$HOME_DIR"; then
	cat "$LOG"
	echo "run_cursorcache_exitclean.sh: FAIL (workload or valgrind error)"
	exit 1
fi

# The pass condition: nothing left allocated apart from what the suppressions
# name.  valgrind prints "All heap blocks were freed" when nothing is left at
# all; otherwise every leak category must be 0 (suppressed blocks are counted
# separately).
if grep -q "All heap blocks were freed" "$LOG"; then
	:
else
	left=0
	for k in "definitely lost" "indirectly lost" "possibly lost" \
	    "still reachable"; do
		n=$(sed -n "s/.*$k: \([0-9,]*\) bytes.*/\1/p" "$LOG" | tr -d ,)
		if [ -z "$n" ]; then
			cat "$LOG"
			echo "run_cursorcache_exitclean.sh: FAIL (no valgrind leak summary)"
			exit 1
		fi
		left=$((left + n))
	done
	if [ "$left" -ne 0 ]; then
		cat "$LOG"
		echo "run_cursorcache_exitclean.sh: FAIL ($left bytes left allocated at exit)"
		exit 1
	fi
fi
echo "run_cursorcache_exitclean.sh: PASS"
