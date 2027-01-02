#!/bin/sh
#-
# Deterministic Simulation Testing (DST) for libdb.
#
# gc-powercut-gate.sh --
#	The gate for commits that wait for another thread's flush.
#
#	Phase 1 (must PASS): gc_powercut on a clean --enable-dst build.  Every
#	acknowledged commit survives each power cut, and every run has at least
#	MINWAIT commits that relied on another thread's flush.
#
#	Phase 2 (must CATCH): the same with planted bug 10 (NOWAIT, see
#	sim_inject.h) in the library: such a commit succeeds without waiting.
#	The gc-durability and gc-adversarial gates plant bug 1, which skips the
#	fsync and is caught without any waiter, so they say little about these
#	commits.
#
#	Usage:  gc-powercut-gate.sh [builddir-prefix]
#	Run from anywhere; needs a configure-capable tree at ../.. from here.
set -u

ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
PREFIX="${1:-${TMPDIR:-/tmp}/gc-powercut-gate.$$}"
TIMEOUT="${SIM_TIMEOUT:-120}"
MINWAIT="${MINWAIT:-500}"
ROUNDS=4
SEEDS="1 2 3 4 5 6"
THREADS="8 24"

CONF="--enable-dst --disable-java --disable-sql --disable-static
      --disable-cxx --disable-tcl"

build() {	# build <dir> [configure arguments]
	bdir=$1; shift
	mkdir -p "$bdir" || return 1
	# shellcheck disable=SC2086
	( cd "$bdir" && \
	  { [ -f Makefile ] || \
	    "$ROOT/dist/configure" $CONF "$@" >configure.log 2>&1; } && \
	  make -j"$(getconf _NPROCESSORS_ONLN)" >build.log 2>&1 && \
	  make gc_powercut >>build.log 2>&1 ) || {
		echo "BUILD FAILED in $bdir (see $bdir/*.log)"; return 1; }
}

# The exit status is 0 both when a clean build survives and when a planted bug
# is caught, so look for the verdict too.  Without that, phase 2 would pass if
# the bug never reached the library.
sweep() {	# sweep <dir> <verdict> ; sets good and bad
	good=0; bad=0
	for seed in $SEEDS; do for threads in $THREADS; do
		if ( cd "$1" && timeout "$TIMEOUT" ./gc_powercut \
		    "$seed" "$threads" "$ROUNDS" "$MINWAIT" ) >"$1/run.out" 2>&1 &&
		    grep -q "^gc_powercut: $2 " "$1/run.out"
		then
			good=$((good + 1))
			tail -2 "$1/run.out" | sed 's/^/  /'
		else
			echo "  seed $seed, $threads threads: no \"$2\" verdict"
			bad=$((bad + 1))
			tail -6 "$1/run.out" | sed 's/^/    /'
		fi
	done; done
}

echo "=== PHASE 1: clean build, every acknowledged commit must survive ==="
build "$PREFIX/clean" || exit 1
sweep "$PREFIX/clean" PASS
pass=$good; fail=$bad
echo "PHASE1: pass=$pass fail=$fail"

# The define has to reach the library, so it goes in CPPFLAGS at configure time.
echo "=== PHASE 2: planted bug 10 (NOWAIT), every run must catch it ==="
build "$PREFIX/nowait" CPPFLAGS="-DDB_DST_INJECT_BUG=10" || exit 1
sweep "$PREFIX/nowait" "CAUGHT NOWAIT"
echo "PHASE2: caught=$good missed=$bad"

if [ "$fail" -eq 0 ] && [ "$bad" -eq 0 ]; then
	echo "gc-powercut-gate: PASS ($pass clean runs, planted bug caught $good times)"
	exit 0
fi
echo "gc-powercut-gate: FAIL (phase 1 fail=$fail, phase 2 missed=$bad)"
exit 1
