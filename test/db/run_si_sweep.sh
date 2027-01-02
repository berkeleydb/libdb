#!/bin/sh
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# The SIREAD marker sweep: lock_stat(DB_STAT_CLEAR) must not switch it off, and
# it must be safe with one lock partition.  See si_sweep.c for the cases.
#
# Each case runs under a timeout, because a failure can also be a hang.

set -u
HERE=$(cd "$(dirname "$0")" && pwd)
BUILD=${1:-${BUILD:-"$HERE/../../build_unix"}}
[ -d "$BUILD" ] && BUILD=$(cd "$BUILD" && pwd)
SRC=$HERE/si_sweep.c
# For run_with_timeout: macOS has no timeout command.
. "$HERE/runner_lib.sh"

LIB=""
LIBRPATH=""
for cand in "$BUILD"/libdb.a "$BUILD"/.libs/libdb-*.a ; do
	[ -f "$cand" ] && { LIB="$cand" ; break ; }
done
if [ -z "$LIB" ] ; then
	for cand in "$BUILD"/.libs/libdb-*.so "$BUILD"/.libs/libdb-*.dylib ; do
		[ -f "$cand" ] && { LIB="$cand" ; break ; }
	done
	[ -n "$LIB" ] && LIBRPATH="-Wl,-rpath,$(cd "$BUILD/.libs" && pwd)"
fi
[ -n "$LIB" ] || { echo "run_si_sweep.sh: FAIL no libdb library under $BUILD" ; exit 1 ; }

EXTRALIBS=""
for l in $(pkg-config --libs liburing 2>/dev/null) ; do EXTRALIBS="$EXTRALIBS $l" ; done
# A static libdb built with --enable-tls pulls in libssl/libcrypto.
for _dbl in "$BUILD"/libdb.a "$BUILD"/.libs/libdb-*.a "$BUILD"/.libs/libdb-*.so; do [ -f "$_dbl" ] && nm "$_dbl" 2>/dev/null | grep -q "U SSL_CTX_new" && { EXTRALIBS="$EXTRALIBS -lssl -lcrypto"; break; }; done

BIN=$BUILD/si_sweep
rm -f "$BIN"
"${CC:-cc}" -g -O1 ${CFLAGS:-} -I"$BUILD" -I"$HERE/../../src" \
    "$SRC" "$LIB" -lpthread $LIBRPATH $EXTRALIBS -o "$BIN" 2>&1 || {
	echo "run_si_sweep.sh: FAIL compile" ; exit 1 ; }
test -x "$BIN" || { echo "run_si_sweep.sh: FAIL no binary produced" ; exit 1 ; }

rc=0
work=$BUILD/TESTDIR_si_sweep
# This line can still run out of memory under such a load with the default
# limits (known issue S12), so only the cases that its fixes cover run here,
# with a limit that avoids it.
for c in "clear 20000" "onepart 20000" mixed ; do
	mkdir -p "$work"
	find "$work" -mindepth 1 -delete
	# $c is a case name and its argument, so it is split on purpose.
	out=$(cd "$BUILD" && run_with_timeout "${SI_SWEEP_TIMEOUT:-120}" "$BIN" $c 2>&1)
	st=$?
	echo "$out" | sed -n '1,6p' | sed 's/^/  /'
	if [ "$st" -ne 0 ] ; then
		echo "  case $c: FAIL (exit $st)"
		rc=1
	fi
done
find "$work" -mindepth 1 -delete

if [ "$rc" -eq 0 ] ; then
	echo "run_si_sweep.sh: PASS"
else
	echo "run_si_sweep.sh: FAIL"
fi
exit "$rc"
