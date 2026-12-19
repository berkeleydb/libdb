#!/bin/sh -
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_hash_offdup_undo.sh --
#	Build and run hash_offdup_undo.c: aborting (or recovering) the
#	conversion of a small on-page hash datum to an off-page duplicate set
#	must restore the page exactly (GitHub issue #282).
#
#	Usage (from the build directory):  sh ../test/db/run_hash_offdup_undo.sh
#	Env: BUILD (default .), TIMEOUT (default 300).

set -e

BUILD=${BUILD:-.}
[ -d "$BUILD" ] && BUILD=$(cd "$BUILD" && pwd)
_HERE=$(cd "$(dirname "$0")" && pwd)
SRC=${SRC:-$_HERE/hash_offdup_undo.c}
HOME_DIR=${HOME_DIR:-$BUILD/HASH_OFFDUP_UNDO_TESTDIR}
TIMEOUT=${TIMEOUT:-300}

# The same library search, link line and fresh home as the other runners on
# this line (runner_lib.sh is not on the LTS branch).
LIB=""
LIBRPATH=""
for cand in "$BUILD"/libdb.a "$BUILD"/.libs/libdb-*.a; do
	if [ -f "$cand" ]; then LIB="$cand"; break; fi
done
if [ -z "$LIB" ]; then
	for cand in "$BUILD"/.libs/libdb-*.so "$BUILD"/.libs/libdb-*.dylib; do
		if [ -f "$cand" ]; then LIB="$cand"; break; fi
	done
	[ -n "$LIB" ] && LIBRPATH="-Wl,-rpath,$(cd "$BUILD/.libs" && pwd)"
fi
[ -n "$LIB" ] || { echo "FAIL: no libdb library (static or shared) found under $BUILD"; exit 1; }
EXTRALIBS=""
for l in $(pkg-config --libs liburing 2>/dev/null); do EXTRALIBS="$EXTRALIBS $l"; done

echo "Compiling hash_offdup_undo against $LIB"
"${CC:-cc}" -g -O1 ${CFLAGS:-} -I"$BUILD" "$SRC" "$LIB" \
    -lpthread $LIBRPATH $EXTRALIBS -o "$BUILD/hash_offdup_undo"

[ -d "$HOME_DIR" ] && find "$HOME_DIR" -mindepth 1 -delete 2>/dev/null
mkdir -p "$HOME_DIR"

if command -v timeout >/dev/null 2>&1; then
	TIMEOUT_CMD="timeout"
elif command -v gtimeout >/dev/null 2>&1; then
	TIMEOUT_CMD="gtimeout"
else
	TIMEOUT_CMD=""
fi
run_with_timeout() {
	if [ -n "$TIMEOUT_CMD" ]; then "$TIMEOUT_CMD" "$@";
	else shift; "$@"; fi
}

echo "Running hash_offdup_undo (timeout ${TIMEOUT}s)"
if run_with_timeout "$TIMEOUT" "$BUILD/hash_offdup_undo" "$HOME_DIR"; then
	echo "run_hash_offdup_undo.sh: PASS"
	exit 0
else
	rc=$?
	echo "run_hash_offdup_undo.sh: FAIL (rc=$rc)"
	exit $rc
fi
