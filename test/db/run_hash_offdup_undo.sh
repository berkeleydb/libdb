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

. "$(cd "$(dirname "$0")" && pwd)/runner_lib.sh"
rl_default_build
_HERE=$(cd "$(dirname "$0")" && pwd)
SRC=${SRC:-$_HERE/hash_offdup_undo.c}
HOME_DIR=${HOME_DIR:-$BUILD/HASH_OFFDUP_UNDO_TESTDIR}
TIMEOUT=${TIMEOUT:-300}

rl_find_lib
rl_compile "$SRC" "$BUILD/hash_offdup_undo"
rl_fresh_home "$HOME_DIR"

echo "Running hash_offdup_undo (timeout ${TIMEOUT}s)"
if run_with_timeout "$TIMEOUT" "$BUILD/hash_offdup_undo" "$HOME_DIR"; then
	echo "run_hash_offdup_undo.sh: PASS"
	exit 0
else
	rc=$?
	echo "run_hash_offdup_undo.sh: FAIL (rc=$rc)"
	exit $rc
fi
