#!/bin/sh
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_inmem_recover.sh -- crash recovery must replay the creation of a named
# in-memory database.  See inmem_recover.c.
#
# Usage (from the build dir):  sh ../test/db/run_inmem_recover.sh
# Env: BUILD (default .), TIMEOUT (default 120).

set -e

_HERE=$(cd "$(dirname "$0")" && pwd)
. "$_HERE/runner_lib.sh"
rl_default_build
SRC=${SRC:-$_HERE/inmem_recover.c}
HOME_DIR=${HOME_DIR:-$BUILD/INMEM_RECOVER_TESTDIR}
TIMEOUT=${TIMEOUT:-120}

rl_find_lib
rl_compile "$SRC" "$BUILD/inmem_recover"
rl_fresh_home "$HOME_DIR"
mkdir -p "$HOME_DIR/committed" "$HOME_DIR/uncommitted"

if run_with_timeout "$TIMEOUT" "$BUILD/inmem_recover" \
    "$HOME_DIR/committed" "$HOME_DIR/uncommitted"; then
	echo "run_inmem_recover.sh: PASS"
else
	echo "run_inmem_recover.sh: FAIL"
	exit 1
fi
