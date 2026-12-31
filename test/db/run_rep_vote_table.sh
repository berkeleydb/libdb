#!/bin/sh
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_rep_vote_table.sh -- votes already counted in an election must survive
# the growth of the table that holds them.  See rep_vote_table.c.
#
# Usage (from the build dir):  sh ../test/db/run_rep_vote_table.sh

set -u

_HERE=$(cd "$(dirname "$0")" && pwd)
. "$_HERE/runner_lib.sh"
rl_default_build
HOME_DIR=${HOME_DIR:-$BUILD/REP_VOTE_TABLE_TESTDIR}

if ! grep -q '^#define HAVE_REPLICATION 1' "$BUILD/db_config.h" 2>/dev/null; then
	echo "run_rep_vote_table.sh: SKIP not a replication build"
	exit 0
fi

rl_find_lib
CFLAGS="${CFLAGS:-} -I$_HERE/../../src"
rl_compile "$_HERE/rep_vote_table.c" "$BUILD/rep_vote_table" || {
	echo "run_rep_vote_table.sh: FAIL (compile)"
	exit 1
}
rl_fresh_home "$HOME_DIR"

run_with_timeout 60 "$BUILD/rep_vote_table" "$HOME_DIR"
rc=$?
if [ "$rc" -eq 0 ]; then
	echo "run_rep_vote_table.sh: PASS"
else
	echo "run_rep_vote_table.sh: FAIL (exit $rc)"
	exit 1
fi
