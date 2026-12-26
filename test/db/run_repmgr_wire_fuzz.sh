#!/bin/sh
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_repmgr_wire_fuzz.sh -- malformed Replication Manager messages from a
# TCP client that is not a member of the group must not crash or stop the
# site.  See repmgr_wire_fuzz.c for the cases.
#
# Usage (from the build dir):  sh ../test/db/run_repmgr_wire_fuzz.sh
# Env: BUILD (default .), PORT (default 6230), TIMEOUT (default 300),
#      EACH=1 to start a fresh site for every case, so that one failing case
#      does not hide the ones after it.

set -e

_HERE=$(cd "$(dirname "$0")" && pwd)
. "$_HERE/runner_lib.sh"
rl_default_build
SRC=${SRC:-$_HERE/repmgr_wire_fuzz.c}
HOME_DIR=${HOME_DIR:-$BUILD/REPMGR_WIRE_FUZZ_TESTDIR}
PORT=${PORT:-6230}
TIMEOUT=${TIMEOUT:-300}

if ! grep -q '^#define HAVE_REPLICATION_THREADS 1' "$BUILD/db_config.h" 2>/dev/null; then
	echo "run_repmgr_wire_fuzz.sh: SKIP this build has no Replication Manager"
	exit 0
fi

rl_find_lib
rl_compile "$SRC" "$BUILD/repmgr_wire_fuzz"

rc=0
if [ -n "${EACH:-}" ]; then
	n=$(grep -c '^	{ "' "$SRC")
	i=0
	while [ "$i" -lt "$n" ]; do
		rl_fresh_home "$HOME_DIR"
		run_with_timeout "$TIMEOUT" "$BUILD/repmgr_wire_fuzz" \
		    "$HOME_DIR" "$((PORT + i))" "$i" || rc=1
		i=$((i + 1))
	done
else
	rl_fresh_home "$HOME_DIR"
	run_with_timeout "$TIMEOUT" "$BUILD/repmgr_wire_fuzz" \
	    "$HOME_DIR" "$PORT" || rc=1
fi

if [ "$rc" -ne 0 ]; then
	echo "run_repmgr_wire_fuzz.sh: FAIL"
	exit 1
fi
echo "run_repmgr_wire_fuzz.sh: PASS"
