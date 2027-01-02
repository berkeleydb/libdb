#!/bin/sh -
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_rep_client_truncate.sh --
#	Build and run rep_client_truncate.c: a replication client that dies
#	right after it shortened, removed or renamed a database file must
#	recover every record.
#
#	Usage (from the build directory):
#		sh ../test/db/run_rep_client_truncate.sh
#	Env: BUILD (default .), TIMEOUT (default 120, for each kill point).

set -u

_HERE=$(cd "$(dirname "$0")" && pwd)
. "$_HERE/runner_lib.sh"
rl_default_build
HOME_DIR=${HOME_DIR:-$BUILD/REP_CLIENT_TRUNCATE_TESTDIR}
TIMEOUT=${TIMEOUT:-120}

if ! grep -q '^#define HAVE_REPLICATION 1' "$BUILD/db_config.h" 2>/dev/null; then
	echo "run_rep_client_truncate.sh: SKIP not a replication build"
	exit 0
fi

rl_find_lib
rl_compile "$_HERE/rep_client_truncate.c" "$BUILD/rep_client_truncate" || {
	echo "run_rep_client_truncate.sh: FAIL (compile)"
	exit 1
}

types="btree hash remove rename"
want=15
if grep -q '^#define HAVE_HEAP 1' "$BUILD/db_config.h"; then
	types="$types heap"
	want=16
fi

fail=0
ran=0
for type in $types; do
	for n in 1 2 3 4 5; do
		rl_fresh_home "$HOME_DIR"
		run_with_timeout "$TIMEOUT" \
		    "$BUILD/rep_client_truncate" "$HOME_DIR" "$type" "$n"
		rc=$?
		# 3: the client did not change files that often.
		[ "$rc" -eq 3 ] && continue
		ran=$((ran + 1))
		if [ "$rc" -ne 0 ]; then
			echo "  $type, change $n: FAIL (exit $rc)"
			fail=1
		fi
	done
done

if [ "$fail" -eq 0 ] && [ "$ran" -ge "$want" ]; then
	echo "run_rep_client_truncate.sh: PASS ($ran kill points)"
else
	echo "run_rep_client_truncate.sh: FAIL ($ran kill points)"
	exit 1
fi
