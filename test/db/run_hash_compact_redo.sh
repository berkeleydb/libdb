#!/bin/sh -
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_hash_compact_redo.sh --
#	Build and run hash_compact_redo.c: a hash DB->compact with
#	DB_FREE_SPACE must work, redo of it, in recovery after a kill and in
#	the roll forward of a backup, must give the database that the compact
#	made, and undo of it the database from before.  Small records on small
#	pages, and four large records to a page.
#
#	Usage (from the build directory):  sh ../test/db/run_hash_compact_redo.sh
#	Env: BUILD (default .), TIMEOUT (default 300).

set -e

. "$(cd "$(dirname "$0")" && pwd)/runner_lib.sh"
rl_default_build
_HERE=$(cd "$(dirname "$0")" && pwd)
HOME_DIR=${HOME_DIR:-$BUILD/HASH_COMPACT_REDO_TESTDIR}
TIMEOUT=${TIMEOUT:-300}

rl_find_lib
rl_compile "$_HERE/hash_compact_redo.c" "$BUILD/hash_compact_redo"

fail=0
for size in "512 120" "4096 960"; do
	for c in close kill backup undo abort; do
		rl_fresh_home "$HOME_DIR"
		mkdir "$HOME_DIR/home" "$HOME_DIR/copy"
		copy=
		[ "$c" = backup ] && copy="$HOME_DIR/copy"
		# shellcheck disable=SC2086 # two arguments, and one or none
		if run_with_timeout "$TIMEOUT" "$BUILD/hash_compact_redo" \
		    "$HOME_DIR/home" "$c" $size $copy; then
			echo "  $size $c: ok"
		else
			echo "  $size $c: FAIL"
			fail=1
		fi
	done
done

if [ "$fail" -eq 0 ]; then
	echo "run_hash_compact_redo.sh: PASS"
else
	echo "run_hash_compact_redo.sh: FAIL"
fi
exit "$fail"
