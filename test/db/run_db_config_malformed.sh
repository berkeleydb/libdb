#!/bin/sh
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_db_config_malformed.sh -- a malformed DB_CONFIG must make the
# environment open fail with a message.  It must not crash the process, and
# it must not apply a setting the file does not contain.
#
# Every process that opens an environment reads its DB_CONFIG, so a bad line
# there takes down each of them.  The cases:
#
#   noarg      a command that takes a string, with nothing after its name:
#              the scanner dereferenced a NULL pointer
#   blankarg   the same with only a blank after the name: an empty
#              directory name was installed
#   nolock     set_lk_partitions 0: the lock region divided by zero
#   longline   a comment line longer than the 256-byte line buffer, whose
#              tail reads "set_cachesize 0 123456789 1": the tail was read
#              as a line of its own and obeyed
#   nulline    the same long comment with a NUL byte near its start, which
#              hides its length from the string functions
#
# and a control that must open: a comment line of exactly 255 bytes, which
# fits, and a valid setting.
#
# Usage (from the build dir):  sh ../test/db/run_db_config_malformed.sh
# Env: BUILD (default .), TIMEOUT (default 60).

set -u

_HERE=$(cd "$(dirname "$0")" && pwd)
. "$_HERE/runner_lib.sh"
rl_default_build
HOME_DIR=${HOME_DIR:-$BUILD/DB_CONFIG_MALFORMED_TESTDIR}
TIMEOUT=${TIMEOUT:-60}
RECOVER="$BUILD/db_recover"
STAT="$BUILD/db_stat"
[ -x "$RECOVER" ] || { echo "FAIL: $RECOVER missing"; exit 1; }
[ -x "$STAT" ] || { echo "FAIL: $STAT missing"; exit 1; }

rl_fresh_home "$HOME_DIR"
cd "$HOME_DIR" || exit 1
mkdir noarg blankarg nolock longline nulline control

printf 'set_data_dir\n' > noarg/DB_CONFIG
printf 'set_data_dir \n' > blankarg/DB_CONFIG
printf 'set_lk_partitions 0\n' > nolock/DB_CONFIG
{
	printf '# '
	i=0; while [ $i -lt 253 ]; do printf 'x'; i=$((i + 1)); done
	printf 'set_cachesize 0 123456789 1\n'
} > longline/DB_CONFIG
{
	printf '# \000'
	i=0; while [ $i -lt 252 ]; do printf 'x'; i=$((i + 1)); done
	printf 'set_cachesize 0 123456789 1\n'
} > nulline/DB_CONFIG
{
	printf '# '
	i=0; while [ $i -lt 253 ]; do printf 'x'; i=$((i + 1)); done
	printf '\nset_cachesize 0 1048576 1\n'
} > control/DB_CONFIG

fail=0

# db_recover -e creates the environment and leaves it in place.
for c in noarg blankarg nolock longline nulline; do
	run_with_timeout "$TIMEOUT" "$RECOVER" -e -h "$c" > "$c.log" 2>&1
	rc=$?
	if [ "$rc" -ge 124 ]; then
		echo "  FAIL: $c crashed or hung the open (exit $rc)"; fail=1
	elif grep -q 'ERROR: AddressSanitizer' "$c.log"; then
		echo "  FAIL: $c: $(grep -m1 'ERROR: AddressSanitizer' "$c.log" | cut -c1-90)"
		fail=1
	elif [ "$rc" -eq 0 ]; then
		echo "  FAIL: $c was accepted: $("$STAT" -m -h "$c" 2>&1 |
		    grep -m1 'Total cache size' | cut -c1-50)"
		fail=1
	elif ! grep -q 'db_recover: ' "$c.log"; then
		echo "  FAIL: $c was refused without a message"; fail=1
	else
		echo "  ok: $c refused: $(grep -m1 'db_recover: ' "$c.log" | cut -c1-80)"
	fi
done

run_with_timeout "$TIMEOUT" "$RECOVER" -e -h control > control.log 2>&1
rc=$?
if [ "$rc" -ne 0 ]; then
	echo "  FAIL: the control did not open (exit $rc): $(head -1 control.log | cut -c1-80)"
	fail=1
else
	echo "  ok: control opened"
fi

if [ "$fail" -ne 0 ]; then
	echo "run_db_config_malformed.sh: FAIL"
	exit 1
fi
echo "run_db_config_malformed.sh: PASS"
