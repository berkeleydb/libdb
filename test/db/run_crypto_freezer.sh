#!/bin/sh
# test/db/run_crypto_freezer.sh -- the freezer files of an encrypted
# multiversion environment must not hold pages in the clear.
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# Under cache pressure a multiversion environment moves old page versions out
# of the cache into HOME/__db.freezer.* files and reads them back when a
# reader needs them.  The cache holds decrypted pages, and the freezer wrote
# them as they were: in an encrypted environment the freezer files held record
# bytes in the clear, and a page changed in a freezer file was handed to the
# reader unchecked.
#
# Each case keeps a snapshot open while every record is rewritten twice in a
# 256KB cache, then searches the freezer files for a marker that every record
# starts with, and reads all records back through the snapshot:
#
#   control-plain-*   unencrypted: the marker is expected, the snapshot reads
#                     its first generation
#   crypto-*          encrypted: no marker in any freezer file, same reads
#   crypto-tamper     one byte of every frozen page changed on disk: the
#                     snapshot must get an error and no changed record
#   crypto-2proc      one process freezes and exits, a second one joins the
#                     environment and reads the newest versions back
#   plain-2proc       the same, unencrypted
#   *-swap            the database in the other byte order: its pages are
#                     byte-swapped as well on the way out and in
#   *-threads         four threads read in snapshots of their own while the
#                     records are rewritten, so that several threads freeze
#                     and thaw buffers of one hash bucket at once
#   crypto-oldfreeze  (only with OLD_BUILD set to a build of an earlier
#                     release) the earlier release freezes and exits, this
#                     build joins the environment and reads the records back

set -u

_HERE=$(cd "$(dirname "$0")" && pwd)
. "$_HERE/runner_lib.sh"
rl_default_build
HOME_DIR=${HOME_DIR:-$BUILD/CRYPTO_FREEZER_TESTDIR}
TIMEOUT=${TIMEOUT:-60}
HELPER="$BUILD/crypto_freezer"
OUT="$BUILD/crypto_freezer.out"

rl_find_lib
rl_compile "$_HERE/crypto_freezer.c" "$HELPER" || {
	echo "run_crypto_freezer.sh: FAIL"; exit 1; }

fail=0

# helper <case> <helper arguments>: leaves the helper's line in $facts, or
# fails the case and returns 1.
helper() {
	_case=$1; shift
	run_with_timeout "$TIMEOUT" "$HELPER" "$HOME_DIR" "$@" > "$OUT" 2>&1
	rc=$?
	facts=$(grep '^frozen=' "$OUT")
	# A failed MAC panics the environment, and a diagnostic build aborts
	# in a panic: for changed freezer files that is a refusal too.
	if [ "$rc" -eq 134 ] && [ "${3:-}" = tamper ] &&
	    grep -q 'BDB0684' "$OUT"; then
		facts="frozen=? thawed=? files=? hits=? wrong=0 panic=1 snap_ok=0"
		return 0
	elif grep -q 'BDB1539' "$OUT"; then
		# OLD_BUILD was configured otherwise than this build.
		echo "  skip: $_case: the regions are another build's"
		return 1
	elif [ "$rc" -ge 124 ]; then
		echo "  FAIL: $_case crashed or hung (exit $rc)"
	elif grep -q 'ERROR: AddressSanitizer' "$OUT"; then
		echo "  FAIL: $_case: $(grep -m1 'ERROR: AddressSanitizer' \
		    "$OUT" | cut -c1-90)"
	elif [ "$rc" -ne 0 ] || [ -z "$facts" ]; then
		echo "  FAIL: $_case: helper failed (exit $rc): $(head -1 \
		    "$OUT" | cut -c1-90)"
	else
		return 0
	fi
	fail=1
	return 1
}

# freezer <case> crypto|plain btree|heap [tamper|threads|swap]
freezer() {
	rl_fresh_home "$HOME_DIR"
	helper "$@" || return
	case "$2,${4:-},$facts" in
	*,tamper,*" files=0 "*)
		echo "  FAIL: $1 found no freezer file ($facts)"; fail=1;;
	*,tamper,*" wrong=0 "*" snap_ok=0")
		echo "  ok: $1 changed pages refused ($facts)";;
	*,tamper,*)
		echo "  FAIL: $1 changed pages were read ($facts)"; fail=1;;
	*" snap_ok=0")
		echo "  FAIL: $1 snapshot read wrong data ($facts)"; fail=1;;
	*"frozen=0 "*|*" thawed=0 "*)
		echo "  FAIL: $1 froze or thawed nothing ($facts)"; fail=1;;
	plain,*|crypto,*" hits=0 "*)
		echo "  ok: $1 ($facts)";;
	*)
		echo "  FAIL: $1 freezer files hold plaintext ($facts)"
		fail=1;;
	esac
}

# twoproc <case> crypto|plain: freeze in one process, thaw in the next.
twoproc() {
	rl_fresh_home "$HOME_DIR"
	helper "$1" "$2" btree freeze || return
	case "$facts" in
	"frozen=0 "*|*" files=0 "*)
		echo "  FAIL: $1 froze nothing ($facts)"; fail=1; return;;
	esac
	helper "$1" "$2" btree thaw || return
	case "$facts" in
	*" thawed=0 "*)
		echo "  FAIL: $1 second process thawed nothing ($facts)"
		fail=1;;
	*" panic=0 snap_ok=1")
		echo "  ok: $1 second process read every record ($facts)";;
	*)
		echo "  FAIL: $1 second process read wrong data ($facts)"
		fail=1;;
	esac
}

freezer control-plain plain btree
freezer control-plain-heap plain heap
freezer crypto-btree crypto btree
freezer crypto-heap crypto heap
freezer crypto-tamper crypto btree tamper
twoproc plain-2proc plain
twoproc crypto-2proc crypto
freezer plain-swap plain btree swap
freezer crypto-swap crypto btree swap
freezer plain-threads plain btree threads
freezer crypto-threads crypto btree threads

# An environment whose cache holds buffers frozen by an earlier release.
if [ -n "${OLD_BUILD:-}" ]; then
	NEW_HELPER=$HELPER
	( BUILD=$OLD_BUILD; rl_find_lib
	    rl_compile "$_HERE/crypto_freezer.c" "$NEW_HELPER.old" ) || {
		echo "run_crypto_freezer.sh: FAIL"; exit 1; }
	rl_fresh_home "$HOME_DIR"
	HELPER=$NEW_HELPER.old
	helper crypto-oldfreeze crypto btree freeze
	old=$?
	HELPER=$NEW_HELPER
	if [ "$old" -eq 0 ] && helper crypto-oldfreeze crypto btree thaw; then
		case "$facts" in
		*" thawed=0 "*)
			echo "  FAIL: crypto-oldfreeze thawed nothing ($facts)"
			fail=1;;
		*" panic=0 snap_ok=1")
			echo "  ok: crypto-oldfreeze read every record ($facts)";;
		*)
			echo "  FAIL: crypto-oldfreeze read wrong data ($facts)"
			fail=1;;
		esac
	fi
fi

rl_fresh_home "$HOME_DIR"
if [ "$fail" -ne 0 ]; then
	echo "run_crypto_freezer.sh: FAIL"
	exit 1
fi
echo "run_crypto_freezer.sh: PASS"
