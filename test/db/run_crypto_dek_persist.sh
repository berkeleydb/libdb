#!/bin/sh
#
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# run_crypto_dek_persist.sh -- data encrypted under a key file must survive
# recovery, DB_ENV->remove(), a DB_PRIVATE reopen and a backup.  See
# crypto_dek_persist.c.
#
# Usage (from the build dir):  sh ../test/db/run_crypto_dek_persist.sh
# Env: BUILD (default .), TIMEOUT (default 180).

set -e

_HERE=$(cd "$(dirname "$0")" && pwd)
. "$_HERE/runner_lib.sh"
rl_default_build
SRC=${SRC:-$_HERE/crypto_dek_persist.c}
HOME_DIR=${HOME_DIR:-$BUILD/CRYPTO_DEK_PERSIST_TESTDIR}
TIMEOUT=${TIMEOUT:-180}

if ! grep -q '^#define HAVE_CRYPTO 1' "$BUILD/db_config.h" 2>/dev/null; then
	echo "run_crypto_dek_persist.sh: SKIP this build has no cryptography"
	exit 0
fi

rl_find_lib
rl_compile "$SRC" "$BUILD/crypto_dek_persist"
rl_fresh_home "$HOME_DIR"

# Two 256-bit keys, readable by their owner only.
umask 077
head -c 32 /dev/urandom > "$HOME_DIR/key"
head -c 32 /dev/urandom > "$HOME_DIR/otherkey"
chmod 600 "$HOME_DIR/key" "$HOME_DIR/otherkey"

if run_with_timeout "$TIMEOUT" "$BUILD/crypto_dek_persist" \
    "$HOME_DIR/key" "$HOME_DIR/otherkey" "$HOME_DIR" \
    2> "$HOME_DIR/stderr.log"; then
	echo "run_crypto_dek_persist.sh: PASS"
else
	sed 's/^/    /' "$HOME_DIR/stderr.log" | head -12
	echo "run_crypto_dek_persist.sh: FAIL"
	exit 1
fi
