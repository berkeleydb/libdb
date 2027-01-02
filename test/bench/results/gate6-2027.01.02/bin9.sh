#!/bin/bash
# Copyright (c) 2027 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# bin9.sh <reps>: curs_next with the sweep's own binaries (v27, rel; linked from the archive) and with the same objects linked as listed (v0, r0), interleaved.
cd /data1/s9 || exit 1; export AS_CACHE_GB=8; unset AS_SYNC; N="numactl --cpunodebind=0 --membind=0"; O=out/bin.tsv; : > $O; : > out/bifail.txt; A=(v27 rel v0 r0)
for r in $(seq 1 $1); do k=$(( (r - 1) % 4 )); B=("${A[@]:k}" "${A[@]:0:k}"); for c in "curs_next 8" "curs_next 4"; do set -- $c; for a in "${B[@]}"; do case $a in v*) s=v27 ;; *) s=rel ;; esac
	find h-c -mindepth 1 -delete; cp -a snap-$s/. h-c/; $N timeout 120 ./as-$a h-c run $1 2 $2 2>> out/err.log < /dev/null | sed "s/^/$a	$r	/" | cut -f1-3,5,6 >> $O; [ ${PIPESTATUS[0]} -eq 0 ] || echo "FAIL $a rep $r $c" >> out/bifail.txt; done; done; echo "rep $r done $(date -u +%T)"; done; echo BIN9 END
