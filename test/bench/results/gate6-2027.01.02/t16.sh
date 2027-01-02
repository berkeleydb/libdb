#!/bin/bash
# Copyright (c) 2027 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# t16.sh <reps>: curs_next at 16 threads.  v27, rel = the sweep's binaries; v0, r0, v2, r2 = the same objects in two other link orders;
# vx = the v27 binary on the database that rel loaded; rx = the other way round.
while pgrep -f '^bash bin9.sh' > /dev/null; do sleep 1; done
cd /data1/s9 || exit 1; export AS_CACHE_GB=8; unset AS_SYNC; N="numactl --cpunodebind=0 --membind=0"; O=out/t16.tsv; : > $O; : > out/t16fail.txt; A=(v27 rel v0 r0 v2 r2 vx rx)
for r in $(seq 1 $1); do k=$(( (r * 3) % 8 )); B=("${A[@]:k}" "${A[@]:0:k}"); for a in "${B[@]}"; do case $a in vx) b=v27 s=rel ;; rx) b=rel s=v27 ;; v*) b=$a s=v27 ;; *) b=$a s=rel ;; esac
	find h-c -mindepth 1 -delete; cp -a snap-$s/. h-c/; $N timeout 120 ./as-$b h-c run curs_next 2 16 2>> out/err.log < /dev/null | sed "s/^/$a	$r	/" | cut -f1-3,5,6 >> $O; [ ${PIPESTATUS[0]} -eq 0 ] || echo "FAIL $a rep $r" >> out/t16fail.txt; done; echo "rep $r done $(date -u +%T)"; done; echo T16 END
