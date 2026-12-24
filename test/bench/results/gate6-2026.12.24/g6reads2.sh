#!/bin/bash
# Copyright (c) 2026 libdb contributors.  All rights reserved.
# SPDX-License-Identifier: Sleepycat
# g6reads2.sh <reps>: extra interleaved batch_bench indiv reps at 4, 64 and 96 threads, prev vs cand,
# to estimate how often each arm lands in the slow (latch-storm) mode.  Appends /data/out/g6-reads2.tsv.
set -u
N=$1; f=/data/out/g6-reads2.tsv
[ -f $f ] || echo -e "arm\trep\tthreads\tkeys_per_s" > $f
fresh() { mkdir -p "$1"; find "$1" -mindepth 1 -delete; }
for r in $(seq 1 $N); do
	if [ $((r % 2)) = 0 ]; then arms="prev cand"; else arms="cand prev"; fi
	for a in $arms; do
		h=/data/run/rd2_$a; fresh $h
		BATCH_HOME=$h /data/$a/b/batch_bench indiv 1000000 1 10 4 64 96 2>>/data/out/g6-reads2.err |
		    grep '^RESULT' | sed -E "s/.*thr=([0-9]+).*keys_per_sec=([0-9]+).*/$a\t$r\t\1\t\2/" >> $f
	done
done
touch /data/out/g6-reads2.done
