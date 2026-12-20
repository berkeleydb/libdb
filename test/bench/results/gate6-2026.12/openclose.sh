#!/bin/bash
# Copyright (c) 2026 libdb contributors.  All rights reserved.
# SPDX-License-Identifier: Sleepycat
# openclose.sh: in-memory database open/close pairs (test_micro b_open -c 10000), each type in a
# fresh process, prev vs cand, 5 reps alternating.  Writes /data/out/openclose.tsv.
set -u
O=/data/out/openclose.tsv; d=/data/run/oc; mkdir -p $d
echo -e "arm\trep\ttype\tpairs_per_s" > $O
for r in 1 2 3 4 5; do
	if [ $((r % 2)) = 0 ]; then arms="prev cand"; else arms="cand prev"; fi
	for a in $arms; do
		for t in btree hash heap queue recno; do
			find $d -mindepth 1 -delete; printf "b_open -c 10000 -t $t\n" > $d/cfg
			(cd $d && LD_LIBRARY_PATH=/data/$a/b/.libs timeout 120 /data/$a/b/.libs/test_micro -d $d -i $d/cfg > /dev/null 2>&1)
			echo -e "$a\t$r\t$t\t$(tail -1 $d/1 2>/dev/null | cut -f2)" >> $O
		done
	done
done
touch /data/out/openclose.done
