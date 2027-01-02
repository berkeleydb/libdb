#!/bin/bash
# Copyright (c) 2027 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# focus9.sh <reps> <rounds of recheck9 to wait for>: the doubtful cells in ~/focus.txt, more repetitions, same arms and start state as recheck9.sh.
while [ "$(grep -c '^rep' ~/recheck9.log)" -lt $2 ]; do sleep 2; done; pkill -f '^bash recheck9.sh'; sleep 1; pkill as-; sleep 2
cd /data1/s9 || exit 1; export AS_CACHE_GB=8; unset AS_SYNC; N="numactl --cpunodebind=0 --membind=0"; O=out/focus.tsv; : > $O; : > out/fofail.txt
for r in $(seq 1 $1); do set -- "$1" "$2"; A=(v27 rel aa); k=$(( (r - 1) % 3 )); A=("${A[@]:k}" "${A[@]:0:k}")
	while read -r op t; do for a in "${A[@]}"; do n=$a; [ $a = aa ] && n=v27; find h-$n -mindepth 1 -delete; cp -a snap-$n/. h-$n/
		$N timeout 120 ./as-$n h-$n run $op 2 $t 2>> out/err.log < /dev/null | sed "s/^/$a	$r	/" | cut -f1-3,5,6 >> $O; [ ${PIPESTATUS[0]} -eq 0 ] || echo "FAIL $a rep $r $op $t" >> out/fofail.txt; done; done < ~/focus.txt
	echo "rep $r done $(date -u +%T)"; done; echo FOCUS9 END
