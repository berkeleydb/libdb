#!/bin/bash
# Copyright (c) 2027 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# recheck9.sh <reps>: re-run the cells listed in ~/cells.txt ("op threads"), every run from the loaded database.  Arms as in sweep9.sh, order rotated.
cd /data1/s9 || exit 1; while ! grep -q "SWEEP9 END" ~/sweep9.log; do sleep 3; done
export AS_CACHE_GB=8; unset AS_SYNC; N="numactl --cpunodebind=0 --membind=0"; O=out/recheck.tsv; : > $O; : > out/refail.txt
for r in $(seq 1 $1); do set -- v27 rel aa; for i in $(seq 1 $(( (r - 1) % 3 ))); do set -- "${@:2}" "$1"; done
	while read -r op t; do for a in "$@"; do n=$a; [ $a = aa ] && n=v27; find h-$n -mindepth 1 -delete; cp -a snap-$n/. h-$n/
		$N timeout 120 ./as-$n h-$n run $op 2 $t 2>> out/err.log < /dev/null | sed "s/^/$a	$r	/" | cut -f1-3,5,6 >> $O; [ ${PIPESTATUS[0]} -eq 0 ] || echo "FAIL $a rep $r $op $t" >> out/refail.txt; done; done < ~/cells.txt
	echo "rep $r done $(date -u +%T)"; done; echo RECHECK9 END
