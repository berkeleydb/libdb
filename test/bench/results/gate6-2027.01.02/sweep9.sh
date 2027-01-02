#!/bin/bash
# Copyright (c) 2027 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# sweep9.sh: gate 6 for 2027.01.02.  v27 (v2027.01.01), rel (release/2027.01.02, 7f0f50e18), aa (v27 again).  PART of PARTS, T = thread counts.
# As sweep8.sh: operations that add records start every thread count from the loaded database.
exec > ~/sweep9.log 2>&1
W=/data1/s9; OUT=$W/out; mkdir -p $OUT && cd $W || exit 1; export AS_CACHE_GB=8; unset AS_SYNC
[ -d src ] || git clone -q https://github.com/berkeleydb/libdb.git src || exit 1; git -C src fetch -q origin release/2027.01.02 || exit 1
mk() { [ -d $1 ] || git -C src worktree add -q --detach $W/$1 $2 || exit 1; cd $W/$1 && git log --oneline -1 && mkdir -p b && cd b || exit 1
	../dist/configure CFLAGS="-O2 -g" > cfg.log 2>&1; make -j32 libdb.a > mk.log 2>&1 || { echo "$1 build failed"; exit 1; }
	cc -O2 -g -I. ~/api_scale.c libdb.a $(sed -n 's/^LIBS[	 ]*=[	 ]*//p' Makefile) -lpthread -o $W/as-$1 || exit 1; cd $W
	mkdir -p h-$1 snap-$1; find h-$1 snap-$1 -mindepth 1 -delete; $N ./as-$1 h-$1 load || exit 1; cp -a h-$1/. snap-$1/; }
N="numactl --cpunodebind=0 --membind=0"; mk v27 v2027.01.01; mk rel 7f0f50e18
OPS=$(./as-rel x list | tr -s ' ,\t\n' '\n' | grep . | awk -v p=$PART -v n=$PARTS 'NR%n==p'); echo "ops: $(echo $OPS)"
one() { find h-$n -mindepth 1 -delete; cp -a snap-$n/. h-$n/
	$N timeout 120 ./as-$n h-$n run $op 2 $1 2>> $OUT/err.log | sed "s/^/$a	$r	/" | cut -f1-3,5,6 >> $OUT/full.tsv; [ ${PIPESTATUS[0]} -eq 0 ] || echo "FAIL $a rep $r $op $1" >> $OUT/fail.txt; }
: > $OUT/full.tsv; : > $OUT/fail.txt
for r in 1 2 3; do set -- v27 rel aa; for i in $(seq 1 $((r - 1))); do set -- "${@:2}" "$1"; done
	for op in $OPS; do for a in "$@"; do n=$a; [ $a = aa ] && n=v27
		case $op in hins|ins_tail|ins_rand|ins_own|rappend|qappend|heapapp) for t in $(echo $T | tr , ' '); do one $t; done ;; *) one $T ;; esac; done; done
	echo "rep $r done $(date -u +%T)"; done
echo SWEEP9 END
