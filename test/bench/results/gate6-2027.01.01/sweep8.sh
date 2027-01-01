#!/bin/bash
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# sweep8.sh: release gate on candidate 8, one part of the operations per host (PART of PARTS).  Arms as in fullsweep.sh.
# Operations that add records start every thread count from the loaded database, so both arms start with the same
# number of records; the others run all thread counts in one process.
exec > ~/sweep8.log 2>&1
for p in $(pgrep -x bash); do tr '\0' ' ' < /proc/$p/cmdline | grep -qE '^bash (attr2|heapsl|lim|tune2|txe4|hinsx[0-9]*)\.sh' && kill $p; done; sleep 1; pkill as-; sleep 1
W=/data1/s8; OUT=$W/out; mkdir -p $OUT && cd $W || exit 1; export AS_CACHE_GB=8; unset AS_SYNC
[ -d src/.git ] || git init -q src; for b in ch cand8; do git -C src fetch -q ~/$b.bundle "refs/heads/*:refs/remotes/$b/*" || exit 1; done
mk() { [ -d $1 ] || git -C src worktree add -q --detach $W/$1 $2 || exit 1; cd $W/$1 && git log --oneline -1 && mkdir -p b && cd b || exit 1
	../dist/configure CFLAGS="-O2 -g" > cfg.log 2>&1; make -j32 libdb.a > mk.log 2>&1 || { echo "$1 build failed"; exit 1; }
	cc -O2 -g -I. ~/api_scale.c libdb.a $(sed -n 's/^LIBS[	 ]*=[	 ]*//p' Makefile) -lpthread -o $W/as-$1 || exit 1; cd $W
	mkdir -p h-$1 snap-$1; find h-$1 snap-$1 -mindepth 1 -delete; $N ./as-$1 h-$1 load || exit 1; cp -a h-$1/. snap-$1/; }
N="numactl --cpunodebind=0 --membind=0"; mk v26 ch/chbase; mk int cand8/wip/scale-int
OPS=$(./as-int x list | tr -s ' ,\t\n' '\n' | grep . | awk -v p=$PART -v n=$PARTS 'NR%n==p'); echo "ops: $(echo $OPS)"
one() { find h-$n -mindepth 1 -delete; cp -a snap-$n/. h-$n/
	$N timeout 120 ./as-$n h-$n run $op 2 $1 2>> $OUT/err.log | sed "s/^/$a	$r	/" | cut -f1-3,5,6 >> $OUT/full.tsv; [ ${PIPESTATUS[0]} -eq 0 ] || echo "FAIL $a rep $r $op $1" >> $OUT/fail.txt; }
: > $OUT/full.tsv; : > $OUT/fail.txt
for r in 1 2 3; do set -- v26 int aa; for i in $(seq 1 $((r - 1))); do set -- "${@:2}" "$1"; done
	for op in $OPS; do for a in "$@"; do n=$a; [ $a = aa ] && n=v26
		case $op in hins|ins_tail|ins_rand|ins_own|rappend|qappend|heapapp) for t in $(echo $T | tr , ' '); do one $t; done ;; *) one $T ;; esac; done; done
	echo "rep $r done $(date -u +%T)"; done
echo SWEEP8 END
