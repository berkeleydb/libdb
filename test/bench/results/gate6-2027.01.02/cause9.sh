#!/bin/bash
# Copyright (c) 2027 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# cause9.sh <reps>: are the two slow ARM cells the code, its placement, or the loaded database?
# Arms: v0..v3 and r0..r3 = v2027.01.01 and 2027.01.02 with the library objects linked in 4 orders (0 = as archived), each on its own database;
# vx = v2027.01.01 on the database that 2027.01.02 loaded; rx = the other way round.
pkill -f '^bash focus9b.sh'; sleep 1; pkill as-; sleep 2; cd /data1/s9 || exit 1; export AS_CACHE_GB=8; unset AS_SYNC; N="numactl --cpunodebind=0 --membind=0"; O=out/cause.tsv
for n in v27 rel; do p=${n:0:1}; mkdir -p ob-$n; (cd ob-$n && [ -n "$(ls)" ] || ar x ../$n/b/libdb.a); L=$(sed -n 's/^LIBS[	 ]*=[	 ]*//p' $n/b/Makefile)
	for k in 0 1 2 3; do if [ $k = 0 ]; then F=$(ar t $n/b/libdb.a | sed "s|^|ob-$n/|"); else F=$(ar t $n/b/libdb.a | sort | shuf --random-source=<(yes "seed$k") | sed "s|^|ob-$n/|"); fi
	cc -O2 -g -I$n/b ~/api_scale.c $F $L -lpthread -o as-$p$k || { echo "link $p$k FAILED"; exit 1; }; done; done; echo "built $(ls as-[vr][0-3] | wc -l)"
: > $O; : > out/cafail.txt; A=(v0 r0 v1 r1 v2 r2 v3 r3 vx rx)
for r in $(seq 1 $1); do k=$(( (r * 3) % 10 )); B=("${A[@]:k}" "${A[@]:0:k}")
	for c in "curs_next 8" "curs_next 4" "put_ckp 32"; do set -- $c; for a in "${B[@]}"; do case $a in vx) b=v0 s=rel ;; rx) b=r0 s=v27 ;; v*) b=$a s=v27 ;; *) b=$a s=rel ;; esac
		mkdir -p h-c; find h-c -mindepth 1 -delete; cp -a snap-$s/. h-c/
		$N timeout 120 ./as-$b h-c run $1 2 $2 2>> out/err.log < /dev/null | sed "s/^/$a	$r	/" | cut -f1-3,5,6 >> $O; [ ${PIPESTATUS[0]} -eq 0 ] || echo "FAIL $a rep $r $c" >> out/cafail.txt; done; done; echo "rep $r done $(date -u +%T)"; done; echo CAUSE9 END
