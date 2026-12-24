#!/bin/bash
# Copyright (c) 2026 libdb contributors.  All rights reserved.
# SPDX-License-Identifier: Sleepycat
# a64ab.sh <reps>: on the c7gd.metal gate 6 host, batch_bench indiv at 64 and 96 threads for prev (v2026.12.21), cand
# (34995f477) and one (cand + fput reads ref once), interleaved with the order rotated each rep.
# Appends /data/out/a64ab.tsv.
set -u
N=$1; f=/data/out/a64ab.tsv
[ -f $f ] || echo -e "arm\trep\tthreads\tkeys_per_s" > $f
fresh() { mkdir -p "$1"; find "$1" -mindepth 1 -delete; }
if [ ! -x /data/one/b/batch_bench ]; then
	git init -q /data/one && git -C /data/one fetch -q ~/one.bundle refs/heads/one && git -C /data/one checkout -q FETCH_HEAD
	mkdir -p /data/one/b && cd /data/one/b && ../dist/configure --enable-test --enable-tcl --with-tcl=/usr/lib/tcl8.6 \
	    CFLAGS="-O2 -g" > cfg.log 2>&1 && make -j"$(nproc)" libdb.a > mk.log 2>&1 || { echo "one build FAIL"; exit 1; }
	cc -O2 -g -I. /data/cand/test/bench/batch_bench.c libdb.a $(sed -n 's/^LIBS[	 ]*=[	 ]*//p' Makefile) -lpthread -lm \
	    -o batch_bench || exit 1
fi
A=(prev cand one)
for r in $(seq 1 $N); do
	for i in 0 1 2; do
		a=${A[$(( (i + r) % 3 ))]}
		h=/data/run/ab_$a; fresh $h
		BATCH_HOME=$h /data/$a/b/batch_bench indiv 1000000 1 10 64 96 2>>/data/out/a64ab.err |
		    grep '^RESULT' | sed -E "s/.*thr=([0-9]+).*keys_per_sec=([0-9]+).*/$a\t$r\t\1\t\2/" >> $f
	done
done
touch /data/out/a64ab.done
