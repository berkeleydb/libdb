#!/bin/bash
# Copyright (c) 2026 libdb contributors.  All rights reserved.
# SPDX-License-Identifier: Sleepycat
# g6b.sh: gate 6 cross-release benchmark, v2026.12.24 (prev) vs the next release candidate (cand), one
# metal host.  Arms interleaved with the order rotated each rep, 5 reps, medians and CV.
# Phases:
#   reads  batch_bench indiv (non-txn DB->get on a shared DB_THREAD btree), t = 1 4 16 32 64 96
#   kv     xrel_kv transactional btree C/A and hash C, t = 1 16 64
#   evict  xrel_evict_probe queue + btree, 4 MB cache (the R3 regression)
#   micro  test_micro run.std, 3 reps
# Expects /data/prev and /data/cand source trees.  Writes /data/out/g6-*.tsv.
set -u
OUT=/data/out; mkdir -p $OUT /data/run
REPS=${REPS:-5}
ARMS=(prev cand)
order() { local r=$1; if [ $((r % 2)) = 0 ]; then echo "prev cand"; else echo "cand prev"; fi; }
fresh() { mkdir -p "$1"; find "$1" -mindepth 1 -delete; }
libs() { sed -n 's/^LIBS[	 ]*=[	 ]*//p' /data/$1/b/Makefile; }

build() {
	for a in "${ARMS[@]}"; do
		b=/data/$a/b; mkdir -p $b; cd $b
		bopt=""
		[ -f libdb.a ] || { ../dist/configure $bopt --enable-test --enable-tcl --with-tcl=/usr/lib/tcl8.6 \
		    CFLAGS="-O2 -g" > cfg.log 2>&1 && make -j"$(nproc)" > mk.log 2>&1 || { echo "build $a FAIL"; exit 1; }; }
		for d in batch_bench xrel_kv xrel_evict_probe; do
			src=/data/cand/test/bench/$d.c
			cc -O2 -g -I. $src libdb.a $(libs $a) -lpthread -lm -o $d || { echo "cc $d $a FAIL"; exit 1; }
		done
		make test_micro > tm.log 2>&1 || echo "test_micro $a build failed (micro skipped for $a)"
	done
}

phase_reads() {
	local f=$OUT/g6-reads.tsv
	[ -f $f ] || echo -e "arm\trep\tthreads\tkeys_per_s" > $f
	for r in $(seq 1 $REPS); do
		for a in $(order $r); do
			h=/data/run/reads_$a; fresh $h
			BATCH_HOME=$h /data/$a/b/batch_bench indiv 1000000 1 10 1 4 16 32 64 96 \
			    2>>$OUT/g6-reads.err | grep '^RESULT' |
			    sed -E "s/.*thr=([0-9]+).*keys_per_sec=([0-9]+).*/$a\t$r\t\1\t\2/" >> $f
		done
	done
	touch $OUT/g6-reads.done
}

phase_kv() {
	local f=$OUT/g6-kv.tsv
	[ -f $f ] || echo -e "arm\trep\trow" > $f
	for am in btree hash recno; do
		for wl in C A I; do
			[ $am = hash ] && [ $wl = A ] && continue
			[ $am = recno ] && [ $wl = C ] && continue
			for r in $(seq 1 $REPS); do
				for a in $(order $r); do
					h=/data/run/kv_$a; fresh $h
					/data/$a/b/xrel_kv $h $am C 1000000 1 1 load > /dev/null 2>&1 || { echo "load $a $am" >&2; continue; }
					for t in 1 4 16 64; do
						row=$(/data/$a/b/xrel_kv $h $am $wl 1000000 $t 10 2>>$OUT/g6-kv.err)
						[ -n "$row" ] && echo -e "$a\t$r\t$row" >> $f
						# an insert run grows the database: reload so every thread count starts equal
						if [ $wl = I ]; then
							fresh $h; /data/$a/b/xrel_kv $h $am C 1000000 1 1 load > /dev/null 2>&1
						fi
					done
				done
			done
		done
	done
	touch $OUT/g6-kv.done
}

phase_evict() {
	local f=$OUT/g6-evict.tsv
	[ -f $f ] || echo -e "arm\trep\trow" > $f
	for am in queue btree; do
		for r in $(seq 1 $REPS); do
			for a in $(order $r); do
				h=/data/run/ev_$a; fresh $h
				row=$(/data/$a/b/xrel_evict_probe $am 1000000 $h 4096 2>>$OUT/g6-evict.err | tail -1)
				[ -n "$row" ] && echo -e "$a\t$r\t$row" >> $f
			done
		done
	done
	touch $OUT/g6-evict.done
}

phase_micro() {
	local f=$OUT/g6-micro.tsv
	[ -f $f ] || echo -e "arm\trep\ttest\tdesc\tops_per_s" > $f
	for r in 1 2 3; do
		for a in $(order $r); do
			[ -x /data/$a/b/test_micro ] || continue
			d=/data/run/micro_$a; fresh $d
			(cd /data/$a/b && ./test_micro -d $d -i /data/$a/test/micro/configs/run.std > /dev/null 2>>$OUT/g6-micro.err)
			for t in $(ls $d | grep -E '^[0-9]+$' | sort -n); do
				echo -e "$a\t$r\t$t\t$(head -1 $d/$t | cut -c3- | tr '\t' ' ')\t$(tail -1 $d/$t | cut -f2)" >> $f
			done
		done
	done
	touch $OUT/g6-micro.done
}

case "${1:-all}" in
build) build ;; reads) phase_reads ;; kv) phase_kv ;; evict) phase_evict ;; micro) phase_micro ;;
all) build && phase_reads && phase_kv && phase_evict && phase_micro; touch $OUT/g6.done ;;
*) echo "usage: g6.sh build|reads|kv|evict|micro|all" >&2; exit 1 ;;
esac
