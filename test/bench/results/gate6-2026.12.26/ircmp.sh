#!/bin/bash
# ircmp.sh: instructions per operation, gate 6 tree (~/all/b-rel = master + the seven PRs,
# 72cfc14c6) against the release tree with #303, #304, #305 (~/frzv/b-plain = cdfaa0b6c).
# callgrind instruction counts are deterministic, so a shared VM is fine.  test_micro b_get,
# b_put, b_del, b_curwalk on btree and hash, 200k operations each, single thread; the totals
# include each test's setup, which is the same on both arms.  b_curwalk walks 50,000 records
# four times (its default of 1000 walks is too long under callgrind).
OUT=$HOME/ircmp.out; : > $OUT
W=$HOME/ircmp; mkdir -p $W
N=200000
printf 'b_get -c %s -t btree\n' $N > $W/get-btree.cfg
printf 'b_get -c %s -t hash\n' $N > $W/get-hash.cfg
printf 'b_put -c %s -t btree\n' $N > $W/put-btree.cfg
printf 'b_put -c %s -t hash\n' $N > $W/put-hash.cfg
printf 'b_del -c %s -t btree\n' $N > $W/del-btree.cfg
printf 'b_del -c %s -t hash\n' $N > $W/del-hash.cfg
printf 'b_curwalk -c %s -w 4 -t btree\n' 50000 > $W/walk-btree.cfg
printf 'b_curwalk -c %s -w 4 -t hash\n' 50000 > $W/walk-hash.cfg
for arm in "g6tree:$HOME/all/b-rel" "release:$HOME/frzv/b-plain"; do
	a=${arm%%:*}; B=${arm#*:}
	( cd $B && make test_micro > tm.log 2>&1 ) || { echo "$a: test_micro build FAIL" >> $OUT; continue; }
	for t in get-btree get-hash put-btree put-hash del-btree del-hash walk-btree walk-hash; do
		d=$W/$a-$t; mkdir -p $d/run; find $d -mindepth 1 -delete; mkdir -p $d/run
		( cd $B && LD_LIBRARY_PATH=$PWD/.libs timeout 1500 valgrind --tool=callgrind \
		    --callgrind-out-file=$d/cg.out --dump-instr=no --collect-jumps=no \
		    ./.libs/test_micro -d $d/run -i $W/$t.cfg > $d/vg.log 2>&1 )
		tot=$(grep -m1 '^summary:' $d/cg.out | awk '{print $2}')
		echo "$a $t total=$tot" >> $OUT
	done
done
echo "IRCMP DONE" >> $OUT
