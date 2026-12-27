#!/usr/bin/env bash
#
# test/cbmc/run.sh -- run every CBMC harness and report PASS/FAIL.
#
# Each harness formally verifies a self-contained algorithmic core of libdb
# against ALL inputs within a stated bound.  Run inside the nix dev shell:
#
#   nix develop /path/to/libdb --command bash test/cbmc/run.sh
#
# or, from a checkout:
#
#   cd test/cbmc && nix develop .. --command bash run.sh
#
# Exit non-zero if any harness that is expected to VERIFY does not.
set -u

cd "$(dirname "$0")"
CBMC=${CBMC:-cbmc}
# --bounds-check + --pointer-check are the memory-safety core.  We do NOT add
# --conversion-check globally: the harnesses deliberately narrow nondet ints
# to bytes (e.g. (u_int8_t)nondet_u32()) to fill buffers, which is not a
# property under test.  The varint harness enables it explicitly (see below).
COMMON="--bounds-check --pointer-check"
# cadical is CBMC's fast built-in SAT backend.  The decompress harness (B1) is
# far too slow on the default solver; the rest verify at least as fast on
# cadical, so the whole suite uses it.
SOLVER="--sat-solver cadical"
FAIL=0

# run <name> <file> <function> <extra cbmc args...>
run() {
	local name=$1 file=$2 func=$3; shift 3
	printf '=== %-14s ' "$name"
	local rc secs tmp
	tmp=$(mktemp)
	SECONDS=0
	"$CBMC" "$file" -Istubs --function "$func" $COMMON $SOLVER "$@" >"$tmp" 2>&1
	rc=$?
	secs=$SECONDS
	if grep -q "VERIFICATION SUCCESSFUL" "$tmp"; then
		printf 'PASS  (%ss)\n' "$secs"
	else
		printf 'FAIL  (%ss)\n' "$secs"
		grep -E ": FAILURE" "$tmp" | head -8 | sed 's/^/        /'
		FAIL=1
	fi
	rm -f "$tmp"
}

# --- harnesses expected to VERIFY on the current (correct) code ---
run varint    harness_varint.c   harness  --conversion-check                # loop-free, full uint64
run swap      harness_swap.c     harness                                   # loop-free
run hash4     harness_hash4.c    harness  --unwind 9  --unwinding-assertions
run getlong   harness_getlong.c  harness_long   --unwind 8
run getulong  harness_getlong.c  harness_ulong  --unwind 8
run dd_find   harness_dd_find.c  harness  --unwind 6  --unwinding-assertions
run cmpvote   harness_cmpvote.c  harness                                     # H1 (a,b,c,e): order-indep + durability (max data_gen)
run cmpvote-d harness_cmpvote.c  harness_likepri                            # H1 (d): same-data_gen lex order
run tally     harness_tally.c    harness  --unwind 8  --unwinding-assertions  # H2 tally array
run maj-arith harness_majority.c harness_arith     --conversion-check          # H3 quorum arithmetic
run maj-inter harness_majority.c harness_intersect --unwind 9 --unwinding-assertions  # H3 intersection
run ack-quorum   harness_ackpolicy.c harness_quorum    --unwind 6 --unwinding-assertions  # H4 QUORUM contract
run ack-allpeers harness_ackpolicy.c harness_all_peers --unwind 6 --unwinding-assertions  # H4 ALL_PEERS
run ack-onepeer  harness_ackpolicy.c harness_one_peer  --unwind 6 --unwinding-assertions  # H4 ONE_PEER
run ack-2site    harness_ackpolicy.c harness_twosite   --unwind 6 --unwinding-assertions  # H4 2-site cases
run ack-shortcut harness_ackpolicy.c harness_shortcut  --unwind 6 --unwinding-assertions  # H4 send shortcuts
run qam-recno    harness_qam_recno.c harness --conversion-check                # Q1 queue record arithmetic
run logc-hdrchk  harness_logc_hdrchk.c harness                                 # L1 log header check
run logc-hdrchk2 harness_logc_hdrchk.c harness -DL1_SET_MAXREC_SHRINK          # L1 w/ maxrec re-read that shrinks
run env-alloc    harness_env_alloc_size.c harness --unwind 12 --unwinding-assertions  # E1 region size classes
run env-alloc-d  harness_env_alloc_size.c harness -DE1_DIAGNOSTIC --unwind 12 --unwinding-assertions  # E1 DIAGNOSTIC size
run b2-roundtrip harness_bt_roundtrip.c harness --unwind 6                      # B2 compress/decompress round trip

# okitem proves the safety guarantee on the real (parenthesised) HPAGE_PTYPE.
# We drop --pointer-check here (keeping --bounds-check + __CPROVER_r_ok, the
# read-region safety predicate) because okitem deliberately forms a past-the-end
# pointer for its bounds math, which --pointer-check flags as a formation
# artifact.
printf '=== %-14s ' "okitem"
SECONDS=0
tmp=$(mktemp)
"$CBMC" harness_okitem.c -Istubs --function harness \
	--bounds-check --no-pointer-check $SOLVER --unwind 65 >"$tmp" 2>&1
secs=$SECONDS
if grep -q "VERIFICATION SUCCESSFUL" "$tmp"; then
	printf 'PASS  (%ss)\n' "$secs"
else
	printf 'FAIL  (%ss)\n' "$secs"; grep ": FAILURE" "$tmp" | head; FAIL=1
fi
rm -f "$tmp"

# okitem must also ACCEPT a valid item.  A 64KB page is one byte more than a
# db_indx_t holds; the guard once held the page size in one and refused the
# first item of every 64KB hash page.  The safety proof above cannot see that.
run okitem-64k   harness_okitem.c harness_64k --bounds-check --no-pointer-check

# B1 decompress: the engine decoder (fixed by #264) verifies: no over-read
# and no over-write on any bounded input.
run b1-decompress harness_bt_decompress.c harness --unwind 10

# Sabotage arms: each plants a real bug shape and MUST fail.  A sabotage arm
# that verifies means its harness has no teeth.
# sabotage <name> <file> <function> <cbmc args...>
sabotage() {
	local name=$1 file=$2 func=$3; shift 3
	printf '=== %-14s ' "$name"
	local tmp; tmp=$(mktemp); SECONDS=0
	"$CBMC" "$file" -Istubs --function "$func" $SOLVER "$@" >"$tmp" 2>&1
	if grep -q "VERIFICATION FAILED" "$tmp"; then
		printf 'FAIL as required (%ss)\n' "$SECONDS"
	else
		printf 'NOT CAUGHT (%ss)  [the harness has no teeth]\n' "$SECONDS"
		FAIL=1
	fi
	rm -f "$tmp"
}
# The pre-2ca81268a HPAGE_PTYPE (no parentheses): the real bug okitem found.
sabotage okitem-sab harness_okitem.c harness -DHPAGE_PTYPE_SABOTAGE \
	--bounds-check --no-pointer-check --unwind 65
# The page size held in a db_indx_t: the first item of a 64KB hash page is
# refused.  The old code MUST FAIL the acceptance property.
sabotage okitem-64k-sab harness_okitem.c harness_64k -DOKITEM_PREV16_SABOTAGE \
	--bounds-check --no-pointer-check
# B1: the decoder before #264 over-read the compressed buffer -- it read
# each varint's leading byte, and the magic byte at offset 0, BEFORE checking
# the buffer was long enough.  The old code MUST FAIL.
sabotage b1-orig harness_bt_decompress.c harness -DB1_ORIG \
	--bounds-check --pointer-check --unwind 10
# B1b: the first fix alone (varint reads bounded, decoded lengths not) must
# also fail: prefix + suffix wraps.  Catches a revert of e067d6507.
sabotage b1-wrap harness_bt_decompress.c harness -DB1_NO_WRAP_CHECK \
	--bounds-check --pointer-check --unwind 10
# Q1: dropping the 1-based "- 1" in QAM_RECNO_INDEX (an off-by-one) breaks the
# index-in-range bound and the (page,index)->recno round-trip.
sabotage qam-recno-sab harness_qam_recno.c harness -DQAM_SABOTAGE \
	--bounds-check --pointer-check --conversion-check
# L1: `<` for `<=` in the record-size sanity check lets a body-less record
# (len == size) pass -- property (1) then fails.
sabotage logc-hdrchk-sab harness_logc_hdrchk.c harness -DL1_SABOTAGE \
	--bounds-check --pointer-check
# E1: `<` for `<=` in SET_QUEUE_FOR_SIZE sends a boundary-size chunk to the
# next, larger queue -- the chosen class is no longer the smallest that fits.
sabotage env-alloc-sab harness_env_alloc_size.c harness -DE1_SABOTAGE \
	--bounds-check --pointer-check --unwind 12 --unwinding-assertions
# B2: dropping the duplicate-path magic byte on the compress side makes
# decompress misread a duplicate record, so the round trip fails.
sabotage b2-roundtrip-sab harness_bt_roundtrip.c harness -DB2_SABOTAGE \
	--bounds-check --pointer-check --unwind 6
# H1: the pre-fix comparator (first-vote special case + the equal-LSN arm
# bypassing data_gen) is order-DEPENDENT and can elect a lower-data_gen site:
# properties (a) order independence and (e) max-data_gen must FAIL on it.
sabotage cmpvote-sab harness_cmpvote.c harness -DCMPVOTE_SABOTAGE \
	--bounds-check --pointer-check
# H2: == -> != on the "seen this eid" test double-counts a site (OOB + count).
sabotage tally-sab harness_tally.c harness -DTALLY_SABOTAGE \
	--bounds-check --pointer-check --unwind 8 --unwinding-assertions
# H3: majority = n/2 (floor) instead of n/2+1 breaks intersection + warning.
sabotage maj-arith-sab harness_majority.c harness_arith -DMAJORITY_SABOTAGE \
	--bounds-check --pointer-check --conversion-check
sabotage maj-inter-sab harness_majority.c harness_intersect -DMAJORITY_SABOTAGE \
	--bounds-check --pointer-check --unwind 9 --unwinding-assertions
# H4: counting non-electable acks as peers over-reports QUORUM durability.
sabotage ack-quorum-sab harness_ackpolicy.c harness_quorum -DACKPOLICY_SABOTAGE \
	--bounds-check --pointer-check --unwind 6 --unwinding-assertions
sabotage ack-onepeer-sab harness_ackpolicy.c harness_one_peer -DACKPOLICY_SABOTAGE \
	--bounds-check --pointer-check --unwind 6 --unwinding-assertions

# Every verbatim copy must still match src/.
printf '=== %-14s ' "copies"
if sh ./check_copies.sh > /tmp/cbmc-copies.$$ 2>&1; then
	printf 'PASS  (%s copies match src/)\n' "$(grep -c '^ok' /tmp/cbmc-copies.$$)"
else
	printf 'FAIL\n'; grep -v '^ok' /tmp/cbmc-copies.$$ | sed 's/^/        /' | head -20; FAIL=1
fi
rm -f /tmp/cbmc-copies.$$

echo
if [ $FAIL -eq 0 ]; then
	echo "ALL HARNESSES OK (every harness verified, every sabotage arm failed, every copy matches src/)"
else
	echo "SOME HARNESSES FAILED"
fi
exit $FAIL
