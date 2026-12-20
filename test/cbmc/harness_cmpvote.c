/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * CBMC harness H1: __rep_cmp_vote (src/rep/rep_elect.c) -- the election
 * winner-selection comparator.  Each incoming VOTE1 is tallied (which bumps
 * rep->sites) and then compared against the running winner by
 * __rep_cmp_vote; the site left in rep->winner after all votes is this site's
 * choice of master.  If two sites that heard the SAME votes pick DIFFERENT
 * winners, an election can fail to settle, and -- the reason this was fixed --
 * a site with OLDER data can be chosen, rolling back a durable commit.
 *
 * We verify the REAL function, copied VERBATIM below (it is static and the
 * file pulls in the whole replication subsystem).  rep->sites is advanced the
 * way the real caller does it: __rep_tally does (*countp)++ (so rep->sites is
 * the arrival position 1,2,3,...) BEFORE __rep_cmp_vote runs.
 *
 * Properties, over 3 nondeterministic votes:
 *   (a) ORDER INDEPENDENCE: tallying the same 3 votes in all 6 permutations
 *       yields the SAME winner EID.  This is the property that matters most:
 *       it is what makes __rep_cmp_vote a consistent order, so two sites that
 *       heard the same votes agree.  It holds on the fixed function and FAILS
 *       under -DCMPVOTE_SABOTAGE (the OLD function, which special-cased the
 *       first vote and let its last arm bypass data_gen).
 *   (b) a vote with priority==0 and NOT REPCTL_ELECTABLE never becomes winner.
 *   (c) when some non-zero-priority electable vote is present, the winner has
 *       non-zero priority.
 *   (d) among like-priority votes at the SAME data_gen (all electable, all
 *       non-zero priority, equal data_gen), the winner maximises
 *       (LSN, then priority, then tiebreaker) AND is order-independent.
 *   (e) DURABILITY: among electable votes, the winner has the MAXIMUM data_gen
 *       (no electable vote with a strictly higher data_gen is passed over).
 *       This is the property whose violation loses a durable commit: electing
 *       a lower-data_gen site rolls back the newer site's tail on sync.  It
 *       holds on the fixed function and FAILS under -DCMPVOTE_SABOTAGE.
 *
 * What is stubbed:
 *   - REP reduced to the winner/vote-tally fields __rep_cmp_vote reads/writes
 *     (sites, winner, w_priority, w_gen, w_datagen, w_lsn, w_tiebreaker),
 *     mirroring src/dbinc/rep.h.
 *   - RPRINT is a no-op (debug tracing).
 *   - env is opaque (only passed to RPRINT).
 *   - LF_ISSET / LOG_COMPARE / DB_LSN mirror src/dbinc/db_int.in verbatim.
 *
 * Bound: 3 votes, all field values nondeterministic (loop-free comparator).
 */

#include <stdint.h>
#include <stddef.h>

typedef uint32_t u_int32_t;

typedef struct __db_lsn { u_int32_t file; u_int32_t offset; } DB_LSN;

typedef struct __env ENV; /* opaque */

/* Reduced REP: exactly the fields __rep_cmp_vote reads or writes. */
typedef struct __rep {
	u_int32_t	sites;		/* Sites heard from. */
	int		winner;		/* Current winner EID. */
	u_int32_t	w_priority;	/* Winner priority. */
	u_int32_t	w_gen;		/* Winner generation. */
	u_int32_t	w_datagen;	/* Winner data generation. */
	DB_LSN		w_lsn;		/* Winner LSN. */
	u_int32_t	w_tiebreaker;	/* Winner tiebreaking value. */
} REP;

#define	DB_EID_INVALID		(-1)
#define	REPCTL_ELECTABLE	0x01

/* --- VERBATIM from src/dbinc/db_int.in --- */
#define	LF_ISSET(f)		((flags) & (f))
#define	LOG_COMPARE(lsn0, lsn1)						\
	((lsn0)->file != (lsn1)->file ?					\
	((lsn0)->file < (lsn1)->file ? -1 : 1) :			\
	((lsn0)->offset != (lsn1)->offset ?				\
	((lsn0)->offset < (lsn1)->offset ? -1 : 1) : 0))
#define	ZERO_LSN(LSN) do {						\
	(LSN).file = 0;							\
	(LSN).offset = 0;						\
} while (0)

#define	DB_VERB_REP_ELECT 0
#define	RPRINT(env, x)		do { (void)(env); } while (0)

#ifdef CMPVOTE_SABOTAGE
/*
 * SABOTAGE arm = the ORIGINAL __rep_cmp_vote (pre-fix), kept here so the
 * harness proves the fix is load-bearing: (a) order independence and (e)
 * data_gen-maximality must FAIL on this version.  It is NOT a verbatim copy of
 * any current src/ function, so check_copies.sh does not guard it; it is a
 * frozen record of the defect.  The two defects: the first vote (sites==1) is
 * adopted outright, and the last arm (equal LSN => priority/tiebreaker) fires
 * regardless of data_gen, so a lower-data_gen vote can beat a higher one.
 */
static void
__rep_cmp_vote(env, rep, eid, lsnp, priority, gen, data_gen, tiebreaker, flags)
	ENV *env;
	REP *rep;
	int eid;
	DB_LSN *lsnp;
	u_int32_t priority;
	u_int32_t data_gen, flags, gen, tiebreaker;
{
	int cmp, like_pri;

	cmp = LOG_COMPARE(lsnp, &rep->w_lsn);
	if (rep->sites > 1 &&
	    (priority != 0 || LF_ISSET(REPCTL_ELECTABLE))) {
		like_pri = (priority == 0 && rep->w_priority == 0) ||
		    (priority != 0 && rep->w_priority != 0);

		if ((priority != 0 && rep->w_priority == 0) ||
		    (like_pri && data_gen > rep->w_datagen) ||
		    (like_pri && data_gen == rep->w_datagen && cmp > 0) ||
		    (cmp == 0 && (priority > rep->w_priority ||
		    (priority == rep->w_priority &&
		    (tiebreaker > rep->w_tiebreaker))))) {
			rep->winner = eid;
			rep->w_priority = priority;
			rep->w_lsn = *lsnp;
			rep->w_gen = gen;
			rep->w_datagen = data_gen;
			rep->w_tiebreaker = tiebreaker;
		}
	} else if (rep->sites == 1) {
		if (priority != 0 || LF_ISSET(REPCTL_ELECTABLE)) {
			rep->winner = eid;
			rep->w_priority = priority;
			rep->w_gen = gen;
			rep->w_datagen = data_gen;
			rep->w_lsn = *lsnp;
			rep->w_tiebreaker = tiebreaker;
		} else {
			rep->winner = DB_EID_INVALID;
			rep->w_priority = 0;
			rep->w_gen = 0;
			rep->w_datagen = 0;
			ZERO_LSN(rep->w_lsn);
			rep->w_tiebreaker = 0;
		}
	}
}
#else
/* --- BEGIN verbatim copy of __rep_cmp_vote from src/rep/rep_elect.c --- */
static void
__rep_cmp_vote(env, rep, eid, lsnp, priority, gen, data_gen, tiebreaker, flags)
	ENV *env;
	REP *rep;
	int eid;
	DB_LSN *lsnp;
	u_int32_t priority;
	u_int32_t data_gen, flags, gen, tiebreaker;
{
	int better, cmp, electable;

	cmp = LOG_COMPARE(lsnp, &rep->w_lsn);

	/*
	 * Choose the election winner by a single TOTAL ORDER, so that every
	 * site that tallies the same set of votes picks the same winner no
	 * matter what order the votes arrived in.  The previous code (1) made
	 * the first vote the winner outright and (2) let its last arm (equal
	 * LSN => higher priority / tiebreaker) fire REGARDLESS of data_gen, so
	 * a vote with an OLDER data_gen but an equal LSN and a higher priority
	 * or tiebreaker could beat a vote with a NEWER data_gen.  Both make the
	 * result order-dependent; (2) can elect a site with older data and roll
	 * back a commit the newer site already had -- a durability bug, not
	 * just a failure to settle.  The order below is the lexicographic one
	 * the comment has always claimed, now applied uniformly:
	 *
	 *   1. electable beats not-electable;
	 *   2. non-zero priority beats zero priority (mixed-version case: an
	 *      old site sets priority 0 but ELECTABLE so it can still vote,
	 *      yet a current-version non-zero-priority site should win);
	 *   3. higher data_gen (more recent generation of data) wins;
	 *   4. higher LSN wins;
	 *   5. higher priority value wins;
	 *   6. higher tiebreaker wins.
	 *
	 * A vote is electable iff it has non-zero priority OR carries the
	 * ELECTABLE flag (the mixed-version semantics the comment describes).
	 * rep->sites is the arrival position of this vote (__rep_tally does
	 * (*countp)++ before calling us), so sites==1 is the first vote of this
	 * election; it is compared against an empty winner the same way as the
	 * rest, so there is no first-vote special case to make the choice
	 * order-dependent.  (rep->winner is NOT reset between elections, so we
	 * key the "empty winner" test off sites==1, not off rep->winner.)  A
	 * non-electable vote never becomes the winner, so whenever there is a
	 * running winner (sites>1) it is electable.
	 */
	electable = (priority != 0 || LF_ISSET(REPCTL_ELECTABLE));

	if (rep->sites == 1) {
		/*
		 * First vote: an electable vote becomes the winner; a
		 * non-electable one leaves the winner empty.  We must set the
		 * winner fields explicitly (they are stale from a prior
		 * election), so handle this case directly rather than via the
		 * "better" comparison below.
		 */
		if (electable) {
			rep->winner = eid;
			rep->w_priority = priority;
			rep->w_lsn = *lsnp;
			rep->w_gen = gen;
			rep->w_datagen = data_gen;
			rep->w_tiebreaker = tiebreaker;
		} else {
			rep->winner = DB_EID_INVALID;
			rep->w_priority = 0;
			rep->w_gen = 0;
			rep->w_datagen = 0;
			ZERO_LSN(rep->w_lsn);
			rep->w_tiebreaker = 0;
		}
		return;
	}

	/*
	 * sites>1: compare this vote against the running (electable) winner by
	 * the total order.  A non-electable vote never displaces the winner.
	 */
	if (!electable)
		better = 0;
	else if (rep->winner == DB_EID_INVALID)
		/* Winner slot is empty (every earlier vote was non-electable):
		 * any electable vote takes it. */
		better = 1;
	else if ((priority != 0) != (rep->w_priority != 0))
		/* 2: non-zero priority beats zero priority. */
		better = (priority != 0 && rep->w_priority == 0);
	else if (data_gen != rep->w_datagen)
		/* 3: higher data_gen wins. */
		better = (data_gen > rep->w_datagen);
	else if (cmp != 0)
		/* 4: higher LSN wins. */
		better = (cmp > 0);
	else if (priority != rep->w_priority)
		/* 5: higher priority value wins. */
		better = (priority > rep->w_priority);
	else if (tiebreaker != rep->w_tiebreaker)
		/* 6: higher tiebreaker wins. */
		better = (tiebreaker > rep->w_tiebreaker);
	else
		/* 7: higher eid wins -- the final, always-distinct tiebreak
		 * that makes this a TOTAL order even if two sites drew equal
		 * random tiebreakers, so every site agrees on the winner. */
		better = (eid > rep->winner);

	if (better) {
		RPRINT(env, (env, DB_VERB_REP_ELECT, "Accepting new vote"));
		rep->winner = eid;
		rep->w_priority = priority;
		rep->w_lsn = *lsnp;
		rep->w_gen = gen;
		rep->w_datagen = data_gen;
		rep->w_tiebreaker = tiebreaker;
	}
}
/* --- END verbatim copy --- */
#endif

/*
 * A vote as it arrives in a VOTE1 message, with the fields __rep_cmp_vote
 * uses.  eid is the site id (0..2 here, distinct per __rep_tally).
 */
struct vote {
	int		eid;
	DB_LSN		lsn;
	u_int32_t	priority;
	u_int32_t	gen;
	u_int32_t	data_gen;
	u_int32_t	tiebreaker;
	u_int32_t	flags;		/* REPCTL_ELECTABLE or 0 */
};

/*
 * Replay a sequence of votes exactly as the real caller does: for each vote,
 * __rep_tally does (*countp)++ (rep->sites becomes the arrival position),
 * then __rep_cmp_vote runs.  Returns the final winner EID.  rep->winner is
 * seeded to a STALE non-INVALID value to mimic the real region (it is not
 * reset between elections); the fixed function must still work, and this also
 * exercises the "winner is not reset" path the fix relies on.
 */
static int
tally_seq(const struct vote *v, const int *order, int n, int stale_winner)
{
	REP rep;
	int i;
	const struct vote *p;

	rep.sites = 0;
	rep.winner = stale_winner;
	rep.w_priority = 0;
	rep.w_gen = 0;
	rep.w_datagen = 0;
	ZERO_LSN(rep.w_lsn);
	rep.w_tiebreaker = 0;

	for (i = 0; i < n; i++) {
		p = &v[order[i]];
		rep.sites++;			/* as __rep_tally's (*countp)++ */
		__rep_cmp_vote(NULL, &rep, p->eid, &p->lsn, p->priority,
		    p->gen, p->data_gen, p->tiebreaker, p->flags);
	}
	return (rep.winner);
}

u_int32_t nondet_u32(void);
int nondet_int(void);

/* Build a nondeterministic vote with site id `eid`. */
static struct vote
mk_vote(int eid)
{
	struct vote v;

	v.eid = eid;
	v.lsn.file = nondet_u32();
	v.lsn.offset = nondet_u32();
	v.priority = nondet_u32();
	v.gen = nondet_u32();
	v.data_gen = nondet_u32();
	v.tiebreaker = nondet_u32();
	/* flags is exactly 0 or REPCTL_ELECTABLE. */
	v.flags = nondet_u32() & REPCTL_ELECTABLE;
	return (v);
}

static int
electable(const struct vote *v)
{
	return (v->priority != 0 || (v->flags & REPCTL_ELECTABLE));
}

/* The 6 permutations of {0,1,2}. */
static const int perms[6][3] = {
	{0,1,2},{0,2,1},{1,0,2},{1,2,0},{2,0,1},{2,1,0}
};

void harness(void)
{
	struct vote v[3];
	int winners[6];
	int i, w0, sw;

	v[0] = mk_vote(0);
	v[1] = mk_vote(1);
	v[2] = mk_vote(2);

	/*
	 * Seed the winner slot with a nondeterministic stale value (either
	 * DB_EID_INVALID or a bogus eid), since the real region does not reset
	 * rep->winner between elections.  The result must not depend on it.
	 */
	sw = nondet_int();
	__CPROVER_assume(sw == DB_EID_INVALID || (sw >= 3 && sw <= 100));

	for (i = 0; i < 6; i++)
		winners[i] = tally_seq(v, perms[i], 3, sw);
	w0 = winners[0];

	/*
	 * (a) ORDER INDEPENDENCE: every arrival order yields the same winner.
	 * This holds on the fixed comparator and FAILS under CMPVOTE_SABOTAGE.
	 */
	for (i = 1; i < 6; i++)
		__CPROVER_assert(winners[i] == w0,
		    "order-independent winner (a)");

	/*
	 * (b) a priority-0, non-electable vote is never the winner.
	 */
	if (w0 != DB_EID_INVALID)
		__CPROVER_assert(electable(&v[w0]),
		    "priority-0 non-electable vote never wins (b)");

	/*
	 * (c) if any non-zero-priority vote is present, the winner exists and
	 * has non-zero priority.
	 */
	if (v[0].priority != 0 || v[1].priority != 0 || v[2].priority != 0) {
		__CPROVER_assert(w0 != DB_EID_INVALID,
		    "a nonzero-priority vote yields a winner (c)");
		__CPROVER_assert(v[w0].priority != 0,
		    "nonzero-priority present => winner nonzero prio (c)");
	}

	/*
	 * (e) DURABILITY: among electable votes the winner has the MAXIMUM
	 * data_gen -- no electable vote with a strictly higher data_gen is
	 * passed over.  Violating this elects a site with older data and loses
	 * a durable commit.  Holds on the fix; FAILS under CMPVOTE_SABOTAGE
	 * (equal-LSN, lower-data_gen, higher-priority/tiebreaker case).
	 *
	 * Caveat: non-zero priority dominates zero priority ABOVE data_gen (a
	 * zero-priority site is a mixed-version/old site that must not win over
	 * a current-version peer).  So (e) is asserted among votes of the same
	 * priority class as the winner.
	 */
	if (w0 != DB_EID_INVALID) {
		for (i = 0; i < 3; i++)
			if (i != w0 && electable(&v[i]) &&
			    (v[i].priority != 0) == (v[w0].priority != 0))
				__CPROVER_assert(
				    v[w0].data_gen >= v[i].data_gen,
				    "winner has max data_gen in its prio class (e)");
	}
}

/*
 * (d) is proved by a SECOND entry point, harness_likepri, run with its own
 * assumptions: all three votes electable, all non-zero priority (so the same
 * priority class) and all the SAME data_gen.  In that domain the comparator
 * reduces to a clean (LSN, priority, tiebreaker) lexicographic order, so:
 * (d-i) the winner dominates every other vote on that key, and (d-ii) the
 * winner is the same in every one of the 6 arrival orders.  Distinct keys
 * make the maximum unique.
 */
static int
lsn_cmp(DB_LSN a, DB_LSN b)
{
	if (a.file != b.file)
		return (a.file < b.file ? -1 : 1);
	if (a.offset != b.offset)
		return (a.offset < b.offset ? -1 : 1);
	return (0);
}

/* lexicographic (LSN, priority, tiebreaker): a "better" than b? */
static int
better_key(const struct vote *a, const struct vote *b)
{
	int c = lsn_cmp(a->lsn, b->lsn);

	if (c != 0)
		return (c > 0);
	if (a->priority != b->priority)
		return (a->priority > b->priority);
	return (a->tiebreaker > b->tiebreaker);
}

void harness_likepri(void)
{
	struct vote v[3];
	int winners[6], w0, i;

	v[0] = mk_vote(0);
	v[1] = mk_vote(1);
	v[2] = mk_vote(2);

	/* All electable, all non-zero priority => same priority class. */
	for (i = 0; i < 3; i++) {
		__CPROVER_assume(v[i].flags & REPCTL_ELECTABLE);
		__CPROVER_assume(v[i].priority != 0);
	}
	/* Same data_gen for all three (the domain where (d) holds). */
	__CPROVER_assume(v[1].data_gen == v[0].data_gen);
	__CPROVER_assume(v[2].data_gen == v[0].data_gen);
	/* Distinct (LSN, priority, tiebreaker) keys so the max is unique. */
	__CPROVER_assume(!(v[0].lsn.file == v[1].lsn.file &&
	    v[0].lsn.offset == v[1].lsn.offset &&
	    v[0].priority == v[1].priority &&
	    v[0].tiebreaker == v[1].tiebreaker));
	__CPROVER_assume(!(v[0].lsn.file == v[2].lsn.file &&
	    v[0].lsn.offset == v[2].lsn.offset &&
	    v[0].priority == v[2].priority &&
	    v[0].tiebreaker == v[2].tiebreaker));
	__CPROVER_assume(!(v[1].lsn.file == v[2].lsn.file &&
	    v[1].lsn.offset == v[2].lsn.offset &&
	    v[1].priority == v[2].priority &&
	    v[1].tiebreaker == v[2].tiebreaker));

	for (i = 0; i < 6; i++)
		winners[i] = tally_seq(v, perms[i], 3, DB_EID_INVALID);
	w0 = winners[0];

	__CPROVER_assert(w0 != DB_EID_INVALID, "like-pri set has a winner (d)");

	/* (d-ii) order independence within this domain. */
	for (i = 1; i < 6; i++)
		__CPROVER_assert(winners[i] == w0,
		    "same-data_gen like-pri: order-independent winner (d)");

	/* (d-i) the winner dominates every other vote on (LSN,priority,tie). */
	for (i = 0; i < 3; i++)
		if (i != w0)
			__CPROVER_assert(better_key(&v[w0], &v[i]),
			    "winner maximises (LSN,priority,tiebreaker) (d)");
}
