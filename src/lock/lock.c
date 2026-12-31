/*-
 * See the file LICENSE for redistribution information.
 *
 * Copyright (c) 1996, 2013 Oracle and/or its affiliates.  All rights reserved.
 *
 * $Id$
 */

#include "db_config.h"

#include "db_int.h"
#include "dbinc/lock.h"
#include "dbinc/log.h"
#include "dbinc/txn.h"

#ifdef HAVE_DST
#include "sim_buggify.h"		/* DST buggify points (--enable-dst only). */
#endif

static int __lock_allocobj __P((DB_LOCKTAB *, u_int32_t));
static int __lock_alloclock __P((DB_LOCKTAB *, u_int32_t));
static int  __lock_freelock __P((DB_LOCKTAB *,
		struct __db_lock *, DB_LOCKER *, u_int32_t));
static int  __lock_freeobj __P((DB_LOCKTAB *, DB_LOCKOBJ *, int *));
static int  __lock_simarker __P((DB_LOCKOBJ *, struct __db_lock *));
static void __lock_siunlink
		__P((DB_LOCKTAB *, DB_LOCKOBJ *, struct __db_lock *));
static int  __lock_getobj
		__P((DB_LOCKTAB *, const DBT *, u_int32_t, int, DB_LOCKOBJ **));
static int __lock_get_api __P((ENV *,
		u_int32_t, u_int32_t, const DBT *, db_lockmode_t, DB_LOCK *));
static int  __lock_inherit_locks __P ((DB_LOCKTAB *, DB_LOCKER *, u_int32_t));
static int  __lock_same_family __P((DB_LOCKTAB *, DB_LOCKER *, DB_LOCKER *));
static int  __lock_put_internal __P((DB_LOCKTAB *,
		struct __db_lock *, u_int32_t,  u_int32_t));
static int  __lock_put_nolock __P((ENV *, DB_LOCK *, int *, u_int32_t));
static int __lock_remove_waiter __P((DB_LOCKTAB *,
		DB_LOCKOBJ *, struct __db_lock *, db_status_t));
static int __lock_trade __P((ENV *, DB_LOCK *, DB_LOCKER *));
static int __lock_vec_api __P((ENV *,
		u_int32_t, u_int32_t,  DB_LOCKREQ *, int, DB_LOCKREQ **));
static int __lock_si_coalescible __P((ENV *, struct __db_lock *));
static int __lock_siclean_obj __P((ENV *, DB_LOCKOBJ *, DB_LSN *));

static const char __db_lock_invalid[] = "%s: Lock is no longer valid";
static const char __db_locker_invalid[] = "Locker is not valid";

/*
 * __lock_refresh_lock_mutex --
 *	Should __lock_freelock re-arm a freed lock's (really: its locker's)
 *	blocking mutex with __mutex_refresh's destroy+init, instead of simply
 *	locking it when it is not already held?
 *
 *	Off by default -- see the enumeration in __lock_freelock for why the
 *	destroy is unnecessary.  DB_LOCK_REFRESH_LOCK_MUTEX restores the
 *	pre-F5 behaviour so the A/B can be run on ONE binary with only a
 *	runtime switch varying, the form test/bench/run_bench.sh's DB_PRIVATE
 *	warning requires.  Cached in a process-local static, like the
 *	DB_NO_OPTREAD (bt_search.c) and DB_NO_GROUP_COMMIT (log_put.c)
 *	switches: it is a pure performance choice with no region-visible
 *	consequence, so unlike a region-stored tunable it need not be
 *	inherited by attachers -- two processes disagreeing about it simply
 *	re-arm their own lockers' mutexes by different means, and both means
 *	leave the same postcondition.
 */
static int
__lock_refresh_lock_mutex()
{
	static int cached = -1;

	if (cached == -1)
		cached = getenv("DB_LOCK_REFRESH_LOCK_MUTEX") != NULL ? 1 : 0;
	return (cached);
}

#ifdef DEBUG
extern void __db_loadme (void);
#endif

/*
 * __lock_vec_pp --
 *	ENV->lock_vec pre/post processing.
 *
 * PUBLIC: int __lock_vec_pp __P((DB_ENV *,
 * PUBLIC:     u_int32_t, u_int32_t, DB_LOCKREQ *, int, DB_LOCKREQ **));
 */
int
__lock_vec_pp(dbenv, lid, flags, list, nlist, elistp)
	DB_ENV *dbenv;
	u_int32_t lid, flags;
	int nlist;
	DB_LOCKREQ *list, **elistp;
{
	DB_THREAD_INFO *ip;
	ENV *env;
	int ret;

	env = dbenv->env;

	ENV_REQUIRES_CONFIG(env,
	    env->lk_handle, "DB_ENV->lock_vec", DB_INIT_LOCK);

	/* Validate arguments. */
	if ((ret = __db_fchk(env,
	     "DB_ENV->lock_vec", flags, DB_LOCK_NOWAIT)) != 0)
		return (ret);

	ENV_ENTER(env, ip);
	REPLICATION_WRAP(env,
	     (__lock_vec_api(env, lid, flags, list, nlist, elistp)), 0, ret);
	ENV_LEAVE(env, ip);
	return (ret);
}

static int
__lock_vec_api(env, lid, flags, list, nlist, elistp)
	ENV *env;
	u_int32_t lid, flags;
	int nlist;
	DB_LOCKREQ *list, **elistp;
{
	DB_LOCKER *sh_locker;
	int ret;

	if ((ret =
	    __lock_getlocker(env->lk_handle, lid, 0, &sh_locker)) == 0)
		ret = __lock_vec(env, sh_locker, flags, list, nlist, elistp);
	return (ret);
}

/*
 * __lock_si_coalescible --
 *	TRUE when this committed reader's SIREAD marker is INTERCHANGEABLE with
 *	every other marker on the same object that also satisfies this
 *	predicate: the effect it has on any future acquirer is identical, so
 *	keeping ONE of them is exactly as strong as keeping ALL of them.
 *
 *	WHY A MARKER CAN BE REDUNDANT.  The only consumer of a marker is the
 *	rw-antidependency branch of __lock_get_internal.  Three conditions make
 *	this marker's contribution there a constant, independent of who acquires
 *	and of anything that happens later:
 *
 *	  1. status == TXN_COMMITTED, so TXN_SI_PAST_CHECK(td) is unconditionally
 *	     true.  That removes the ONE path in the branch whose outcome depends
 *	     on the reader's future ("defer the edge to the reader's own pivot
 *	     check").  TXN_ABORTED is deliberately NOT accepted: an aborted
 *	     reader is not past-check, so it drives a different path.
 *	  2. visible_lsn == MAX_LSN, i.e. the reader never wrote and so has no
 *	     serialization point of its own.  The branch's guard
 *	     LOG_COMPARE(COMMITLSN, acquirer->read_lsn) > 0 is then true for
 *	     EVERY acquirer, because MAX_LSN exceeds every read_lsn -- the edge
 *	     is always recorded and never skipped.  A committed reader that DID
 *	     write has a real COMMITLSN, its guard IS acquirer-dependent, and it
 *	     is therefore never coalesced.
 *	  3. TXN_DTL_WCONF clear.  With WCONF set (and 1's PAST_CHECK) the branch
 *	     returns DB_SNAPSHOT_UNSAFE instead of recording an edge -- a
 *	     different outcome -- so those markers are never coalesced either.
 *
 *	With all three, the branch's entire effect is "set the ACQUIRER's WCONF
 *	unless it already has RCONF (then DB_SNAPSHOT_UNSAFE), and set this
 *	reader's RCONF".  That is idempotent in the acquirer, and a committed
 *	reader's own RCONF is never read again, so N such markers on one object
 *	do exactly what 1 does.  Keeping one loses NO conflict: every schedule
 *	the N markers would have aborted, the surviving marker still aborts.
 *
 *	WHY THIS IS NEEDED.  The LSN gate in __lock_siclean_obj keeps a marker
 *	while its snapshot is newer than the oldest ACTIVE reader.  One
 *	long-lived transaction pins __txn_oldest_reader at its read_lsn forever,
 *	so every later committed reader's read_lsn is newer and the gate keeps
 *	EVERY marker: the sweep then fires on every txn_begin and reclaims
 *	nothing, and the marker population -- plus the TXN_DETAIL each marker
 *	pins through si_ref -- grows with the TRANSACTION count until the txn
 *	region cannot allocate another detail (BDB4525).  Coalescing bounds the
 *	population by the number of lock OBJECTS instead.
 *
 *	MEMORY ORDERING.  status, visible_lsn and flags are read without
 *	TXN_SYSTEM_LOCK, exactly as the existing status and COMMITLSN reads in
 *	this same sweep are.  That is sound for the same reason: __txn_end
 *	publishes status != TXN_RUNNING last, after the transaction has finished
 *	acquiring, so observing TXN_COMMITTED means every WCONF write to this
 *	detail has already happened.  WCONF is only ever set on an ACQUIRER's
 *	detail and a committed transaction never acquires again, so it is stable
 *	here.
 */
static int
__lock_si_coalescible(env, lp)
	ENV *env;
	struct __db_lock *lp;
{
	DB_LOCKER *sh_locker;
	TXN_DETAIL *td;

	sh_locker = LOCK_HOLDER(env, lp);
	if (sh_locker->td_off == INVALID_ROFF)
		return (0);
	td = LOCKER_TD(env, sh_locker);
	return (td->status == TXN_COMMITTED && IS_MAX_LSN(td->visible_lsn) &&
	    !F_ISSET(td, TXN_DTL_WCONF));
}

/*
 * __lock_simarker --
 *	Return if a lock is on its object's list of SIREAD markers.  The mode
 *	does not say: an application may call DB_ENV->lock_get with
 *	DB_LOCK_SIREAD, and that lock is an ordinary holder.  The caller must
 *	hold the object's partition mutex.
 */
static int
__lock_simarker(obj, lockp)
	DB_LOCKOBJ *obj;
	struct __db_lock *lockp;
{
	struct __db_lock *lp;

	SH_TAILQ_FOREACH(lp, &obj->sireaders, links, __db_lock)
		if (lp == lockp)
			return (1);
	return (0);
}

/*
 * __lock_siunlink --
 *	Take a SIREAD marker off its object's list, and take the object off its
 *	partition's list of objects with markers if that was the last one.  The
 *	caller must hold the object's partition mutex.
 */
static void
__lock_siunlink(lt, obj, lp)
	DB_LOCKTAB *lt;
	DB_LOCKOBJ *obj;
	struct __db_lock *lp;
{
	DB_LOCKREGION *region;

	region = lt->reginfo.primary;

	SH_TAILQ_REMOVE(&obj->sireaders, lp, links, __db_lock);
	if (SH_TAILQ_FIRST(&obj->sireaders, __db_lock) == NULL)
		SH_TAILQ_REMOVE(&SI_OBJS(lt, LOCK_PART(region, obj->indx)),
		    obj, si_links, __db_lockobj);
}

/*
 * __lock_siclean_obj --
 *	Garbage-collect SSI snapshot-read (SIREAD) locks on one object whose
 *	owning transactions have committed and whose snapshots are no longer
 *	visible to any active reader (old_lsnp == oldest active read LSN), plus
 *	the redundant duplicates identified by __lock_si_coalescible.  Frees the
 *	object too if that leaves it unused, so the caller must not touch it
 *	afterwards.  The caller must hold the object's partition mutex.
 */
static int
__lock_siclean_obj(env, obj, old_lsnp)
	ENV *env;
	DB_LOCKOBJ *obj;
	DB_LSN *old_lsnp;
{
	DB_LOCKTAB *lt;
	DB_LOCKER *sh_locker;
	struct __db_lock *keep, *lp, *next_lock;
	int freed, ret;

	lt = env->lk_handle;

	/*
	 * Pass 1: elect the survivor among the interchangeable markers (see
	 * __lock_si_coalescible).  Any one of them would do; keep the one with
	 * the NEWEST read_lsn, which is the one the LSN gate below would have
	 * retained longest, so the surviving marker is the same one the
	 * uncoalesced sweep would eventually have been left with.
	 */
	keep = NULL;
	SH_TAILQ_FOREACH(lp, &obj->sireaders, links, __db_lock)
		if (__lock_si_coalescible(env, lp) && (keep == NULL ||
		    LOG_COMPARE(&LOCK_READLSN(env, lp),
		    &LOCK_READLSN(env, keep)) > 0))
			keep = lp;

	for (lp = SH_TAILQ_FIRST(&obj->sireaders, __db_lock);
	    lp != NULL; lp = next_lock) {
		next_lock = SH_TAILQ_NEXT(lp, links, __db_lock);

		/* Keep readers whose transaction is still running. */
		if (LOCK_OWNER(env, lp)->status == TXN_RUNNING)
			continue;

		/*
		 * Redundant duplicate: another marker on this object records
		 * the identical edge for every possible acquirer, so dropping
		 * this one cannot lose a conflict.  Reclaim it regardless of the
		 * LSN gate below -- that gate is what a long-lived reader pins
		 * open, and duplicates are precisely what it then holds.  The
		 * survivor itself still goes through the gate, so a genuinely
		 * obsolete population still collapses to nothing.
		 */
		if (lp != keep && __lock_si_coalescible(env, lp))
			goto reclaim;

		/*
		 * Keep the marker while its snapshot may still be part of a
		 * dangerous structure -- i.e. while some active transaction's
		 * snapshot is no newer than this reader's.  A committed reader
		 * that made writes advertises its serialization point in
		 * visible_lsn (COMMITLSN); a read-only reader never sets
		 * visible_lsn (it stays MAX_LSN), so fall back to its read_lsn
		 * (READLSN).  In both cases the marker is obsolete once the
		 * oldest active read LSN has advanced past that point.
		 *
		 * The gate stays strict ("> 0"), NOT the ">= 0" of the edge test
		 * in __lock_si_wconflict.  A writer that still needs this marker
		 * finds it on its OWN grant scan, which runs before this GC pass
		 * can (GC runs lock-free at commit, after the writer has already
		 * locked the page and scanned).  Retaining markers one extra LSN
		 * tick instead makes the writer-side scan re-evaluate them on
		 * every page re-lock; on a dense leaf that manufactures a flood
		 * of page-granularity edges (measured: SSI false-abort went to
		 * ~100%).  So reclaim at equality -- the marker has done its job.
		 */
		if (IS_MAX_LSN(LOCK_COMMITLSN(env, lp))) {
			/*
			 * Read-only committed reader (never sets visible_lsn):
			 * order by its read_lsn.  Keep only while its snapshot is
			 * strictly newer than the oldest active snapshot; once the
			 * oldest active reader has caught up to (or passed) this
			 * committed reader's snapshot, no new concurrent writer can
			 * form a dangerous edge through it.
			 */
			if (LOG_COMPARE(&LOCK_READLSN(env, lp), old_lsnp) > 0)
				continue;
		} else if (LOG_COMPARE(&LOCK_COMMITLSN(env, lp), old_lsnp) > 0)
			continue;

reclaim:	__lock_siunlink(lt, obj, lp);
		sh_locker = LOCK_HOLDER(env, lp);
		if (atomic_read_relaxed(&((DB_LOCKREGION *)lt->reginfo.primary)->nsireaders) > 0)
			(void)atomic_dec(env,
			    &((DB_LOCKREGION *)lt->reginfo.primary)->nsireaders);
		/*
		 * Committed readers' markers were already detached from the
		 * locker's heldby list by __lock_sicommit, so free WITHOUT
		 * DB_LOCK_UNLINK and account for the marker by hand.  The owner
		 * detail and the (DB_LOCKER_FREED) locker are reclaimed by
		 * __lock_sicleanup once their last marker is gone.
		 */
		if (sh_locker->td_off != INVALID_ROFF &&
		    atomic_dec(env,
		    &LOCKER_TD(env, sh_locker)->si_ref) == 0 &&
		    F_ISSET(sh_locker, DB_LOCKER_FREED))
			/*
			 * We just removed the LAST marker of a locker whose
			 * reclamation __lock_freelocker_int deferred (that
			 * deferral is why DB_LOCKER_FREED is set, and it always
			 * happened already: __txn_end frees the locker before it
			 * publishes status != TXN_RUNNING, which is what let this
			 * sweep consider the marker at all).  Nothing references
			 * the locker any more, so mark it reclaimable by dropping
			 * its detail link, and let __lock_sireap_lockers free it
			 * after this partition mutex is released -- freeing a
			 * locker needs LOCK_LOCKERS, and the established order is
			 * LOCK_LOCKERS -> partition, never the reverse.
			 *
			 * Clearing td_off here (rather than re-reading si_ref
			 * later) is what makes the reclaim UAF-free: mpool's
			 * __txn_remove_buffer may free this detail the instant
			 * si_ref reaches zero, so the reclaim pass must never
			 * dereference it again.  atomic_dec's return value is the
			 * last safe observation of the detail.
			 */
			sh_locker->td_off = INVALID_ROFF;
		if (sh_locker->nlocks > 0)
			sh_locker->nlocks--;
		if ((ret = __lock_freelock(lt, lp, sh_locker,
		    DB_LOCK_FREE)) != 0)
			return (ret);
	}

	return (__lock_freeobj(lt, obj, &freed));
}

/*
 * __lock_sitrigger --
 *	Set the marker count at which txn_begin sweeps next: the present count
 *	plus SI_SWEEP_INTERVAL, or less if the configured maximums are small.
 *	With lower_only, never raise it: only a sweep may do that, or frequent
 *	callers would put the next sweep off for ever.  Needs no mutex; the
 *	trigger is a hint and the next sweep sets it again.
 *
 * PUBLIC: void __lock_sitrigger __P((DB_LOCKREGION *, int));
 */
void
__lock_sitrigger(region, lower_only)
	DB_LOCKREGION *region;
	int lower_only;
{
	atomic_value_t trigger;
	u_int32_t max, n;

	/* Each marker takes one of each of these, so leave most of them free. */
	n = SI_SWEEP_INTERVAL;
	if ((max = region->stat.st_maxlocks) != 0 && max / 4 < n)
		n = max / 4;
	if ((max = region->stat.st_maxlockers) != 0 && max / 4 < n)
		n = max / 4;
	if ((max = region->stat.st_maxobjects) != 0 && max / 4 < n)
		n = max / 4;

	trigger = atomic_read_relaxed(&region->nsireaders) + (atomic_value_t)n;
	if (!lower_only || trigger < atomic_read_relaxed(&region->si_trigger))
		__os_atomic_store(&region->si_trigger, trigger);
}

/*
 * __lock_sicleanup --
 *	Garbage-collect SIREAD locks that are no longer needed for
 *	serializable-snapshot conflict detection.  Visits only the objects that
 *	have markers, so the cost does not depend on the size of the lock table.
 *	The oldest active read LSN is computed once up front (before any
 *	partition mutex is held, since __txn_oldest_reader takes the txn system
 *	lock).
 *
 * PUBLIC: int __lock_sicleanup __P((ENV *));
 */
int
__lock_sicleanup(env)
	ENV *env;
{
	DB_LOCKTAB *lt;
	DB_LOCKREGION *region;
	DB_LOCKOBJ *obj, *next_obj;
	DB_LSN old_lsn;
	u_int32_t i;
	int ret;

	if (!LOCKING_ON(env))
		return (0);

	lt = env->lk_handle;
	region = lt->reginfo.primary;

	/* Keep other threads from starting a sweep while this one runs. */
	__lock_sitrigger(region, 0);

	if ((ret = __txn_oldest_reader(env, &old_lsn)) != 0)
		return (ret);

	/* With one partition the region mutex protects the object lists. */
	LOCK_SYSTEM_LOCK(lt, region);
	for (i = 0; i < region->part_t_size; i++) {
		MUTEX_LOCK_PARTITION(lt, region, i);
		for (obj = SH_TAILQ_FIRST(&SI_OBJS(lt, i), __db_lockobj);
		    obj != NULL; obj = next_obj) {
			next_obj = SH_TAILQ_NEXT(obj, si_links, __db_lockobj);
			if ((ret =
			    __lock_siclean_obj(env, obj, &old_lsn)) != 0) {
				MUTEX_UNLOCK_PARTITION(lt, region, i);
				LOCK_SYSTEM_UNLOCK(lt, region);
				return (ret);
			}
		}
		MUTEX_UNLOCK_PARTITION(lt, region, i);
	}
	LOCK_SYSTEM_UNLOCK(lt, region);
	__lock_sitrigger(region, 0);

	/*
	 * Reclaim committed-reader lockers whose last marker was just removed
	 * (marked by __lock_siclean_obj), then free the details those markers
	 * were pinning.  Both are done here, with no object partition mutex
	 * held: locker frees need LOCK_LOCKERS and detail frees need the txn
	 * region lock, and the established order puts both outside a partition
	 * mutex.  Lockers first, so no locker is left naming a freed detail.
	 */
	(void)__lock_sireap_lockers(env);

	/*
	 * Free committed-reader details whose last SIREAD marker was just
	 * reclaimed above.  __txn_end parked them on the mvcc_txn list
	 * (TXN_DTL_SNAPSHOT) because their si_ref was still nonzero; now that
	 * the markers are gone, reclaim them.  Done here, with no object mutex
	 * held, so it can take the txn region lock.
	 */
	(void)__txn_reap_si_details(env);

	return (0);
}

/*
 * __lock_sicommit --
 *	Handle a transaction's SIREAD markers at txn end.  On commit the markers
 *	persist on their objects' sireaders lists (detached from the locker so
 *	normal lock release leaves them in place); the locker is flagged
 *	DB_LOCKER_FREED so it survives until GC reclaims the last marker.  On
 *	abort the markers are released immediately (an aborted reader leaves no
 *	footprint).
 *
 * PUBLIC: int __lock_sicommit __P((ENV *, DB_LOCKER *, int));
 */
int
__lock_sicommit(env, sh_locker, is_commit)
	ENV *env;
	DB_LOCKER *sh_locker;
	int is_commit;
{
	DB_LOCKTAB *lt;
	DB_LOCKREGION *region;
	DB_LOCKOBJ *obj;
	struct __db_lock *lp, *next_lock;
	u_int32_t ndx;
	int detached, dropped, freed, ret;

	if (!LOCKING_ON(env) || sh_locker == NULL)
		return (0);

	lt = env->lk_handle;
	region = lt->reginfo.primary;
	detached = dropped = ret = 0;

	/*
	 * The locker's heldby list and flags (nlocks, DB_LOCKER_FREED, si_ref
	 * on the detail) are protected by the locker's stripe -- the deadlock
	 * detector holds every stripe when it reads locker flags -- while the
	 * object's sireaders list needs the object partition mutex.
	 * LOCK_SYSTEM_LOCK alone does NOT serialize either when the lock table
	 * is partitioned (it is then a no-op), so touching these lists under
	 * LOCK_SYSTEM_LOCK only, as before, raced the deadlock detector and
	 * concurrent lock_get/put -- a use-after-free of SIREAD markers.
	 * Hold the stripe across the walk and nest OBJECT_LOCK inside it for
	 * the sireaders op (stripe -> object is the order the deadlock detector
	 * also uses).
	 */
	LOCK_SYSTEM_LOCK(lt, region);
	LOCK_LOCKER_WRITE(env, region, sh_locker->id);
	for (lp = SH_LIST_FIRST(&sh_locker->heldby, __db_lock);
	    lp != NULL; lp = next_lock) {
		next_lock = SH_LIST_NEXT(lp, locker_links, __db_lock);
		if (lp->mode != DB_LOCK_SIREAD)
			continue;
		obj = (DB_LOCKOBJ *)SH_OFF_TO_PTR(lp, lp->obj, DB_LOCKOBJ);
		if (is_commit) {
			/*
			 * Detach from the locker so normal release leaves it
			 * alone.  Marker persists on the object's sireaders
			 * list.
			 */
			SH_LIST_REMOVE(lp, locker_links, __db_lock);
			detached++;
			continue;
		}
		/* Abort: drop the marker entirely. */
		ndx = obj->indx;
		OBJECT_LOCK_NDX(lt, region, ndx);
		if (!__lock_simarker(obj, lp)) {
			/* An application's lock; normal release frees it. */
			OBJECT_UNLOCK(lt, region, ndx);
			continue;
		}
		SH_LIST_REMOVE(lp, locker_links, __db_lock);
		__lock_siunlink(lt, obj, lp);
		if (atomic_read_relaxed(&region->nsireaders) > 0)
			(void)atomic_dec(env, &region->nsireaders);
		if (sh_locker->td_off != INVALID_ROFF)
			(void)atomic_dec(env, &LOCKER_TD(env, sh_locker)->si_ref);
		sh_locker->nlocks--;
		dropped = 1;
		/*
		 * Freeing the object cannot need the region mutex, which must
		 * not be taken under LOCK_LOCKERS: a marker's object is a page
		 * lock, and its name is stored in the object itself.
		 */
		if ((ret = __lock_freelock(lt,
		    lp, sh_locker, DB_LOCK_FREE)) == 0)
			ret = __lock_freeobj(lt, obj, &freed);
		OBJECT_UNLOCK(lt, region, ndx);
		if (ret != 0)
			break;
	}
	if (is_commit && detached > 0)
		F_SET(sh_locker, DB_LOCKER_FREED);
	UNLOCK_LOCKER_WRITE(env, region, sh_locker->id);
	LOCK_SYSTEM_UNLOCK(lt, region);

	/*
	 * The last sweep may have allowed for these markers.  Without this, a
	 * large scan that aborts would leave the trigger far above the count.
	 */
	if (dropped)
		__lock_sitrigger(region, 1);

	return (ret);
}

/*
 * __lock_vec --
 *	ENV->lock_vec.
 *
 *	Vector lock routine.  This function takes a set of operations
 *	and performs them all at once.  In addition, lock_vec provides
 *	functionality for lock inheritance, releasing all locks for a
 *	given locker (used during transaction commit/abort), releasing
 *	all locks on a given object, and generating debugging information.
 *
 * PUBLIC: int __lock_vec __P((ENV *,
 * PUBLIC:     DB_LOCKER *, u_int32_t, DB_LOCKREQ *, int, DB_LOCKREQ **));
 */
int
__lock_vec(env, sh_locker, flags, list, nlist, elistp)
	ENV *env;
	DB_LOCKER *sh_locker;
	u_int32_t flags;
	int nlist;
	DB_LOCKREQ *list, **elistp;
{
	struct __db_lock *lp, *next_lock;
	DB_LOCK lock; DB_LOCKOBJ *sh_obj;
	DB_LOCKREGION *region;
	DB_LOCKTAB *lt;
	DBT *objlist, *np;
	u_int32_t ndx, nobj;
	int did_abort, i, ret, run_dd, upgrade, writes;

	/* Check if locks have been globally turned off. */
	if (F_ISSET(env->dbenv, DB_ENV_NOLOCKING))
		return (0);

	lt = env->lk_handle;
	region = lt->reginfo.primary;

	run_dd = 0;
	LOCK_SYSTEM_LOCK(lt, region);
	for (i = 0, ret = 0; i < nlist && ret == 0; i++) {
		/*
		 * A4 test hook: between vector elements no lock-region mutex is
		 * held once the region is partitioned (LOCK_SYSTEM_LOCK is a
		 * no-op), so another locker can interpose here.  This yield (a
		 * no-op in every build but a CONFIG_TEST build whose caller set
		 * test_abort = DB_TEST_LOCKVEC_GAP) makes that window observable.
		 */
		if (i > 0)
			DB_TEST_LOCKVEC_ELEM_GAP(env);
		switch (list[i].op) {
		case DB_LOCK_GET_TIMEOUT:
			LF_SET(DB_LOCK_SET_TIMEOUT);
			/* FALLTHROUGH */
		case DB_LOCK_GET:
			if (IS_RECOVERING(env)) {
				LOCK_INIT(list[i].lock);
				break;
			}
			ret = __lock_get_internal(lt,
			    sh_locker, flags, list[i].obj,
			    list[i].mode, list[i].timeout, &list[i].lock);
			break;
		case DB_LOCK_INHERIT:
			ret = __lock_inherit_locks(lt, sh_locker, flags);
			break;
		case DB_LOCK_PUT:
			ret = __lock_put_nolock(env,
			    &list[i].lock, &run_dd, flags);
			break;
		case DB_LOCK_PUT_ALL:		/* Put all locks. */
		case DB_LOCK_PUT_READ:		/* Put read locks. */
		case DB_LOCK_UPGRADE_WRITE:
				/* Upgrade was_write and put read locks. */
			/*
			 * Since the locker may hold no
			 * locks (i.e., you could call abort before you've
			 * done any work), it's perfectly reasonable for there
			 * to be no locker; this is not an error.
			 */
			if (sh_locker == NULL)
				/*
				 * If ret is set, then we'll generate an
				 * error.  If it's not set, we have nothing
				 * to do.
				 */
				break;
			upgrade = 0;
			writes = 1;
			if (list[i].op == DB_LOCK_PUT_READ)
				writes = 0;
			else if (list[i].op == DB_LOCK_UPGRADE_WRITE) {
				if (F_ISSET(sh_locker, DB_LOCKER_DIRTY))
					upgrade = 1;
				writes = 0;
			}
			objlist = list[i].obj;
			if (objlist != NULL) {
				/*
				 * We know these should be ilocks,
				 * but they could be something else,
				 * so allocate room for the size too.
				 *
				 * Size from the SAME predicate the populate
				 * branch below uses -- one slot per retained
				 * write lock -- so sizing and population agree
				 * by construction.  Do NOT size from
				 * sh_locker->nwrites: that counter only counts
				 * write locks whose status is DB_LSTAT_HELD,
				 * and it says nothing about the non-write
				 * modes this loop retains (DB_LOCK_SIREAD,
				 * DB_LOCK_IREAD, DB_LOCK_WAIT, ...), which used
				 * to fall through and consume uncounted
				 * slots -- a heap overflow (issue #140).
				 */
				nobj = 0;
				if (writes != 1)
					SH_LIST_FOREACH(lp,
					    &sh_locker->heldby,
					    locker_links, __db_lock)
						if (IS_WRITELOCK(lp->mode))
							nobj++;
				objlist->size = nobj * sizeof(DBT);
				if ((ret = __os_malloc(env,
				     objlist->size, &objlist->data)) != 0)
					goto up_done;
				memset(objlist->data, 0, objlist->size);
				np = (DBT *) objlist->data;
			} else
				np = NULL;

			/* Now traverse the locks, releasing each one. */
			for (lp = SH_LIST_FIRST(&sh_locker->heldby, __db_lock);
			    lp != NULL; lp = next_lock) {
				sh_obj = SH_OFF_TO_PTR(lp, lp->obj, DB_LOCKOBJ);
				next_lock = SH_LIST_NEXT(lp,
				    locker_links, __db_lock);
				if (writes == 1 ||
				    lp->mode == DB_LOCK_READ ||
				    lp->mode == DB_LOCK_READ_UNCOMMITTED) {
					/*
					 * It is safe to look at lp before
					 * locking because any threads sharing
					 * this locker must not be in the API
					 * at the same time.
					 */
					sh_obj = SH_OFF_TO_PTR(lp,
					    lp->obj, DB_LOCKOBJ);
					ndx = sh_obj->indx;
					OBJECT_LOCK_NDX(lt, region, ndx);
					SH_LIST_REMOVE(lp,
					    locker_links, __db_lock);
					/*
					 * We are not letting lock_put_internal
					 * unlink the lock, so we'll have to
					 * update counts here.
					 */
					if (lp->status == DB_LSTAT_HELD) {
						DB_ASSERT(env,
						    sh_locker->nlocks != 0);
						sh_locker->nlocks--;
						if (IS_WRITELOCK(lp->mode))
							sh_locker->nwrites--;
					}
					ret = __lock_put_internal(lt, lp,
					    sh_obj->indx,
					    DB_LOCK_FREE | DB_LOCK_DOALL);
					OBJECT_UNLOCK(lt, region, ndx);
					if (ret != 0)
						break;
					continue;
				}
				/*
				 * MODE ENUMERATION (keep in sync with the
				 * sizing pass above, and with IS_WRITELOCK in
				 * dbinc/lock.h):
				 *
				 * The replication commit lock list is consumed
				 * by __rep_process_txn, which reacquires every
				 * listed object as DB_LOCK_WRITE before apply.
				 * It must therefore contain EXACTLY the write
				 * locks this transaction retains.  A retained
				 * non-write mode (DB_LOCK_SIREAD -- an SSI read
				 * marker, DB_LOCK_IREAD, DB_LOCK_WAIT, ...) is
				 * not a write lock and must not enter the list:
				 * before this test existed such a lock consumed
				 * a descriptor slot that the sizing never
				 * allocated (heap overflow) and, because newly
				 * granted locks go to the head of heldby, could
				 * displace a modified page's write-lock object
				 * from the truncated list -- letting apply
				 * change a page a client still read-locks
				 * (issue #140).
				 *
				 * Non-write locks retained here are released
				 * later by the DB_LOCK_PUT_ALL in __txn_end;
				 * SIREAD markers are handled just before it by
				 * __lock_sicommit, which is why they must be
				 * RETAINED (not released) on this path.
				 */
				if (objlist != NULL && IS_WRITELOCK(lp->mode)) {
					/*
					 * Runtime bounds check, not a
					 * DB_ASSERT: DB_ASSERT compiles out of
					 * every non-DIAGNOSTIC build, which is
					 * precisely where a sizing/population
					 * skew would corrupt the heap in
					 * silence.  Fail loudly instead.
					 */
					if ((u_int8_t *)(np + 1) >
					    (u_int8_t *)objlist->data +
					    objlist->size) {
						__db_errx(env, DB_STR("2056",
						   "Lock list overflow"));
						ret = __env_panic(env, EINVAL);
						break;
					}
					np->data = SH_DBT_PTR(&sh_obj->lockobj);
					np->size = sh_obj->lockobj.size;
					np++;
				}
			}
			if (ret != 0)
				goto up_done;

			/*
			 * Serialize exactly the descriptors populated above --
			 * not sh_locker->nwrites, which is an independently
			 * maintained counter and so could truncate the list or
			 * read uninitialized slots.
			 */
			if (objlist != NULL) {
				nobj = (u_int32_t)(np - (DBT *)objlist->data);
				if ((ret = __lock_fix_list(env,
				    objlist, nobj)) != 0)
					goto up_done;
			}
			switch (list[i].op) {
			case DB_LOCK_UPGRADE_WRITE:
				/*
				 * Upgrade all WWRITE locks to WRITE so
				 * that we can abort a transaction which
				 * was supporting dirty readers.
				 */
				if (upgrade != 1)
					goto up_done;
				SH_LIST_FOREACH(lp, &sh_locker->heldby,
				    locker_links, __db_lock) {
					if (lp->mode != DB_LOCK_WWRITE)
						continue;
					lock.off = R_OFFSET(&lt->reginfo, lp);
					lock.gen = lp->gen;
					F_SET(sh_locker, DB_LOCKER_INABORT);
					if ((ret = __lock_get_internal(lt,
					    sh_locker, flags | DB_LOCK_UPGRADE,
					    NULL, DB_LOCK_WRITE, 0, &lock)) !=0)
						break;
				}
			up_done:
				/* FALLTHROUGH */
			case DB_LOCK_PUT_READ:
			case DB_LOCK_PUT_ALL:
				break;
			default:
				break;
			}
			break;
		case DB_LOCK_PUT_OBJ:
			/* Remove all the locks associated with an object. */
			OBJECT_LOCK(lt, region, list[i].obj, ndx);
			if ((ret = __lock_getobj(lt, list[i].obj,
			    ndx, 0, &sh_obj)) != 0 || sh_obj == NULL) {
				if (ret == 0)
					ret = EINVAL;
				OBJECT_UNLOCK(lt, region, ndx);
				break;
			}

			/*
			 * Go through both waiters and holders.  Don't bother
			 * to run promotion, because everyone is getting
			 * released.  The processes waiting will still get
			 * awakened as their waiters are released.
			 */
			for (lp = SH_TAILQ_FIRST(&sh_obj->waiters, __db_lock);
			    ret == 0 && lp != NULL;
			    lp = SH_TAILQ_FIRST(&sh_obj->waiters, __db_lock))
				ret = __lock_put_internal(lt, lp, ndx,
				    DB_LOCK_UNLINK |
				    DB_LOCK_NOPROMOTE | DB_LOCK_DOALL);

			/*
			 * On the last time around, the object will get
			 * reclaimed by __lock_put_internal, structure the
			 * loop carefully so we do not get bitten.
			 */
			for (lp = SH_TAILQ_FIRST(&sh_obj->holders, __db_lock);
			    ret == 0 && lp != NULL;
			    lp = next_lock) {
				next_lock = SH_TAILQ_NEXT(lp, links, __db_lock);
				ret = __lock_put_internal(lt, lp, ndx,
				    DB_LOCK_UNLINK |
				    DB_LOCK_NOPROMOTE | DB_LOCK_DOALL);
			}
			OBJECT_UNLOCK(lt, region, ndx);
			break;

		case DB_LOCK_TIMEOUT:
			ret = __lock_set_timeout_internal(env,
			    sh_locker, 0, DB_SET_TXN_NOW);
			break;

		case DB_LOCK_TRADE:
			/*
			 * INTERNAL USE ONLY.
			 * Change the holder of the lock described in
			 * list[i].lock to the locker-id specified by
			 * the locker parameter.
			 */
			/*
			 * You had better know what you're doing here.
			 * We are trading locker-id's on a lock to
			 * facilitate file locking on open DB handles.
			 * We do not do any conflict checking on this,
			 * so heaven help you if you use this flag under
			 * any other circumstances.
			 */
			ret = __lock_trade(env, &list[i].lock, sh_locker);
			break;
#if defined(DEBUG) && defined(HAVE_STATISTICS)
		case DB_LOCK_DUMP:
			if (sh_locker == NULL)
				break;

			SH_LIST_FOREACH(
			    lp, &sh_locker->heldby, locker_links, __db_lock)
				__lock_printlock(lt, NULL, lp, 1);
			break;
#endif
		default:
			__db_errx(env, DB_STR_A("2035",
			    "Invalid lock operation: %d", "%d"), list[i].op);
			ret = EINVAL;
			break;
		}
	}

	if (ret == 0 && region->detect != DB_LOCK_NORUN &&
	     (region->need_dd || timespecisset(&region->next_timeout)))
		run_dd = 1;
#ifdef HAVE_DST
	/*
	 * BUGGIFY lock.dd_now: run the deadlock detector on this lock-vec
	 * operation even though nothing flagged a possible deadlock
	 * (need_dd clear, no timeout).  Legal-but-pessimal: the detector is
	 * a read-only graph walk that aborts a txn ONLY on a real cycle, so
	 * running it more often can never manufacture a false deadlock or
	 * change a result -- it just exercises the detector (and the abort/
	 * retry path when it does find a genuine cycle) far more than a lazy
	 * need_dd policy would.  Only when detection is enabled at all.
	 */
	if (ret == 0 && region->detect != DB_LOCK_NORUN &&
	    DB_BUGGIFY(BUGGIFY_LOCK_DD_NOW))
		run_dd = 1;
#endif
	LOCK_SYSTEM_UNLOCK(lt, region);

	if (run_dd)
		(void)__lock_detect(env, region->detect, &did_abort);

	if (ret != 0 && elistp != NULL)
		*elistp = &list[i - 1];

	return (ret);
}

/*
 * __lock_get_pp --
 *	ENV->lock_get pre/post processing.
 *
 * PUBLIC: int __lock_get_pp __P((DB_ENV *,
 * PUBLIC:     u_int32_t, u_int32_t, DBT *, db_lockmode_t, DB_LOCK *));
 */
int
__lock_get_pp(dbenv, locker, flags, obj, lock_mode, lock)
	DB_ENV *dbenv;
	u_int32_t locker, flags;
	DBT *obj;
	db_lockmode_t lock_mode;
	DB_LOCK *lock;
{
	DB_THREAD_INFO *ip;
	ENV *env;
	int ret;

	env = dbenv->env;

	ENV_REQUIRES_CONFIG(env,
	    env->lk_handle, "DB_ENV->lock_get", DB_INIT_LOCK);

	/* Validate arguments. */
	if ((ret = __db_fchk(env, "DB_ENV->lock_get", flags,
	    DB_LOCK_NOWAIT | DB_LOCK_UPGRADE | DB_LOCK_SWITCH)) != 0)
		return (ret);

	if ((ret = __dbt_usercopy(env, obj)) != 0)
		return (ret);

	ENV_ENTER(env, ip);
	REPLICATION_WRAP(env,
	     (__lock_get_api(env, locker, flags, obj, lock_mode, lock)),
	     0, ret);
	ENV_LEAVE(env, ip);
	__dbt_userfree(env, obj, NULL, NULL);
	return (ret);
}

static int
__lock_get_api(env, locker, flags, obj, lock_mode, lock)
	ENV *env;
	u_int32_t locker, flags;
	const DBT *obj;
	db_lockmode_t lock_mode;
	DB_LOCK *lock;
{
	DB_LOCKER *sh_locker;
	DB_LOCKREGION *region;
	int ret;

	COMPQUIET(region, NULL);

	region = env->lk_handle->reginfo.primary;

	RDLOCK_LOCKER(env, region, locker);
	ret = __lock_getlocker_int(env->lk_handle, locker, 0, &sh_locker);
	RDUNLOCK_LOCKER(env, region, locker);
	LOCK_SYSTEM_LOCK(env->lk_handle, region);
	if (ret == 0)
		ret = __lock_get_internal(env->lk_handle,
		    sh_locker, flags, obj, lock_mode, 0, lock);
	LOCK_SYSTEM_UNLOCK(env->lk_handle, region);
	return (ret);
}

/*
 * __lock_get --
 *	ENV->lock_get.
 *
 * PUBLIC: int __lock_get __P((ENV *,
 * PUBLIC:     DB_LOCKER *, u_int32_t, const DBT *, db_lockmode_t, DB_LOCK *));
 */
int
__lock_get(env, locker, flags, obj, lock_mode, lock)
	ENV *env;
	DB_LOCKER *locker;
	u_int32_t flags;
	const DBT *obj;
	db_lockmode_t lock_mode;
	DB_LOCK *lock;
{
	DB_LOCKTAB *lt;
	int ret;

	lt = env->lk_handle;

	if (IS_RECOVERING(env) && !LF_ISSET(DB_LOCK_IGNORE_REC)) {
		LOCK_INIT(*lock);
		return (0);
	}

	LOCK_SYSTEM_LOCK(lt, (DB_LOCKREGION *)lt->reginfo.primary);
	ret = __lock_get_internal(lt, locker, flags, obj, lock_mode, 0, lock);
	LOCK_SYSTEM_UNLOCK(lt, (DB_LOCKREGION *)lt->reginfo.primary);
	return (ret);
}
/*
 * __lock_alloclock -- allocate a lock from another partition.
 *	We assume we have the partition locked on entry and leave
 * it unlocked on success since we will have to retry the lock operation.
 * The mutex will still be locked if we are out of space.
 */
static int
__lock_alloclock(lt, part_id)
	DB_LOCKTAB *lt;
	u_int32_t part_id;
{
#define	FREE_LIST_HEAD	free_locks
#define	STRUCT_NAME	__db_lock
#define	CURRENT_COUNT	st_locks
#define	MAX_COUNT	st_maxlocks
#define	STEAL_NAME	st_locksteals
#define	STEAL_EVENT	steal

#ifdef DEBUG
	__db_loadme();
#endif

#include "lock_alloc.incl"
}

/*
 * __lock_si_wconflict --
 *	SSI mechanism (a): a snapshot-safe WRITE on sh_obj is being granted.
 *	Walk the object's SIREAD markers and record every rw-antidependency
 *	R --rw--> W (R = a snapshot reader of this page, W = this writer).
 *	Returns DB_SNAPSHOT_UNSAFE if W becomes the pivot of a dangerous
 *	structure and must abort; otherwise sets *rwconfp when at least one
 *	edge was recorded.  The caller holds the object partition mutex; this
 *	takes the txn-region mutex (si_txn_lock) exactly as the inline scan
 *	did.  Factored out so it can ALSO run on the two WRITE grant paths that
 *	used to skip it: a re-granted WRITE we already held (a second write to
 *	the same page -- another key on the leaf, or the B-tree write descent
 *	re-locking it) and a WRITE granted after WAITING on a conflicting
 *	writer (__lock_promote, the PENDING->HELD wakeup).  Both reach a page
 *	whose SIREAD markers were never scanned, so without this the
 *	R --rw--> W edge is silently lost and a write skew commits -- the SSI
 *	second miss under write-write contention, which is why it surfaced
 *	only at high thread counts.
 */
static int
__lock_si_wconflict(env, lt, sh_locker, sh_obj, sh_off, si_txn_lock, rwconfp)
	ENV *env;
	DB_LOCKTAB *lt;
	DB_LOCKER *sh_locker;
	DB_LOCKOBJ *sh_obj;
	roff_t sh_off;
	int si_txn_lock;
	int *rwconfp;
{
	struct __db_lock *sireadlp, *next_lock;
	int ret;

	COMPQUIET(lt, NULL);
	ret = 0;
	for (sireadlp = SH_TAILQ_FIRST(&sh_obj->sireaders, __db_lock);
	    sireadlp != NULL; sireadlp = next_lock) {
		next_lock = SH_TAILQ_NEXT(sireadlp, links, __db_lock);
		if (sh_off == sireadlp->holder)
			/*
			 * Our own SIREAD marker.  A txn never forms an
			 * rw-antidependency with itself, so skip it -- but DO NOT
			 * remove it: conflict detection is at PAGE granularity, so
			 * write-locking this page does not mean we wrote the record
			 * we read.  Dropping it erased "T read this page" and let a
			 * later writer miss the edge (the cross-page miss).  The
			 * marker is reclaimed by the normal GC (__lock_sicommit /
			 * __lock_siclean_obj), which balances si_ref (#137).
			 */
			continue;
		if (LOCK_OWNER(env, sireadlp)->status == TXN_RUNNING ||
		    TXN_SI_CONCURRENT(LOCK_OWNER(env, sireadlp),
		    LOCKER_TD(env, sh_locker))) {
			/*
			 * Record R --rw--> W under the txn-region mutex so the
			 * two-flag reads and writes are atomic against a concurrent
			 * recorder and the commit-time check.
			 *
			 * "Concurrent" is TXN_SI_CONCURRENT: R committed strictly
			 * after W's snapshot.  Strict on purpose -- an inclusive
			 * test livelocked SSI under retry pressure (aborting SSI txns
			 * write no log record, so every retry's read_lsn ties with a
			 * committed reader's commit LSN; #257).  The concurrent pair
			 * that a strict test misses at equality (R read the page after
			 * W had already write-locked and scanned it) is recorded from
			 * the reader side by __lock_si_rconflict instead.  Mirrors
			 * __memp_si_rwconflict.
			 *
			 * Both fate tests below ask "can R still resolve this edge
			 * itself?", which is FALSE once R has committed AND while R
			 * is inside DB_TXN->commit past its pivot check --
			 * TXN_SI_PAST_CHECK covers both (TXN_DTL_SICHECKED is
			 * published under this same mutex).  Testing R's status
			 * alone deferred to a check that had already happened and
			 * both committed a write skew (#136).
			 */
			if (si_txn_lock)
				TXN_SYSTEM_LOCK(env);
			if (F_ISSET(LOCK_OWNER(env, sireadlp), TXN_DTL_WCONF) &&
			    TXN_SI_PAST_CHECK(LOCK_OWNER(env, sireadlp)))
				ret = DB_SNAPSHOT_UNSAFE;
			else {
				*rwconfp = 1;
				/*
				 * Set our incoming-conflict flag unless the reader
				 * will itself abort -- which it only will if it has a
				 * pivot check left.
				 */
				if (TXN_SI_PAST_CHECK(LOCK_OWNER(env, sireadlp)) ||
				    !F_ISSET(LOCK_OWNER(env, sireadlp),
				    TXN_DTL_WCONF)) {
					if (F_ISSET(LOCKER_TD(env, sh_locker),
					    TXN_DTL_RCONF))
						ret = DB_SNAPSHOT_UNSAFE;
					else
						F_SET(LOCKER_TD(env, sh_locker),
						    TXN_DTL_WCONF);
				}
				if (ret == 0)
					F_SET(LOCK_OWNER(env, sireadlp),
					    TXN_DTL_RCONF);
			}
			if (si_txn_lock)
				TXN_SYSTEM_UNLOCK(env);
			if (ret != 0)
				break;
		}
	}
	return (ret);
}

/*
 * __lock_si_rconflict --
 *	SSI: the symmetric counterpart to __lock_si_wconflict, run when a
 *	snapshot-safe SIREAD marker is being placed on sh_obj by reader R
 *	(sh_locker).  Walk the object's WRITE holders and record R --rw--> W
 *	for every concurrent writer W that already write-locks this page.
 *
 *	WHY THIS IS NEEDED.  __lock_si_wconflict only sees the SIREAD markers
 *	that EXIST when the writer scans.  If R reads the page AFTER W took and
 *	scanned its write lock, W never saw R's marker and the edge R --rw--> W
 *	was lost -- and because SIREAD is non-blocking, R's read succeeds
 *	silently and never prompts W to re-scan.  At low thread counts, where
 *	a writer takes its lock once and holds it, this is the dominant missed
 *	edge (the 2-thread write-skew residual).  Recording it here, from the
 *	reader side, closes the race: whichever of the read and the write
 *	happens second finds the other already present.
 *
 *	W is a current WRITE holder, hence RUNNING, hence always concurrent
 *	with R -- no snapshot/commit comparison is needed.  Flag protocol
 *	mirrors __lock_si_wconflict with the roles swapped: W is the write end
 *	(TXN_DTL_WCONF), R is the read end (TXN_DTL_RCONF); R aborts now only if
 *	this closes its own dangerous structure (R already a write end and past
 *	no further check), otherwise the edge is left for W's own pivot check.
 */
static int
__lock_si_rconflict(env, sh_locker, sh_obj, sh_off, si_txn_lock)
	ENV *env;
	DB_LOCKER *sh_locker;
	DB_LOCKOBJ *sh_obj;
	roff_t sh_off;
	int si_txn_lock;
{
	struct __db_lock *lp, *next_lock;
	TXN_DETAIL *rtd, *wtd;
	int ret;

	ret = 0;
	for (lp = SH_TAILQ_FIRST(&sh_obj->holders, __db_lock);
	    lp != NULL; lp = next_lock) {
		next_lock = SH_TAILQ_NEXT(lp, links, __db_lock);
		if (lp->mode != DB_LOCK_WRITE || lp->holder == sh_off)
			continue;
		if (LOCK_HOLDER(env, lp)->td_off == INVALID_ROFF)
			continue;
		wtd = LOCK_OWNER(env, lp);		/* write end */
		/*
		 * Only another snapshot-safe writer forms an SSI edge: a
		 * non-SSI writer has no pivot machinery, and its write is
		 * serialized by the normal write lock, not by SSI.  A running
		 * writer that is not snapshot-safe has visible_lsn == MAX and
		 * no RCONF/WCONF handling, so skip it.
		 */
		if (wtd->status != TXN_RUNNING)
			continue;	/* not a concurrent writer */
		rtd = LOCKER_TD(env, sh_locker);	/* read end (us) */
		if (si_txn_lock)
			TXN_SYSTEM_LOCK(env);
		/*
		 * Set R's incoming read-conflict flag; if R is already a write
		 * end it becomes the pivot and must abort now (it is the txn
		 * doing the acquire, so it is the natural one to resolve).
		 */
		if (F_ISSET(rtd, TXN_DTL_WCONF))
			ret = DB_SNAPSHOT_UNSAFE;
		else {
			F_SET(rtd, TXN_DTL_RCONF);
			/*
			 * Mark W as a write end.  If W already carries the read
			 * end it is now a pivot, but W is RUNNING and will reach
			 * its own commit pivot check, so leave the resolution to
			 * W rather than aborting R for W's structure.
			 */
			F_SET(wtd, TXN_DTL_WCONF);
		}
		if (si_txn_lock)
			TXN_SYSTEM_UNLOCK(env);
		if (ret != 0)
			break;
	}
	return (ret);
}

/*
 * __lock_get_internal --
 *	All the work for lock_get (and for the GET option of lock_vec) is done
 *	inside of lock_get_internal.
 *
 * PUBLIC: int  __lock_get_internal __P((DB_LOCKTAB *, DB_LOCKER *, u_int32_t,
 * PUBLIC:     const DBT *, db_lockmode_t, db_timeout_t, DB_LOCK *));
 */
int
__lock_get_internal(lt, sh_locker, flags, obj, lock_mode, timeout, lock)
	DB_LOCKTAB *lt;
	DB_LOCKER *sh_locker;
	u_int32_t flags;
	const DBT *obj;
	db_lockmode_t lock_mode;
	db_timeout_t timeout;
	DB_LOCK *lock;
{
	struct __db_lock *newl, *lp, *sireadlp, *next_lock;
	ENV *env;
	DB_LOCKOBJ *sh_obj;
	DB_LOCKREGION *region;
	DB_THREAD_INFO *ip;
	u_int32_t ndx, part_id;
	int did_abort, ihold, grant_dirty, no_dd, ret, rwconf, safe_si, t_ret;
	int si_txn_lock, sapromote, sareader;
	roff_t holder, sh_off;

	/*
	 * We decide what action to take based on what locks are already held
	 * and what locks are in the wait queue.
	 */
	enum {
		GRANT,		/* Grant the lock. */
		UPGRADE,	/* Upgrade the lock. */
		HEAD,		/* Wait at head of wait queue. */
		SECOND,		/* Wait as the second waiter. */
		TAIL		/* Wait at tail of the wait queue. */
	} action;

	env = lt->env;
	region = lt->reginfo.primary;

	/* Check if locks have been globally turned off. */
	if (F_ISSET(env->dbenv, DB_ENV_NOLOCKING))
		return (0);

	if (sh_locker == NULL) {
		__db_errx(env, DB_STR("2036", "Locker does not exist"));
		return (EINVAL);
	}

	DB_ASSERT(env, lock_mode == DB_LOCK_WAIT || !LF_ISSET(DB_LOCK_SWITCH));

	no_dd = ret = 0;
	newl = NULL;
	sh_obj = NULL;

	/* SSI: snapshot-safe bookkeeping is strictly opt-in. */
	safe_si = LF_ISSET(DB_LOCK_SNAPSHOT_SAFE) ? 1 : 0;
	LF_CLR(DB_LOCK_SNAPSHOT_SAFE);
	if (safe_si)
		DB_ASSERT(env, sh_locker->td_off != INVALID_ROFF);

	/*
	 * Must the SSI branch below acquire the txn-region latch itself, or does
	 * our caller already hold that very latch?
	 *
	 * The lock, txn and log "regions" are not separate regions: each lives
	 * in the environment region and sets its own mtx_region to the SAME
	 * mutex, ((REGENV *)env->reginfo->primary)->mtx_regenv -- see
	 * __lock_region_init (lock_region.c), __txn_init (txn_region.c) and
	 * __log_init (log.c).  TXN_SYSTEM_LOCK and LOCK_SYSTEM_LOCK therefore
	 * name ONE physical mutex, and LOCK_SYSTEM_LOCK actually acquires it in
	 * exactly one case: a single lock partition (lock.h -- with more than
	 * one partition it is a no-op and the per-partition mutex serializes
	 * instead).
	 *
	 * Every caller of this function holds LOCK_SYSTEM_LOCK across the call
	 * (__lock_get, __lock_get_api, __lock_vec, __lock_get_list).  So with
	 * one partition the txn-region latch is ALREADY held by this thread on
	 * entry, and re-acquiring a non-recursive latch would hang this thread
	 * against itself forever -- a real self-deadlock for the supported
	 * DB_ENV->set_lk_partitions(1) configuration (and the default on a
	 * single-CPU machine, __lock_env_create).  Skip the redundant
	 * acquisition, and the matching release with it.
	 *
	 * Mutual exclusion is a property of the latch being HELD, not of who
	 * called MUTEX_LOCK: in the skipped case the flag read-modify-write
	 * below is covered by the caller's hold, whose interval strictly
	 * CONTAINS the interval we would otherwise have carved out, so the
	 * serialization against __txn_commit's pivot check + TXN_DTL_SICHECKED
	 * publish, __txn_end's status store and __memp_si_rwconflict (issue
	 * #136) is preserved -- indeed widened, never narrowed.
	 *
	 * This is the same idiom the surrounding code already uses for the very
	 * same aliasing (see the region->part_t_size != 1 guards around
	 * LOCK_REGION_LOCK in __lock_put_internal and __lock_getobj, and the
	 * part_t_size == 1 "goto alloc" in lock_alloc.incl); the SSI branch was
	 * the one site that omitted it.
	 */
	si_txn_lock = TXN_ON(env) && region->part_t_size != 1;
	if (safe_si && TXN_ON(env) && region->part_t_size == 1) {
		/*
		 * Teeth for the reasoning above, in DIAGNOSTIC builds only: the
		 * two latches really are one mutex, and it really is held here.
		 * If a future change stops aliasing them, or stops holding
		 * LOCK_SYSTEM_LOCK across this call, this fires instead of
		 * silently dropping the #136 serialization.
		 */
		DB_ASSERT(env, region->mtx_region == ((DB_TXNREGION *)
		    env->tx_handle->reginfo.primary)->mtx_region);
		MUTEX_REQUIRED(env, region->mtx_region);
	}

	/* Check that the lock mode is valid.  */
	if (lock_mode >= (db_lockmode_t)region->nmodes) {
		__db_errx(env, DB_STR_A("2037",
		    "DB_ENV->lock_get: invalid lock mode %lu", "%lu"),
		    (u_long)lock_mode);
		return (EINVAL);
	}

again:	if (obj == NULL) {
		DB_ASSERT(env, LOCK_ISSET(*lock));
		lp = R_ADDR(&lt->reginfo, lock->off);
		DB_ASSERT(env, lock->gen == lp->gen);
		sh_obj = SH_OFF_TO_PTR(lp, lp->obj, DB_LOCKOBJ);
		ndx = sh_obj->indx;
		OBJECT_LOCK_NDX(lt, region, ndx);
	} else {
		/* Allocate a shared memory new object. */
		OBJECT_LOCK(lt, region, obj, lock->ndx);
		ndx = lock->ndx;
		if ((ret = __lock_getobj(lt,
		    obj, lock->ndx, !LF_ISSET(DB_LOCK_CHECK), &sh_obj)) != 0)
			goto err;
#ifdef DIAGNOSTIC
		if (sh_obj == NULL) {
			ret = ENOENT;
			goto err;
		}
		if (LF_ISSET(DB_LOCK_UPGRADE)) {
			DB_ASSERT(env, LOCK_ISSET(*lock));
			lp = R_ADDR(&lt->reginfo, lock->off);
			DB_ASSERT(env, lock->gen == lp->gen);
			DB_ASSERT(env,
			    SH_OFF_TO_PTR(lp, lp->obj, DB_LOCKOBJ) == sh_obj);
		}
#endif
	}

#ifdef HAVE_STATISTICS
	if (LF_ISSET(DB_LOCK_UPGRADE))
		STAT_INC_VERB(env, lock, upgrade,
		    lt->obj_stat[ndx].st_nupgrade,
		    (DBT *) obj, sh_locker->id);
	else if (!LF_ISSET(DB_LOCK_SWITCH | DB_LOCK_CHECK))
		STAT_INC_VERB(env, lock, request,
		    lt->obj_stat[ndx].st_nrequests,
		    (DBT *) obj, sh_locker->id);
#endif

	/*
	 * Figure out if we can grant this lock or if it should wait.
	 * By default, we can grant the new lock if it does not conflict with
	 * anyone on the holders list OR anyone on the waiters list.
	 * The reason that we don't grant if there's a conflict is that
	 * this can lead to starvation (a writer waiting on a popularly
	 * read item will never be granted).  The downside of this is that
	 * a waiting reader can prevent an upgrade from reader to writer,
	 * which is not uncommon.
	 *
	 * There are two exceptions to the no-conflict rule.  First, if
	 * a lock is held by the requesting locker AND the new lock does
	 * not conflict with any other holders, then we grant the lock.
	 * The most common place this happens is when the holder has a
	 * WRITE lock and a READ lock request comes in for the same locker.
	 * If we do not grant the read lock, then we guarantee deadlock.
	 * Second, dirty readers are granted if at all possible while
	 * avoiding starvation, see below.
	 *
	 * In case of conflict, we put the new lock on the end of the waiters
	 * list, unless we are upgrading or this is a dirty reader in which
	 * case the locker goes at or near the front of the list.
	 */
	ihold = 0;
	grant_dirty = 0;
	rwconf = 0;
	sapromote = 0;
	sareader = 0;
	holder = 0;

	/*
	 * DB_LOCK_WAIT is is a special case used by the queue
	 * access method when we want to get an entry which is past
	 * the end of the queue.  With CDB we have a DB_READ_LOCK and
	 * need to switch it to DB_LOCK_WAIT. Otherwise we insert a
	 * DB_LOCK_WAIT and and then after releasing the metadata
	 * page wait on it and join the waiters queue.  This must be
	 * done as a single operation so that another locker cannot
	 * get in and fail to wake us up.
	 */
	if (lock_mode == DB_LOCK_WAIT)
		lp = NULL;
	else
		lp = SH_TAILQ_FIRST(&sh_obj->holders, __db_lock);

	sh_off = R_OFFSET(&lt->reginfo, sh_locker);
	for (; lp != NULL; lp = SH_TAILQ_NEXT(lp, links, __db_lock)) {
		if (sh_off == lp->holder) {
			if (lp->mode == lock_mode &&
			    lp->status == DB_LSTAT_HELD) {
				if (LF_ISSET(DB_LOCK_UPGRADE))
					goto upgrade;

#ifdef DIAGNOSTIC
				if (LF_ISSET(DB_LOCK_CHECK))
					goto done;
#endif

				/*
				 * SSI: a WRITE lock we ALREADY hold is being
				 * re-granted for a second write to this page (another
				 * key on the same leaf, or the B-tree write descent
				 * re-locking it).  The rw-conflict scan runs only on a
				 * fresh grant (lp == NULL below), so without this a
				 * SIREAD marker another reader placed on this page
				 * AFTER our first write-lock is never seen and the edge
				 * R --rw--> us is lost (an SSI write-skew miss under
				 * write-write contention).  Scan BEFORE bumping the
				 * refcount so an abort leaves no dangling reference.
				 */
				if (safe_si && lp->mode == DB_LOCK_WRITE &&
				    (ret = __lock_si_wconflict(env, lt, sh_locker,
				    sh_obj, sh_off, si_txn_lock, &rwconf)) != 0)
					goto err;
				/*
				 * Lock is held, so we can increment the
				 * reference count and return this lock
				 * to the caller.  We do not count reference
				 * increments towards the locks held by
				 * the locker.
				 */
				lp->refcount++;
				lock->off = R_OFFSET(&lt->reginfo, lp);
				lock->gen = lp->gen;
				lock->mode = lp->mode;
				goto done;
			} else if (safe_si && lp->mode == DB_LOCK_WRITE &&
			    lock_mode == DB_LOCK_SIREAD) {
				/*
				 * SSI: this locker already holds WRITE on the
				 * object, so a snapshot-read marker is
				 * redundant -- grant trivially.
				 */
				LOCK_INIT(*lock);
				goto done;
			} else {
				ihold = 1;
			}
		} else if (__lock_same_family(lt,
		    R_ADDR(&lt->reginfo, lp->holder), sh_locker))
			ihold = 1;
		else if (CONFLICTS(lt, region, lp->mode, lock_mode))
			break;
		else if (lp->mode == DB_LOCK_READ ||
		     lp->mode == DB_LOCK_WWRITE) {
			grant_dirty = 1;
			holder = lp->holder;
		}
	}

	/*
	 * SSI: when a snapshot-safe writer (or reader) acquires a lock and the
	 * object has snapshot readers, record rw-antidependencies.  A reader
	 * R that read a version now being written by W creates an edge
	 * R --rw--> W.  A transaction that is both the read end and the write
	 * end of such edges (a "pivot") may produce a serializability anomaly
	 * and is aborted with DB_SNAPSHOT_UNSAFE.
	 */
	if (safe_si && lp == NULL &&
	    (lock_mode == DB_LOCK_WRITE || lock_mode == DB_LOCK_SIREAD)) {
		/*
		 * SSI pivot flags (TXN_DTL_RCONF/TXN_DTL_WCONF) and the txn
		 * status reads in this walk are shared with __txn_commit's
		 * pivot check and __txn_end's status transition.  Under multiple
		 * lock partitions the partition mutex held here does not exclude
		 * a flag write from a writer in a different partition, nor the
		 * lock-free commit-time read.  __lock_si_wconflict serializes
		 * *only the flag read-modify-write* on the txn-region mutex; it is
		 * taken and released tightly around the flag ops, never across a
		 * list change (the partition mutex already protects that), so it
		 * cannot nest with per-lock or region mutexes.  Ordering
		 * partition -> txn-region is non-circular.
		 *
		 * With a SINGLE partition there is no partition mutex; the caller
		 * already holds the lock-region mutex, which IS the txn-region
		 * mutex (both are renv->mtx_regenv), so it is that hold which
		 * serializes the flag ops and si_txn_lock is 0 -- see the long
		 * comment where si_txn_lock is computed.
		 */
		if (lock_mode == DB_LOCK_WRITE) {
			if ((ret = __lock_si_wconflict(env, lt, sh_locker,
			    sh_obj, sh_off, si_txn_lock, &rwconf)) != 0)
				goto err;
		} else {
			/* SIREAD: if we already hold a marker here, reuse it. */
			for (sireadlp =
			    SH_TAILQ_FIRST(&sh_obj->sireaders, __db_lock);
			    sireadlp != NULL; sireadlp = next_lock) {
				next_lock =
				    SH_TAILQ_NEXT(sireadlp, links, __db_lock);
				if (sh_off == sireadlp->holder) {
					sireadlp->refcount++;
					lock->off =
					    R_OFFSET(&lt->reginfo, sireadlp);
					lock->gen = sireadlp->gen;
					lock->mode = sireadlp->mode;
					goto done;
				}
			}
		}
		/*
		 * Note: obsolete SIREAD markers are reclaimed by
		 * __lock_sicleanup (run without a partition mutex held), not
		 * here -- computing the oldest reader needs the txn system
		 * lock, which must not be taken under a partition mutex.
		 */
	}

#ifdef DIAGNOSTIC
	if (LF_ISSET(DB_LOCK_CHECK)) {
		ret = ENOENT;
		goto err;
	}
#endif

	/*
	 * If there are conflicting holders we will have to wait.  If we
	 * already hold a lock on this object or are doing an upgrade or
	 * this is a dirty reader it goes to the head of the queue, everyone
	 * else to the back.
	 */
	if (lp != NULL) {
		if (ihold || LF_ISSET(DB_LOCK_UPGRADE) ||
		    lock_mode == DB_LOCK_READ_UNCOMMITTED)
			action = HEAD;
		else
			action = TAIL;
	} else {
		if (LF_ISSET(DB_LOCK_UPGRADE))
			action = UPGRADE;
		else if (lock_mode == DB_LOCK_WAIT)
			action = TAIL;
		else if (ihold)
			action = GRANT;
		else {
			/*
			 * Look for conflicting waiters.
			 */
			SH_TAILQ_FOREACH(lp, &sh_obj->waiters, links, __db_lock)
				if (lp->holder != sh_off &&
				    CONFLICTS(lt, region, lp->mode, lock_mode))
					break;

			/*
			 * If there are no conflicting holders or waiters,
			 * then we grant. Normally when we wait, we
			 * wait at the end (TAIL).  However, the goal of
			 * DIRTY_READ locks to allow forward progress in the
			 * face of updating transactions, so we try to allow
			 * all DIRTY_READ requests to proceed as rapidly
			 * as possible, so long as we can prevent starvation.
			 *
			 * When determining how to queue a DIRTY_READ
			 * request:
			 *
			 *	1. If there is a waiting upgrading writer,
			 *	   then we enqueue the dirty reader BEHIND it
			 *	   (second in the queue).
			 *	2. Else, if the current holders are either
			 *	   READ or WWRITE, we grant
			 *	3. Else queue SECOND i.e., behind the first
			 *	   waiter.
			 *
			 * The end result is that dirty_readers get to run
			 * so long as other lockers are blocked.  Once
			 * there is a locker which is only waiting on
			 * dirty readers then they queue up behind that
			 * locker so that it gets to run.  In general
			 * this locker will be a WRITE which will shortly
			 * get downgraded to a WWRITE, permitting the
			 * DIRTY locks to be granted.
			 */
			if (lp == NULL)
				action = GRANT;
			else if (grant_dirty &&
			    lock_mode == DB_LOCK_READ_UNCOMMITTED) {
				/*
				 * An upgrade will be at the head of the
				 * queue.
				 */
				lp = SH_TAILQ_FIRST(
				     &sh_obj->waiters, __db_lock);
				if (lp->mode == DB_LOCK_WRITE &&
				     lp->holder == holder)
					action = SECOND;
				else
					action = GRANT;
			} else if (lock_mode == DB_LOCK_READ_UNCOMMITTED)
				action = SECOND;
			else
				action = TAIL;
		}
	}

	switch (action) {
	case HEAD:
	case TAIL:
	case SECOND:
		if (LF_ISSET(DB_LOCK_NOWAIT) && lock_mode != DB_LOCK_WAIT) {
			ret = DB_LOCK_NOTGRANTED;
			STAT_INC_VERB(env, lock, nowait_notgranted,
			    region->stat.st_lock_nowait,
			    (DBT *) obj, sh_locker->id);
			goto err;
		}
		/* FALLTHROUGH */
	case GRANT:
		part_id = LOCK_PART(region, ndx);
		/* Allocate a new lock. */
		if ((newl = SH_TAILQ_FIRST(
		    &FREE_LOCKS(lt, part_id), __db_lock)) == NULL) {
			if ((ret = __lock_alloclock(lt, part_id)) != 0)
				goto err;
			/* Allocation dropped the mutex, start over. */
			OBJECT_UNLOCK(lt, region, ndx);
			sh_obj = NULL;
			goto again;
		}
		SH_TAILQ_REMOVE(
		    &FREE_LOCKS(lt, part_id), newl, links, __db_lock);

#ifdef HAVE_STATISTICS
		/*
		 * Keep track of the maximum number of locks allocated
		 * in each partition and the maximum number of locks
		 * used by any one bucket.
		 */
		if (++lt->obj_stat[ndx].st_nlocks >
		    lt->obj_stat[ndx].st_maxnlocks)
			lt->obj_stat[ndx].st_maxnlocks =
			    lt->obj_stat[ndx].st_nlocks;
		if (++lt->part_array[part_id].part_stat.st_nlocks >
		    lt->part_array[part_id].part_stat.st_maxnlocks)
			lt->part_array[part_id].part_stat.st_maxnlocks =
			    lt->part_array[part_id].part_stat.st_nlocks;
#endif

		newl->holder = R_OFFSET(&lt->reginfo, sh_locker);
		newl->refcount = 1;
		newl->mode = lock_mode;
		newl->obj = (roff_t)SH_PTR_TO_OFF(newl, sh_obj);
		newl->indx = sh_obj->indx;
		newl->mtx_lock = MUTEX_INVALID;
		/*
		 * Now, insert the lock onto its locker's list.
		 * If the locker does not currently hold any locks,
		 * there's no reason to run a deadlock
		 * detector, save that information.
		 */
		no_dd = sh_locker->master_locker == INVALID_ROFF &&
		    SH_LIST_FIRST(
		    &sh_locker->child_locker, __db_locker) == NULL &&
		    SH_LIST_FIRST(&sh_locker->heldby, __db_lock) == NULL;

		SH_LIST_INSERT_HEAD(
		    &sh_locker->heldby, newl, locker_links, __db_lock);

		break;

	case UPGRADE:
upgrade:	lp = R_ADDR(&lt->reginfo, lock->off);
		DB_ASSERT(env, lock->gen == lp->gen);
		if (IS_WRITELOCK(lock_mode) && !IS_WRITELOCK(lp->mode))
			sh_locker->nwrites++;
		lp->mode = lock_mode;
		/* If we are upgrading to a WAIT we must wait. */
		if (lock_mode != DB_LOCK_WAIT) {
			/*
			 * SSI: an in-place upgrade to WRITE (e.g. READ/WWRITE ->
			 * WRITE) does not run the fresh-grant rw-conflict scan, so
			 * a SIREAD marker on this page would be missed and the
			 * edge R --rw--> us lost.  Scan on the upgrade too.
			 */
			if (safe_si && lock_mode == DB_LOCK_WRITE &&
			    (ret = __lock_si_wconflict(env, lt, sh_locker,
			    sh_obj, sh_off, si_txn_lock, &rwconf)) != 0)
				goto err;
			goto done;
		}
		if (lp->status != DB_LSTAT_WAITING) {
			/* We have already been granted. */
			MUTEX_LOCK(env, lp->mtx_lock);
			newl = lp;
			if (lp->status == DB_LSTAT_EXPIRED)
				goto expired;
			DB_ASSERT(env, lp->status == DB_LSTAT_PENDING);
			SH_TAILQ_REMOVE(
			    &sh_obj->holders, newl, links, __db_lock);
			newl->links.stqe_prev = -1;
			goto done;
		}
		COMPQUIET(action, UPGRADE);
	}

	switch (action) {
	case GRANT:
		newl->status = DB_LSTAT_HELD;
		if (safe_si && lock_mode == DB_LOCK_SIREAD) {
			if (SH_TAILQ_FIRST(
			    &sh_obj->sireaders, __db_lock) == NULL)
				SH_TAILQ_INSERT_TAIL(
				    &SI_OBJS(lt, part_id), sh_obj, si_links);
			SH_TAILQ_INSERT_TAIL(&sh_obj->sireaders, newl, links);
			/*
			 * Count the detail reference this marker holds, symmetric
			 * with the decrements in __lock_sicommit/__lock_siclean_obj
			 * (both guard td_off).  Without the same guard the increment
			 * could land on a bogus detail (INVALID_ROFF) while the
			 * decrement is skipped -- an si_ref undercount that frees a
			 * live-marker detail (use-after-free).
			 */
			if (sh_locker->td_off != INVALID_ROFF)
				(void)atomic_inc(env,
				    &LOCKER_TD(env, sh_locker)->si_ref);
			(void)atomic_inc(env, &region->nsireaders);	/* SSI GC hint. */
			/*
			 * SSI: close the SIREAD-after-WRITE-scan race.  A writer that
			 * already holds this page scanned the sireaders list BEFORE
			 * our marker existed, so it could not record R --rw--> W.
			 * Defer the reader-side scan of the WRITE holders to after
			 * out: has fully accounted this marker (same discipline as the
			 * promote path): if it makes us the pivot we return
			 * DB_SNAPSHOT_UNSAFE with the marker HELD and let the caller
			 * abort, which detaches it through __lock_sicommit.
			 */
			sareader = 1;
		} else
			SH_TAILQ_INSERT_TAIL(&sh_obj->holders, newl, links);
		break;
	case UPGRADE:
		DB_ASSERT(env, lock_mode == DB_LOCK_WAIT);
		/* FALLTHROUGH */
	case HEAD:
	case TAIL:
	case SECOND:
		if ((lp =
		    SH_TAILQ_FIRST(&sh_obj->waiters, __db_lock)) == NULL) {
			LOCK_DD(env, region);
			SH_TAILQ_INSERT_HEAD(&region->dd_objs,
				    sh_obj, dd_links, __db_lockobj);
			UNLOCK_DD(env, region);
		}
		switch (action) {
		case HEAD:
			SH_TAILQ_INSERT_HEAD(
			     &sh_obj->waiters, newl, links, __db_lock);
			break;
		case SECOND:
			SH_TAILQ_INSERT_AFTER(
			     &sh_obj->waiters, lp, newl, links, __db_lock);
			break;
		case TAIL:
			SH_TAILQ_INSERT_TAIL(&sh_obj->waiters, newl, links);
			break;
		case UPGRADE:
			/* The lock is already in the queue. */
			newl = R_ADDR(&lt->reginfo, lock->off);
			break;
		default:
			DB_ASSERT(env, 0);
		}

		/*
		 * First check to see if this txn has expired.
		 * If not then see if the lock timeout is past
		 * the expiration of the txn, if it is, use
		 * the txn expiration time.  lk_expire is passed
		 * to avoid an extra call to get the time.
		 */
		timespecclear(&sh_locker->lk_expire);
		if (__clock_expired(env,
		    &sh_locker->lk_expire, &sh_locker->tx_expire)) {
			newl->status = DB_LSTAT_EXPIRED;
			sh_locker->lk_expire = sh_locker->tx_expire;

			/* We are done. */
			goto expired;
		}

		/*
		 * If a timeout was specified in this call then it
		 * takes priority.  If a lock timeout has been specified
		 * for this transaction then use that, otherwise use
		 * the global timeout value.
		 */
		if (!LF_ISSET(DB_LOCK_SET_TIMEOUT)) {
			if (F_ISSET(sh_locker, DB_LOCKER_TIMEOUT))
				timeout = sh_locker->lk_timeout;
			else
				timeout = region->lk_timeout;
		}

		/*
		 * For queue we insert the WAIT lock and don't wait on it.
		 * That way we can unpin the metadata page first and then
		 * block.
		 */
		if (lock_mode == DB_LOCK_WAIT && LF_ISSET(DB_LOCK_NOWAIT)) {
			newl->mtx_lock = sh_locker->mtx_locker;
			newl->status = DB_LSTAT_WAITING;
			goto out;
		}

		if (timeout != 0)
			__clock_set_expires(env,
			    &sh_locker->lk_expire, timeout);
		else
			timespecclear(&sh_locker->lk_expire);

		if (timespecisset(&sh_locker->tx_expire) &&
			(timeout == 0 || __clock_expired(env,
			    &sh_locker->lk_expire, &sh_locker->tx_expire)))
				sh_locker->lk_expire = sh_locker->tx_expire;
		if (timespecisset(&sh_locker->lk_expire) &&
		    (!timespecisset(&region->next_timeout) ||
		    timespeccmp(
		    &region->next_timeout, &sh_locker->lk_expire, >)))
			region->next_timeout = sh_locker->lk_expire;

in_abort:	newl->status = DB_LSTAT_WAITING;
		newl->mtx_lock = sh_locker->mtx_locker;
		STAT(lt->obj_stat[ndx].st_lock_wait++);
		/* We are about to block, deadlock detector must run. */
		region->need_dd = 1;

		OBJECT_UNLOCK(lt, region, sh_obj->indx);

		/* If we are switching drop the lock we had. */
		if (LF_ISSET(DB_LOCK_SWITCH) &&
		    (ret = __lock_put_nolock(env, lock, &ihold, 0)) != 0) {
			OBJECT_LOCK_NDX(lt, region, sh_obj->indx);
			(void)__lock_remove_waiter(
			    lt, sh_obj, newl, DB_LSTAT_FREE);
			goto err;
		}

		LOCK_SYSTEM_UNLOCK(lt, region);

		/*
		 * Before waiting, see if the deadlock detector should run.
		 */
		if (region->detect != DB_LOCK_NORUN && !no_dd)
			(void)__lock_detect(env, region->detect, &did_abort);
#ifdef HAVE_DST
		/*
		 * BUGGIFY lock.dd_wait_now: run the deadlock detector before
		 * this thread blocks even in the no_dd case (the locker holds
		 * no locks yet, so it is in no cycle).  Legal-but-pessimal: the
		 * detector is a read-only cycle finder that aborts only on a
		 * genuine deadlock, so running it here finds nothing to abort
		 * for this locker and cannot change a result -- it just drives
		 * the detector on the blocking path far more often, surfacing
		 * detector-vs-block races.  Only when detection is enabled.
		 */
		else if (region->detect != DB_LOCK_NORUN &&
		    DB_BUGGIFY(BUGGIFY_LOCK_DD_WAIT_NOW))
			(void)__lock_detect(env, region->detect, &did_abort);
#endif

		ip = NULL;
		if (env->thr_hashtab != NULL &&
		     (ret = __env_set_state(env, &ip, THREAD_BLOCKED)) != 0) {
			LOCK_SYSTEM_LOCK(lt, region);
			OBJECT_LOCK_NDX(lt, region, ndx);
			goto err;
		}

		PERFMON2(env, lock, suspend, (DBT *) obj, lock_mode);
		MUTEX_LOCK(env, newl->mtx_lock);
		PERFMON2(env, lock, resume, (DBT *) obj, lock_mode);

		if (ip != NULL)
			ip->dbth_state = THREAD_ACTIVE;

		LOCK_SYSTEM_LOCK(lt, region);
		OBJECT_LOCK_NDX(lt, region, ndx);

		/* Turn off lock timeout. */
		if (newl->status != DB_LSTAT_EXPIRED)
			timespecclear(&sh_locker->lk_expire);

		switch (newl->status) {
		case DB_LSTAT_ABORTED:
			/*
			 * If we raced with the deadlock detector and it
			 * mistakenly picked this transaction to abort again
			 * ignore the abort and request the lock again.
			 */
			if (F_ISSET(sh_locker, DB_LOCKER_INABORT))
				goto in_abort;
			ret = DB_LOCK_DEADLOCK;
			goto err;
		case DB_LSTAT_EXPIRED:
expired:		ret = __lock_put_internal(lt, newl,
			    ndx, DB_LOCK_UNLINK | DB_LOCK_FREE);
			newl = NULL;
			if (ret != 0)
				goto err;
#ifdef HAVE_STATISTICS
			if (timespeccmp(
			    &sh_locker->lk_expire, &sh_locker->tx_expire, ==))
				STAT_INC(env, lock, txntimeout,
				    lt->obj_stat[ndx].st_ntxntimeouts,
				    (DBT *) obj);
			else
				STAT_INC(env, lock, locktimeout,
				    lt->obj_stat[ndx].st_nlocktimeouts,
				    (DBT *) obj);
#endif
			ret = DB_LOCK_NOTGRANTED;
			timespecclear(&sh_locker->lk_expire);
			goto err;
		case DB_LSTAT_PENDING:
			if (LF_ISSET(DB_LOCK_UPGRADE)) {
				/*
				 * The lock just granted got put on the holders
				 * list.  Since we're upgrading some other lock,
				 * we've got to remove it here.
				 */
				SH_TAILQ_REMOVE(
				    &sh_obj->holders, newl, links, __db_lock);
				/*
				 * Ensure the object is not believed to be on
				 * the object's lists, if we're traversing by
				 * locker.
				 */
				newl->links.stqe_prev = -1;
				if (newl->mode == DB_LOCK_WAIT)
					goto done;
				goto upgrade;
			} else {
				newl->status = DB_LSTAT_HELD;
				/*
				 * SSI: this WRITE was granted AFTER WAITING on a
				 * conflicting writer (promotion via __lock_promote).
				 * The fresh-grant rw-conflict scan (lp == NULL, far
				 * above) never ran for it, so any SIREAD marker placed
				 * on this page while we waited -- or that we would have
				 * seen had we not blocked -- was never checked, and the
				 * edge R --rw--> us is silently lost.  Write-write waits
				 * on one page are common at high thread counts, which is
				 * why this miss surfaced only then.  Defer the scan to
				 * after out: has fully accounted this lock; if it finds
				 * us a pivot we return DB_SNAPSHOT_UNSAFE with the lock
				 * HELD -- the caller aborts the txn, which releases it
				 * through the normal path (no manual release here, which
				 * is what mis-accounted nlocks before).
				 */
				if (safe_si && newl->mode == DB_LOCK_WRITE)
					sapromote = 1;
			}
			break;
		case DB_LSTAT_FREE:
		case DB_LSTAT_HELD:
		case DB_LSTAT_WAITING:
		default:
			__db_errx(env, DB_STR_A("2038",
			    "Unexpected lock status: %d", "%d"),
			    (int)newl->status);
			ret = __env_panic(env, EINVAL);
			goto err;
		}
	}

out:	lock->off = R_OFFSET(&lt->reginfo, newl);
	lock->gen = newl->gen;
	lock->mode = newl->mode;
	sh_locker->nlocks++;
	if (IS_WRITELOCK(newl->mode)) {
		sh_locker->nwrites++;
		if (newl->mode == DB_LOCK_WWRITE)
			F_SET(sh_locker, DB_LOCKER_DIRTY);
	}

	/*
	 * SSI: run the deferred rw-conflict scan for a WRITE granted after
	 * WAITING (promotion).  The lock is now fully accounted and HELD; if the
	 * scan makes us the pivot we return DB_SNAPSHOT_UNSAFE with the lock held
	 * and let the caller abort the txn (which releases it the normal way).
	 * The partition mutex is still held here.
	 */
	if (sapromote) {
		int saret = __lock_si_wconflict(env, lt, sh_locker,
		    sh_obj, sh_off, si_txn_lock, &rwconf);
		if (saret != 0) {
			OBJECT_UNLOCK(lt, region, ndx);
			return (saret);
		}
	}

	/*
	 * SSI: run the deferred reader-side rw-conflict scan for a freshly
	 * granted SIREAD marker (see the GRANT case).  The marker is now fully
	 * accounted and HELD; if it makes us the pivot we return
	 * DB_SNAPSHOT_UNSAFE and let the caller abort.
	 */
	if (sareader) {
		int saret = __lock_si_rconflict(env, sh_locker,
		    sh_obj, sh_off, si_txn_lock);
		if (saret != 0) {
			OBJECT_UNLOCK(lt, region, ndx);
			return (saret);
		}
	}

	OBJECT_UNLOCK(lt, region, ndx);
	return (0);

err:	if (!LF_ISSET(DB_LOCK_UPGRADE | DB_LOCK_SWITCH))
		LOCK_INIT(*lock);

done:	if (newl != NULL &&
	     (t_ret = __lock_freelock(lt, newl, sh_locker,
	     DB_LOCK_FREE | DB_LOCK_UNLINK)) != 0 && ret == 0)
		ret = t_ret;
	OBJECT_UNLOCK(lt, region, ndx);

	return (ret);
}

/*
 * __lock_put_pp --
 *	ENV->lock_put pre/post processing.
 *
 * PUBLIC: int  __lock_put_pp __P((DB_ENV *, DB_LOCK *));
 */
int
__lock_put_pp(dbenv, lock)
	DB_ENV *dbenv;
	DB_LOCK *lock;
{
	DB_THREAD_INFO *ip;
	ENV *env;
	int ret;

	env = dbenv->env;

	ENV_REQUIRES_CONFIG(env,
	    env->lk_handle, "DB_LOCK->lock_put", DB_INIT_LOCK);

	ENV_ENTER(env, ip);
	REPLICATION_WRAP(env, (__lock_put(env, lock)), 0, ret);
	ENV_LEAVE(env, ip);
	return (ret);
}

/*
 * __lock_put --
 *
 * PUBLIC: int  __lock_put __P((ENV *, DB_LOCK *));
 *  Internal lock_put interface.
 */
int
__lock_put(env, lock)
	ENV *env;
	DB_LOCK *lock;
{
	DB_LOCKTAB *lt;
	int ret, run_dd;

	if (IS_RECOVERING(env))
		return (0);

	lt = env->lk_handle;

	LOCK_SYSTEM_LOCK(lt, (DB_LOCKREGION *)lt->reginfo.primary);
	ret = __lock_put_nolock(env, lock, &run_dd, 0);
	LOCK_SYSTEM_UNLOCK(lt, (DB_LOCKREGION *)lt->reginfo.primary);

	/*
	 * Only run the lock detector if put told us to AND we are running
	 * in auto-detect mode.  If we are not running in auto-detect, then
	 * a call to lock_detect here will 0 the need_dd bit, but will not
	 * actually abort anything.
	 */
	if (ret == 0 && run_dd)
		(void)__lock_detect(env,
		    ((DB_LOCKREGION *)lt->reginfo.primary)->detect, NULL);
	return (ret);
}

static int
__lock_put_nolock(env, lock, runp, flags)
	ENV *env;
	DB_LOCK *lock;
	int *runp;
	u_int32_t flags;
{
	struct __db_lock *lockp;
	DB_LOCKREGION *region;
	DB_LOCKTAB *lt;
	int ret;

	/* Check if locks have been globally turned off. */
	if (F_ISSET(env->dbenv, DB_ENV_NOLOCKING))
		return (0);

	lt = env->lk_handle;
	region = lt->reginfo.primary;

	lockp = R_ADDR(&lt->reginfo, lock->off);
	DB_ASSERT(env, lock->gen == lockp->gen);
	if (lock->gen != lockp->gen) {
		__db_errx(env, __db_lock_invalid, "DB_LOCK->lock_put");
		LOCK_INIT(*lock);
		return (EINVAL);
	}

	OBJECT_LOCK_NDX(lt, region, lock->ndx);
	ret = __lock_put_internal(lt,
	    lockp, lock->ndx, flags | DB_LOCK_UNLINK | DB_LOCK_FREE);
	OBJECT_UNLOCK(lt, region, lock->ndx);

	LOCK_INIT(*lock);

	*runp = 0;
	if (ret == 0 && region->detect != DB_LOCK_NORUN &&
	     (region->need_dd || timespecisset(&region->next_timeout)))
		*runp = 1;

	return (ret);
}

/*
 * __lock_downgrade --
 *
 * Used to downgrade locks.  Currently this is used in three places: 1) by the
 * Concurrent Data Store product to downgrade write locks back to iwrite locks
 * and 2) to downgrade write-handle locks to read-handle locks at the end of
 * an open/create. 3) To downgrade write locks to was_write to support dirty
 * reads.
 *
 * PUBLIC: int __lock_downgrade __P((ENV *,
 * PUBLIC:     DB_LOCK *, db_lockmode_t, u_int32_t));
 */
int
__lock_downgrade(env, lock, new_mode, flags)
	ENV *env;
	DB_LOCK *lock;
	db_lockmode_t new_mode;
	u_int32_t flags;
{
	struct __db_lock *lockp;
	DB_LOCKER *sh_locker;
	DB_LOCKOBJ *obj;
	DB_LOCKREGION *region;
	DB_LOCKTAB *lt;
	int ret;

	ret = 0;

	/* Check if locks have been globally turned off. */
	if (F_ISSET(env->dbenv, DB_ENV_NOLOCKING))
		return (0);

	lt = env->lk_handle;
	region = lt->reginfo.primary;

	LOCK_SYSTEM_LOCK(lt, region);

	lockp = R_ADDR(&lt->reginfo, lock->off);
	if (lock->gen != lockp->gen) {
		__db_errx(env, __db_lock_invalid, "lock_downgrade");
		ret = EINVAL;
		goto out;
	}

	sh_locker = R_ADDR(&lt->reginfo, lockp->holder);

	if (IS_WRITELOCK(lockp->mode) && !IS_WRITELOCK(new_mode))
		sh_locker->nwrites--;

	lockp->mode = new_mode;
	lock->mode = new_mode;

	/* Get the object associated with this lock. */
	obj = SH_OFF_TO_PTR(lockp, lockp->obj, DB_LOCKOBJ);
	OBJECT_LOCK_NDX(lt, region, obj->indx);
	STAT(lt->obj_stat[obj->indx].st_ndowngrade++);
	ret = __lock_promote(lt, obj, NULL, flags);
	OBJECT_UNLOCK(lt, region, obj->indx);

out:	LOCK_SYSTEM_UNLOCK(lt, region);
	return (ret);
}

/*
 * __lock_put_internal -- put a lock structure
 * We assume that we are called with the proper object locked.
 */
static int
__lock_put_internal(lt, lockp, obj_ndx, flags)
	DB_LOCKTAB *lt;
	struct __db_lock *lockp;
	u_int32_t obj_ndx, flags;
{
	DB_LOCKOBJ *sh_obj;
	DB_LOCKREGION *region;
	ENV *env;
	int ret, state_changed;

	COMPQUIET(env, NULL);
	env = lt->env;
	region = lt->reginfo.primary;
	ret = state_changed = 0;

	if (!OBJ_LINKS_VALID(lockp)) {
		/*
		 * Someone removed this lock while we were doing a release
		 * by locker id.  We are trying to free this lock, but it's
		 * already been done; all we need to do is return it to the
		 * free list.
		 */
		(void)__lock_freelock(lt, lockp, NULL, DB_LOCK_FREE);
		return (0);
	}

#ifdef HAVE_STATISTICS
	if (LF_ISSET(DB_LOCK_DOALL))
		lt->obj_stat[obj_ndx].st_nreleases += lockp->refcount;
	else
		lt->obj_stat[obj_ndx].st_nreleases++;
#endif

	if (!LF_ISSET(DB_LOCK_DOALL) && lockp->refcount > 1) {
		lockp->refcount--;
		PERFMON2(env, lock, put_reduce_count,
		    &(SH_OFF_TO_PTR(lockp, lockp->obj, DB_LOCKOBJ))->lockobj,
		    flags);
		return (0);
	}

	/* Increment generation number. */
	lockp->gen++;

	/* Get the object associated with this lock. */
	sh_obj = SH_OFF_TO_PTR(lockp, lockp->obj, DB_LOCKOBJ);

	PERFMON2(env, lock, put, &sh_obj->lockobj, flags);
	/*
	 * Remove this lock from its holders/waitlist.  Set its status
	 * to ABORTED.  It may get freed below, but if not then the
	 * waiter has been aborted (it will panic if the lock is
	 * free).
	 */
	if (lockp->status != DB_LSTAT_HELD &&
	    lockp->status != DB_LSTAT_PENDING) {
		DB_ASSERT(env, lockp !=
		     SH_TAILQ_FIRST(&sh_obj->holders, __db_lock));
		if ((ret = __lock_remove_waiter(
		    lt, sh_obj, lockp, DB_LSTAT_ABORTED)) != 0)
			return (ret);
	} else {
		DB_ASSERT(env, lockp !=
		     SH_TAILQ_FIRST(&sh_obj->waiters, __db_lock));
		/*
		 * SSI SIREAD markers live on the object's sireaders list, not
		 * the holders list.  Removing from the wrong list corrupts it
		 * and leaves the freed marker linked in sireaders -- a
		 * use-after-free for anyone walking it.  Remove from the list
		 * the lock is actually on.
		 */
		if (lockp->mode == DB_LOCK_SIREAD &&
		    __lock_simarker(sh_obj, lockp))
			__lock_siunlink(lt, sh_obj, lockp);
		else
			SH_TAILQ_REMOVE(&sh_obj->holders,
			    lockp, links, __db_lock);
		lockp->links.stqe_prev = -1;
	}

	if (LF_ISSET(DB_LOCK_NOPROMOTE))
		state_changed = 0;
	else if ((ret = __lock_promote(lt,
		    sh_obj, &state_changed, flags)) != 0)
			return (ret);

	if ((ret = __lock_freeobj(lt, sh_obj, &state_changed)) != 0)
		return (ret);

	/* Free lock. */
	if (LF_ISSET(DB_LOCK_UNLINK | DB_LOCK_FREE))
		ret = __lock_freelock(lt, lockp,
		     R_ADDR(&lt->reginfo, lockp->holder), flags);

	/*
	 * If we did not promote anyone; we need to run the deadlock
	 * detector again.
	 */
	if (state_changed == 0)
		region->need_dd = 1;

	return (ret);
}

/*
 * __lock_freeobj --
 *	Return a lock object to its partition's free list if nothing refers to
 *	it: no holders, no waiters, and no SIREAD markers.  Persisted markers
 *	live on the sireaders list and still reference the object; freeing it
 *	out from under them corrupts the list and crashes any concurrent walker
 *	(a WRITE acquirer scanning sireaders, or the marker GC).  Sets *freedp
 *	if the object was freed.  The caller must hold the object's partition
 *	mutex.
 */
static int
__lock_freeobj(lt, sh_obj, freedp)
	DB_LOCKTAB *lt;
	DB_LOCKOBJ *sh_obj;
	int *freedp;
{
	DB_LOCKREGION *region;
	ENV *env;
	u_int32_t ndx, part_id;

	env = lt->env;
	region = lt->reginfo.primary;

	if (SH_TAILQ_FIRST(&sh_obj->holders, __db_lock) != NULL ||
	    SH_TAILQ_FIRST(&sh_obj->waiters, __db_lock) != NULL ||
	    SH_TAILQ_FIRST(&sh_obj->sireaders, __db_lock) != NULL)
		return (0);

	ndx = sh_obj->indx;
	part_id = LOCK_PART(region, ndx);
	SH_TAILQ_REMOVE(&lt->obj_tab[ndx], sh_obj, links, __db_lockobj);
	if (sh_obj->lockobj.size > sizeof(sh_obj->objdata)) {
		if (region->part_t_size != 1)
			LOCK_REGION_LOCK(env);
		__env_alloc_free(&lt->reginfo, SH_DBT_PTR(&sh_obj->lockobj));
		if (region->part_t_size != 1)
			LOCK_REGION_UNLOCK(env);
	}
	SH_TAILQ_INSERT_HEAD(&FREE_OBJS(lt, part_id),
	    sh_obj, links, __db_lockobj);
	sh_obj->generation++;
	STAT(lt->part_array[part_id].part_stat.st_nobjects--);
	STAT(lt->obj_stat[ndx].st_nobjects--);
	*freedp = 1;
	return (0);
}

/*
 * __lock_freelock --
 *	Free a lock.  Unlink it from its locker if necessary.
 * We must hold the object lock.
 *
 */
static int
__lock_freelock(lt, lockp, sh_locker, flags)
	DB_LOCKTAB *lt;
	struct __db_lock *lockp;
	DB_LOCKER *sh_locker;
	u_int32_t flags;
{
	DB_LOCKREGION *region;
	ENV *env;
	u_int32_t part_id;
	int ret;

	env = lt->env;
	region = lt->reginfo.primary;

	if (LF_ISSET(DB_LOCK_UNLINK)) {
		SH_LIST_REMOVE(lockp, locker_links, __db_lock);
		if (lockp->status == DB_LSTAT_HELD) {
			sh_locker->nlocks--;
			if (IS_WRITELOCK(lockp->mode))
				sh_locker->nwrites--;
		}
	}

	if (LF_ISSET(DB_LOCK_FREE)) {
		/*
		 * Re-arm the holder locker's blocking mutex, which this lock
		 * ALIASES.  It must be left LOCKED exactly once, by us.
		 *
		 * lockp->mtx_lock is NOT a per-lock mutex.  Its only non-
		 * MUTEX_INVALID assignments (lock.c:1591, :1613) copy
		 * sh_locker->mtx_locker, whose only assignment is at locker
		 * creation (lock_id.c:448).  So the pthread object underneath
		 * belongs to the LOCKER, outlives this lock, and is shared with
		 * every other queued lock of the same locker.
		 *
		 * LOCKED is that mutex's armed/idle state under
		 * DB_MUTEX_SELF_BLOCK: lock_id.c:374 MUTEX_LOCKs it at creation,
		 * a waiter blocks by MUTEX_LOCKing it again (:1661), and whoever
		 * grants or aborts the wait MUTEX_UNLOCKs it to wake the waiter
		 * (__lock_promote :2528, __lock_remove_waiter :2595,
		 * lock_deadlock.c :437, :623, :918).  A freed lock must therefore
		 * hand the mutex back LOCKED, ready for the locker's next wait.
		 *
		 * ENUMERATION of the non-HELD/non-EXPIRED states reachable here
		 * with mtx_lock != MUTEX_INVALID (mtx_lock is set only on the two
		 * queueing paths, so the lock was always a waiter):
		 *
		 *   WAITING  queued at :1591 and never blocked on, or demoted by
		 *            __lock_remove_waiter(DB_LSTAT_FREE) at :1625;
		 *   PENDING  granted by __lock_promote, which UNLOCKed us, and we
		 *            returned from the :1661 MUTEX_LOCK holding it;
		 *   ABORTED  aborted by the detector (lock_deadlock.c:903/:918) or
		 *            by __lock_put_internal (:1994 -> remove_waiter, which
		 *            UNLOCKs at :2595), then likewise re-acquired at :1661;
		 *   FREE     __lock_remove_waiter(DB_LSTAT_FREE), DB_LOCK_SWITCH.
		 *
		 * In every case the thread reaching here HOLDS the mutex: either
		 * it never released it, or it returned from the :1661 MUTEX_LOCK
		 * with it.  A waiter that is still blocked has not reached this
		 * function, and no other thread puts a queued lock on the free
		 * list without first going through __lock_remove_waiter, which
		 * UNLOCKs (waking the owner) before the lock gets here.  So
		 * "locked by a waiter still blocked" is unreachable, and
		 * "locked by a waiter that went away" is a dead-process concern
		 * that failchk, not this path, is responsible for
		 * (__db_pthread_mutex_prep mut_pthread.c:247, mut_tas.c:151/:391
		 * test is_alive under DB_ENV_FAILCHK).
		 *
		 * The pre-existing code reached the same postcondition with
		 * __mutex_refresh() + MUTEX_LOCK(): a destroy+memset+init that
		 * forced the mutex UNLOCKED so the following blocking MUTEX_LOCK
		 * could not self-deadlock.  That is an unlock spelled as an
		 * annihilation -- locked -> unlocked -> locked -- and it is a
		 * round trip to the state we were already in.  On FreeBSD it is
		 * also ruinous: libthr's pshared_gc() walks the whole process
		 * pshared hash on every pthread_{mutex,cond}_destroy of a
		 * PROCESS_SHARED object, one _umtx_op(UMTX_SHM_ALIVE) syscall per
		 * live entry, and libdb holds one DB_MUTEX per buffer header.  One
		 * destroy measured 3.8 us at 0 live shared objects and 5,245 us at
		 * 32,000.  Since this fires per contended lock free, it capped
		 * FreeBSD at one thread (F5: 117,124 commits at t=1, 1,644 at
		 * t=2).  Linux is flat, but the round trip is wasted there too.
		 *
		 * So assert the postcondition instead of manufacturing it: lock
		 * the mutex only if it is not already held.  MUTEX_IS_OWNED
		 * (mutex_int.h) tests DB_MUTEX_LOCKED, which both backends set on
		 * acquire and clear on release (mut_pthread.c:426/:446/:671,
		 * mut_tas.c:203/:551).  It does not say WHO holds it -- but per the
		 * enumeration above the only possible holder on this path is this
		 * thread, which is exactly the question being asked.  The DB_MUTEX
		 * is never destroyed here, so no pshared object is destroyed and
		 * no waiter's wake can be lost.
		 *
		 * DB_LOCK_REFRESH_LOCK_MUTEX restores the destroy+init form so the
		 * A/B can be run on ONE binary with only a runtime switch varying,
		 * following the DB_NO_OPTREAD (bt_search.c) precedent.
		 */
		part_id = LOCK_PART(region, lockp->indx);
		if (lockp->mtx_lock != MUTEX_INVALID &&
		     lockp->status != DB_LSTAT_HELD &&
		     lockp->status != DB_LSTAT_EXPIRED) {
			if (__lock_refresh_lock_mutex()) {
				if ((ret = __mutex_refresh(env,
				    lockp->mtx_lock)) != 0)
					return (ret);
				MUTEX_LOCK(env, lockp->mtx_lock);
			} else if (!MUTEX_IS_OWNED(env, lockp->mtx_lock))
				MUTEX_LOCK(env, lockp->mtx_lock);
		}

		lockp->status = DB_LSTAT_FREE;
		SH_TAILQ_INSERT_HEAD(&FREE_LOCKS(lt, part_id),
		     lockp, links, __db_lock);
		STAT(lt->part_array[part_id].part_stat.st_nlocks--);
		STAT(lt->obj_stat[lockp->indx].st_nlocks--);
	}

	return (0);
}

#undef FREE_LIST_HEAD
#undef STRUCT_NAME
#undef CURRENT_COUNT
#undef MAX_COUNT
#undef STEAL_NAME
#undef STEAL_EVENT
/*
 * __lock_allocobj -- allocate a object from another partition.
 *	We assume we have the partition locked on entry and leave
 * with the same partition locked on exit.
 */
static int
__lock_allocobj(lt, part_id)
	DB_LOCKTAB *lt;
	u_int32_t part_id;
{
#define	FREE_LIST_HEAD	free_objs
#define	STRUCT_NAME	__db_lockobj
#define	CURRENT_COUNT	st_objects
#define	MAX_COUNT	st_maxobjects
#define	STEAL_NAME	st_objectsteals
#define	STEAL_EVENT	object_steal

#ifdef DEBUG
	__db_loadme();
#endif

#include "lock_alloc.incl"

}

/*
 * __lock_getobj --
 *	Get an object in the object hash table.  The create parameter
 * indicates if the object should be created if it doesn't exist in
 * the table.
 *
 * This must be called with the object bucket locked.
 */
static int
__lock_getobj(lt, obj, ndx, create, retp)
	DB_LOCKTAB *lt;
	const DBT *obj;
	u_int32_t ndx;
	int create;
	DB_LOCKOBJ **retp;
{
	DB_LOCKOBJ *sh_obj;
	DB_LOCKREGION *region;
	ENV *env;
	int ret;
	void *p;
	u_int32_t len, part_id;

	env = lt->env;
	region = lt->reginfo.primary;
	len = 0;

	/* Look up the object in the hash table. */
retry:	SH_TAILQ_FOREACH(sh_obj, &lt->obj_tab[ndx], links, __db_lockobj) {
		len++;
		if (obj->size == sh_obj->lockobj.size &&
		    memcmp(obj->data,
		    SH_DBT_PTR(&sh_obj->lockobj), obj->size) == 0)
			break;
	}

	/*
	 * If we found the object, then we can just return it.  If
	 * we didn't find the object, then we need to create it.
	 */
	if (sh_obj == NULL && create) {
		/* Create new object and then insert it into hash table. */
		part_id = LOCK_PART(region, ndx);
		if ((sh_obj = SH_TAILQ_FIRST(&FREE_OBJS(
		    lt, part_id), __db_lockobj)) == NULL) {
			if ((ret = __lock_allocobj(lt, part_id)) == 0)
				goto retry;
			goto err;
		}

		/*
		 * If we can fit this object in the structure, do so instead
		 * of alloc-ing space for it.
		 */
		if (obj->size <= sizeof(sh_obj->objdata))
			p = sh_obj->objdata;
		else {
			/*
			 * If we have only one partition, the region is locked.
			 */
			if (region->part_t_size != 1)
				LOCK_REGION_LOCK(env);
			ret = __env_alloc(&lt->reginfo, obj->size, &p);
			if (region->part_t_size != 1)
				LOCK_REGION_UNLOCK(env);
			if (ret != 0) {
				__db_errx(env,
				    "No space for lock object storage");
				goto err;
			}
		}

		memcpy(p, obj->data, obj->size);

		SH_TAILQ_REMOVE(&FREE_OBJS(
		    lt, part_id), sh_obj, links, __db_lockobj);
#ifdef HAVE_STATISTICS
		/*
		 * Keep track of both the max number of objects allocated
		 * per partition and the max number of objects used by
		 * this bucket.
		 */
		len++;
		if (++lt->obj_stat[ndx].st_nobjects >
		    lt->obj_stat[ndx].st_maxnobjects)
			lt->obj_stat[ndx].st_maxnobjects =
			    lt->obj_stat[ndx].st_nobjects;
		if (++lt->part_array[part_id].part_stat.st_nobjects >
		    lt->part_array[part_id].part_stat.st_maxnobjects)
			lt->part_array[part_id].part_stat.st_maxnobjects =
			    lt->part_array[part_id].part_stat.st_nobjects;
#endif

		sh_obj->indx = ndx;
		SH_TAILQ_INIT(&sh_obj->waiters);
		SH_TAILQ_INIT(&sh_obj->holders);
		SH_TAILQ_INIT(&sh_obj->sireaders);	/* SSI snapshot readers. */
		sh_obj->lockobj.size = obj->size;
		sh_obj->lockobj.off =
		    (roff_t)SH_PTR_TO_OFF(&sh_obj->lockobj, p);
		SH_TAILQ_INSERT_HEAD(
		    &lt->obj_tab[ndx], sh_obj, links, __db_lockobj);
	}

#ifdef HAVE_STATISTICS
	if (len > lt->obj_stat[ndx].st_hash_len)
		lt->obj_stat[ndx].st_hash_len = len;
#endif

	*retp = sh_obj;
	return (0);

err:	return (ret);
}

/*
 * __lock_same_family --
 *	Looks for compatible lockers. There are two modes:
 *	1) If the lockers 2 belongs to a family transaction, then the locks are
 *	   compatible if the lockers share the same last ancestor.
 *	2) Otherwise the lockers are compatible if locker 1 is a parent of
 *	   locker 2.
 *	Return 1 if the lockers are compatible.
 *
 * This is used to determine if we should grant locks that appear to conflict,
 * but don't because the lock is already held by a compatible locker.
 */
static int
__lock_same_family(lt, sh_locker1, sh_locker2)
	DB_LOCKTAB *lt;
	DB_LOCKER *sh_locker1;
	DB_LOCKER *sh_locker2;
{
	while (sh_locker2->parent_locker != INVALID_ROFF) {
		sh_locker2 = R_ADDR(&lt->reginfo, sh_locker2->parent_locker);
		if (sh_locker2 == sh_locker1)
			return (1);
	}

	if (!F_ISSET(sh_locker2, DB_LOCKER_FAMILY_LOCKER))
		return (0);

	/*
	 * If checking for a family locker situation, compare the last ancestor
	 * of each locker.
	 */
	while (sh_locker1->parent_locker != INVALID_ROFF)
		sh_locker1 =
		    R_ADDR(&lt->reginfo, sh_locker1->parent_locker);

	return (sh_locker1 == sh_locker2);
}

/*
 * __lock_locker_same_family --
 *	Determine if "locker" is an ancestor of "child".
 * *retp == 1 if so, 0 otherwise.
 *
 * PUBLIC: int __lock_locker_same_family
 * PUBLIC:     __P((ENV *, DB_LOCKER *, DB_LOCKER *, int *));
 */
int
__lock_locker_same_family(env, locker1, locker2, retp)
	ENV *env;
	DB_LOCKER *locker1;
	DB_LOCKER *locker2;
	int *retp;
{
	DB_LOCKTAB *lt;

	lt = env->lk_handle;

	/*
	 * The locker may not exist for this transaction, if not then it has
	 * no parents.
	 */
	if (locker1 == NULL)
		*retp = 0;
	else
		*retp = __lock_same_family(lt, locker1, locker2);
	return (0);
}

/*
 * __lock_inherit_locks --
 *	Called on child commit to merge child's locks with parent's.
 */
static int
__lock_inherit_locks(lt, sh_locker, flags)
	DB_LOCKTAB *lt;
	DB_LOCKER *sh_locker;
	u_int32_t flags;
{
	DB_LOCKER *sh_parent;
	DB_LOCKOBJ *obj;
	DB_LOCKREGION *region;
	ENV *env;
	int ret;
	struct __db_lock *hlp, *lp;
	roff_t poff;

	env = lt->env;
	region = lt->reginfo.primary;

	/*
	 * Get the committing locker and mark it as deleted.
	 * This allows us to traverse the locker links without
	 * worrying that someone else is deleting locks out
	 * from under us.  However, if the locker doesn't
	 * exist, that just means that the child holds no
	 * locks, so inheritance is easy!
	 */
	if (sh_locker == NULL) {
		__db_errx(env, __db_locker_invalid);
		return (EINVAL);
	}

	/* Make sure we are a child transaction. */
	if (sh_locker->parent_locker == INVALID_ROFF) {
		__db_errx(env, DB_STR("2039", "Not a child transaction"));
		return (EINVAL);
	}
	sh_parent = R_ADDR(&lt->reginfo, sh_locker->parent_locker);

	/*
	 * In order to make it possible for a parent to have
	 * many, many children who lock the same objects, and
	 * not require an inordinate number of locks, we try
	 * to merge the child's locks with its parent's.
	 */
	poff = R_OFFSET(&lt->reginfo, sh_parent);
	for (lp = SH_LIST_FIRST(&sh_locker->heldby, __db_lock);
	    lp != NULL;
	    lp = SH_LIST_FIRST(&sh_locker->heldby, __db_lock)) {
		/*
		 * See if the parent already has a lock. It is safe to look at
		 * lp before locking it because any threads sharing this locker
		 * must not be in the API with the same time.
		 */
		obj = SH_OFF_TO_PTR(lp, lp->obj, DB_LOCKOBJ);
		OBJECT_LOCK_NDX(lt, region, obj->indx);
		SH_LIST_REMOVE(lp, locker_links, __db_lock);

		SH_TAILQ_FOREACH(hlp, &obj->holders, links, __db_lock)
			if (hlp->holder == poff && lp->mode == hlp->mode)
				break;

		if (hlp != NULL) {
			/* Parent already holds lock. */
			hlp->refcount += lp->refcount;

			/* Remove lock from object list and free it. */
			DB_ASSERT(env, lp->status == DB_LSTAT_HELD);
			SH_TAILQ_REMOVE(&obj->holders, lp, links, __db_lock);
			(void)__lock_freelock(lt, lp, sh_locker, DB_LOCK_FREE);
		} else {
			/* Just move lock to parent chains. */
			SH_LIST_INSERT_HEAD(&sh_parent->heldby,
			    lp, locker_links, __db_lock);
			lp->holder = poff;
			sh_parent->nlocks++;
			if (IS_WRITELOCK(lp->mode))
				sh_parent->nwrites++;
		}

		/*
		 * We may need to promote regardless of whether we simply
		 * moved the lock to the parent or changed the parent's
		 * reference count, because there might be a sibling waiting,
		 * who will now be allowed to make forward progress.
		 */
		ret = __lock_promote(lt, obj, NULL, flags);
		OBJECT_UNLOCK(lt, region, obj->indx);
		if (ret != 0)
			return (ret);
	}

	return (0);
}
/*
 * __lock_wakeup --
 *
 * Wakeup any waiters on a lock objects.
 *
 * PUBLIC: int __lock_wakeup __P((ENV *, const DBT *));
 */
int
__lock_wakeup(env, obj)
	ENV *env;
	const DBT *obj;
{
	DB_LOCKOBJ *sh_obj;
	DB_LOCKREGION *region;
	DB_LOCKTAB *lt;
	u_int32_t ndx;
	int ret;

	/* Check if locks have been globally turned off. */
	if (F_ISSET(env->dbenv, DB_ENV_NOLOCKING))
		return (0);

	lt = env->lk_handle;
	region = lt->reginfo.primary;

	OBJECT_LOCK(lt, region, obj, ndx);
	if ((ret = __lock_getobj(lt, obj, ndx, 0, &sh_obj)) == 0 &&
	    sh_obj != NULL)
		ret = __lock_promote(lt, sh_obj, NULL, DB_LOCK_ONEWAITER);

	OBJECT_UNLOCK(lt, region, ndx);
	return (ret);
}

/*
 * __lock_promote --
 *
 * Look through the waiters and holders lists and decide which (if any)
 * locks can be promoted.   Promote any that are eligible.
 *
 * PUBLIC: int __lock_promote
 * PUBLIC:    __P((DB_LOCKTAB *, DB_LOCKOBJ *, int *, u_int32_t));
 */
int
__lock_promote(lt, obj, state_changedp, flags)
	DB_LOCKTAB *lt;
	DB_LOCKOBJ *obj;
	int *state_changedp;
	u_int32_t flags;
{
	struct __db_lock *lp_w, *lp_h, *next_waiter;
	DB_LOCKREGION *region;
	int had_waiters, state_changed;

	region = lt->reginfo.primary;
	had_waiters = 0;

	/*
	 * We need to do lock promotion.  We also need to determine if we're
	 * going to need to run the deadlock detector again.  If we release
	 * locks, and there are waiters, but no one gets promoted, then we
	 * haven't fundamentally changed the lockmgr state, so we may still
	 * have a deadlock and we have to run again.  However, if there were
	 * no waiters, or we actually promoted someone, then we are OK and we
	 * don't have to run it immediately.
	 *
	 * During promotion, we look for state changes so we can return this
	 * information to the caller.
	 */

	for (lp_w = SH_TAILQ_FIRST(&obj->waiters, __db_lock),
	    state_changed = lp_w == NULL;
	    lp_w != NULL;
	    lp_w = next_waiter) {
		had_waiters = 1;
		next_waiter = SH_TAILQ_NEXT(lp_w, links, __db_lock);

		/* Waiter may have aborted or expired. */
		if (lp_w->status != DB_LSTAT_WAITING)
			continue;

		SH_TAILQ_FOREACH(lp_h, &obj->holders, links, __db_lock) {
			if (lp_h->holder != lp_w->holder &&
			    CONFLICTS(lt, region, lp_h->mode, lp_w->mode)) {
				if (!__lock_same_family(lt,
				     R_ADDR(&lt->reginfo, lp_h->holder),
				     R_ADDR(&lt->reginfo, lp_w->holder)))
					break;
			}
		}
		if (lp_h != NULL)	/* Found a conflict. */
			break;

		/* No conflict, promote the waiting lock. */
		SH_TAILQ_REMOVE(&obj->waiters, lp_w, links, __db_lock);
		lp_w->status = DB_LSTAT_PENDING;
		SH_TAILQ_INSERT_TAIL(&obj->holders, lp_w, links);

		/* Wake up waiter. */
		MUTEX_UNLOCK(lt->env, lp_w->mtx_lock);
		state_changed = 1;
		if (LF_ISSET(DB_LOCK_ONEWAITER))
			break;
	}

	/*
	 * If this object had waiters and doesn't any more, then we need
	 * to remove it from the dd_obj list.
	 */
	if (had_waiters && SH_TAILQ_FIRST(&obj->waiters, __db_lock) == NULL) {
		LOCK_DD(lt->env, region);
		/*
		 * Bump the generation when removing an object from the
		 * queue so that the deadlock detector will retry.
		 */
		obj->generation++;
		SH_TAILQ_REMOVE(&region->dd_objs, obj, dd_links, __db_lockobj);
		UNLOCK_DD(lt->env, region);
	}

	if (state_changedp != NULL)
		*state_changedp = state_changed;

	return (0);
}

/*
 * __lock_remove_waiter --
 *	Any lock on the waitlist has a process waiting for it.  Therefore,
 * we can't return the lock to the freelist immediately.  Instead, we can
 * remove the lock from the list of waiters, set the status field of the
 * lock, and then let the process waking up return the lock to the
 * free list.
 *
 * This must be called with the Object bucket locked.
 */
static int
__lock_remove_waiter(lt, sh_obj, lockp, status)
	DB_LOCKTAB *lt;
	DB_LOCKOBJ *sh_obj;
	struct __db_lock *lockp;
	db_status_t status;
{
	DB_LOCKREGION *region;
	int do_wakeup;

	region = lt->reginfo.primary;

	do_wakeup = lockp->status == DB_LSTAT_WAITING;

	SH_TAILQ_REMOVE(&sh_obj->waiters, lockp, links, __db_lock);
	lockp->links.stqe_prev = -1;
	lockp->status = status;
	if (SH_TAILQ_FIRST(&sh_obj->waiters, __db_lock) == NULL) {
		LOCK_DD(lt->env, region);
		sh_obj->generation++;
		SH_TAILQ_REMOVE(
		    &region->dd_objs,
		    sh_obj, dd_links, __db_lockobj);
		UNLOCK_DD(lt->env, region);
	}

	/*
	 * Wake whoever is waiting on this lock.
	 */
	if (do_wakeup)
		MUTEX_UNLOCK(lt->env, lockp->mtx_lock);

	return (0);
}

/*
 * __lock_trade --
 *
 * Trade locker ids on a lock.  This is used to reassign file locks from
 * a transactional locker id to a long-lived locker id.  This should be
 * called with the region mutex held.
 */
static int
__lock_trade(env, lock, new_locker)
	ENV *env;
	DB_LOCK *lock;
	DB_LOCKER *new_locker;
{
	struct __db_lock *lp;
	DB_LOCKTAB *lt;
	int ret;

	lt = env->lk_handle;
	lp = R_ADDR(&lt->reginfo, lock->off);

	/* If the lock is already released, simply return. */
	if (lp->gen != lock->gen)
		return (DB_NOTFOUND);

	if (new_locker == NULL) {
		__db_errx(env, DB_STR("2040", "Locker does not exist"));
		return (EINVAL);
	}

	/* Remove the lock from its current locker. */
	if ((ret = __lock_freelock(lt,
	    lp, R_ADDR(&lt->reginfo, lp->holder), DB_LOCK_UNLINK)) != 0)
		return (ret);

	/* Add lock to its new locker. */
	SH_LIST_INSERT_HEAD(&new_locker->heldby, lp, locker_links, __db_lock);
	new_locker->nlocks++;
	if (IS_WRITELOCK(lp->mode))
		new_locker->nwrites++;
	lp->holder = R_OFFSET(&lt->reginfo, new_locker);

	return (0);
}

/*
 * __lock_change --
 *
 * PUBLIC: int __lock_change __P((ENV *, DB_LOCK *, DB_LOCK *));
 *
 * Change a lock to a different object.  This is used when we move a
 * metadata page to change the handle lock.  We know that the new lock
 * has replaced the old lock so we just delete that lock.
 */
int
__lock_change(env, old_lock, new_lock)
	ENV *env;
	DB_LOCK *old_lock, *new_lock;
{
	struct __db_lock *lp, *old_lp;
	DB_LOCKOBJ *old_obj, *new_obj;
	DB_LOCKTAB *lt;
	DB_LOCKREGION *region;
	u_int32_t old_part, new_part;
	int ret;

	lt = env->lk_handle;
	region = lt->reginfo.primary;

	old_lp = R_ADDR(&lt->reginfo, old_lock->off);
	DB_ASSERT(env, old_lp->gen == old_lock->gen);
	old_obj = SH_OFF_TO_PTR(old_lp, old_lp->obj, DB_LOCKOBJ);

	lp = R_ADDR(&lt->reginfo, new_lock->off);
	DB_ASSERT(env, lp->gen == new_lock->gen);
	new_obj = SH_OFF_TO_PTR(lp, lp->obj, DB_LOCKOBJ);

	/* Don't deadlock on partition mutexes, order the latches. */
	LOCK_SYSTEM_LOCK(lt, region);
	old_part = LOCK_PART(region, old_obj->indx);
	new_part = LOCK_PART(region, new_obj->indx);

	if (old_part == new_part)
		MUTEX_LOCK_PARTITION(lt, region, old_part);
	else if (new_obj->indx < old_obj->indx) {
		MUTEX_LOCK_PARTITION(lt, region, new_part);
		MUTEX_LOCK_PARTITION(lt, region, old_part);
	} else  {
		MUTEX_LOCK_PARTITION(lt, region, old_part);
		MUTEX_LOCK_PARTITION(lt, region, new_part);
	}

	for (lp = SH_TAILQ_FIRST(&old_obj->waiters, __db_lock);
	    lp != NULL;
	    lp = SH_TAILQ_FIRST(&old_obj->waiters, __db_lock)) {
		SH_TAILQ_REMOVE(&old_obj->waiters, lp, links, __db_lock);
		SH_TAILQ_INSERT_TAIL(&new_obj->waiters, lp, links);
		lp->indx = new_obj->indx;
		lp->obj = (roff_t)SH_PTR_TO_OFF(lp, new_obj);
	}

	for (lp = SH_TAILQ_FIRST(&old_obj->holders, __db_lock);
	    lp != NULL;
	    lp = SH_TAILQ_FIRST(&old_obj->holders, __db_lock)) {
		SH_TAILQ_REMOVE(&old_obj->holders, lp, links, __db_lock);
		if (lp == old_lp)
			continue;
		SH_TAILQ_INSERT_TAIL(&new_obj->holders, lp, links);
		lp->indx = new_obj->indx;
		lp->obj = (roff_t)SH_PTR_TO_OFF(lp, new_obj);
	}

	/* Put the lock back in and call put so the object goes away too. */
	SH_TAILQ_INSERT_TAIL(&old_obj->holders, old_lp, links);
	ret = __lock_put_internal(lt, old_lp, old_obj->indx,
	     DB_LOCK_UNLINK | DB_LOCK_FREE | DB_LOCK_NOPROMOTE);

	MUTEX_UNLOCK_PARTITION(lt, region, new_part);
	if (new_part != old_part)
		MUTEX_UNLOCK_PARTITION(lt, region, old_part);
	LOCK_SYSTEM_UNLOCK(lt, region);

	return (ret);
}
