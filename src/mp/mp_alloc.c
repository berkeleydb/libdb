/*-
 * See the file LICENSE for redistribution information.
 *
 * Copyright (c) 1996, 2013 Oracle and/or its affiliates.  All rights reserved.
 *
 * $Id$
 */

#include "db_config.h"

#include "db_int.h"
#include "dbinc/mp.h"
#include "dbinc/txn.h"

#ifdef HAVE_DST
#include "sim_buggify.h"		/* DST buggify points (--enable-dst only). */
#endif

/*
 * Bound on the COOL-first (non-aggressive) phase of the sweep (regression R3,
 * RFC 0002 rfc/0002/R3-FIX.md).  The COOL-first scan (RFC 0002 §11) only cools
 * the HOT band once a full sweep finds no COOL victim; proving "all-HOT" over
 * the whole table on every allocation is O(htab_buckets) and was measured at
 * 80-520 buckets examined per allocation under bulk insert, vs 1-2 in 5.3.28.
 *
 * We cap the pre-aggressive window at MPOOL_COOL_SWEEP_LIMIT buckets, then
 * escalate.  This is scan-safe: the victim is always the lowest-warmth buffer
 * the sweep compares (COOL beats HOT), and aggressive mode only *considers* the
 * HOT band, it does not age it (the warmth-- is gated on !aggressive), so the
 * hot working set is not decayed by escalating early.  COOL pages still get
 * their second chance within the window.  A larger value restores more
 * second-chance recency at the cost of re-introducing the regression; a smaller
 * value is cheaper but coarser.
 */
#if !defined(MPOOL_COOL_SWEEP_LIMIT)
#define	MPOOL_COOL_SWEEP_LIMIT	16
#endif

/*
 * __memp_alloc --
 *	Allocate some space from a cache region.
 *
 * PUBLIC: int __memp_alloc __P((DB_MPOOL *,
 * PUBLIC:     REGINFO *, MPOOLFILE *, size_t, roff_t *, void *));
 */
int
__memp_alloc(dbmp, infop, mfp, len, offsetp, retp)
	DB_MPOOL *dbmp;
	REGINFO *infop;
	MPOOLFILE *mfp;
	size_t len;
	roff_t *offsetp;
	void *retp;
{
	BH *bhp, *current_bhp, *mvcc_bhp, *oldest_bhp;
	BH_FROZEN_PAGE *frozen_bhp;
	DB_LSN oldest_reader, vlsn;
	DB_MPOOL_HASH *dbht, *hp, *hp_end, *hp_saved, *hp_tmp;
	ENV *env;
	MPOOL *c_mp;
	MPOOLFILE *bh_mfp;
	size_t freed_space;
	u_int32_t buckets, bucket_priority, buffers;
	u_int32_t dirty_eviction, high_priority, priority, versions;
	u_int32_t priority_saved, put_counter, total_buckets;
	int aggressive, alloc_freeze, b_lock, giveup;
	int h_locked, need_free, obsolete, ret, write_error;
	u_int8_t *endp;
	void *p;

	env = dbmp->env;
	c_mp = infop->primary;
	dbht = R_ADDR(infop, c_mp->htab);
	hp_end = &dbht[c_mp->htab_buckets];
	hp_saved = NULL;
	priority_saved = 0;
	write_error = 0;

	buckets = buffers = put_counter = total_buckets = versions = 0;
	aggressive = alloc_freeze = giveup = h_locked = 0;

#ifdef HAVE_DST
	/*
	 * BUGGIFY mp.alloc_aggressive: start the buffer-pool scan in
	 * AGGRESSIVE mode instead of ramping into it only after a full
	 * sweep frees nothing.  Aggressive means "consider buffers of any
	 * warmth, one per bucket" -- a strict SUPERSET of the normal
	 * second-chance scan, so it still only ever evicts a legally
	 * evictable buffer; it just picks victims more eagerly, stressing
	 * the write-back / re-read path that a lazy cache rarely exercises.
	 * aggressive==1 is the mildest level (its switch arm is a plain
	 * break), so no sync/yield is forced here -- purely a scan-policy
	 * change, never a correctness change.
	 */
	if (DB_BUGGIFY(BUGGIFY_MP_ALLOC_AGGRESSIVE))
		aggressive = 1;
#endif

	/*
	 * If we're allocating a buffer, and the one we're discarding is the
	 * same size, we don't want to waste the time to re-integrate it into
	 * the shared memory free list.  If the DB_MPOOLFILE argument isn't
	 * NULL, we'll compare the underlying page sizes of the two buffers
	 * before free-ing and re-allocating buffers.
	 */
	if (mfp != NULL) {
		len = SSZA(BH, buf) + mfp->pagesize;
		/* Add space for alignment padding for MVCC diagnostics. */
		MVCC_BHSIZE(mfp, len);
	}

	STAT_INC(env, mpool, nallocs, c_mp->stat.st_alloc, len);

	MPOOL_REGION_LOCK(env, infop);

	/*
	 * First we try to allocate from free memory.  If that fails, scan the
	 * buffer pool to find buffers with low priorities.  We consider small
	 * sets of hash buckets each time to limit the amount of work needing
	 * to be done.  This approximates LRU, but not very well.  We either
	 * find a buffer of the same size to use, or we will free 3 times what
	 * we need in the hopes it will coalesce into a contiguous chunk of the
	 * right size.  In the latter case we branch back here and try again.
	 */
alloc:	if ((ret = __env_alloc(infop, len, &p)) == 0) {
		if (mfp != NULL) {
			/*
			 * For MVCC diagnostics, align the pointer so that the
			 * buffer starts on a page boundary.
			 */
			MVCC_BHALIGN(p);
			bhp = (BH *)p;

			if ((ret = __mutex_alloc(env, MTX_MPOOL_BH,
			    DB_MUTEX_SHARED, &bhp->mtx_buf)) != 0) {
				MVCC_BHUNALIGN(bhp);
				__env_alloc_free(infop, bhp);
				goto search;
			}
			c_mp->pages++;
		}
		MPOOL_REGION_UNLOCK(env, infop);
found:		if (offsetp != NULL)
			*offsetp = R_OFFSET(infop, p);
		*(void **)retp = p;

		/*
		 * Update the search statistics.
		 *
		 * We're not holding the region locked here, these statistics
		 * can't be trusted.
		 */
#ifdef HAVE_STATISTICS
		total_buckets += buckets;
		if (total_buckets != 0) {
			if (total_buckets > c_mp->stat.st_alloc_max_buckets)
				STAT_SET(env, mpool, alloc_max_buckets,
				    c_mp->stat.st_alloc_max_buckets,
				    total_buckets, infop->id);
			STAT_ADJUST(env, mpool, alloc_buckets,
			    c_mp->stat.st_alloc_buckets,
			    total_buckets, infop->id);
		}
		if (buffers != 0) {
			if (buffers > c_mp->stat.st_alloc_max_pages)
				STAT_SET(env, mpool, alloc_max_pages,
				    c_mp->stat.st_alloc_max_pages,
				    buffers, infop->id);
			STAT_ADJUST(env, mpool, alloc_pages,
			    c_mp->stat.st_alloc_pages, buffers, infop->id);
		}
#endif
		return (0);
	} else if (giveup || c_mp->pages == 0) {
		MPOOL_REGION_UNLOCK(env, infop);

		__db_errx(env, DB_STR("3017",
		    "unable to allocate space from the buffer cache"));
		return ((ret == ENOMEM && write_error != 0) ? EIO : ret);
	}

search:
	/*
	 * CLOCK replacement: consider buffers of any warmth.  The hash-bucket
	 * scan below ages (decrements) each unreferenced singleton it passes and
	 * frees one whose warmth has reached 0 (second chance); when aggressive,
	 * it frees the coldest buffer it can find regardless of warmth.
	 */
	high_priority = MPOOL_CLOCK_MAX + 1;

	ret = 0;
	MAX_LSN(oldest_reader);

	/*
	 * We re-attempt the allocation every time we've freed 3 times what
	 * we need.  Reset our free-space counter.
	 */
	freed_space = 0;
	total_buckets += buckets;
	buckets = 0;

	/*
	 * Walk the hash buckets and find the next two with potentially useful
	 * buffers.  Free the buffer with the lowest priority from the buckets'
	 * chains.
	 */
	for (;;) {
		/* All pages have been freed, make one last try */
		if (c_mp->pages == 0)
			goto alloc;

		/* Check for wrap around. */
		hp = &dbht[c_mp->last_checked++];
		if (hp >= hp_end) {
			c_mp->last_checked = 0;
			hp = &dbht[c_mp->last_checked++];
		}

		/*
		 * The failure mode is when there are too many buffers we can't
		 * write or there's not enough memory in the system to support
		 * the number of pinned buffers.
		 *
		 * Get aggressive if we've reviewed the entire cache without
		 * freeing the needed space.  (The code resets "aggressive"
		 * when we free any space.)  Aggressive means:
		 *
		 * a: set a flag to attempt to flush high priority buffers as
		 *    well as other buffers.
		 * b: look at a buffer in every hash bucket rather than choose
		 *    the more preferable of two.
		 * c: start to think about giving up.
		 *
		 * If we get here three or more times, sync the mpool to force
		 * out queue extent pages.  While we might not have enough
		 * space for what we want and flushing is expensive, why not?
		 * Then sleep for a second, hopefully someone else will run and
		 * free up some memory.
		 *
		 * Always try to allocate memory too, in case some other thread
		 * returns its memory to the region.
		 *
		 * We don't have any way to know an allocation has no way to
		 * succeed.  Fail if no pages are returned to the cache after
		 * we've been trying for a relatively long time.
		 *
		 * !!!
		 * This test ignores pathological cases like no buffers in the
		 * system -- we check for that early on, so it isn't possible.
		 */
		if (buckets++ == c_mp->htab_buckets) {
			if (freed_space > 0)
				goto alloc;
			MPOOL_REGION_UNLOCK(env, infop);

			aggressive++;
			/*
			 * Once aggressive, we consider all buffers. Setting the
			 * ceiling above MPOOL_CLOCK_MAX lets us still select a
			 * victim even if every buffer is at maximum warmth.
			 */
			high_priority = MPOOL_CLOCK_MAX + 1;
			PERFMON4(env, mpool, alloc_wrap,
			    len, infop->id, aggressive, c_mp->put_counter);
			switch (aggressive) {
			case 1:
				break;
			case 2:
				put_counter = c_mp->put_counter;
				break;
			case 3:
			case 4:
			case 5:
			case 6:
				(void)__memp_sync_int(
				    env, NULL, 0, DB_SYNC_ALLOC, NULL, NULL);

				__os_yield(env, 1, 0);
				break;
			default:
				aggressive = 1;
				if (put_counter == c_mp->put_counter)
					giveup = 1;
				break;
			}

			MPOOL_REGION_LOCK(env, infop);
			goto alloc;
		}

		/*
		 * Skip empty buckets.
		 *
		 * We can check for empty buckets before locking the hash
		 * bucket as we only care if the pointer is zero or non-zero.
		 */
		if (SH_TAILQ_FIRST(&hp->hash_bucket, __bh) == NULL)
			continue;

		/*
		 * Set aggressive if the bounded COOL-first window found no COOL
		 * victim (regression R3, rfc/0002/R3-FIX.md).  Escalating here
		 * does not cool the hot set -- aggressive only widens which
		 * buffers are *considered*; selection is still lowest-warmth
		 * first, so a COOL victim (if one exists anywhere the sweep
		 * reaches) is still evicted before any HOT buffer.
		 */
		if (aggressive == 0 && buckets >= MPOOL_COOL_SWEEP_LIMIT) {
			aggressive = 1;
			/* Once aggressive, we consider all buffers. */
			high_priority = MPOOL_CLOCK_MAX + 1;
		}

		/* Unlock the region and lock the hash bucket. */
		MPOOL_REGION_UNLOCK(env, infop);
		MUTEX_READLOCK(env, hp->mtx_hash);
		h_locked = 1;
		b_lock = 0;

		/*
		 * Find a buffer we can use.
		 *
		 * We use the lowest-LRU singleton buffer if we find one and
		 * it's better than the result of another hash bucket we've
		 * reviewed.  We do not use a buffer which has a priority
		 * greater than high_priority unless we are being aggressive.
		 *
		 * With MVCC buffers, the situation is more complicated: we
		 * don't want to free a buffer out of the middle of an MVCC
		 * chain, since that requires I/O.  So, walk the buffers,
		 * looking for an obsolete buffer at the end of an MVCC chain.
		 * Once a buffer becomes obsolete, its warmth is
		 * irrelevant because that version can never be accessed again.
		 *
		 * If we don't find any obsolete MVCC buffers, we will get
		 * aggressive, and in that case consider the lowest priority
		 * buffer within a chain.
		 *
		 * Ignore referenced buffers, we can't get rid of them.
		 */
retry_search:	bhp = NULL;
		bucket_priority = high_priority;
		obsolete = 0;
		SH_TAILQ_FOREACH(current_bhp, &hp->hash_bucket, hq, __bh) {
			/*
			 * First, do the standard LRU check for singletons.
			 * We can use the buffer if it is unreferenced, has a
			 * priority that isn't too high (unless we are
			 * aggressive), and is better than the best candidate
			 * we have found so far in this bucket.
			 */
			if (SH_CHAIN_SINGLETON(current_bhp, vc)) {
				u_int32_t warmth;

				if (BH_REFCOUNT(current_bhp) != 0 ||
				    current_bhp->wired)
					continue;
				buffers++;
				/*
				 * A buffer of a dead file (removed, or a closed
				 * temporary or in-memory database) can never
				 * be read again and is discarded without a
				 * write, so take it whatever its warmth.
				 */
				if (((MPOOLFILE *)R_ADDR(dbmp->reginfo,
				    current_bhp->mf_offset))->deadfile) {
					if (bhp != NULL)
						atomic_dec(env, &bhp->ref);
					bhp = current_bhp;
					atomic_inc(env, &bhp->ref);
					goto this_buffer;
				}
				warmth = current_bhp->priority;
				/*
				 * COOL-first, scan-resistant selection.  In the
				 * normal (non-aggressive) sweep we only touch the
				 * COOL band: a HOT-band buffer is protected (not
				 * aged, not selected), a COOL buffer above 0 is
				 * aged one step (second chance), and a buffer at
				 * warmth 0 is the victim.  A scan keeps supplying
				 * warmth-0 COOL pages, so the hot working set is
				 * never aged out from under it.  When aggressive
				 * (a full sweep found no COOL victim) we consider
				 * and age every buffer, cooling the hot band too.
				 * The warmth store races benignly with concurrent
				 * puts, the same tolerance the old LRU had.
				 */
				if (!aggressive) {
					if (warmth >= MPOOL_CLOCK_HOT)
						continue;
					if (warmth != 0) {
						warmth--;
						current_bhp->priority = warmth;
						if (warmth != 0)
							continue;
					}
				}
				if (bucket_priority > warmth) {
					bucket_priority = warmth;
					if (bhp != NULL)
						atomic_dec(env, &bhp->ref);
					bhp = current_bhp;
					atomic_inc(env, &bhp->ref);
				}
				continue;
			}

			/*
			 * For MVCC buffers, walk through the chain.  If we are
			 * aggressive, choose the best candidate from within
			 * the chain for freezing.
			 */
			for (mvcc_bhp = oldest_bhp = current_bhp;
			    mvcc_bhp != NULL;
			    oldest_bhp = mvcc_bhp,
			    mvcc_bhp = SH_CHAIN_PREV(mvcc_bhp, vc, __bh)) {
				DB_ASSERT(env, mvcc_bhp !=
				    SH_CHAIN_PREV(mvcc_bhp, vc, __bh));
				if ((aggressive < 2 &&
				    ++versions < (buffers >> 2)) ||
				    BH_REFCOUNT(mvcc_bhp) != 0)
					continue;
				buffers++;
				if (!F_ISSET(mvcc_bhp, BH_FROZEN) &&
				    (bhp == NULL ||
				    bhp->priority > mvcc_bhp->priority)) {
					if (bhp != NULL)
						atomic_dec(env, &bhp->ref);
					bhp = mvcc_bhp;
					atomic_inc(env, &bhp->ref);
				}
			}

			/*
			 * oldest_bhp is the last buffer on the MVCC chain, and
			 * an obsolete buffer at the end of the MVCC chain gets
			 * used without further search. Before checking for
			 * obsolescence, update the cached oldest reader LSN in
			 * the bucket if it is older than call's oldest_reader.
			 */
			if (BH_REFCOUNT(oldest_bhp) != 0)
				continue;

			if (LOG_COMPARE(&oldest_reader, &hp->old_reader) > 0) {
				if (IS_MAX_LSN(oldest_reader) &&
				   (ret = __txn_oldest_reader(
				    env, &oldest_reader)) != 0) {
					MUTEX_UNLOCK(env, hp->mtx_hash);
					if (bhp != NULL)
						atomic_dec(env, &bhp->ref);
					return (ret);
				}
				if (LOG_COMPARE(&oldest_reader,
				    &hp->old_reader) > 0)
					hp->old_reader = oldest_reader;
			}

			if (BH_OBSOLETE(oldest_bhp, hp->old_reader, vlsn)) {
				if (aggressive < 2)
					buffers++;
				obsolete = 1;
				if (bhp != NULL)
					atomic_dec(env, &bhp->ref);
				bhp = oldest_bhp;
				atomic_inc(env, &bhp->ref);
				goto this_buffer;
			}
		}

		/*
		 * bhp is either NULL or the best candidate buffer.
		 * We'll use the chosen buffer only if we have compared its
		 * priority against one chosen from another hash bucket.
		 */
		if (bhp == NULL)
			goto next_hb;

		priority = bhp->priority;

		/*
		 * Compare two hash buckets and select the one with the lower
		 * priority. Performance testing showed looking at two improves
		 * the LRU-ness and looking at more only does a little better.
		 */
		if (hp_saved == NULL) {
			hp_saved = hp;
			priority_saved = priority;
			goto next_hb;
		}

		/*
		 * If the buffer we just found is a better choice than our
		 * previous choice, use it.
		 *
		 * If the previous choice was better, pretend we're moving
		 * from this hash bucket to the previous one and re-do the
		 * search.
		 *
		 * We don't worry about simply swapping between two buckets
		 * because that could only happen if a buffer was removed
		 * from the chain, or its priority updated.   If a buffer
		 * is removed from the chain, some other thread has managed
		 * to discard a buffer, so we're moving forward.  Updating
		 * a buffer's priority will make it a high-priority buffer,
		 * so we'll ignore it when we search again, and so we will
		 * eventually zero in on a buffer to use, or we'll decide
		 * there are no buffers we can use.
		 *
		 * If there's only a single hash bucket with buffers, we'll
		 * search the bucket once, choose a buffer, walk the entire
		 * list of buckets and search it again.   In the case of a
		 * system that's busy, it's possible to imagine a case where
		 * we'd loop for a long while.  For that reason, and because
		 * the test is easy, we special case and test for it.
		 */
		if (priority > priority_saved && hp != hp_saved) {
			MUTEX_UNLOCK(env, hp->mtx_hash);
			hp_tmp = hp_saved;
			hp_saved = hp;
			hp = hp_tmp;
			priority_saved = priority;
			MUTEX_READLOCK(env, hp->mtx_hash);
			h_locked = 1;
			DB_ASSERT(env, BH_REFCOUNT(bhp) > 0);
			atomic_dec(env, &bhp->ref);
			goto retry_search;
		}

		/*
		 * Discard any previously remembered hash bucket, we've got
		 * a winner.
		 */
this_buffer:	/*
		 * Discard any previously remembered hash bucket, we've got
		 * a winner.
		 */
		hp_saved = NULL;

		/* Drop the hash mutex and lock the buffer exclusively. */
		MUTEX_UNLOCK(env, hp->mtx_hash);
		h_locked = 0;

		/* Don't bother trying to latch a busy buffer. */
		if (BH_REFCOUNT(bhp) > 1)
			goto next_hb;

		/* We cannot block as the caller is probably holding locks. */
		if ((ret = MUTEX_TRYLOCK(env, bhp->mtx_buf)) != 0) {
			if (ret != DB_LOCK_NOTGRANTED)
				return (ret);
			goto next_hb;
		}
		BH_SET_EXCLUSIVE(bhp);
		b_lock = 1;

		/* Someone may have grabbed it while we got the lock. */
		if (BH_REFCOUNT(bhp) != 1)
			goto next_hb;

		/*
		 * RFC 0007 phase 1: an optimistic reader holds no ref, so
		 * BH_REFCOUNT above does not see it.  Its per-thread pin record
		 * does.  BH_SET_EXCLUSIVE above already bumped the generation
		 * and marked the frame in flux, and it did so with a fence, so
		 * the order is: bump, then scan.  A reader that publishes its
		 * pin before the bump is seen here; one that publishes after
		 * the bump fails validation.  Neither can slip through.
		 *
		 * O(threads) and off the hot path, but eviction is not rare
		 * under memory pressure -- see the measurement in
		 * test/bench/OPTIMISTIC-READS-2026-09.md.
		 */
		if (__memp_bh_pinned(env, infop, bhp))
			goto next_hb;

		/* Find the associated MPOOLFILE. */
		bh_mfp = R_ADDR(dbmp->reginfo, bhp->mf_offset);

		/* If the page is dirty, write it. */
		ret = 0;
		dirty_eviction = 0;
		if (F_ISSET(bhp, BH_DIRTY)) {
			DB_ASSERT(env, atomic_read_relaxed(&hp->hash_page_dirty) > 0);
			ret = __memp_bhwrite(dbmp, hp, bh_mfp, bhp, 0);
			DB_ASSERT(env, atomic_read(&bhp->ref) > 0);

			/*
			 * If a write fails for any reason, we can't proceed.
			 *
			 * If there's a write error and we're having problems
			 * finding something to allocate, avoid selecting this
			 * buffer again by maximizing its priority.
			 */
			if (ret != 0) {
				if (ret != EPERM && ret != EAGAIN) {
					write_error++;
					__db_errx(env, DB_STR_A("3018",
		"%s: unwritable page %d remaining in the cache after error %d",
					    "%s %d %d"),
					    __memp_fns(dbmp, bh_mfp),
					    bhp->pgno, ret);
				}
				bhp->priority = MPOOL_CLOCK_MAX;

				goto next_hb;
			}

			dirty_eviction = 1;
		}

		/*
		 * Freeze this buffer, if necessary.  That is, if the buffer is
		 * part of an MVCC chain and could be required by a reader.
		 */
		if (SH_CHAIN_HASPREV(bhp, vc) ||
		    (SH_CHAIN_HASNEXT(bhp, vc) && !obsolete)) {
			if (!aggressive ||
			    F_ISSET(bhp, BH_DIRTY | BH_FROZEN))
				goto next_hb;
			ret = __memp_bh_freeze(
			    dbmp, infop, hp, bhp, &alloc_freeze);
			if (ret == EIO)
				write_error++;
			if (ret == EBUSY || ret == EIO ||
			    ret == ENOMEM || ret == ENOSPC) {
				ret = 0;
				goto next_hb;
			} else if (ret != 0) {
				DB_ASSERT(env, BH_REFCOUNT(bhp) > 0);
				DB_ASSERT(env, b_lock);
				BH_CLR_EXCLUSIVE(bhp);
				MUTEX_UNLOCK(env, bhp->mtx_buf);
				atomic_dec(env, &bhp->ref);
				DB_ASSERT(env, !h_locked);
				return (ret);
			}
		}

		MUTEX_LOCK(env, hp->mtx_hash);
		h_locked = 1;

		/*
		 * We released the hash bucket lock while doing I/O, so another
		 * thread may have acquired this buffer and incremented the ref
		 * count or dirtied the buffer or installed a new version after
		 * we wrote it, in which case we can't have it.
		 */
		if (BH_REFCOUNT(bhp) != 1 || F_ISSET(bhp, BH_DIRTY) ||
		    (SH_CHAIN_HASNEXT(bhp, vc) &&
		    SH_CHAIN_NEXTP(bhp, vc, __bh)->td_off != bhp->td_off &&
		    !BH_OBSOLETE(bhp, hp->old_reader, vlsn)))
			goto next_hb;

		/*
		 * If the buffer is frozen, thaw it and look for another one
		 * we can use. (Calling __memp_bh_freeze above will not
		 * mark bhp BH_FROZEN.)
		 */
		if (F_ISSET(bhp, BH_FROZEN)) {
			DB_ASSERT(env, obsolete || SH_CHAIN_SINGLETON(bhp, vc));
			DB_ASSERT(env, BH_REFCOUNT(bhp) > 0);
			if (!F_ISSET(bhp, BH_THAWED)) {
				/*
				 * This call releases the hash bucket mutex.
				 * We're going to retry the search, so we need
				 * to re-lock it.
				 */
				if ((ret = __memp_bh_thaw(dbmp,
				    infop, hp, bhp, NULL)) != 0)
					return (ret);
				MUTEX_READLOCK(env, hp->mtx_hash);
			} else {
				BH_CLR_EXCLUSIVE(bhp);
				MUTEX_UNLOCK(env, bhp->mtx_buf);
				need_free = (atomic_dec(env, &bhp->ref) == 0);
				if (need_free) {
					MPOOL_REGION_LOCK(env, infop);
					SH_TAILQ_INSERT_TAIL(&c_mp->free_frozen,
					    bhp, hq);
					MPOOL_REGION_UNLOCK(env, infop);
				}
			}
			bhp = NULL;
			b_lock = alloc_freeze = 0;
			goto retry_search;
		}

		/* We are certainly freeing this buf; now update statistic. */
		if (dirty_eviction)
			STAT_INC(env, mpool,
			    dirty_eviction, c_mp->stat.st_rw_evict, infop->id);
		else
			STAT_INC(env, mpool,
			    clean_eviction, c_mp->stat.st_ro_evict, infop->id);
		/*
		 * If we need some empty buffer headers for freezing, turn the
		 * buffer we've found into frozen headers and put them on the
		 * free list.  Only reset alloc_freeze if we've actually
		 * allocated some frozen buffer headers.
		 */
		if (alloc_freeze) {
			if ((ret = __memp_bhfree(dbmp,
			     infop, bh_mfp, hp, bhp, 0)) != 0)
				return (ret);
			b_lock = 0;
			h_locked = 0;

			MVCC_MPROTECT(bhp->buf, bh_mfp->pagesize,
			    PROT_READ | PROT_WRITE | PROT_EXEC);

			MPOOL_REGION_LOCK(env, infop);
			SH_TAILQ_INSERT_TAIL(&c_mp->alloc_frozen,
			    (BH_FROZEN_ALLOC *)bhp, links);
			frozen_bhp = (BH_FROZEN_PAGE *)
			    ((BH_FROZEN_ALLOC *)bhp + 1);
			endp = (u_int8_t *)bhp->buf + bh_mfp->pagesize;
			while ((u_int8_t *)(frozen_bhp + 1) < endp) {
				frozen_bhp->header.mtx_buf = MUTEX_INVALID;
				SH_TAILQ_INSERT_TAIL(&c_mp->free_frozen,
				    (BH *)frozen_bhp, hq);
				frozen_bhp++;
			}
			MPOOL_REGION_UNLOCK(env, infop);

			alloc_freeze = 0;
			MUTEX_READLOCK(env, hp->mtx_hash);
			h_locked = 1;
			goto retry_search;
		}

		/*
		 * Check to see if the buffer is the size we're looking for.
		 * If so, we can simply reuse it.  Otherwise, free the buffer
		 * and its space and keep looking.
		 */
		if (mfp != NULL && mfp->pagesize == bh_mfp->pagesize) {
			if ((ret = __memp_bhfree(dbmp,
			     infop, bh_mfp, hp, bhp, 0)) != 0)
				return (ret);
			p = bhp;
			goto found;
		}

		freed_space += sizeof(*bhp) + bh_mfp->pagesize;
		if ((ret =
		    __memp_bhfree(dbmp, infop,
			 bh_mfp, hp, bhp, BH_FREE_FREEMEM)) != 0)
			return (ret);

		/* Reset "aggressive" and "write_error" if we free any space. */
		if (aggressive > 1)
			aggressive = 1;
		write_error = 0;

		/*
		 * Unlock this buffer and re-acquire the region lock. If
		 * we're reaching here as a result of calling memp_bhfree, the
		 * buffer lock has already been discarded.
		 */
		if (0) {
next_hb:		if (bhp != NULL) {
				DB_ASSERT(env, BH_REFCOUNT(bhp) > 0);
				if (b_lock) {
					BH_CLR_EXCLUSIVE(bhp);
					MUTEX_UNLOCK(env, bhp->mtx_buf);
				}
				atomic_dec(env, &bhp->ref);
			}
			if (h_locked)
				MUTEX_UNLOCK(env, hp->mtx_hash);
			h_locked = 0;
		}
		MPOOL_REGION_LOCK(env, infop);

		/*
		 * Retry the allocation as soon as we've freed up sufficient
		 * space.  We're likely to have to coalesce of memory to
		 * satisfy the request, don't try until it's likely (possible?)
		 * we'll succeed.
		 */
		if (freed_space >= 3 * len)
			goto alloc;
	}
	/* NOTREACHED */
}

/*
 * __memp_free --
 *	Free some space from a cache region.
 *
 * PUBLIC: void __memp_free __P((REGINFO *, void *));
 */
void
__memp_free(infop, buf)
	REGINFO *infop;
	void *buf;
{
	__env_alloc_free(infop, buf);
}

/*
 * __memp_purge_obsolete --
 *	Proactively reclaim obsolete MVCC version buffers -- those that no
 *	active reader's snapshot can ever see again -- so the committed
 *	snapshot TXN_DETAILs their versions pin (parked on region->mvcc_txn
 *	with TXN_DTL_SNAPSHOT and their mvcc_mtx retained) get freed without
 *	waiting for cache-allocation pressure to revisit the bucket.
 *
 *	Why this exists: __memp_alloc frees obsolete versions ONLY when it is
 *	hunting an eviction victim in a bucket.  With a large cache and a wide
 *	keyspace that never fills it, an obsolete version's bucket is never
 *	rescanned, so its detail (and mvcc_mtx slot) is retained without bound
 *	(#138).  This routine, called from the checkpoint path, walks every
 *	bucket once and frees exactly the buffers __memp_alloc would have
 *	freed as obsolete -- reusing the SAME BH_OBSOLETE test, the SAME
 *	hp->old_reader advance, and the SAME __memp_bhfree/__txn_remove_buffer
 *	free path.  It introduces NO new reclamation protocol and NO new lock
 *	ordering.
 *
 *	CORRECTNESS INVARIANT: a version is freed only when BH_OBSOLETE says
 *	its successor version is already visible to the oldest reader -- i.e.
 *	no live reader can ever read this version again.  We compute the
 *	oldest-reader frontier once up front and only advance hp->old_reader
 *	toward it (never past a value some reader might still need), exactly
 *	as __memp_alloc does.  We never free a version any active snapshot can
 *	still see.
 *
 *	This is best effort: any buffer that is busy (referenced, dirty,
 *	frozen, or momentarily latched by another thread) is simply skipped;
 *	it will be revisited at the next checkpoint or by eviction.
 *
 * PUBLIC: int __memp_purge_obsolete __P((ENV *));
 */
int
__memp_purge_obsolete(env)
	ENV *env;
{
	BH *bhp, *current_bhp, *oldest_bhp;
	DB_LSN oldest_reader, vlsn;
	DB_MPOOL *dbmp;
	DB_MPOOL_HASH *hp;
	MPOOL *c_mp, *mp;
	MPOOLFILE *bh_mfp;
	REGINFO *infop;
	u_int32_t bucket;
	u_int i;
	int ret;

	if (!MPOOL_ON(env) || !TXN_ON(env))
		return (0);

	dbmp = env->mp_handle;
	mp = dbmp->reginfo[0].primary;
	ret = 0;
	ZERO_LSN(vlsn);

	/*
	 * The visibility frontier.  A version is reclaimable only if the
	 * next-newer version is already visible to this LSN -- i.e. no active
	 * reader could ever see the older version.  Computed once; each bucket
	 * advances its cached hp->old_reader toward it under mtx_hash, mirroring
	 * __memp_alloc.
	 */
	if ((ret = __txn_oldest_reader(env, &oldest_reader)) != 0)
		return (ret);

	for (i = 0; i < mp->nreg; ++i) {
		infop = &dbmp->reginfo[i];
		c_mp = infop->primary;
		hp = R_ADDR(infop, c_mp->htab);
		for (bucket = 0; bucket < c_mp->htab_buckets; ++hp, ++bucket) {
			/* Cheap unlocked skip of empty buckets. */
			if (SH_TAILQ_FIRST(&hp->hash_bucket, __bh) == NULL)
				continue;

retry_bucket:			MUTEX_LOCK(env, hp->mtx_hash);

			/*
			 * Advance this bucket's cached oldest-reader LSN toward
			 * the frontier -- never past it.  Same guarded advance
			 * __memp_alloc performs.
			 */
			if (LOG_COMPARE(&oldest_reader, &hp->old_reader) > 0)
				hp->old_reader = oldest_reader;

			/*
			 * Find an obsolete buffer at the END of an MVCC chain --
			 * the only kind __memp_alloc frees as obsolete.  We free
			 * at most one per lock acquisition, then re-lock, because
			 * __memp_bhfree drops mtx_hash while freeing.
			 */
			bhp = NULL;
			SH_TAILQ_FOREACH(current_bhp,
			    &hp->hash_bucket, hq, __bh) {
				/* Singletons are handled by normal eviction. */
				if (SH_CHAIN_SINGLETON(current_bhp, vc))
					continue;
				/* Walk to the oldest (last) version in the chain. */
				for (oldest_bhp = current_bhp;
				    SH_CHAIN_HASPREV(oldest_bhp, vc);
				    oldest_bhp =
				    SH_CHAIN_PREV(oldest_bhp, vc, __bh))
					continue;
				if (BH_REFCOUNT(oldest_bhp) != 0 ||
				    F_ISSET(oldest_bhp,
				    BH_DIRTY | BH_FROZEN | BH_EXCLUSIVE))
					continue;
				if (!BH_OBSOLETE(oldest_bhp,
				    hp->old_reader, vlsn))
					continue;
				bhp = oldest_bhp;
				break;
			}

			if (bhp == NULL) {
				MUTEX_UNLOCK(env, hp->mtx_hash);
				continue;
			}

			/*
			 * Claim the buffer exclusively, mirroring __memp_alloc:
			 * take a reference, drop mtx_hash, trylock mtx_buf (never
			 * block -- a caller may hold locks), re-lock mtx_hash, and
			 * re-verify the buffer is still the free-able obsolete
			 * oldest version before calling __memp_bhfree.
			 */
			atomic_inc(env, &bhp->ref);
			MUTEX_UNLOCK(env, hp->mtx_hash);

			if ((ret = MUTEX_TRYLOCK(env, bhp->mtx_buf)) != 0) {
				atomic_dec(env, &bhp->ref);
				if (ret != DB_LOCK_NOTGRANTED)
					return (ret);
				ret = 0;
				continue;
			}
			BH_SET_EXCLUSIVE(bhp);
			MUTEX_LOCK(env, hp->mtx_hash);

			/*
			 * Re-verify under both latches: another thread may have
			 * referenced, dirtied, frozen, extended, or already freed
			 * (making it a singleton) this buffer, or a new reader may
			 * have made it no longer obsolete.  Any of those and we
			 * release and move on -- exactly __memp_alloc's re-checks.
			 */
			if (BH_REFCOUNT(bhp) != 1 ||
			    F_ISSET(bhp, BH_DIRTY | BH_FROZEN) ||
			    SH_CHAIN_HASPREV(bhp, vc) ||
			    !SH_CHAIN_HASNEXT(bhp, vc) ||
			    !BH_OBSOLETE(bhp, hp->old_reader, vlsn)) {
				BH_CLR_EXCLUSIVE(bhp);
				MUTEX_UNLOCK(env, bhp->mtx_buf);
				atomic_dec(env, &bhp->ref);
				MUTEX_UNLOCK(env, hp->mtx_hash);
				continue;
			}

			bh_mfp = R_ADDR(dbmp->reginfo, bhp->mf_offset);

			/*
			 * Free the buffer for real.  __memp_bhfree unlinks it from
			 * the version chain, calls __txn_remove_buffer (which drops
			 * the owning detail's mvcc_ref and frees the detail + its
			 * mvcc_mtx when it reaches 0 -- the reclamation we want),
			 * releases mtx_hash and mtx_buf, and returns the memory.
			 */
			if ((ret = __memp_bhfree(dbmp, infop,
			    bh_mfp, hp, bhp, BH_FREE_FREEMEM)) != 0)
				return (ret);

			/* Bucket may hold more obsolete versions; rescan it. */
			goto retry_bucket;
		}
	}

	return (ret);
}

/*
 * __memp_bh_pinned --
 *	RFC 0007 phase 1: is this frame referenced by any LIVE thread's pin
 *	list?  Eviction must not reuse a frame that an optimistic (pin-free)
 *	reader is looking at, and bhp->ref no longer tells it -- the per-thread
 *	pin record does.
 *
 *	A stale pin left behind by a DEAD process must NOT block eviction, or a
 *	single SIGKILLed reader wedges that frame (and, once enough frames are
 *	wedged, the whole pool) until failchk runs.  So a pin only counts when
 *	the owning thread of control is (a) in a state that means it is inside
 *	the library and (b) alive according to the application's is_alive
 *	callback, when one is configured.
 *
 *	When no is_alive callback is configured (the default) liveness cannot be
 *	established, and this returns "pinned" for any in-use slot -- exactly
 *	the behaviour bhp->ref had, since a dead process's leaked ref also
 *	blocked eviction.  DB_ENV->set_isalive is what buys the improvement, and
 *	that is already the documented requirement for failchk.
 *
 * PUBLIC: int __memp_bh_pinned __P((ENV *, REGINFO *, BH *));
 */
int
__memp_bh_pinned(env, infop, bhp)
	ENV *env;
	REGINFO *infop;
	BH *bhp;
{
	DB_ENV *dbenv;
	DB_HASHTAB *htab;
	DB_MPOOL *dbmp;
	DB_THREAD_INFO *ip;
	PIN_LIST *list, *lp;
	roff_t b_ref;
	u_int32_t i;
	int region;

	if ((htab = env->thr_hashtab) == NULL)
		return (0);
	dbenv = env->dbenv;
	dbmp = env->mp_handle;
	b_ref = R_OFFSET(infop, bhp);
	region = (int)(infop - dbmp->reginfo);

	for (i = 0; i < env->thr_nbucket; i++)
		SH_TAILQ_FOREACH(ip, &htab[i], dbth_links, __db_thread_info) {
			/*
			 * A slot not in use, or one whose thread has left the
			 * library, cannot be mid-descent.  THREAD_OUT is the
			 * normal idle state and its pin list must be empty; if
			 * it is not, the owner died holding pins.
			 */
			if (ip->dbth_state == THREAD_SLOT_NOT_IN_USE ||
			    ip->dbth_state == THREAD_BLOCKED_DEAD)
				continue;
			if (ip->dbth_pincount == 0)
				continue;
			/*
			 * Dead owner: its pins are garbage that failchk will
			 * reclaim.  Do not let them block eviction.
			 */
			if (ALIVE_ON(env) && !dbenv->is_alive(
			    dbenv, ip->dbth_pid, ip->dbth_tid, 0))
				continue;

			list = R_ADDR(env->reginfo, ip->dbth_pinlist);
			for (lp = list; lp < &list[ip->dbth_pinmax]; lp++)
				if (lp->b_ref == b_ref && lp->region == region)
					return (1);
		}
	return (0);
}
