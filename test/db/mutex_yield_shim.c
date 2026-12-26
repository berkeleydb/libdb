/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * mutex_yield_shim --
 *	Linked into a test binary with -Wl,--wrap=pthread_mutex_lock, this
 *	yields the CPU before every pthread mutex acquisition.
 *
 *	libdb's hybrid latches take their pthread mutex only on the slow path:
 *	a thread that has to sleep on a latch, and a thread that releases a
 *	latch someone is sleeping on and must wake them.  Yielding there widens
 *	the window between a latch's release and the wake-up, which is where
 *	KNOWN-ISSUES S7 lived: a buffer unpinned before its latch was released
 *	could be evicted and its mutex destroyed in that window.  On an 8-CPU
 *	Linux host the shim made test/db/bt_split_restart.c panic in about one
 *	1000-round run in four instead of one in 25.
 */
#include <pthread.h>
#include <sched.h>

int __real_pthread_mutex_lock(pthread_mutex_t *);
int __wrap_pthread_mutex_lock(pthread_mutex_t *);

int
__wrap_pthread_mutex_lock(pthread_mutex_t *m)
{
	(void)sched_yield();
	return (__real_pthread_mutex_lock(m));
}
