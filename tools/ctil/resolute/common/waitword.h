/* waitword.h - cache-line monitored word wait (MONITORX/MWAITX on AMD, atomic load + pause elsewhere).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Watches a 4-byte-aligned word in place for up to a bounded tick/time budget,
 * returning 1 immediately when *p != exp_raw and 0 if the budget expires first.
 * Re-checks *p after arming MONITORX so a concurrent store can never be missed.
 */
#ifndef CTIL_WAITWORD_H
#define CTIL_WAITWORD_H

#include <stdint.h>

#if defined(__x86_64__) || (defined(__i386__) && defined(__SSE2__))
#include <immintrin.h>
#define CTIL_WAITWORD_TSC 1
#else
#define CTIL_WAITWORD_TSC 0
#endif

/* The Cell's PPE is told by the build (CTIL_CELL_PPE, tools/lv2/lv2prog.cmake: LV2 runs on nothing else), not by the
 * compiler: a kit for it is compiled as a 970's. It has pauses of its own, or 28 to or 31, which hold the thread's
 * dispatch for 8 to 16 cycles (IBM, Cell Broadband Engine Programming Tutorial 3.0, table 3: __db8cyc to __db16cyc);
 * or 27,27,27, which Power ISA 2.06 made the hint of a thread that waits, is a plain nop there. A POWER reads
 * or 31,31,31 as a priority, so no other PowerPC gets it. No form changes a priority in a program on a console. */

/* the looks between two reads of the clock: a wait ends late by so many and that read at most. On the PPE 15, made from
 * what both cost there (src/os/lv2/wait.lisp): 270 ns beside a thread at work and 125 ns alone, where a sleep of LV2
 * ends 7200 ns late */
#ifdef CTIL_CELL_PPE
#include "lv2nums.h"
#define CTIL_WAIT_LOOKS LV2_WAIT_LOOKS
#else
#define CTIL_WAIT_LOOKS 1
#endif

static inline void ctil_wait_word_pause(void)
{
#if defined(_WIN32)
	YieldProcessor();
#elif defined(__x86_64__) || (defined(__i386__) && defined(__SSE2__))
	__asm__ __volatile__("pause" : : : "memory");
#elif defined(__aarch64__) || (defined(__ARM_ARCH) && __ARM_ARCH >= 7)
	__asm__ __volatile__("yield" : : : "memory");
#elif (defined(__powerpc__) || defined(__powerpc64__)) && defined(CTIL_CELL_PPE)
	__asm__ __volatile__("or 31,31,31; or 31,31,31; or 31,31,31; or 31,31,31" : : : "memory");
#elif defined(__powerpc__) || defined(__powerpc64__)
	__asm__ __volatile__("or 27,27,27" : : : "memory");
#else
	__asm__ __volatile__("" : : : "memory");
#endif
}

static inline void ctil_wait_word_done(void)
{
#if (defined(__powerpc__) || defined(__powerpc64__)) && !defined(CTIL_CELL_PPE)
	__asm__ __volatile__("or 2,2,2" : : : "memory");
#endif
}

#if CTIL_WAITWORD_TSC && !defined(_MSC_VER)
static inline uint8_t ctil_wait_word_tsc_loop(const uint32_t *p, uint32_t exp_raw, uint64_t ticks, int mwaitx)
{
	uint64_t k0;
	if (__atomic_load_n(p, __ATOMIC_ACQUIRE) != exp_raw)
		return 1u;
	if (ticks == 0u)
		return 0u;
	k0 = __rdtsc();
	for (;;) {
		uint64_t k;
		if (__atomic_load_n(p, __ATOMIC_ACQUIRE) != exp_raw)
			return 1u;
		_mm_lfence();
		k = __rdtsc() - k0;
		if (k >= ticks)
			return __atomic_load_n(p, __ATOMIC_ACQUIRE) != exp_raw ? 1u : 0u;
		if (mwaitx) {
			uint64_t left = ticks - k;
			uint32_t cap = (uint32_t)(left < 1000u ? left : 1000u);
			void *mon = (void *)((uintptr_t)p & ~(uintptr_t)63u);
#ifdef __xspe_cc__
			__builtin_cbc_wait((volatile uint64_t *)mon, cap);
#else
			__asm__ volatile("monitorx" : : "a"(mon), "c"(0), "d"(0) : "memory");
			if (__atomic_load_n(p, __ATOMIC_ACQUIRE) != exp_raw)
				return 1u;
			__asm__ volatile("mwaitx" : : "a"(0xf0), "b"(cap), "c"(2) : "memory");
#endif
		} else {
			ctil_wait_word_pause();
		}
	}
}
#endif

/* the tick at which a wait of NS nanoseconds that starts at tick NOW ends, on a clock of HZ ticks a second (up to
 * 10^9): rounded up, the last tick of all when the sum has no 64 bits */
static inline uint64_t ctil_wait_end(uint64_t now, uint64_t ns, uint64_t hz)
{
	uint64_t ticks = ns / 1000000000u * hz + (ns % 1000000000u * hz + 999999999u) / 1000000000u;
	return ticks > UINT64_MAX - now ? UINT64_MAX : now + ticks;
}

/* Waits until CHANGED(WHAT, WAS) or until the clock NOW reads END, in NOW's own unit -> 1 when it changed. Every wait
 * with no counter of its own is this loop: a look, a pause, and the clock once in CTIL_WAIT_LOOKS looks */
static inline uint8_t ctil_wait_loop(uint8_t (*changed)(const void *what, uint32_t was), const void *what, uint32_t was,
                                     uint64_t end, uint64_t (*now)(void))
{
	int spun = 0;
	if (changed(what, was))
		return 1u;
	while (now() < end) {
		unsigned looks = CTIL_WAIT_LOOKS;
		do {
			if (changed(what, was)) {
				if (spun)
					ctil_wait_word_done();
				return 1u;
			}
			ctil_wait_word_pause();
			spun = 1;
		} while (--looks);
	}
	if (spun)
		ctil_wait_word_done();
	return changed(what, was) ? 1u : 0u;
}

/* a word at a host address, WAS its value there. PowerPC's load that acquires ends in an isync, at every look: there
 * the look that finds the change acquires, once */
static inline uint8_t ctil_wait_word_changed(const void *p, uint32_t was)
{
#if defined(__powerpc__) || defined(__powerpc64__)
	if (__atomic_load_n((const uint32_t *)p, __ATOMIC_RELAXED) == was)
		return 0u;
	__atomic_thread_fence(__ATOMIC_ACQUIRE);
	return 1u;
#else
	return __atomic_load_n((const uint32_t *)p, __ATOMIC_ACQUIRE) != was ? 1u : 0u;
#endif
}

static inline uint8_t ctil_wait_word_ns_loop(const uint32_t *p, uint32_t exp_raw, uint64_t end_ns,
                                             uint64_t (*now_ns_fn)(void))
{
	return ctil_wait_loop(ctil_wait_word_changed, p, exp_raw, end_ns, now_ns_fn);
}

#endif /* CTIL_WAITWORD_H */
