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

static inline void ctil_wait_word_pause(void)
{
#if defined(_WIN32)
	YieldProcessor();
#elif defined(__x86_64__) || (defined(__i386__) && defined(__SSE2__))
	__asm__ __volatile__("pause" : : : "memory");
#elif defined(__aarch64__) || defined(__arm__)
	__asm__ __volatile__("yield" : : : "memory");
#elif defined(__powerpc__) || defined(__powerpc64__)
	__asm__ __volatile__("or 27,27,27" : : : "memory");
#else
	__asm__ __volatile__("" : : : "memory");
#endif
}

static inline void ctil_wait_word_done(void)
{
#if defined(__powerpc__) || defined(__powerpc64__)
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

static inline uint8_t ctil_wait_word_ns_loop(const uint32_t *p, uint32_t exp_raw, uint64_t end_ns,
                                             uint64_t (*now_ns_fn)(void))
{
	int spun = 0;
	if (__atomic_load_n(p, __ATOMIC_ACQUIRE) != exp_raw)
		return 1u;
	while (now_ns_fn() < end_ns) {
		if (__atomic_load_n(p, __ATOMIC_ACQUIRE) != exp_raw) {
			if (spun)
				ctil_wait_word_done();
			return 1u;
		}
		ctil_wait_word_pause();
		spun = 1;
	}
	if (spun)
		ctil_wait_word_done();
	return __atomic_load_n(p, __ATOMIC_ACQUIRE) != exp_raw ? 1u : 0u;
}

#endif /* CTIL_WAITWORD_H */
