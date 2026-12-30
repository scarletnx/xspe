/* linestripe.h - 128-byte cache-line stripes: bounded-backoff spin lock + lock-free 64-bit generation counter.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Each 64-byte-aligned entry holds the stripe spin lock and an atomic 64-bit
 * generation counter in the same cache line (zero extra memory, zero false
 * sharing between adjacent stripes). Reservation commits (PPU stwcx./stdcx.,
 * SPU putllc/putlluc, DMA puts) bump the stripe's generation atomically in O(1)
 * without a global mutex or per-CPU monitor scan.
 */
#ifndef CTIL_LINESTRIPE_H
#define CTIL_LINESTRIPE_H

#include <stdint.h>

#include "waitword.h"

#define LINE_STRIPES 4096u

#ifndef CTIL_ONE_THREAD

static inline void ctil_line_spin_pause(void)
{
#if defined(_WIN32)
	YieldProcessor();
#elif defined(__x86_64__) || defined(__i386__)
	__asm__ __volatile__("pause" : : : "memory");
#elif defined(__aarch64__) || (defined(__ARM_ARCH) && __ARM_ARCH >= 7)
	__asm__ __volatile__("yield" : : : "memory");
#elif defined(__powerpc__) || defined(__powerpc64__)
	ctil_wait_word_pause();
#else
	__asm__ __volatile__("" : : : "memory");
#endif
}

static inline void ctil_line_spin_done(void)
{
	ctil_wait_word_done();
}

/* Spin iterations before yielding the line-stripe lock:
 *   1. Explicit override via -DCTIL_LINE_SPINS=... or prior #define.
 *   2. On Cell PPE (CTIL_CELL_PPE), waitword.h includes lv2nums.h, which exports
 *      LV2_LINE_SPINS derived from src/isa/ppc/wait.lisp via src/os/lv2/wait.lisp
 *      (54-cycle SMT look vs 1600-cycle syscall before falling back to sys_timer_usleep).
 *   3. Documented fallback (64u) when compiled standalone (tests/lv2/line_stripe.c)
 *      or on non-LV2 hosts before host waitgen.h (#6201) exports a per-CPU spin bound. */
#ifndef CTIL_LINE_SPINS
#ifdef LV2_LINE_SPINS
#define CTIL_LINE_SPINS LV2_LINE_SPINS
#else
#define CTIL_LINE_SPINS 64u
#endif
#endif

#ifndef CTIL_LINE_YIELD
#if defined(_WIN32)
#define CTIL_LINE_YIELD() SwitchToThread()
#else
#define CTIL_LINE_YIELD() sched_yield()
#endif
#endif

#if defined(__GCC_ATOMIC_LLONG_LOCK_FREE) && __GCC_ATOMIC_LLONG_LOCK_FREE != 2
typedef uint32_t ctil_line_gen_t;
#define CTIL_LINE_PAD1_BYTES 52
#else
typedef uint64_t ctil_line_gen_t;
#define CTIL_LINE_PAD1_BYTES 48
#endif

#ifdef _MSC_VER
__declspec(align(64))
#endif
struct ctil_line_stripe {
	unsigned char lock;
	unsigned char pad0[7];
	ctil_line_gen_t gen;
	unsigned char pad1[CTIL_LINE_PAD1_BYTES];
}
#ifndef _MSC_VER
__attribute__((aligned(64)))
#endif
;

static struct ctil_line_stripe line_stripe[LINE_STRIPES];

void CTIL_N(host_line_lock)(uint64_t ea)
{
	unsigned char *l = &line_stripe[(ea >> 7) & (LINE_STRIPES - 1u)].lock;
	unsigned spins = 0;
	int spun = 0;
	while (__atomic_test_and_set(l, __ATOMIC_ACQUIRE)) {
		while (__atomic_load_n(l, __ATOMIC_RELAXED)) {
			if (++spins < (unsigned)CTIL_LINE_SPINS) {
				ctil_line_spin_pause();
				spun = 1;
			} else {
				spins = 0;
				if (spun) {
					ctil_line_spin_done();
					spun = 0;
				}
				CTIL_LINE_YIELD();
			}
		}
	}
	if (spun)
		ctil_line_spin_done();
}

void CTIL_N(host_line_unlock)(uint64_t ea)
{
	__atomic_clear(&line_stripe[(ea >> 7) & (LINE_STRIPES - 1u)].lock, __ATOMIC_RELEASE);
}

uint64_t CTIL_N(host_line_gen)(uint64_t ea)
{
	return (uint64_t)__atomic_load_n(&line_stripe[(ea >> 7) & (LINE_STRIPES - 1u)].gen, __ATOMIC_ACQUIRE)
	       + UINT64_C(1);
}

uint64_t CTIL_N(host_line_bump)(uint64_t ea)
{
	return (uint64_t)__atomic_add_fetch(&line_stripe[(ea >> 7) & (LINE_STRIPES - 1u)].gen, (ctil_line_gen_t)1u,
	                                    __ATOMIC_ACQ_REL)
	       + UINT64_C(1);
}

#else /* CTIL_ONE_THREAD */

static uint64_t line_stripe_gen[LINE_STRIPES];

void CTIL_N(host_line_lock)(uint64_t ea) { (void)ea; }
void CTIL_N(host_line_unlock)(uint64_t ea) { (void)ea; }

uint64_t CTIL_N(host_line_gen)(uint64_t ea)
{
	return line_stripe_gen[(ea >> 7) & (LINE_STRIPES - 1u)] + UINT64_C(1);
}

uint64_t CTIL_N(host_line_bump)(uint64_t ea)
{
	return ++line_stripe_gen[(ea >> 7) & (LINE_STRIPES - 1u)] + UINT64_C(1);
}

#endif /* CTIL_ONE_THREAD */

#endif /* CTIL_LINESTRIPE_H */
