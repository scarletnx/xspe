/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Lock-free 4 KiB physical wide-memory (wmem) write-watch clock table shared by
 * Win32 (VirtualProtect PAGE_READONLY + VEH) and POSIX (mprotect PROT_READ + SIGSEGV/SIGBUS).
 *
 * Invariants:
 *  1. Fault handlers NEVER acquire any lock and NEVER call into the GPU thread or Lisp.
 *  2. host_wmem_watch_arm NEVER downgrades a gpuown PAGE_NOACCESS / PROT_NONE page to READONLY.
 *  3. wmem_watch_clock starts at 1 and increments atomically on every watched write fault
 *     or reset; lookups compare against seen_clock in O(1) before scanning 4 KiB page slots.
 *  4. A clock of 4 bytes stops at its last value and never starts again: from there on no
 *     token is given out and every page counts as written.
 */
#ifndef XSPE_RESOLUTE_COMMON_WMEM_WATCH_H
#define XSPE_RESOLUTE_COMMON_WMEM_WATCH_H

#include <stdint.h>

#define WMEM_WATCH_SLOTS 65536u
#define WMEM_WATCH_MASK  65535u
#define WMEM_WATCH_MAX_PAGES 4096u
#define WMEM_WATCH_BITSET_MAX_PA (16ull << 30)
#define WMEM_WATCH_BITSET_PAGES  (WMEM_WATCH_BITSET_MAX_PA >> 12) /* exact 1-bit-per-4KiB */
#define WMEM_WATCH_BITSET_WORDS  (WMEM_WATCH_BITSET_PAGES / WMEM_WATCH_WORD_BITS)

/* What the clock, the generations and the bits are kept in: 8 bytes, or 4 on a processor with no atomic access to 8
 * (an i486, 32-bit PowerPC and MIPS), where the compiler calls a library that takes a lock, against invariant 1. The
 * alignment is said in the type, since IA-32's ABI has a uint64_t at multiples of 4 */
#if defined(__GCC_ATOMIC_LLONG_LOCK_FREE) && __GCC_ATOMIC_LLONG_LOCK_FREE != 2
typedef uint32_t wmem_watch_word;
#define WMEM_WATCH_WORD_BITS 32u
#else
typedef uint64_t wmem_watch_word __attribute__((aligned(8)));
#define WMEM_WATCH_WORD_BITS 64u
#endif

static wmem_watch_word wmem_watch_clock = 1u;
static wmem_watch_word wmem_watch_all_gen = 0u;
static uint32_t wmem_watch_active = 0u;
static uint32_t wmem_watch_in_flight = 0u;
static wmem_watch_word wmem_watch_gen[WMEM_WATCH_SLOTS];
static wmem_watch_word wmem_noaccess_bits[WMEM_WATCH_BITSET_WORDS];

static inline wmem_watch_word wmem_bit_mask(uint64_t pg4k)
{
	return (wmem_watch_word)1u << (pg4k % WMEM_WATCH_WORD_BITS);
}

static inline void wmem_bit_set(wmem_watch_word *bits, uint64_t pg4k)
{
	if (pg4k < WMEM_WATCH_BITSET_PAGES)
		__atomic_fetch_or(&bits[pg4k / WMEM_WATCH_WORD_BITS], wmem_bit_mask(pg4k), __ATOMIC_RELEASE);
}

static inline void wmem_bit_clear(wmem_watch_word *bits, uint64_t pg4k)
{
	if (pg4k < WMEM_WATCH_BITSET_PAGES)
		__atomic_fetch_and(&bits[pg4k / WMEM_WATCH_WORD_BITS], ~wmem_bit_mask(pg4k), __ATOMIC_RELEASE);
}

static inline int wmem_bit_test(const wmem_watch_word *bits, uint64_t pg4k)
{
	if (pg4k >= WMEM_WATCH_BITSET_PAGES)
		return 0;
	return (__atomic_load_n(&bits[pg4k / WMEM_WATCH_WORD_BITS], __ATOMIC_ACQUIRE) & wmem_bit_mask(pg4k)) != 0u;
}

static inline int wmem_noaccess_any(uint64_t sp0, uint64_t sp1)
{
	uint64_t sp;
	for (sp = sp0; sp <= sp1; sp++) {
		if (wmem_bit_test(wmem_noaccess_bits, sp))
			return 1;
	}
	return 0;
}

static inline void wmem_watch_wait_no_faults(void)
{
	while (__atomic_load_n(&wmem_watch_in_flight, __ATOMIC_SEQ_CST) != 0u) {
#if !defined(__xspe_cc__) && !defined(_MSC_VER)
#if defined(__x86_64__) || defined(_M_X64) || defined(__i386__)
		__asm__ __volatile__("pause" ::: "memory");
#elif defined(__aarch64__)
		__asm__ __volatile__("yield" ::: "memory");
#endif
#endif
	}
}

static inline uint32_t wmem_watch_slot(uint64_t pg4k)
{
	return (uint32_t)((pg4k ^ (pg4k >> 16)) & (uint64_t)WMEM_WATCH_MASK);
}

static inline void wmem_watch_cas_max(wmem_watch_word *dst, wmem_watch_word val)
{
	wmem_watch_word cur = __atomic_load_n(dst, __ATOMIC_ACQUIRE);
	while (cur < val && !__atomic_compare_exchange_n(dst, &cur, val, 0, __ATOMIC_RELEASE, __ATOMIC_ACQUIRE))
		;
}

/* a clock of 4 bytes at its last value (invariant 4) */
static inline int wmem_watch_clock_over(wmem_watch_word c)
{
	return WMEM_WATCH_WORD_BITS == 32u && c == UINT32_MAX;
}

/* the clock's next value */
static inline wmem_watch_word wmem_watch_tick(void)
{
	wmem_watch_word c;
	if (WMEM_WATCH_WORD_BITS != 32u)
		return __atomic_add_fetch(&wmem_watch_clock, 1u, __ATOMIC_SEQ_CST);
	c = __atomic_load_n(&wmem_watch_clock, __ATOMIC_SEQ_CST);
	do {
		if (wmem_watch_clock_over(c))
			return c;
	} while (!__atomic_compare_exchange_n(&wmem_watch_clock, &c, c + 1u, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST));
	return c + 1u;
}

static inline void wmem_watch_fault_begin(void)
{
	__atomic_add_fetch(&wmem_watch_in_flight, 1u, __ATOMIC_SEQ_CST);
}

static inline void wmem_watch_fault_end(void)
{
	__atomic_sub_fetch(&wmem_watch_in_flight, 1u, __ATOMIC_SEQ_CST);
}

/* Async-signal-safe, lock-free notification that [pa, pa + bytes) in wmem was written. */
static inline void wmem_watch_note_write(uint64_t pa, uint64_t bytes)
{
	uint64_t p0, p1, np, k;
	wmem_watch_word c;
	if (bytes == 0u)
		return;
	wmem_watch_fault_begin();
	c = wmem_watch_tick();
	p0 = pa >> 12;
	p1 = (bytes > UINT64_MAX - pa ? UINT64_MAX : pa + bytes - 1u) >> 12;
	np = (p1 - p0) + 1u;
	if (np > WMEM_WATCH_MAX_PAGES) {
		wmem_watch_cas_max(&wmem_watch_all_gen, c);
		wmem_watch_fault_end();
		return;
	}
	for (k = 0; k < np; k++) {
		uint32_t s = wmem_watch_slot(p0 + k);
		wmem_watch_cas_max(&wmem_watch_gen[s], c);
	}
	wmem_watch_fault_end();
}

static inline uint64_t wmem_watch_clock_read(void)
{
	wmem_watch_word c = __atomic_load_n(&wmem_watch_clock, __ATOMIC_SEQ_CST);
	if (wmem_watch_clock_over(c) || __atomic_load_n(&wmem_watch_in_flight, __ATOMIC_SEQ_CST) != 0u ||
	    __atomic_load_n(&wmem_watch_clock, __ATOMIC_SEQ_CST) != c)
		return 0u;
	return c;
}

static inline void wmem_watch_reset_all(void)
{
	wmem_watch_word c;
	wmem_watch_fault_begin();
	c = wmem_watch_tick();
	wmem_watch_cas_max(&wmem_watch_all_gen, c);
	wmem_watch_fault_end();
}

/* Returns 1 if any 4 KiB physical page in [pa, pa + bytes) was written after SINCE, else 0. */
static inline uint32_t wmem_watch_written_since(uint64_t pa, uint64_t bytes, uint64_t since)
{
	wmem_watch_word now, allg;
	uint64_t p0, p1, np, k;
	if (bytes == 0u)
		return 0u;
	now = __atomic_load_n(&wmem_watch_clock, __ATOMIC_SEQ_CST);
	if (wmem_watch_clock_over(now) || __atomic_load_n(&wmem_watch_in_flight, __ATOMIC_SEQ_CST) != 0u)
		return 1u;
	if (now == since) {
		if (__atomic_load_n(&wmem_watch_in_flight, __ATOMIC_SEQ_CST) != 0u ||
		    __atomic_load_n(&wmem_watch_clock, __ATOMIC_SEQ_CST) != now)
			return 1u;
		return 0u;
	}
	allg = __atomic_load_n(&wmem_watch_all_gen, __ATOMIC_ACQUIRE);
	if (since == 0u || since > now || allg > since)
		return 1u;
	p0 = pa >> 12;
	p1 = (bytes > UINT64_MAX - pa ? UINT64_MAX : pa + bytes - 1u) >> 12;
	np = (p1 - p0) + 1u;
	if (np > WMEM_WATCH_MAX_PAGES)
		return 1u;
	for (k = 0; k < np; k++) {
		uint32_t s = wmem_watch_slot(p0 + k);
		if (__atomic_load_n(&wmem_watch_gen[s], __ATOMIC_ACQUIRE) > since)
			return 1u;
	}
	if (__atomic_load_n(&wmem_watch_in_flight, __ATOMIC_SEQ_CST) != 0u ||
	    __atomic_load_n(&wmem_watch_clock, __ATOMIC_SEQ_CST) != now)
		return 1u;
	return 0u;
}

#endif /* XSPE_RESOLUTE_COMMON_WMEM_WATCH_H */
