/* waitspin.h - CPU spin/wait, sleep-lateness and TSC calibration, and monitored word wait (src/core/wait.lisp).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included once, by unix.c. */
#ifndef CTIL_WAITSPIN_H
#define CTIL_WAITSPIN_H

enum { WAY_SLEEP = 1, WAY_SPIN_PAUSE, WAY_SPIN_MWAITX, WAY_SLEEP_PAUSE, WAY_SLEEP_MWAITX };

static uint64_t wait_late_ns;     /* how late a sleep of 100 us ends here: the middle of 15 */

static uint64_t mono_ns(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000000u + (uint64_t)ts.tv_nsec;
}

static void sleep_ns(uint64_t ns)
{
#if defined(__APPLE__)
	ctil_mach_sleep_ns(ns);
#else
	struct timespec ts;
	ts.tv_sec = (time_t)(ns / 1000000000u);
	ts.tv_nsec = (long)(ns % 1000000000u);
	while (nanosleep(&ts, &ts) != 0 && errno == EINTR)
		;
#endif
}

static int cmp_u64(const void *a, const void *b)
{
	uint64_t x = *(const uint64_t *)a, y = *(const uint64_t *)b;
	return (x > y) - (x < y);
}

static void wait_measure_late(void)
{
	uint64_t late[15];
	int i;
	for (i = 0; i < 15; i++) {
		uint64_t t0 = mono_ns();
		sleep_ns(100000);
		late[i] = mono_ns() - t0 - 100000;
	}
	qsort(late, 15, sizeof late[0], cmp_u64);
	wait_late_ns = late[7];
}

uint64_t CTIL_N(host_wait_late)(void)
{
	static pthread_once_t once = PTHREAD_ONCE_INIT;
	pthread_once(&once, wait_measure_late);
	return wait_late_ns;
}

/* the spins read the time-stamp counter in order, RDTSC after LFENCE: x86-64, and IA-32 with SSE2. An older
   IA-32 target (the -march=i486 tests) has no LFENCE: its waits sleep */
#if defined(__x86_64__) || (defined(__i386__) && defined(__SSE2__))
#define WAIT_SPIN 1
#else
#define WAIT_SPIN 0
#endif

#if WAIT_SPIN
static pthread_once_t wait_tsc_once = PTHREAD_ONCE_INIT;
static uint32_t wait_declared;
static uint32_t wait_tsc_mhz;     /* the counter's ticks a microsecond the spins count */
static int wait_mwaitx;           /* the core has MONITORX */

/* the counter's rate against the monotonic clock over 2 ms, and whether the
   core has MONITORX; a rate that differs from the build's by more than 2% is
   said once, with both, and the measured one counts */
static void wait_check_tsc(void)
{
	unsigned a, b, c, d;
	uint64_t t0 = mono_ns(), k0 = __rdtsc(), t1, k1, mhz;
	uint32_t decl = __atomic_load_n(&wait_declared, __ATOMIC_RELAXED);
	sleep_ns(2000000);
	t1 = mono_ns();
	k1 = __rdtsc();
	mhz = (k1 - k0) * 1000u / (t1 - t0);
	wait_tsc_mhz = decl;
	if (mhz * 50 < (uint64_t)decl * 49 || mhz * 50 > (uint64_t)decl * 51) {
		fprintf(stderr, CTIL_NAME ": the time-stamp counter runs at %llu MHz here, the build declared %u "
		        "(src/core/wait.lisp, :wait-clock-mhz/:clock-mhz, xspe#247): the spins count %llu\n",
		        (unsigned long long)mhz, (unsigned)decl, (unsigned long long)mhz);
		wait_tsc_mhz = (uint32_t)mhz;
	}
	wait_mwaitx = __get_cpuid(0x80000001, &a, &b, &c, &d) && (c >> 29 & 1);
}

static void spin_until(uint64_t end_ns, int mwaitx)
{
	static volatile uint64_t line[8] __attribute__((aligned(64)));
	uint64_t now = mono_ns(), k0, ticks;
	if (now >= end_ns)
		return;
	ticks = (end_ns - now) * wait_tsc_mhz / 1000u;
	k0 = __rdtsc();
	for (;;) {
		uint64_t k;
		_mm_lfence();
		k = __rdtsc() - k0;
		if (k >= ticks)
			return;
		if (mwaitx) {
			uint64_t left = ticks - k;
#ifdef __xspe_cc__
			__builtin_cbc_wait(line, (uint32_t)(left < 1000 ? left : 1000));
#else
			__asm__ volatile("monitorx" : : "a"(line), "c"(0), "d"(0));
			__asm__ volatile("mwaitx" : : "a"(0xf0), "b"((uint32_t)(left < 1000 ? left : 1000)), "c"(2));
#endif
		} else
			_mm_pause();
	}
}
#endif

void CTIL_N(host_wait_run)(uint64_t ns, uint8_t way, uint32_t mhz)
{
	uint64_t end = mono_ns() + ns, late;
	if (way == WAY_SLEEP || way < WAY_SLEEP || way > WAY_SLEEP_MWAITX || mhz == 0) {
		sleep_ns(ns);
		return;
	}
#if WAIT_SPIN
	{
		static uint8_t said_mwaitx;
		int mwaitx = way == WAY_SPIN_MWAITX || way == WAY_SLEEP_MWAITX;
		__atomic_store_n(&wait_declared, mhz, __ATOMIC_RELAXED);
		pthread_once(&wait_tsc_once, wait_check_tsc);
		if (mwaitx && !wait_mwaitx) {
			if (!said_mwaitx++)
				fprintf(stderr, CTIL_NAME ": a wait priced MWAITX, which this core lacks (no MONITORX): "
				        "it spins on PAUSE\n");
			mwaitx = 0;
		}
		if (way == WAY_SLEEP_PAUSE || way == WAY_SLEEP_MWAITX) {
			late = CTIL_N(host_wait_late)();
			if (ns > late)
				sleep_ns(ns - late);
		}
		spin_until(end, mwaitx);
	}
#else
	{
		static uint8_t said_spin;
		if (!said_spin) {
			said_spin = 1;
			fprintf(stderr, CTIL_NAME ": a wait priced a spin (way %u), which this build's target cannot do (no "
			        "LFENCE to order RDTSC): it sleeps\n", (unsigned)way);
		}
	}
	(void)end;
	(void)late;
	sleep_ns(ns);
#endif
}

#include "../common/waitword.h"

static inline const uint32_t *wait_word_aligned_ptr(uint32_t ea)
{
	if ((ea & 3u) == 0u && CTIL_MEM_FITS(ea, 4u)) {
		if (CTIL_MEM_PLAIN())
			return (const uint32_t *)(const void *)CTIL_MEM_PTR(ea);
		{
			uint8_t *p = CTIL_N(mem_span)(ea, 4u);
			if (CTIL_MEM_SPAN_OK(p))
				return (const uint32_t *)(const void *)p;
		}
	}
	return NULL;
}

uint8_t CTIL_N(host_wait_word)(uint32_t ea, uint32_t expected, uint64_t ns, uint8_t way, uint32_t mhz)
{
	uint64_t end;
	const uint32_t *p;
	if (CTIL_N(host_mem_read32)(ea) != expected)
		return 1u;
	if (ns == 0u)
		return 0u;
	end = mono_ns() + ns;
	p = wait_word_aligned_ptr(ea);
	if (way == WAY_SLEEP || way < WAY_SLEEP || way > WAY_SLEEP_MWAITX || mhz == 0u) {
		sleep_ns(ns);
		return CTIL_N(host_mem_read32)(ea) != expected ? 1u : 0u;
	}
#if WAIT_SPIN
	{
		int mwaitx = way == WAY_SPIN_MWAITX || way == WAY_SLEEP_MWAITX;
		uint64_t now;
		__atomic_store_n(&wait_declared, mhz, __ATOMIC_RELAXED);
		pthread_once(&wait_tsc_once, wait_check_tsc);
		if (mwaitx && !wait_mwaitx)
			mwaitx = 0;
		now = mono_ns();
		if (now >= end)
			return CTIL_N(host_mem_read32)(ea) != expected ? 1u : 0u;
		if (p) {
			uint64_t ticks = (end - now) * wait_tsc_mhz / 1000u;
			return ctil_wait_word_tsc_loop(p, CTIL_MEM_BE32(expected), ticks, mwaitx);
		}
		while (mono_ns() < end) {
			if (CTIL_N(host_mem_read32)(ea) != expected)
				return 1u;
			ctil_wait_word_pause();
		}
		return CTIL_N(host_mem_read32)(ea) != expected ? 1u : 0u;
	}
#else
	if (p)
		return ctil_wait_word_ns_loop(p, CTIL_MEM_BE32(expected), end, mono_ns);
	while (mono_ns() < end) {
		if (CTIL_N(host_mem_read32)(ea) != expected)
			return 1u;
		ctil_wait_word_pause();
	}
	return CTIL_N(host_mem_read32)(ea) != expected ? 1u : 0u;
#endif
}

#endif /* CTIL_WAITSPIN_H */
