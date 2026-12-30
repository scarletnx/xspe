/* waitspin.h - CPU spin/wait, sleep-lateness and counter calibration, and monitored word wait (src/core/wait.lisp).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included once, by unix.c. */
#ifndef CTIL_WAITSPIN_H
#define CTIL_WAITSPIN_H

enum {
	WAY_SLEEP = 1,
	WAY_SPIN = 2,
	WAY_TIMED = 3,
	WAY_SLEEP_SPIN = 4,
	WAY_SLEEP_TIMED = 5,
	WAY_SPIN_PAUSE = WAY_SPIN,
	WAY_SPIN_MWAITX = WAY_TIMED,
	WAY_SLEEP_PAUSE = WAY_SLEEP_SPIN,
	WAY_SLEEP_MWAITX = WAY_SLEEP_TIMED
};

#if defined(__has_include)
#if __has_include("waitgen.h")
#include "waitgen.h"
#endif
#endif

#ifndef CTIL_WAITGEN_H
/* Standalone fallback when compiled without <build>/gen/waitgen.h (e.g. xcc / unit tests). */
#ifdef CTIL_STEP_ASM
#define CTIL_WAIT_STEP_ASM CTIL_STEP_ASM
#else
#if defined(__GNUC__) && !defined(__xspe_cc__) && (defined(__x86_64__) || defined(__aarch64__)) && !defined(__AARCH64EB__)
#define CTIL_WAIT_STEP_ASM 1
#else
#define CTIL_WAIT_STEP_ASM 0
#endif
#endif
#if CTIL_WAIT_STEP_ASM && defined(__x86_64__)
CTIL_INLINE void CTIL_N(host_step_pause)(void)
{
	__asm__ __volatile__("pause" : : : "memory");
}
CTIL_INLINE void CTIL_N(host_step_monitorx)(uint64_t addr, uint64_t ext, uint64_t hints)
{
	__asm__ __volatile__("monitorx" : : "a"(addr), "c"(ext), "d"(hints) : "memory");
}
CTIL_INLINE void CTIL_N(host_step_mwaitx)(uint64_t hints, uint64_t timeout, uint64_t ext)
{
	__asm__ __volatile__("mwaitx" : : "a"(hints), "b"(timeout), "c"(ext) : "memory");
}
CTIL_INLINE void CTIL_N(host_step_tpause)(uint64_t ctrl, uint64_t hi, uint64_t lo)
{
	__asm__ __volatile__("tpause %k0" : : "r"(ctrl), "d"(hi), "a"(lo) : "memory");
}
#elif CTIL_WAIT_STEP_ASM && defined(__aarch64__)
#ifndef CTIL_STEP_WORD
#define CTIL_STEP_WORD(w) \
	".ifndef .Lstep_v31\n.irp n,0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31\n" \
	".set .Lstep_v\\n, \\n\n.set .Lstep_x\\n, \\n\n.endr\n.endif\n.inst " w
#endif
CTIL_INLINE void CTIL_N(host_step_yield)(void)
{
	__asm__ __volatile__(CTIL_STEP_WORD("0xD503203F") : : : "memory");
}
CTIL_INLINE void CTIL_N(host_step_wfe)(void)
{
	__asm__ __volatile__(CTIL_STEP_WORD("0xD503205F") : : : "memory");
}
CTIL_INLINE void CTIL_N(host_step_wfet)(uint64_t rd)
{
	__asm__ __volatile__(CTIL_STEP_WORD("0xD5031000 | (.Lstep_%0 << 0)") : : "r"(rd) : "memory");
}
#endif
#endif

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

/* x86-64 / IA-32+SSE2 use RDTSC ordered by LFENCE; AArch64 reads CNTFRQ_EL0/CNTVCT_EL0 independently of core clock */
#if defined(__x86_64__) || (defined(__i386__) && defined(__SSE2__))
#define WAIT_SPIN_X86 1
#define WAIT_SPIN_A64 0
#elif defined(__aarch64__) && !defined(__AARCH64EB__) && CTIL_WAIT_STEP_ASM
#define WAIT_SPIN_X86 0
#define WAIT_SPIN_A64 1
#else
#define WAIT_SPIN_X86 0
#define WAIT_SPIN_A64 0
#endif

#if WAIT_SPIN_X86
static pthread_once_t wait_tsc_once = PTHREAD_ONCE_INIT;
static uint32_t wait_declared;
static uint32_t wait_tsc_mhz;     /* the counter's ticks a microsecond the spins count */
static int wait_has_mwaitx;       /* CPUID 0x80000001 ECX[29]: MONITORX/MWAITX */
static int wait_has_waitpkg;      /* CPUID 7.0 ECX[5]: TPAUSE */

static inline void wait_x86_pause(void)
{
#if defined(__x86_64__) && CTIL_WAIT_STEP_ASM
	CTIL_N(host_step_pause)();
#else
	_mm_pause();
#endif
}

/* the counter's rate against the monotonic clock over 2 ms, and whether the
   core has MONITORX or WAITPKG (TPAUSE); a rate that differs from the build's
   by more than 2% is said once, with both, and the measured one counts */
static void wait_check_tsc(void)
{
	unsigned a = 0, b = 0, c = 0, d = 0;
	uint64_t t0 = mono_ns(), k0 = __rdtsc(), t1, k1, mhz;
	uint32_t decl = __atomic_load_n(&wait_declared, __ATOMIC_RELAXED);
	sleep_ns(2000000);
	t1 = mono_ns();
	k1 = __rdtsc();
	mhz = (t1 > t0) ? ((k1 - k0) * 1000u / (t1 - t0)) : (uint64_t)decl;
	wait_tsc_mhz = decl;
	if (mhz * 50 < (uint64_t)decl * 49 || mhz * 50 > (uint64_t)decl * 51) {
		fprintf(stderr, CTIL_NAME ": the time-stamp counter runs at %llu MHz here, the build declared %u "
		        "(src/core/wait.lisp, :wait-clock-mhz/:clock-mhz, xspe#247): the spins count %llu\n",
		        (unsigned long long)mhz, (unsigned)decl, (unsigned long long)mhz);
		wait_tsc_mhz = (uint32_t)mhz;
	}
	wait_has_mwaitx = __get_cpuid(0x80000000u, &a, &b, &c, &d) && a >= 0x80000001u &&
		__get_cpuid(0x80000001u, &a, &b, &c, &d) && ((c >> 29) & 1u);
	wait_has_waitpkg = __get_cpuid(0u, &a, &b, &c, &d) && a >= 7u &&
		__get_cpuid_count(7u, 0u, &a, &b, &c, &d) && ((c >> 5) & 1u);
}

static void spin_until_x86(uint64_t end_ns, int timed)
{
	static volatile uint64_t line[8] __attribute__((aligned(64)));
	uint64_t now = mono_ns(), k0, ticks, dl_tsc;
	if (now >= end_ns)
		return;
	ticks = (end_ns - now) * wait_tsc_mhz / 1000u;
	k0 = __rdtsc();
	dl_tsc = k0 + ticks;
	for (;;) {
		uint64_t k;
		_mm_lfence();
		k = __rdtsc() - k0;
		if (k >= ticks)
			return;
		if (timed) {
			if (wait_has_waitpkg) {
#if defined(__x86_64__) && CTIL_WAIT_STEP_ASM
				CTIL_N(host_step_tpause)(0ULL, (uint32_t)(dl_tsc >> 32), (uint32_t)dl_tsc);
				continue;
#endif
			}
			if (wait_has_mwaitx) {
				uint64_t left = ticks - k;
				uint32_t cap = left > 0xFFFFFFFFULL ? 0xFFFFFFFFu : (uint32_t)left;
#ifdef __xspe_cc__
				__builtin_cbc_wait(line, cap);
#elif defined(__x86_64__) && CTIL_WAIT_STEP_ASM
				CTIL_N(host_step_monitorx)((uint64_t)(uintptr_t)line, 0ULL, 0ULL);
				CTIL_N(host_step_mwaitx)(0xf0ULL, (uint64_t)cap, 2ULL);
#else
				(void)line;
				(void)cap;
				wait_x86_pause();
#endif
				continue;
			}
		}
		(void)dl_tsc;
		(void)line;
		wait_x86_pause();
	}
}

static uint8_t wait_word_x86_loop(const uint32_t *p, uint32_t exp_raw, uint64_t ticks, int timed)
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
		if (timed && wait_has_mwaitx) {
			uint64_t left = ticks - k;
			void *mon = (void *)((uintptr_t)p & ~(uintptr_t)63u);
#ifdef __xspe_cc__
			uint32_t cap = left > 1000u ? 1000u : (uint32_t)left;
			__builtin_cbc_wait((volatile uint64_t *)mon, cap);
#elif defined(__x86_64__) && CTIL_WAIT_STEP_ASM
			uint32_t cap = left > 0xFFFFFFFFULL ? 0xFFFFFFFFu : (uint32_t)left;
			/* Arm MONITORX on the cache line first, then re-check the word before MWAITX. */
			CTIL_N(host_step_monitorx)((uint64_t)(uintptr_t)mon, 0ULL, 0ULL);
			if (__atomic_load_n(p, __ATOMIC_ACQUIRE) != exp_raw)
				return 1u;
			CTIL_N(host_step_mwaitx)(0xf0ULL, (uint64_t)cap, 2ULL);
#else
			(void)left;
			(void)mon;
			wait_x86_pause();
#endif
		} else {
			wait_x86_pause();
		}
	}
}
#endif /* WAIT_SPIN_X86 */

#if WAIT_SPIN_A64
static pthread_once_t wait_a64_once = PTHREAD_ONCE_INIT;
static uint64_t wait_a64_cntfrq;        /* CNTFRQ_EL0 in Hz (separate from CPU core MHz!) */
static uint64_t wait_a64_wfe_period_ns; /* measured kernel WFE event-stream period, or UINT64_MAX if none */
static int wait_a64_has_wfxt;           /* runtime FEAT_WFxT (WFET) */

static inline uint64_t wait_a64_cntvct(void)
{
	uint64_t v;
	__asm__ __volatile__("isb\n\tmrs %0, cntvct_el0" : "=r"(v) : : "memory");
	return v;
}

static inline uint32_t wait_a64_ldaxr32(const uint32_t *p)
{
	uint32_t v;
	__asm__ __volatile__("ldaxr %w0, [%1]" : "=&r"(v) : "r"(p) : "memory");
	return v;
}

static inline void wait_a64_clrex(void)
{
	__asm__ __volatile__("clrex" : : : "memory");
}

static inline uint64_t wait_a64_ns_to_ticks(uint64_t ns, uint64_t frq)
{
	if (ns == 0u || frq == 0u)
		return 0u;
#ifdef __SIZEOF_INT128__
	__extension__ unsigned __int128 t =
		((unsigned __int128)ns * (unsigned __int128)frq + 999999999ULL) / 1000000000ULL;
	return t > UINT64_MAX ? UINT64_MAX : (uint64_t)t;
#else
	uint64_t sec = ns / 1000000000u;
	uint64_t rem = ns % 1000000000u;
	return sec * frq + (rem * frq + 999999999u) / 1000000000u;
#endif
}

static inline uint64_t wait_a64_ticks_to_ns(uint64_t ticks, uint64_t frq)
{
	if (ticks == 0u || frq == 0u)
		return 0u;
#ifdef __SIZEOF_INT128__
	__extension__ unsigned __int128 ns = ((unsigned __int128)ticks * 1000000000ULL) / (unsigned __int128)frq;
	return ns > UINT64_MAX ? UINT64_MAX : (uint64_t)ns;
#else
	return (ticks / frq) * 1000000000u + ((ticks % frq) * 1000000000u) / frq;
#endif
}

static int wait_a64_probe_wfxt(uint64_t *evtstrm_out)
{
	uint64_t h1 = 0, h2 = 0;
	*evtstrm_out = 0u;
#if defined(__APPLE__)
#if defined(CTIL_WAITGEN_HAS_WFET) && !CTIL_WAITGEN_HAS_WFET
	(void)h1;
	(void)h2;
	return 0;
#else
	int val = 0;
	size_t sz = sizeof val;
	return sysctlbyname("hw.optional.arm.FEAT_WFxT", &val, &sz, NULL, 0) == 0 && val != 0;
#endif
#elif defined(__linux__) || defined(__ANDROID__) || defined(__FreeBSD__)
#ifdef CTIL_CPUIDRT_H
	if (CTIL_N(host_auxv_ok)()) {
		h1 = CTIL_N(host_auxv_hwcap)(0);
		h2 = CTIL_N(host_auxv_hwcap)(1);
	}
#elif defined(__FreeBSD__)
	unsigned long v1 = 0, v2 = 0;
	if (elf_aux_info(AT_HWCAP, &v1, sizeof v1) == 0)
		h1 = (uint64_t)v1;
	if (elf_aux_info(AT_HWCAP2, &v2, sizeof v2) == 0)
		h2 = (uint64_t)v2;
#else
	h1 = (uint64_t)getauxval(AT_HWCAP);
	h2 = (uint64_t)getauxval(AT_HWCAP2);
#endif
	*evtstrm_out = (h1 >> 2) & 1ULL; /* HWCAP_EVTSTRM */
#if defined(CTIL_WAITGEN_HAS_WFET) && !CTIL_WAITGEN_HAS_WFET
	(void)h1;
	(void)h2;
	return 0;
#else
	if ((h2 >> 31) & 1ULL)            /* HWCAP2_WFXT */
		return 1;
#if !defined(__FreeBSD__) || (defined(__FreeBSD_version) && __FreeBSD_version >= 1400000)
	if ((h1 >> 11) & 1ULL) {          /* HWCAP_CPUID: ID_AA64ISAR2_EL1.WFxT [3:0] >= 2 */
		uint64_t isar2 = 0;
		__asm__ __volatile__("mrs %0, S3_0_C0_C6_2" : "=r"(isar2));
		return (isar2 & 0xfULL) >= 2ULL;
	}
#endif
#endif
#endif
	(void)h1;
	(void)h2;
	return 0;
}

static void wait_init_a64(void)
{
	uint64_t frq = 0, evtstrm = 0;
	__asm__ __volatile__("mrs %0, cntfrq_el0" : "=r"(frq));
	if (frq == 0u) {
		uint64_t t0 = mono_ns(), c0 = wait_a64_cntvct(), t1, c1;
		sleep_ns(2000000u);
		t1 = mono_ns();
		c1 = wait_a64_cntvct();
		if (t1 > t0 && c1 > c0)
			frq = (c1 - c0) * 1000000000u / (t1 - t0);
		if (frq > 0u)
			fprintf(stderr, CTIL_NAME ": CNTFRQ_EL0 is 0 here: measured CNTVCT_EL0 at %llu Hz\n",
			        (unsigned long long)frq);
		else
			fprintf(stderr, CTIL_NAME ": CNTFRQ_EL0 is 0 here and CNTVCT_EL0 did not advance: "
			        "waits spin on YIELD\n");
	}
	wait_a64_cntfrq = frq;
	wait_a64_has_wfxt = wait_a64_probe_wfxt(&evtstrm);
	wait_a64_wfe_period_ns = UINT64_MAX;
	if (evtstrm && frq > 0u) {
		uint64_t periods[5];
		int i;
		for (i = 0; i < 5; i++) {
			uint64_t t0, t1;
			__asm__ __volatile__("sevl" : : : "memory");
			CTIL_N(host_step_wfe)(); /* clear local event register before timing evtstrm */
			t0 = mono_ns();
			CTIL_N(host_step_wfe)();
			t1 = mono_ns();
			periods[i] = t1 > t0 ? (t1 - t0) : 0u;
		}
		qsort(periods, 5, sizeof periods[0], cmp_u64);
		if (periods[2] > 0u)
			wait_a64_wfe_period_ns = periods[2];
	}
}

static int wait_a64_timed(int timed)
{
	static uint8_t said_timed;
	if (timed && (wait_a64_cntfrq == 0u || (!wait_a64_has_wfxt && wait_a64_wfe_period_ns == UINT64_MAX))) {
		if (!__atomic_exchange_n(&said_timed, 1u, __ATOMIC_RELAXED))
			fprintf(stderr, CTIL_NAME ": a wait priced timed wait, which this core lacks "
			        "(%s): it spins on YIELD\n",
			        wait_a64_cntfrq == 0u ? "CNTFRQ_EL0 is 0" : "no WFxT or event stream");
		return 0;
	}
	return timed;
}

static void spin_until_a64(uint64_t ns, int timed)
{
	uint64_t frq = wait_a64_cntfrq, ticks, dl;
	if (ns == 0u)
		return;
	if (frq == 0u) {
		uint64_t end = mono_ns() + ns;
		while (mono_ns() < end)
			CTIL_N(host_step_yield)();
		return;
	}
	ticks = wait_a64_ns_to_ticks(ns, frq);
	dl = wait_a64_cntvct() + ticks;
	for (;;) {
		uint64_t now = wait_a64_cntvct();
		if ((int64_t)(now - dl) >= 0)
			return;
		if (timed) {
#if !defined(CTIL_WAITGEN_HAS_WFET) || CTIL_WAITGEN_HAS_WFET
			if (wait_a64_has_wfxt) {
				CTIL_N(host_step_wfet)(dl);
				continue;
			}
#endif
			if (wait_a64_ticks_to_ns(dl - now, frq) >= wait_a64_wfe_period_ns) {
				CTIL_N(host_step_wfe)();
				continue;
			}
		}
		CTIL_N(host_step_yield)();
	}
}

static uint8_t wait_word_a64_loop(const uint32_t *p, uint32_t exp_raw, uint64_t ns, int timed)
{
	uint64_t frq, ticks, dl;
	const int has_wfxt = wait_a64_has_wfxt;
	const uint64_t wfe_period = wait_a64_wfe_period_ns;
	if (__atomic_load_n(p, __ATOMIC_ACQUIRE) != exp_raw)
		return 1u;
	if (ns == 0u)
		return 0u;
	frq = wait_a64_cntfrq;
	if (frq == 0u) {
		uint64_t end = mono_ns() + ns;
		while (mono_ns() < end) {
			if (__atomic_load_n(p, __ATOMIC_ACQUIRE) != exp_raw)
				return 1u;
			CTIL_N(host_step_yield)();
		}
		return __atomic_load_n(p, __ATOMIC_ACQUIRE) != exp_raw ? 1u : 0u;
	}
	ticks = wait_a64_ns_to_ticks(ns, frq);
	dl = wait_a64_cntvct() + ticks;
	for (;;) {
		uint64_t now = wait_a64_cntvct();
		if ((int64_t)(now - dl) >= 0)
			return __atomic_load_n(p, __ATOMIC_ACQUIRE) != exp_raw ? 1u : 0u;
		if (timed) {
#if !defined(CTIL_WAITGEN_HAS_WFET) || CTIL_WAITGEN_HAS_WFET
			if (has_wfxt) {
				/* Arm exclusive monitor with LDAXR first, check word, then WFET (no load between). */
				if (wait_a64_ldaxr32(p) != exp_raw) {
					wait_a64_clrex();
					return 1u;
				}
				CTIL_N(host_step_wfet)(dl);
				continue;
			} else
#endif
			if (wait_a64_ticks_to_ns(dl - now, frq) >= wfe_period) {
				/* Arm exclusive monitor with LDAXR first, check word, then WFE (no load between). */
				if (wait_a64_ldaxr32(p) != exp_raw) {
					wait_a64_clrex();
					return 1u;
				}
				CTIL_N(host_step_wfe)();
				continue;
			}
		}
		if (__atomic_load_n(p, __ATOMIC_ACQUIRE) != exp_raw)
			return 1u;
		CTIL_N(host_step_yield)();
	}
}
#endif /* WAIT_SPIN_A64 */

void CTIL_N(host_wait_run)(uint64_t ns, uint8_t way, uint32_t mhz)
{
	uint64_t end = mono_ns() + ns, late;
	if (way == WAY_SLEEP || way < WAY_SLEEP || way > WAY_SLEEP_TIMED || mhz == 0u) {
		sleep_ns(ns);
		return;
	}
#if WAIT_SPIN_X86
	{
		static uint8_t said_timed;
		int timed = way == WAY_TIMED || way == WAY_SLEEP_TIMED;
		__atomic_store_n(&wait_declared, mhz, __ATOMIC_RELAXED);
		pthread_once(&wait_tsc_once, wait_check_tsc);
		if (timed && !wait_has_mwaitx && !wait_has_waitpkg) {
			if (!__atomic_exchange_n(&said_timed, 1u, __ATOMIC_RELAXED))
				fprintf(stderr, CTIL_NAME ": a wait priced timed wait, which this core lacks "
				        "(no MONITORX or TPAUSE): it spins on PAUSE\n");
			timed = 0;
		}
		if (way == WAY_SLEEP_SPIN || way == WAY_SLEEP_TIMED) {
			late = CTIL_N(host_wait_late)();
			if (ns > late)
				sleep_ns(ns - late);
		}
		spin_until_x86(end, timed);
	}
#elif WAIT_SPIN_A64
	{
		int timed = way == WAY_TIMED || way == WAY_SLEEP_TIMED;
		uint64_t now;
		pthread_once(&wait_a64_once, wait_init_a64);
		timed = wait_a64_timed(timed);
		if (way == WAY_SLEEP_SPIN || way == WAY_SLEEP_TIMED) {
			late = CTIL_N(host_wait_late)();
			if (ns > late)
				sleep_ns(ns - late);
		}
		now = mono_ns();
		if (now < end)
			spin_until_a64(end - now, timed);
	}
#else
	{
		static uint8_t said_spin;
		if (!__atomic_exchange_n(&said_spin, 1u, __ATOMIC_RELAXED))
			fprintf(stderr, CTIL_NAME ": a wait priced a spin (way %u), which this build's target cannot do: "
			        "it sleeps\n", (unsigned)way);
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
	if (way == WAY_SLEEP || way < WAY_SLEEP || way > WAY_SLEEP_TIMED || mhz == 0u) {
		sleep_ns(ns);
		return CTIL_N(host_mem_read32)(ea) != expected ? 1u : 0u;
	}
#if WAIT_SPIN_X86
	{
		static uint8_t said_word_timed;
		int timed = way == WAY_TIMED || way == WAY_SLEEP_TIMED;
		uint64_t now;
		__atomic_store_n(&wait_declared, mhz, __ATOMIC_RELAXED);
		pthread_once(&wait_tsc_once, wait_check_tsc);
		if (timed && !wait_has_mwaitx) {
			if (!__atomic_exchange_n(&said_word_timed, 1u, __ATOMIC_RELAXED))
				fprintf(stderr, CTIL_NAME ": a word wait priced timed wait, which this core lacks "
				        "(no MONITORX%s): it spins on PAUSE\n",
				        wait_has_waitpkg ? "; TPAUSE cannot watch a word" : "");
			timed = 0;
		}
		now = mono_ns();
		if (now >= end)
			return CTIL_N(host_mem_read32)(ea) != expected ? 1u : 0u;
		if (p) {
			uint64_t ticks = (end - now) * wait_tsc_mhz / 1000u;
			return wait_word_x86_loop(p, CTIL_MEM_BE32(expected), ticks, timed);
		}
		while (mono_ns() < end) {
			if (CTIL_N(host_mem_read32)(ea) != expected)
				return 1u;
			wait_x86_pause();
		}
		return CTIL_N(host_mem_read32)(ea) != expected ? 1u : 0u;
	}
#elif WAIT_SPIN_A64
	{
		int timed = way == WAY_TIMED || way == WAY_SLEEP_TIMED;
		uint64_t now;
		pthread_once(&wait_a64_once, wait_init_a64);
		timed = wait_a64_timed(timed);
		now = mono_ns();
		if (now >= end)
			return CTIL_N(host_mem_read32)(ea) != expected ? 1u : 0u;
		if (p)
			return wait_word_a64_loop(p, CTIL_MEM_BE32(expected), end - now, timed);
		while (mono_ns() < end) {
			if (CTIL_N(host_mem_read32)(ea) != expected)
				return 1u;
			CTIL_N(host_step_yield)();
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
