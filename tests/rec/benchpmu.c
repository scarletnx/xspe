/* benchpmu.c - monotonic nanosecond clock and in-process Linux perf_event_open
 * user-space instruction/cycle counters for tests/rec/cpubench.lisp.
 * On freestanding PS3 LV2 (__STDC_HOSTED__ == 0), uses host_dev_now_ns() (mftb).
 * Falls back cleanly to 0 (printed as n/a) when PMU access is unavailable.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#if defined(__linux__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE
#endif

#include <stdint.h>
#include <string.h>

#if defined(__STDC_HOSTED__) && __STDC_HOSTED__ == 0
#define REC_BENCH_LV2 1
#elif defined(_WIN32)
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#else
#include <time.h>
#endif

#if defined(__linux__) && !defined(REC_BENCH_LV2)
#include <linux/perf_event.h>
#include <sys/ioctl.h>
#include <sys/syscall.h>
#include <unistd.h>
#endif

#define REC_BENCH_C_PASTE(p, n) p##_##n
#define REC_BENCH_C_N(p, n) REC_BENCH_C_PASTE(p, n)

#ifdef REC_BENCH_LV2
uint64_t REC_BENCH_C_N(CTIL_PREFIX, host_dev_now_ns)(void);
#endif

static uint64_t g_pmu_insns = 0;
static uint64_t g_pmu_cycles = 0;

#if defined(__linux__) && !defined(REC_BENCH_LV2)
static int g_pmu_init = 0;
static int g_fd_insns = -1;
static int g_fd_cycles = -1;

static int pmu_open_hw(uint64_t cfg)
{
	struct perf_event_attr pe;
	memset(&pe, 0, sizeof pe);
	pe.type = PERF_TYPE_HARDWARE;
	pe.size = sizeof pe;
	pe.config = cfg;
	pe.disabled = 1;
	pe.exclude_kernel = 1;
	pe.exclude_hv = 1;
	return (int)syscall(SYS_perf_event_open, &pe, 0, -1, -1, 0);
}

static void pmu_ensure_open(void)
{
	if (g_pmu_init)
		return;
	g_pmu_init = 1;
	g_fd_insns = pmu_open_hw(PERF_COUNT_HW_INSTRUCTIONS);
	g_fd_cycles = pmu_open_hw(PERF_COUNT_HW_CPU_CYCLES);
}
#endif

uint64_t REC_BENCH_C_N(CTIL_PREFIX, host_bench_ns)(void)
{
#ifdef REC_BENCH_LV2
	return REC_BENCH_C_N(CTIL_PREFIX, host_dev_now_ns)();
#elif defined(_WIN32)
	static LARGE_INTEGER freq;
	LARGE_INTEGER now;
	if (freq.QuadPart == 0)
		QueryPerformanceFrequency(&freq);
	QueryPerformanceCounter(&now);
	if (freq.QuadPart == 0)
		return 0;
	{
		uint64_t q = (uint64_t)now.QuadPart;
		uint64_t f = (uint64_t)freq.QuadPart;
		return (q / f) * 1000000000ull + ((q % f) * 1000000000ull) / f;
	}
#else
	struct timespec ts;
	if (clock_gettime(CLOCK_MONOTONIC, &ts) != 0)
		return 0;
	return (uint64_t)ts.tv_sec * 1000000000ull + (uint64_t)ts.tv_nsec;
#endif
}

void REC_BENCH_C_N(CTIL_PREFIX, host_bench_pmu_begin)(void)
{
	g_pmu_insns = 0;
	g_pmu_cycles = 0;
#if defined(__linux__) && !defined(REC_BENCH_LV2)
	pmu_ensure_open();
	if (g_fd_insns >= 0) {
		(void)ioctl(g_fd_insns, PERF_EVENT_IOC_RESET, 0);
		(void)ioctl(g_fd_insns, PERF_EVENT_IOC_ENABLE, 0);
	}
	if (g_fd_cycles >= 0) {
		(void)ioctl(g_fd_cycles, PERF_EVENT_IOC_RESET, 0);
		(void)ioctl(g_fd_cycles, PERF_EVENT_IOC_ENABLE, 0);
	}
#endif
}

void REC_BENCH_C_N(CTIL_PREFIX, host_bench_pmu_end)(void)
{
#if defined(__linux__) && !defined(REC_BENCH_LV2)
	uint64_t v = 0;
	if (g_fd_insns >= 0) {
		(void)ioctl(g_fd_insns, PERF_EVENT_IOC_DISABLE, 0);
		if (read(g_fd_insns, &v, sizeof v) == (ssize_t)sizeof v)
			g_pmu_insns = v;
	}
	v = 0;
	if (g_fd_cycles >= 0) {
		(void)ioctl(g_fd_cycles, PERF_EVENT_IOC_DISABLE, 0);
		if (read(g_fd_cycles, &v, sizeof v) == (ssize_t)sizeof v)
			g_pmu_cycles = v;
	}
#endif
}

uint64_t REC_BENCH_C_N(CTIL_PREFIX, host_bench_pmu_insns)(void)
{
	return g_pmu_insns;
}

uint64_t REC_BENCH_C_N(CTIL_PREFIX, host_bench_pmu_cycles)(void)
{
	return g_pmu_cycles;
}
