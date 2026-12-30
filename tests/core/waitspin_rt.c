/* waitspin_rt.c - C99 runtime unit tests for tools/ctil/resolute/unix/waitspin.h.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#if defined(__APPLE__)
#define _DARWIN_C_SOURCE
#endif
#if !defined(_POSIX_C_SOURCE)
#define _POSIX_C_SOURCE 200809L
#endif
#ifndef _DEFAULT_SOURCE
#define _DEFAULT_SOURCE
#endif

#include <errno.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>

#if defined(__x86_64__) || defined(__i386__)
#include <cpuid.h>
#include <x86intrin.h>
#elif defined(__aarch64__) && (defined(__linux__) || defined(__ANDROID__))
#include <sys/auxv.h>
#elif defined(__aarch64__) && defined(__FreeBSD__)
#include <sys/auxv.h>
#elif defined(__aarch64__) && defined(__APPLE__)
#include <sys/sysctl.h>
#endif

#if defined(__FreeBSD__)
#include <sys/param.h>
#endif

#if defined(__APPLE__)
static inline void ctil_mach_sleep_ns(uint64_t ns)
{
	struct timespec ts;
	ts.tv_sec = (time_t)(ns / 1000000000u);
	ts.tv_nsec = (long)(ns % 1000000000u);
	while (nanosleep(&ts, &ts) != 0 && errno == EINTR)
		;
}
#endif

#define CTIL_NAME "waitspin_rt"
#define CTIL_N(x) x
#define CTIL_INLINE static inline

static uint32_t g_test_word_aligned[4];
static uint32_t g_test_word_unaligned;

#define CTIL_MEM_FITS(ea, n) ((ea) == 0x1000u && (n) == 4u)
#define CTIL_MEM_PLAIN() 1
#define CTIL_MEM_PTR(ea) ((void)(ea), (uint8_t *)(void *)g_test_word_aligned)
#define CTIL_MEM_SPAN_OK(p) ((p) != NULL)
#define CTIL_MEM_BE32(x) (x)

static uint8_t *mem_span(uint32_t ea, uint32_t n)
{
	(void)ea;
	(void)n;
	return NULL;
}

static uint32_t host_mem_read32(uint32_t ea)
{
	if (ea == 0x1000u)
		return __atomic_load_n(&g_test_word_aligned[0], __ATOMIC_ACQUIRE);
	return __atomic_load_n(&g_test_word_unaligned, __ATOMIC_ACQUIRE);
}

#include "waitspin.h"

struct waker_arg {
	uint32_t *target;
	uint32_t new_val;
	uint64_t delay_ns;
};

static void *waker_fn(void *arg)
{
	struct waker_arg *w = (struct waker_arg *)arg;
	sleep_ns(w->delay_ns);
	__atomic_store_n(w->target, w->new_val, __ATOMIC_RELEASE);
#if defined(__aarch64__) && !defined(__AARCH64EB__)
	__asm__ __volatile__("dsb ish\n\tsev" : : : "memory");
#endif
	return NULL;
}

int main(void)
{
	int fails = 0;
	uint64_t late1, late2;
	uint8_t r;

	/* 1. host_wait_late() calibrates deterministically once */
	late1 = host_wait_late();
	late2 = host_wait_late();
	if (late1 != late2 || late1 > 500000000ULL) {
		fprintf(stderr, "FAIL host_wait_late: %llu vs %llu\n",
		        (unsigned long long)late1, (unsigned long long)late2);
		fails++;
	}

	/* 2. host_wait_run() across all WAIT_WAY_* modes and unpriced mhz=0 */
	host_wait_run(1000ULL, WAY_SLEEP, 2000u);
	host_wait_run(1000ULL, WAY_SPIN, 0u);
	host_wait_run(1000ULL, WAY_SPIN, 2000u);
	host_wait_run(1000ULL, WAY_TIMED, 2000u);
	host_wait_run(1000ULL, WAY_SLEEP_SPIN, 2000u);
	host_wait_run(1000ULL, WAY_SLEEP_TIMED, 2000u);

	/* 3. host_wait_word() immediate mismatch & zero-ns timeout */
	__atomic_store_n(&g_test_word_aligned[0], 42u, __ATOMIC_RELEASE);
	r = host_wait_word(0x1000u, 99u, 100000ULL, WAY_TIMED, 2000u);
	if (r != 1u) {
		fprintf(stderr, "FAIL immediate mismatch: got %u, want 1\n", (unsigned)r);
		fails++;
	}
	r = host_wait_word(0x1000u, 42u, 0ULL, WAY_TIMED, 2000u);
	if (r != 0u) {
		fprintf(stderr, "FAIL zero-ns timeout: got %u, want 0\n", (unsigned)r);
		fails++;
	}
	r = host_wait_word(0x1000u, 42u, 5000ULL, WAY_SPIN, 2000u);
	if (r != 0u) {
		fprintf(stderr, "FAIL short spin expiry: got %u, want 0\n", (unsigned)r);
		fails++;
	}
	r = host_wait_word(0x1000u, 42u, 5000ULL, WAY_TIMED, 2000u);
	if (r != 0u) {
		fprintf(stderr, "FAIL short timed expiry: got %u, want 0\n", (unsigned)r);
		fails++;
	}

	/* 4. Concurrent store wakes host_wait_word() across WAY_SPIN, WAY_TIMED, and unaligned fallback */
	{
		uint8_t ways[2] = { WAY_SPIN, WAY_TIMED };
		int i;
		for (i = 0; i < 2; i++) {
			pthread_t th;
			struct waker_arg wa;
			__atomic_store_n(&g_test_word_aligned[0], 10u, __ATOMIC_RELEASE);
			wa.target = &g_test_word_aligned[0];
			wa.new_val = 11u;
			wa.delay_ns = 1000000ULL;
			if (pthread_create(&th, NULL, waker_fn, &wa) != 0) {
				fprintf(stderr, "FAIL pthread_create\n");
				return 1;
			}
			r = host_wait_word(0x1000u, 10u, 200000000ULL, ways[i], 2000u);
			pthread_join(th, NULL);
			if (r != 1u) {
				fprintf(stderr, "FAIL concurrent wake (way %u): got %u, want 1\n",
				        (unsigned)ways[i], (unsigned)r);
				fails++;
			}
		}
		{
			pthread_t th;
			struct waker_arg wa;
			__atomic_store_n(&g_test_word_unaligned, 7u, __ATOMIC_RELEASE);
			wa.target = &g_test_word_unaligned;
			wa.new_val = 8u;
			wa.delay_ns = 1000000ULL;
			if (pthread_create(&th, NULL, waker_fn, &wa) != 0) {
				fprintf(stderr, "FAIL pthread_create unaligned\n");
				return 1;
			}
			r = host_wait_word(0x1002u, 7u, 200000000ULL, WAY_TIMED, 2000u);
			pthread_join(th, NULL);
			if (r != 1u) {
				fprintf(stderr, "FAIL unaligned concurrent wake: got %u, want 1\n", (unsigned)r);
				fails++;
			}
		}
	}

	if (fails > 0)
		return 1;
	printf("core_wait_rt: PASS\n");
	return 0;
}
