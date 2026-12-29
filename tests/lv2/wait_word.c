/* wait_word.c - multi-threaded test for tools/ctil/resolute/common/waitword.h.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Verifies immediate detection of an already-changed word, early wake on a
 * concurrent writer store well before the timeout, clean timeout on an
 * unchanged word, multi-round ping-pong across threads, and x86-64/SSE2
 * ctil_wait_word_tsc_loop coverage (PAUSE and CPUID-gated MONITORX/MWAITX).
 * Clean under ThreadSanitizer.
 */
#define _DEFAULT_SOURCE
#define _POSIX_C_SOURCE 200809L

#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>

#include "waitword.h"

#if CTIL_WAITWORD_TSC && !defined(_MSC_VER)
#include <cpuid.h>
#endif

static uint64_t test_now_ns(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * UINT64_C(1000000000) + (uint64_t)ts.tv_nsec;
}

static void sleep_us(unsigned us)
{
	struct timespec ts;
	ts.tv_sec = us / 1000000u;
	ts.tv_nsec = (long)(us % 1000000u) * 1000L;
	nanosleep(&ts, NULL);
}

static uint32_t g_word __attribute__((aligned(64)));
static uint32_t g_ping __attribute__((aligned(64)));

static void *delayed_writer(void *arg)
{
	(void)arg;
	sleep_us(2000u);
	__atomic_store_n(&g_word, 0xCAFEBABEu, __ATOMIC_RELEASE);
	return NULL;
}

static void *pingpong_peer(void *arg)
{
	unsigned rounds = *(unsigned *)arg;
	unsigned r;
	for (r = 0; r < rounds; r++) {
		uint32_t expect = r * 2u;
		uint8_t ok = ctil_wait_word_ns_loop(&g_ping, expect,
		                                    test_now_ns() + UINT64_C(2000000000), test_now_ns);
		if (!ok) {
			fprintf(stderr, "wait_word: peer timed out at round %u\n", r);
			abort();
		}
		__atomic_store_n(&g_ping, expect + 2u, __ATOMIC_RELEASE);
	}
	return NULL;
}

#if CTIL_WAITWORD_TSC && !defined(_MSC_VER)
static int test_tsc_mode(int mwaitx, const char *label)
{
	pthread_t th;
	uint64_t t0, dt_ns;
	uint8_t r;

	/* Already-changed word returns 1 immediately */
	__atomic_store_n(&g_word, 100u, __ATOMIC_RELEASE);
	r = ctil_wait_word_tsc_loop(&g_word, 99u, UINT64_C(100000000), mwaitx);
	if (r != 1u) {
		fprintf(stderr, "wait_word (%s): already-changed word returned %u\n", label, (unsigned)r);
		return 1;
	}

	/* Unchanged word times out cleanly and returns 0 */
	r = ctil_wait_word_tsc_loop(&g_word, 100u, UINT64_C(200000), mwaitx);
	if (r != 0u) {
		fprintf(stderr, "wait_word (%s): unchanged word returned %u\n", label, (unsigned)r);
		return 1;
	}

	/* Concurrent store wakes waiter early well before the tick budget */
	__atomic_store_n(&g_word, 7u, __ATOMIC_RELEASE);
	if (pthread_create(&th, NULL, delayed_writer, NULL) != 0) {
		perror("pthread_create");
		return 1;
	}
	t0 = test_now_ns();
	r = ctil_wait_word_tsc_loop(&g_word, 7u, UINT64_C(4000000000), mwaitx);
	dt_ns = test_now_ns() - t0;
	pthread_join(th, NULL);
	if (r != 1u || __atomic_load_n(&g_word, __ATOMIC_ACQUIRE) != 0xCAFEBABEu) {
		fprintf(stderr, "wait_word (%s): concurrent store wake failed (r=%u)\n", label, (unsigned)r);
		return 1;
	}
	if (dt_ns > UINT64_C(1000000000)) {
		fprintf(stderr, "wait_word (%s): wake took too long (%llu ns)\n", label, (unsigned long long)dt_ns);
		return 1;
	}
	return 0;
}
#endif

int main(void)
{
	pthread_t th;
	uint64_t t0, dt_ns;
	uint8_t r;
	unsigned rounds = 200u, i;

	/* 1. Already-changed word returns 1 immediately */
	__atomic_store_n(&g_word, 42u, __ATOMIC_RELEASE);
	r = ctil_wait_word_ns_loop(&g_word, 41u, test_now_ns() + UINT64_C(100000000), test_now_ns);
	if (r != 1u) {
		fprintf(stderr, "wait_word: already-changed word returned %u\n", (unsigned)r);
		return 1;
	}

	/* 2. Unchanged word times out cleanly and returns 0 */
	r = ctil_wait_word_ns_loop(&g_word, 42u, test_now_ns() + UINT64_C(500000), test_now_ns);
	if (r != 0u) {
		fprintf(stderr, "wait_word: unchanged word returned %u\n", (unsigned)r);
		return 1;
	}

	/* 3. Concurrent store wakes waiter early (well before 2 s budget) */
	__atomic_store_n(&g_word, 1u, __ATOMIC_RELEASE);
	if (pthread_create(&th, NULL, delayed_writer, NULL) != 0) {
		perror("pthread_create");
		return 1;
	}
	t0 = test_now_ns();
	r = ctil_wait_word_ns_loop(&g_word, 1u, t0 + UINT64_C(2000000000), test_now_ns);
	dt_ns = test_now_ns() - t0;
	pthread_join(th, NULL);
	if (r != 1u || __atomic_load_n(&g_word, __ATOMIC_ACQUIRE) != 0xCAFEBABEu) {
		fprintf(stderr, "wait_word: concurrent store wake failed (r=%u)\n", (unsigned)r);
		return 1;
	}
	if (dt_ns > UINT64_C(1000000000)) {
		fprintf(stderr, "wait_word: wake took too long (%llu ns)\n", (unsigned long long)dt_ns);
		return 1;
	}

	/* 4. Multi-round ping-pong across two threads */
	__atomic_store_n(&g_ping, 0u, __ATOMIC_RELEASE);
	if (pthread_create(&th, NULL, pingpong_peer, &rounds) != 0) {
		perror("pthread_create");
		return 1;
	}
	for (i = 0; i < rounds; i++) {
		uint32_t v = i * 2u + 1u;
		__atomic_store_n(&g_ping, v, __ATOMIC_RELEASE);
		r = ctil_wait_word_ns_loop(&g_ping, v, test_now_ns() + UINT64_C(2000000000), test_now_ns);
		if (r != 1u) {
			fprintf(stderr, "wait_word: main timed out at round %u\n", i);
			return 1;
		}
	}
	pthread_join(th, NULL);

	/* 5. x86-64/SSE2 RDTSC loop coverage (PAUSE and CPUID-gated MONITORX/MWAITX) */
#if CTIL_WAITWORD_TSC && !defined(_MSC_VER)
	if (test_tsc_mode(0, "tsc-pause") != 0)
		return 1;
	{
		unsigned a = 0, b = 0, c = 0, d = 0;
		if (__get_cpuid(0x80000001u, &a, &b, &c, &d) && ((c >> 29) & 1u)) {
			if (test_tsc_mode(1, "tsc-mwaitx") != 0)
				return 1;
		}
	}
#endif

	printf("lv2_wait_word: PASS (early wake in %llu us, %u ping-pong rounds)\n",
	       (unsigned long long)(dt_ns / 1000u), rounds);
	return 0;
}
