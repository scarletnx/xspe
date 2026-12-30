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
#include <string.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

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

static int test_word_wake_way(uint8_t way)
{
	pthread_t th;
	struct waker_arg wa;
	uint8_t r;
	__atomic_store_n(&g_test_word_aligned[0], 10u, __ATOMIC_RELEASE);
	wa.target = &g_test_word_aligned[0];
	wa.new_val = 11u;
	wa.delay_ns = 1000000ULL;
	if (pthread_create(&th, NULL, waker_fn, &wa) != 0) {
		fprintf(stderr, "FAIL pthread_create\n");
		return 1;
	}
	r = host_wait_word(0x1000u, 10u, 200000000ULL, way, 2000u);
	pthread_join(th, NULL);
	if (r != 1u) {
		fprintf(stderr, "FAIL concurrent wake (way %u): got %u, want 1\n",
		        (unsigned)way, (unsigned)r);
		return 1;
	}
	return 0;
}

#if WAIT_SPIN_X86 || WAIT_SPIN_A64
static int count_substr(const char *haystack, const char *needle)
{
	int count = 0;
	size_t nlen = strlen(needle);
	const char *p = haystack;
	if (nlen == 0)
		return 0;
	while ((p = strstr(p, needle)) != NULL) {
		count++;
		p += nlen;
	}
	return count;
}

static int run_child_capture(int (*fn)(void *), void *ctx, char *err_buf, size_t err_cap)
{
	int pfd[2], st = 0;
	pid_t pid;
	size_t off = 0;
	if (err_cap > 0)
		err_buf[0] = '\0';
	if (pipe(pfd) != 0)
		return -1;
	fflush(stdout);
	fflush(stderr);
	pid = fork();
	if (pid < 0) {
		close(pfd[0]);
		close(pfd[1]);
		return -1;
	}
	if (pid == 0) {
		int rc;
		close(pfd[0]);
		if (dup2(pfd[1], STDERR_FILENO) < 0)
			_exit(125);
		close(pfd[1]);
		rc = fn(ctx);
		fflush(stderr);
		_exit(rc);
	}
	close(pfd[1]);
	while (off + 1 < err_cap) {
		ssize_t n = read(pfd[0], err_buf + off, err_cap - 1 - off);
		if (n < 0) {
			if (errno == EINTR)
				continue;
			break;
		}
		if (n == 0)
			break;
		off += (size_t)n;
	}
	if (err_cap > 0)
		err_buf[off] = '\0';
	close(pfd[0]);
	while (waitpid(pid, &st, 0) < 0 && errno == EINTR)
		;
	return (WIFEXITED(st) && WEXITSTATUS(st) == 0) ? 0 : -1;
}
#endif

#if WAIT_SPIN_X86
struct x86_matrix_ctx {
	int mwaitx;
	int waitpkg;
	int run_timed_wait;
};

static int x86_matrix_child(void *arg)
{
	struct x86_matrix_ctx *c = (struct x86_matrix_ctx *)arg;
	uint8_t r;
	wait_has_mwaitx = c->mwaitx;
	wait_has_waitpkg = c->waitpkg;
	__atomic_store_n(&g_test_word_aligned[0], 42u, __ATOMIC_RELEASE);
	if (c->run_timed_wait) {
		host_wait_run(1000ULL, WAY_TIMED, 2000u);
		host_wait_run(1000ULL, WAY_TIMED, 2000u);
	}
	r = host_wait_word(0x1000u, 42u, 5000ULL, WAY_TIMED, 2000u);
	if (r != 0u)
		return 1;
	r = host_wait_word(0x1000u, 42u, 5000ULL, WAY_TIMED, 2000u);
	if (r != 0u)
		return 1;
	return test_word_wake_way(WAY_TIMED);
}
#elif WAIT_SPIN_A64
struct a64_matrix_ctx {
	uint64_t cntfrq;
	int wfxt;
	uint64_t wfe_period;
};

static int a64_matrix_child(void *arg)
{
	struct a64_matrix_ctx *c = (struct a64_matrix_ctx *)arg;
	uint8_t r;
	wait_a64_cntfrq = c->cntfrq;
	wait_a64_has_wfxt = c->wfxt;
	wait_a64_wfe_period_ns = c->wfe_period;
	__atomic_store_n(&g_test_word_aligned[0], 42u, __ATOMIC_RELEASE);
	host_wait_run(1000ULL, WAY_TIMED, 2000u);
	host_wait_run(1000ULL, WAY_TIMED, 2000u);
	r = host_wait_word(0x1000u, 42u, 5000ULL, WAY_TIMED, 2000u);
	if (r != 0u)
		return 1;
	r = host_wait_word(0x1000u, 42u, 5000ULL, WAY_TIMED, 2000u);
	if (r != 0u)
		return 1;
	return test_word_wake_way(WAY_TIMED);
}
#endif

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

	/* 1b. Feature-matrix dispatch & one-shot stderr fallback logging (initialized via non-timed WAY_SPIN) */
	host_wait_run(1000ULL, WAY_SPIN, 2000u);
#if WAIT_SPIN_X86
	{
		char err[4096];
		int real_mw = wait_has_mwaitx, real_wp = wait_has_waitpkg;
		struct x86_matrix_ctx c;

		/* none (PAUSE-only): both wait_run and wait_word log once */
		c.mwaitx = 0; c.waitpkg = 0; c.run_timed_wait = 1;
		if (run_child_capture(x86_matrix_child, &c, err, sizeof err) != 0 ||
		    count_substr(err, "no MONITORX or TPAUSE") != 1 ||
		    count_substr(err, "no MONITORX): it spins on PAUSE") != 1) {
			fprintf(stderr, "FAIL x86 matrix none: '%s'\n", err);
			fails++;
		}

		/* WAITPKG alone: wait_word falls back to PAUSE and logs once; wait_run uses TPAUSE when host has it */
		c.mwaitx = 0; c.waitpkg = 1; c.run_timed_wait = real_wp;
		if (run_child_capture(x86_matrix_child, &c, err, sizeof err) != 0 ||
		    count_substr(err, "no MONITORX; TPAUSE cannot watch a word") != 1 ||
		    count_substr(err, "no MONITORX or TPAUSE") != 0) {
			fprintf(stderr, "FAIL x86 matrix waitpkg-only: '%s'\n", err);
			fails++;
		}

		/* MWAITX alone: neither logs fallback */
		if (real_mw) {
			c.mwaitx = 1; c.waitpkg = 0; c.run_timed_wait = 1;
			if (run_child_capture(x86_matrix_child, &c, err, sizeof err) != 0 || err[0] != '\0') {
				fprintf(stderr, "FAIL x86 matrix mwaitx-only: '%s'\n", err);
				fails++;
			}
		}

		/* MWAITX + WAITPKG: neither logs fallback */
		if (real_mw && real_wp) {
			c.mwaitx = 1; c.waitpkg = 1; c.run_timed_wait = 1;
			if (run_child_capture(x86_matrix_child, &c, err, sizeof err) != 0 || err[0] != '\0') {
				fprintf(stderr, "FAIL x86 matrix mwaitx+waitpkg: '%s'\n", err);
				fails++;
			}
		}
	}
#elif WAIT_SPIN_A64
	{
		char err[4096];
		uint64_t real_frq = wait_a64_cntfrq, real_wfe = wait_a64_wfe_period_ns;
		int real_wfxt = wait_a64_has_wfxt;
		struct a64_matrix_ctx c;

		/* CNTFRQ_EL0 == 0 fallback: logs once across wait_run + wait_word */
		c.cntfrq = 0u; c.wfxt = 0; c.wfe_period = UINT64_MAX;
		if (run_child_capture(a64_matrix_child, &c, err, sizeof err) != 0 ||
		    count_substr(err, "CNTFRQ_EL0 is 0") != 1) {
			fprintf(stderr, "FAIL a64 matrix cntfrq=0: '%s'\n", err);
			fails++;
		}

		/* No WFxT and no event stream: logs once across wait_run + wait_word */
		if (real_frq > 0u) {
			c.cntfrq = real_frq; c.wfxt = 0; c.wfe_period = UINT64_MAX;
			if (run_child_capture(a64_matrix_child, &c, err, sizeof err) != 0 ||
			    count_substr(err, "no WFxT or event stream") != 1) {
				fprintf(stderr, "FAIL a64 matrix no-wfxt-no-evtstrm: '%s'\n", err);
				fails++;
			}
		}

		/* Event stream alone (when host has it): no fallback log */
		if (real_frq > 0u && real_wfe != UINT64_MAX) {
			c.cntfrq = real_frq; c.wfxt = 0; c.wfe_period = real_wfe;
			if (run_child_capture(a64_matrix_child, &c, err, sizeof err) != 0 || err[0] != '\0') {
				fprintf(stderr, "FAIL a64 matrix evtstrm-only: '%s'\n", err);
				fails++;
			}
		}

		/* WFxT (when host has it): no fallback log */
		if (real_frq > 0u && real_wfxt) {
			c.cntfrq = real_frq; c.wfxt = 1; c.wfe_period = real_wfe;
			if (run_child_capture(a64_matrix_child, &c, err, sizeof err) != 0 || err[0] != '\0') {
				fprintf(stderr, "FAIL a64 matrix wfxt: '%s'\n", err);
				fails++;
			}
		}
	}
#endif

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
			if (test_word_wake_way(ways[i]) != 0)
				fails++;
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
