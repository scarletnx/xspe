/* platprobe.c - a platform table's commands measured without a window (src/hostisa/platform/<platform>.lisp):
 * frameloop.c's calibrate for the three a platform declares, on POSIX alone, so a phone or a server with no X
 * runs it.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 *   helper-handoff  a condition signalled under its mutex to another thread's wake: the latency to its return
 *   mux-wait        a ppoll on a pipe to a deadline 2 ms away: how late it returns
 *   kernel-wait     a 200 us absolute sleep's CPU on the sleeping thread (CLOCK_THREAD_CPUTIME_ID)
 *
 * Each over 200 samples: the median, the median absolute deviation and the 99th percentile, in ns, printed as
 * the table's rows.
 */
#define _GNU_SOURCE
#include <errno.h>
#include <poll.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>
#include <unistd.h>

enum { N = 200 };

static uint64_t now_ns(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000000ull + (uint64_t)ts.tv_nsec;
}

static void sleep_until(uint64_t t)
{
	struct timespec ts = { .tv_sec = (time_t)(t / 1000000000ull), .tv_nsec = (long)(t % 1000000000ull) };
	while (clock_nanosleep(CLOCK_MONOTONIC, TIMER_ABSTIME, &ts, NULL) == EINTR)
		;
}

static int cmp64(const void *a, const void *b)
{
	uint64_t x = *(const uint64_t *)a, y = *(const uint64_t *)b;
	return x < y ? -1 : x > y;
}

static uint64_t med(uint64_t *v, int n, uint64_t *p99, uint64_t *mad)
{
	uint64_t d[N], m;
	qsort(v, (size_t)n, sizeof *v, cmp64);
	m = v[n / 2];
	*p99 = v[n * 99 / 100];
	for (int i = 0; i < n; i++)
		d[i] = v[i] > m ? v[i] - m : m - v[i];
	qsort(d, (size_t)n, sizeof *d, cmp64);
	*mad = d[n / 2];
	return m;
}

static pthread_mutex_t hlock = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t hcond = PTHREAD_COND_INITIALIZER;
static uint32_t hput, hgot;

static void *wake_thread(void *arg)
{
	uint64_t *v = arg;
	for (int i = 0; i < N; i++) {
		pthread_mutex_lock(&hlock);
		while (hgot == hput)
			pthread_cond_wait(&hcond, &hlock);
		v[i] = now_ns() - v[i];
		hgot++;
		pthread_mutex_unlock(&hlock);
	}
	return NULL;
}

int main(void)
{
	uint64_t v[N], p99, mad, m;
	pthread_t th;
	int fds[2];
	/* helper-handoff: the issuing thread stamps v[i], the woken one takes the difference */
	pthread_create(&th, NULL, wake_thread, v);
	for (int i = 0; i < N; i++) {
		sleep_until(now_ns() + 200000);
		pthread_mutex_lock(&hlock);
		v[i] = now_ns();
		hput++;
		pthread_cond_signal(&hcond);
		pthread_mutex_unlock(&hlock);
	}
	pthread_join(th, NULL);
	m = med(v, N, &p99, &mad);
	printf("(helper-handoff :latency %llu :mad %llu :p99 %llu)\n", (unsigned long long)m, (unsigned long long)mad,
	       (unsigned long long)p99);
	/* mux-wait: a ppoll on a pipe nothing writes, to a deadline 2 ms away */
	if (pipe(fds) != 0) {
		perror("platprobe: pipe");
		return 1;
	}
	for (int i = 0; i < N; i++) {
		uint64_t d = now_ns() + 2000000, t;
		while ((t = now_ns()) < d) {
			struct pollfd p = { .fd = fds[0], .events = POLLIN };
			struct timespec ts = { .tv_sec = (time_t)((d - t) / 1000000000ull),
					       .tv_nsec = (long)((d - t) % 1000000000ull) };
			ppoll(&p, 1, &ts, NULL);
		}
		v[i] = now_ns() - d;
	}
	m = med(v, N, &p99, &mad);
	printf("(mux-wait :late %llu :mad %llu :p99 %llu)\n", (unsigned long long)m, (unsigned long long)mad,
	       (unsigned long long)p99);
	/* kernel-wait: the sleeping thread's CPU a sleep */
	{
		struct timespec a, b;
		clock_gettime(CLOCK_THREAD_CPUTIME_ID, &a);
		for (int i = 0; i < N; i++)
			sleep_until(now_ns() + 200000);
		clock_gettime(CLOCK_THREAD_CPUTIME_ID, &b);
		printf("(kernel-wait :cpu %lld)\n",
		       (((long long)b.tv_sec - a.tv_sec) * 1000000000ll + (b.tv_nsec - a.tv_nsec)) / N);
	}
	return 0;
}
