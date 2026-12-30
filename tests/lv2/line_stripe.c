/* line_stripe.c - multi-threaded stress test for tools/ctil/resolute/common/linestripe.h.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Exercises concurrent host_line_lock / host_line_unlock / host_line_gen / host_line_bump
 * across 4 worker threads performing LL/SC-style 128-byte reservation updates, same-value
 * invalidation commits, and neighbouring-line independence checks. Clean under TSan.
 */
#define _DEFAULT_SOURCE
#define _POSIX_C_SOURCE 200809L

#include <pthread.h>
#include <sched.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define CTIL_N(x) line_stripe_test_##x

#include "linestripe.h"

#if defined(__STDC_VERSION__) && __STDC_VERSION__ >= 201112L
_Static_assert(sizeof(struct ctil_line_stripe) == 64u, "line_stripe entry must fit in one 64B cache line");
_Static_assert(CTIL_LINE_SPINS == 64u, "standalone host linestripe.h must use documented 64u fallback");
#endif

enum {
	NTHREADS = 4,
	ITERS = 25000,
	LINE_EA = 0x00400000u,
	NEIGHBOUR_EA = 0x00400080u
};

static uint64_t shared_line[16]; /* 128 bytes guarded by LINE_EA stripe */
static uint64_t neighbour_line[16]; /* 128 bytes guarded by NEIGHBOUR_EA stripe */

static void *worker_fn(void *arg)
{
	unsigned tid = *(unsigned *)arg;
	unsigned done = 0;

	while (done < ITERS) {
		uint64_t snap[16];
		uint64_t gen0;
		int i;

		/* Simulated GETLLAR / lwarx under stripe lock */
		CTIL_N(host_line_lock)(LINE_EA);
		memcpy(snap, shared_line, sizeof(snap));
		gen0 = CTIL_N(host_line_gen)(LINE_EA);
		CTIL_N(host_line_unlock)(LINE_EA);

		/* Verify snapshot internal consistency (word 0 == sum of words 1..4) */
		if (snap[0] != snap[1] + snap[2] + snap[3] + snap[4]) {
			fprintf(stderr, "line_stripe: torn 128B snapshot on thread %u\n", tid);
			abort();
		}

		/* Prepare updated line: bump total (word 0) and per-thread count (word 1+tid) */
		snap[0] += 1u;
		snap[1u + tid] += 1u;
		for (i = 5; i < 16; i++)
			snap[i] = snap[0] ^ (uint64_t)i;

		/* Simulated PUTLLC / stwcx. under stripe lock */
		CTIL_N(host_line_lock)(LINE_EA);
		if (CTIL_N(host_line_gen)(LINE_EA) == gen0) {
			memcpy(shared_line, snap, sizeof(snap));
			CTIL_N(host_line_bump)(LINE_EA);
			done++;
		}
		CTIL_N(host_line_unlock)(LINE_EA);

		/* Interleave updates on the adjacent 128-byte line */
		if ((done & 7u) == 0u) {
			CTIL_N(host_line_lock)(NEIGHBOUR_EA);
			neighbour_line[tid] += 1u;
			CTIL_N(host_line_bump)(NEIGHBOUR_EA);
			CTIL_N(host_line_unlock)(NEIGHBOUR_EA);
		}
	}
	return NULL;
}

int main(void)
{
	pthread_t th[NTHREADS];
	unsigned ids[NTHREADS];
	unsigned i;
	uint64_t sum = 0;

	memset(shared_line, 0, sizeof(shared_line));
	memset(neighbour_line, 0, sizeof(neighbour_line));

	for (i = 0; i < NTHREADS; i++) {
		ids[i] = i;
		if (pthread_create(&th[i], NULL, worker_fn, &ids[i]) != 0) {
			perror("pthread_create");
			return 1;
		}
	}
	for (i = 0; i < NTHREADS; i++) {
		if (pthread_join(th[i], NULL) != 0) {
			perror("pthread_join");
			return 1;
		}
	}

	for (i = 0; i < NTHREADS; i++) {
		if (shared_line[1u + i] != ITERS) {
			fprintf(stderr, "line_stripe: thread %u count %llu != %u\n", i,
			        (unsigned long long)shared_line[1u + i], ITERS);
			return 1;
		}
		sum += shared_line[1u + i];
	}
	if (shared_line[0] != sum || sum != (uint64_t)NTHREADS * ITERS) {
		fprintf(stderr, "line_stripe: total %llu != expected %llu\n", (unsigned long long)shared_line[0],
		        (unsigned long long)((uint64_t)NTHREADS * ITERS));
		return 1;
	}
	/* Same-value commit & neighbouring-stripe isolation (quiescent after join) */
	{
		uint64_t g0 = CTIL_N(host_line_gen)(LINE_EA);
		uint64_t g_nb0 = CTIL_N(host_line_gen)(NEIGHBOUR_EA);
		uint64_t g1 = CTIL_N(host_line_bump)(LINE_EA);
		uint64_t g_nb1 = CTIL_N(host_line_gen)(NEIGHBOUR_EA);
		if (g1 == g0 || CTIL_N(host_line_gen)(LINE_EA) != g1) {
			fprintf(stderr, "line_stripe: same-value bump did not advance generation\n");
			return 1;
		}
		if (g_nb1 != g_nb0) {
			fprintf(stderr, "line_stripe: bump spilled into neighbouring 128B stripe\n");
			return 1;
		}
	}
	printf("lv2_line_stripe: PASS (%llu commits across %u threads)\n", (unsigned long long)sum, NTHREADS);
	return 0;
}
