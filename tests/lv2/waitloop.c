/* waitloop.c - the arithmetic of the shared wait loop (tools/ctil/resolute/common/waitword.h) on a made-up clock.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Built twice: as the header is on this host (the clock at every look), and with CTIL_CELL_PPE, the Cell's count of
 * looks between two reads of the clock with this host's pause. The clock moves only when the loop looks or reads it,
 * so the numbers of looks and reads, and the tick at which a wait ends, are exact.
 */
#include <stdint.h>
#include <stdio.h>
#ifdef _WIN32
#include <windows.h> /* YieldProcessor, waitword.h's pause */
#endif

#include "waitword.h"

#define PS3_HZ UINT64_C(79800000)
#define LOOK 5u  /* ticks that a look takes, */
#define READ 11u /* and a read of the clock */

static uint64_t tick, change_at;
static unsigned looks, reads;

static uint64_t clock_read(void)
{
	reads++;
	return tick += READ;
}

static uint8_t look(const void *what, uint32_t was)
{
	(void)what;
	(void)was;
	looks++;
	tick += LOOK;
	return tick >= change_at;
}

static int bad;
#define CHECK(cond, ...) \
	do { \
		if (!(cond)) { \
			bad = 1; \
			printf("waitloop.c:%d: " #cond ": ", __LINE__); \
			printf(__VA_ARGS__); \
			printf("\n"); \
		} \
	} while (0)
#define U(x) ((unsigned long long)(x))

static uint8_t run(uint64_t start, uint64_t end, uint64_t change)
{
	tick = start;
	change_at = change;
	looks = reads = 0;
	return ctil_wait_loop(look, NULL, 0, end, clock_read);
}

int main(void)
{
	static const uint64_t ns[] = { 0, 1, 12, 13, 500, 999, 1000, 7200, 999999999, 1000000000, 1000000001,
	                               UINT64_C(4294967295000), UINT64_MAX - 1, UINT64_MAX };
	static const uint64_t hz[] = { 1, 1000000, 19200000, PS3_HZ, 999999999, 1000000000 };
	unsigned i, j;

#ifdef __SIZEOF_INT128__ /* the exact ticks need 128 bits, which a 32-bit target has not */
	/* ticks: never fewer than the nanoseconds ask for, never one more than needed */
	for (i = 0; i < sizeof ns / sizeof *ns; i++)
		for (j = 0; j < sizeof hz / sizeof *hz; j++) {
			unsigned __int128 want = ((unsigned __int128)ns[i] * hz[j] + 999999999u) / 1000000000u;
			uint64_t got = ctil_wait_end(0, ns[i], hz[j]);
			CHECK(got == want, "%llu ns at %llu Hz are %llu ticks, not %llu", U(ns[i]), U(hz[j]), U(want), U(got));
			got = ctil_wait_end(12345, ns[i], hz[j]);
			CHECK(got == (want > UINT64_MAX - 12345 ? UINT64_MAX : 12345 + want), "from tick 12345: %llu", U(got));
		}
#else
	(void)ns;
	(void)hz;
	(void)j;
#endif
	/* a sum past the last tick ends at the last tick, not at once */
	CHECK(ctil_wait_end(UINT64_MAX - 10, 1000, PS3_HZ) == UINT64_MAX, "it wrapped");
	CHECK(ctil_wait_end(UINT64_MAX - 80, 1000, PS3_HZ) == UINT64_MAX, "80 ticks before the last one");
	CHECK(ctil_wait_end(UINT64_MAX - 81, 1000, PS3_HZ) == UINT64_MAX - 1, "81 ticks before the last one");

	/* a wait of 0, and one whose end is past: one read of the clock, a look before it and one after */
	CHECK(run(1000, ctil_wait_end(1000, 0, PS3_HZ), UINT64_MAX) == 0 && reads == 1 && looks == 2,
	      "a wait of 0: %u reads, %u looks", reads, looks);
	CHECK(run(1000, 10, UINT64_MAX) == 0 && reads == 1 && looks == 2, "a past end: %u reads, %u looks", reads, looks);
	/* but what has changed is seen even then */
	CHECK(run(1000, 10, 0) == 1 && looks == 1 && reads == 0, "changed before: %u reads, %u looks", reads, looks);

	/* a wait that runs out: never early, late by CTIL_WAIT_LOOKS looks and two reads at most, and with so many looks
	 * to each read */
	for (i = 0; i < 20000; i += 7) {
		uint64_t end = ctil_wait_end(1000, i, PS3_HZ);
		CHECK(run(1000, end, UINT64_MAX) == 0, "%u ns: a change that was none", i);
		CHECK(tick >= end, "%u ns: %llu ticks early", i, U(end - tick));
		CHECK(tick <= end + CTIL_WAIT_LOOKS * LOOK + 2 * READ + LOOK, "%u ns: %llu ticks late", i, U(tick - end));
		CHECK(looks == 2 + (reads - 1) * CTIL_WAIT_LOOKS, "%u ns: %u looks, %u reads", i, looks, reads);
	}

	/* a change is seen by the first look after it, wherever between two reads of the clock it falls */
	for (i = 0; i < 2000; i++) {
		CHECK(run(0, UINT64_MAX, i) == 1, "change at tick %u: not seen", i);
		CHECK(tick < i + LOOK + READ || looks == 1, "change at tick %u: seen at %llu", i, U(tick));
	}

#ifdef CTIL_CELL_PPE
	CHECK(CTIL_WAIT_LOOKS > 1, "the Cell reads its clock at every look");
#else
	CHECK(CTIL_WAIT_LOOKS == 1, "%d looks to a read on this host", CTIL_WAIT_LOOKS);
#endif
	if (!bad)
		printf("lv2_wait_loop: PASS (%d looks to a read of the clock)\n", CTIL_WAIT_LOOKS);
	return bad;
}
