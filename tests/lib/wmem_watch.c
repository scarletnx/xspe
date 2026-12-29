/* wmem_watch.c - the write watch of wide memory (tools/ctil/resolute/common/wmem_watch.h): its bits, clock and
 * generations, with no guest memory and no fault. Built for this processor, and for an i486 where the compiler can,
 * whose words are 4 bytes: there the clock's end is tested too.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdint.h>
#include <stdio.h>

#include "wmem_watch.h"

static int failed;
#define CHECK(x)                                                              \
	do {                                                                  \
		if (!(x)) {                                                   \
			fprintf(stderr, "wmem_watch.c:%d: %s\n", __LINE__, #x); \
			failed = 1;                                           \
		}                                                             \
	} while (0)

#define PAGE(n) ((uint64_t)(n) << 12)

static uint32_t written(uint64_t page, uint64_t since)
{
	return wmem_watch_written_since(PAGE(page), 4096u, since);
}

/* a page's bit is its own: the first and last of a word of 4 bytes and of 8, and the last page there is */
static void bits(void)
{
	static const uint64_t pages[] = { 0u, 31u, 32u, 63u, 64u, WMEM_WATCH_BITSET_PAGES - 1u };
	uint32_t i, k;
	CHECK(sizeof wmem_noaccess_bits * 8u == WMEM_WATCH_BITSET_PAGES);
	for (i = 0; i < sizeof pages / sizeof pages[0]; i++) {
		wmem_bit_set(wmem_noaccess_bits, pages[i]);
		for (k = 0; k < sizeof pages / sizeof pages[0]; k++)
			CHECK(wmem_bit_test(wmem_noaccess_bits, pages[k]) == (k == i));
		CHECK(wmem_noaccess_any(pages[i], pages[i] + 1u));
		CHECK(!wmem_noaccess_any(pages[i] + 1u, pages[i] + 40u));
		wmem_bit_clear(wmem_noaccess_bits, pages[i]);
		CHECK(!wmem_bit_test(wmem_noaccess_bits, pages[i]));
	}
	/* above the last page: no bit, and none of another page */
	wmem_bit_set(wmem_noaccess_bits, WMEM_WATCH_BITSET_PAGES);
	CHECK(!wmem_bit_test(wmem_noaccess_bits, WMEM_WATCH_BITSET_PAGES));
	CHECK(!wmem_bit_test(wmem_noaccess_bits, 0u));
}

static void clock_and_pages(void)
{
	uint64_t t0 = wmem_watch_clock_read(), t1;
	CHECK(t0 == 1u && wmem_watch_active == 0u); /* no page is watched here */
	CHECK(written(5u, t0) == 0u);
	CHECK(written(5u, 0u) == 1u);
	wmem_watch_note_write(PAGE(5u) + 100u, 4096u); /* pages 5 and 6 */
	t1 = wmem_watch_clock_read();
	CHECK(t1 == t0 + 1u);
	CHECK(written(5u, t0) == 1u && written(6u, t0) == 1u);
	CHECK(written(4u, t0) == 0u && written(7u, t0) == 0u);
	CHECK(written(5u, t1) == 0u);
	wmem_watch_note_write(PAGE(8u), 0u); /* no bytes: no write */
	CHECK(wmem_watch_clock_read() == t1);
	wmem_watch_note_write(PAGE(100000u), (uint64_t)(WMEM_WATCH_MAX_PAGES + 1u) << 12); /* too many: every page */
	CHECK(written(7u, t1) == 1u);
	t1 = wmem_watch_clock_read();
	CHECK(written(7u, t1) == 0u);
	wmem_watch_reset_all();
	CHECK(written(7u, t1) == 1u);
	/* while a fault is being handled no token is given out, and each page counts as written */
	t1 = wmem_watch_clock_read();
	wmem_watch_fault_begin();
	CHECK(wmem_watch_clock_read() == 0u && written(7u, t1) == 1u);
	wmem_watch_fault_end();
	CHECK(wmem_watch_clock_read() == t1 && written(7u, t1) == 0u);
}

/* the clock at UINT32_MAX: one of 8 bytes goes on, one of 4 stops there and says "written" of every page */
static void clock_end(void)
{
	uint64_t t0, t1;
	wmem_watch_clock = UINT32_MAX - 2u;
	t0 = wmem_watch_clock_read();
	wmem_watch_note_write(PAGE(20u), 4096u);
	t1 = wmem_watch_clock_read();
	CHECK(t0 == UINT32_MAX - 2u && t1 == UINT32_MAX - 1u);
	CHECK(written(20u, t0) == 1u && written(21u, t0) == 0u && written(20u, t1) == 0u);
	wmem_watch_note_write(PAGE(21u), 4096u);
	CHECK(written(21u, t1) == 1u);
	if (WMEM_WATCH_WORD_BITS == 32u) {
		CHECK(wmem_watch_clock == UINT32_MAX && wmem_watch_clock_read() == 0u);
		CHECK(written(20u, t1) == 1u && written(20u, UINT32_MAX) == 1u);
		wmem_watch_note_write(PAGE(22u), 4096u);
		wmem_watch_reset_all();
		CHECK(wmem_watch_clock == UINT32_MAX && wmem_watch_clock_read() == 0u);
		CHECK(written(22u, t1) == 1u && written(23u, t1) == 1u);
	} else {
		t0 = wmem_watch_clock_read();
		CHECK(t0 == UINT32_MAX && written(20u, t1) == 0u);
		wmem_watch_note_write(PAGE(22u), 4096u);
		CHECK(wmem_watch_clock_read() == t0 + 1u);
		CHECK(written(22u, t0) == 1u && written(23u, t0) == 0u);
	}
}

int main(void)
{
	bits();
	clock_and_pages();
	clock_end();
	printf("words of %u bits: %s\n", (unsigned)WMEM_WATCH_WORD_BITS, failed ? "failed" : "ok");
	return failed;
}
