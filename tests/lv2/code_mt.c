/* code_mt.c - multi-threaded LV2 code cache test (tools/ctil/resolute/lv2/codelv2.c without CTIL_ONE_THREAD, #5874):
 * main thread (chained blocks) and a PPU worker thread (RSP/VU blocks, then chained) concurrently commit PowerPC
 * blocks under host_rec_lock, link cells, run blocks across stop-world resets, and fold rec_counts on worker exit.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include "check.h"

extern void con_counts_leave(void);

enum {
	EPOCHS = 4u,
	BLOCKS_PER_EPOCH = 24u
};

static uint32_t bar_mutex, bar_cond, bar_count, bar_gen;
static uint64_t stub_addr;

static void sync_two(void)
{
	uint32_t g;
	lv2_mutex_lock(bar_mutex);
	g = bar_gen;
	if (++bar_count == 2u) {
		bar_count = 0u;
		bar_gen = g + 1u;
		lv2_cond_signal(bar_cond);
	} else {
		while (bar_gen == g)
			lv2_cond_wait(bar_cond, 0u);
	}
	lv2_mutex_unlock(bar_mutex);
}

/* li r3, val; blr (val in 0..32767) */
static uint32_t commit_ret(uint32_t val, uint32_t pad)
{
	uint32_t w[32], i, at;
	for (i = 0; i < pad; i++)
		w[i] = 0x60000000u; /* nop */
	w[pad] = 0x38600000u | (val & 0x7FFFu);
	w[pad + 1u] = 0x4E800020u;
	CTIL_N(host_rec_lock)();
	at = CTIL_N(host_code_commit)((const uint8_t *)w, (pad + 2u) * 4u);
	CTIL_N(host_rec_unlock)();
	return at;
}

static void worker_fn(void *arg)
{
	uint32_t ep, i;
	uint32_t (*sfn)(void) = (uint32_t (*)(void))(uintptr_t)stub_addr;
	(void)arg;
	for (ep = 0; ep < EPOCHS; ep++) {
		uint32_t first = 0u;
		sync_two();
		for (i = 0; i < BLOCKS_PER_EPOCH; i++) {
			uint32_t want = 2000u + ep * 100u + i;
			uint32_t at = commit_ret(want, i & 7u);
			CHECK(at != 0xFFFFFFFFu, at);
			if (i == 0u)
				first = at;
			CTIL_N(host_rec_pending_set)(50u + i, 0x20000ull + i, ep + 1u);
			CHECK(CTIL_N(host_rec_pending_cell)() == 50u + i, CTIL_N(host_rec_pending_cell)());
			CHECK(CTIL_N(host_code_run_rsp)(at, NULL) == want, want);
			CTIL_N(host_rec_count_add)(1u, 3u);
		}
		CHECK(CTIL_N(host_code_run_vu)(first, NULL) == 2000u + ep * 100u, first);
		CHECK(sfn() == 0x55u, sfn());
		sync_two(); /* park for main thread's stop-world reset */
		sync_two(); /* resume after reset */
	}
	con_counts_leave();
}

void CTIL_N(main)(void)
{
	static const uint32_t stub_code[] = { 0x38600055u, 0x4E800020u };
	uint64_t tid = 0;
	uint32_t ep, i;
	int64_t r;

	CHECK(lv2_mutex_make(&bar_mutex, "cmtb") == 0, 0);
	CHECK(lv2_cond_make(&bar_cond, bar_mutex, "cmtc") == 0, 0);

	CTIL_N(host_rec_lock)();
	stub_addr = CTIL_N(host_code_stub)((const uint8_t *)stub_code, sizeof stub_code);
	CTIL_N(host_rec_unlock)();

	r = lv2_thread_start(&tid, worker_fn, NULL, 1001, 0x10000u, "codemt");
	CHECK(r == 0, r);

	for (ep = 0; ep < EPOCHS; ep++) {
		sync_two();
		for (i = 0; i < BLOCKS_PER_EPOCH; i++) {
			uint32_t want = 1000u + ep * 100u + i;
			uint32_t at = commit_ret(want, (i + 3u) & 7u);
			CHECK(at != 0xFFFFFFFFu, at);
			CTIL_N(host_rec_pending_set)(i, 0x10000ull + i, ep);
			CHECK(CTIL_N(host_rec_pending_cell)() == i, CTIL_N(host_rec_pending_cell)());
			CHECK(CTIL_N(host_code_run_chain)(at, NULL, 100u) == want, want);
			if (i == 0u) {
				CTIL_N(host_code_link)(0u, at, 0x40000000ull + ep * 0x100u, 2u);
				CHECK(*(uint64_t *)(uintptr_t)CTIL_N(host_code_link_at)(0u) == CTIL_N(host_code_base)() + at, at);
			}
			CTIL_N(host_rec_count_add)(1u, 2u);
		}
		sync_two(); /* worker parked: reset code cache */
		CTIL_N(host_rec_lock)();
		CHECK(CTIL_N(host_code_unlink)(0x40000000ull, 0x40010000ull, 16u) == 1u, ep);
		CTIL_N(host_code_reset)();
		CHECK(CTIL_N(host_code_used)() == 0u && CTIL_N(host_code_resets)() == ep + 1u, CTIL_N(host_code_resets)());
		CTIL_N(host_rec_unlock)();
		sync_two();
	}

	CHECK(lv2_thread_join(tid) == 0, 0);
	CHECK(CTIL_N(host_rec_count)(1u) == (uint64_t)EPOCHS * BLOCKS_PER_EPOCH * 5u, CTIL_N(host_rec_count)(1u));
	CHECK(lv2_cond_free(bar_cond) == 0, 0);
	CHECK(lv2_mutex_free(bar_mutex) == 0, 0);
	check_end("code_mt");
}
