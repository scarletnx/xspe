/* code_mt.c - multi-threaded LV2 code cache test (tools/ctil/resolute/lv2/codelv2.c without CTIL_ONE_THREAD, #5874):
 * main thread (chained blocks) and a PPU worker thread (RSP/VU blocks, then chained) concurrently commit PowerPC
 * blocks under host_rec_lock, link cells, run blocks across stop-world resets, and fold rec_counts on worker exit.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include "check.h"

extern void con_counts_leave(void);

enum {
	EPOCHS = 4u,
	BLOCKS_PER_EPOCH = 24u,
	LINK_RACE_CELLS = 16u
};

static uint32_t bar_mutex, bar_cond, bar_count, bar_gen;
static uint64_t stub_addr;
static uint32_t phase2_main_blk, phase2_worker_blk;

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

	/* Phase 2: cross-thread execution before any local commit (exercises CON_CODE_ISYNC mismatch path),
	 * become second chained runner (code_runners: 1 -> 2), and race link cells concurrently */
	sync_two();
	CHECK(CTIL_N(host_code_run_chain)(phase2_main_blk, NULL, 100u) == 0x3111u, phase2_main_blk);
	phase2_worker_blk = commit_ret(0x3222u, 2u);
	CHECK(phase2_worker_blk != 0xFFFFFFFFu, phase2_worker_blk);
	sync_two();
	for (i = 0; i < LINK_RACE_CELLS; i++)
		CTIL_N(host_code_link)(i, phase2_worker_blk, 0x60000000ull + i, 20u + i);
	sync_two();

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

	/* Phase 2: commit main block, let worker execute it via host_code_run_chain before committing locally,
	 * then execute worker's block before any local commit, then race link cells with code_runners == 2 */
	phase2_main_blk = commit_ret(0x3111u, 1u);
	CHECK(phase2_main_blk != 0xFFFFFFFFu, phase2_main_blk);
	sync_two();
	sync_two();
	CHECK(CTIL_N(host_code_run_chain)(phase2_worker_blk, NULL, 100u) == 0x3222u, phase2_worker_blk);
	for (i = 0; i < LINK_RACE_CELLS; i++)
		CTIL_N(host_code_link)(i, phase2_main_blk, 0x50000000ull + i, 10u + i);
	sync_two();
	{
		uint64_t base = CTIL_N(host_code_base)();
		uint64_t em = base + phase2_main_blk;
		uint64_t ew = base + phase2_worker_blk;
		for (i = 0; i < LINK_RACE_CELLS; i++) {
			uint64_t *cell = (uint64_t *)(uintptr_t)CTIL_N(host_code_link_at)(i);
			uint64_t got_e = __atomic_load_n(&cell[0], __ATOMIC_ACQUIRE);
			uint64_t got_pc = __atomic_load_n(&cell[1], __ATOMIC_RELAXED);
			uint32_t got_len = __atomic_load_n((uint32_t *)(uintptr_t)(cell + 2), __ATOMIC_RELAXED);
			if (got_e == em) {
				CHECK(got_pc == 0x50000000ull + i && got_len == 10u + i, i);
			} else if (got_e == ew) {
				CHECK(got_pc == 0x60000000ull + i && got_len == 20u + i, i);
			} else {
				CHECK(0, i);
			}
			/* code_runners == 2: overwrite of a taken cell must be ignored until emptied */
			CTIL_N(host_code_link)(i, phase2_main_blk, 0xDEADBEEFull, 99u);
			CHECK(__atomic_load_n(&cell[0], __ATOMIC_ACQUIRE) == got_e &&
			      __atomic_load_n(&cell[1], __ATOMIC_RELAXED) == got_pc, i);
			CTIL_N(host_code_link)(i, 0xFFFFFFFFu, 0u, 0u);
			CHECK(__atomic_load_n(&cell[0], __ATOMIC_ACQUIRE) == 0u, i);
		}
	}

	CHECK(lv2_thread_join(tid) == 0, 0);
	CHECK(CTIL_N(host_rec_count)(1u) == (uint64_t)EPOCHS * BLOCKS_PER_EPOCH * 5u, CTIL_N(host_rec_count)(1u));
	CHECK(lv2_cond_free(bar_cond) == 0, 0);
	CHECK(lv2_mutex_free(bar_mutex) == 0, 0);
	check_end("code_mt");
}
