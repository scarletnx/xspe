/* concode_mt.c - multi-threaded PC host test for tools/ctil/resolute/console/concode.h (#5874):
 * exercises two host threads acting as two units (chained CPU + worker coprocessor, then two chained runners)
 * concurrently committing, linking, executing, resetting/dropping blocks, checking per-thread chain TLS isolation,
 * lazy link-table allocation, CON_CODE_ISYNC cross-thread sync, and per-thread rec_counts folding on thread exit.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#if defined(__APPLE__)
#define _DARWIN_C_SOURCE
#endif
#if defined(__FreeBSD__)
#define __BSD_VISIBLE 1
#endif
#define _DEFAULT_SOURCE
#define _POSIX_C_SOURCE 200809L

#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#if defined(__APPLE__)
#include <libkern/OSCacheControl.h>
#endif

#define CTIL_PREFIX concode_mt
#define CTIL_MEM_WINDOW 4096u

#include "chainrec.h"
#include "unix.h"

uint8_t *CTIL_N(mem);

__attribute__((noreturn)) void CTIL_N(trap)(const char *what, const char *where)
{
	fprintf(stderr, "concode_mt: trap: %s at %s\n", what, where);
	abort();
}

enum {
	CON_CODE_BYTES = 256u * 1024u,
	CON_CODE_LINKS = 256u,
	CON_CODE_STUB_BYTES = 4096u
};

static uint8_t *code_region;
static pthread_mutex_t rec_mtx = PTHREAD_MUTEX_INITIALIZER;
static pthread_mutex_t link_mtx = PTHREAD_MUTEX_INITIALIZER;
static pthread_mutex_t counts_mtx = PTHREAD_MUTEX_INITIALIZER;
static uint32_t links_alloc_calls;
static uint32_t rec_lock_waits;
static uint32_t isync_hits[2];
static __thread uint32_t my_tid;

static uint8_t *con_code_base(void) { return code_region; }

static void con_code_put(uint32_t at, const uint8_t *buf, uint32_t n)
{
#if defined(__APPLE__) && defined(__aarch64__)
	pthread_jit_write_protect_np(0);
#endif
	memcpy(code_region + at, buf, n);
#if defined(__APPLE__) && defined(__aarch64__)
	pthread_jit_write_protect_np(1);
#endif
#if defined(__APPLE__)
	sys_icache_invalidate(code_region + at, n);
#else
	__builtin___clear_cache((char *)(code_region + at), (char *)(code_region + at + n));
#endif
}

static void *test_links_alloc(uint32_t bytes)
{
	void *p = calloc(1u, bytes);
	if (!p)
		abort();
	__atomic_add_fetch(&links_alloc_calls, 1u, __ATOMIC_RELAXED);
	return p;
}

static uint8_t test_rec_lock(void)
{
	if (pthread_mutex_trylock(&rec_mtx) == 0)
		return 0u;
	pthread_mutex_lock(&rec_mtx);
	__atomic_add_fetch(&rec_lock_waits, 1u, __ATOMIC_RELAXED);
	return 1u;
}

static void test_rec_unlock(void) { pthread_mutex_unlock(&rec_mtx); }
static void test_link_lock(void) { pthread_mutex_lock(&link_mtx); }
static void test_link_unlock(void) { pthread_mutex_unlock(&link_mtx); }
static void test_counts_lock(void) { pthread_mutex_lock(&counts_mtx); }
static void test_counts_unlock(void) { pthread_mutex_unlock(&counts_mtx); }

static void test_code_isync(void)
{
	__atomic_add_fetch(&isync_hits[my_tid & 1u], 1u, __ATOMIC_ACQ_REL);
}

#define CON_CODE_LINKS_ALLOC(bytes) test_links_alloc(bytes)
#define CON_REC_LOCK() test_rec_lock()
#define CON_REC_UNLOCK() test_rec_unlock()
#define CON_LINK_LOCK() test_link_lock()
#define CON_LINK_UNLOCK() test_link_unlock()
#define CON_COUNTS_LOCK() test_counts_lock()
#define CON_COUNTS_UNLOCK() test_counts_unlock()
#define CON_CODE_ISYNC() test_code_isync()

#include "concode.h"

#define CHECK(cond, msg)                                                                                               \
	do {                                                                                                           \
		if (!(cond)) {                                                                                         \
			fprintf(stderr, "concode_mt FAIL (%s:%d): %s\n", __FILE__, __LINE__, (msg));                  \
			abort();                                                                                       \
		}                                                                                                      \
	} while (0)

#if defined(__x86_64__)
/* uint32_t block(uint32_t *cpu, uint8_t *mem): *cpu += val; return val; */
static uint32_t emit_ret_block(uint8_t *buf, uint32_t val)
{
	uint32_t n = 0;
	buf[n++] = 0x81u; buf[n++] = 0x07u; /* add dword ptr [rdi], imm32 */
	memcpy(buf + n, &val, 4u); n += 4u;
	buf[n++] = 0xB8u; /* mov eax, imm32 */
	memcpy(buf + n, &val, 4u); n += 4u;
	buf[n++] = 0xC3u; /* ret */
	return n;
}

/* uint32_t block(uint32_t *cpu, uint8_t *mem, chain *ch):
 *   *cpu += ch->left; ch->native = nat; ch->probed = prb; ch->last = cell_addr;
 *   if (*(uint64_t *)cell_addr) tail-jump to entry; else return val; */
static uint32_t emit_chain_block(uint8_t *buf, uint32_t val, uint32_t nat, uint32_t prb, uint64_t cell_addr)
{
	uint32_t n = 0;
	/* mov eax, [rdx + 4]; add [rdi], eax */
	buf[n++] = 0x8Bu; buf[n++] = 0x42u; buf[n++] = 0x04u;
	buf[n++] = 0x01u; buf[n++] = 0x07u;
	/* mov dword ptr [rdx + 16], nat */
	buf[n++] = 0xC7u; buf[n++] = 0x42u; buf[n++] = 0x10u;
	memcpy(buf + n, &nat, 4u); n += 4u;
	/* mov dword ptr [rdx + 36], prb */
	buf[n++] = 0xC7u; buf[n++] = 0x42u; buf[n++] = 0x24u;
	memcpy(buf + n, &prb, 4u); n += 4u;
	/* mov rax, cell_addr */
	buf[n++] = 0x48u; buf[n++] = 0xB8u;
	memcpy(buf + n, &cell_addr, 8u); n += 8u;
	/* mov [rdx + 8], rax */
	buf[n++] = 0x48u; buf[n++] = 0x89u; buf[n++] = 0x42u; buf[n++] = 0x08u;
	/* mov rax, [rax]; test rax, rax; jz +2; jmp rax */
	buf[n++] = 0x48u; buf[n++] = 0x8Bu; buf[n++] = 0x00u;
	buf[n++] = 0x48u; buf[n++] = 0x85u; buf[n++] = 0xC0u;
	buf[n++] = 0x74u; buf[n++] = 0x02u;
	buf[n++] = 0xFFu; buf[n++] = 0xE0u;
	/* mov eax, val; ret */
	buf[n++] = 0xB8u;
	memcpy(buf + n, &val, 4u); n += 4u;
	buf[n++] = 0xC3u;
	return n;
}

static uint32_t emit_stub_ret(uint8_t *buf, uint32_t val)
{
	uint32_t n = 0;
	buf[n++] = 0xB8u;
	memcpy(buf + n, &val, 4u); n += 4u;
	buf[n++] = 0xC3u;
	return n;
}
#define HAVE_NATIVE_CODE 1
#elif defined(__aarch64__)
static void put_u32(uint8_t *buf, uint32_t *n, uint32_t w)
{
	memcpy(buf + *n, &w, 4u);
	*n += 4u;
}
static void emit_mov32(uint8_t *buf, uint32_t *n, uint32_t rd, uint32_t val)
{
	put_u32(buf, n, 0x52800000u | ((val & 0xFFFFu) << 5) | rd);
	put_u32(buf, n, 0x72A00000u | (((val >> 16) & 0xFFFFu) << 5) | rd);
}
static void emit_mov64(uint8_t *buf, uint32_t *n, uint32_t rd, uint64_t val)
{
	put_u32(buf, n, 0xD2800000u | ((uint32_t)(val & 0xFFFFu) << 5) | rd);
	put_u32(buf, n, 0xF2A00000u | ((uint32_t)((val >> 16) & 0xFFFFu) << 5) | rd);
	put_u32(buf, n, 0xF2C00000u | ((uint32_t)((val >> 32) & 0xFFFFu) << 5) | rd);
	put_u32(buf, n, 0xF2E00000u | ((uint32_t)((val >> 48) & 0xFFFFu) << 5) | rd);
}
static uint32_t emit_ret_block(uint8_t *buf, uint32_t val)
{
	uint32_t n = 0;
	emit_mov32(buf, &n, 9u, val);
	put_u32(buf, &n, 0xB940000Au); /* ldr w10, [x0] */
	put_u32(buf, &n, 0x0B09014Au); /* add w10, w10, w9 */
	put_u32(buf, &n, 0xB900000Au); /* str w10, [x0] */
	put_u32(buf, &n, 0x2A0903E0u); /* mov w0, w9 */
	put_u32(buf, &n, 0xD65F03C0u); /* ret */
	return n;
}
static uint32_t emit_chain_block(uint8_t *buf, uint32_t val, uint32_t nat, uint32_t prb, uint64_t cell_addr)
{
	uint32_t n = 0;
	put_u32(buf, &n, 0xB9400449u); /* ldr w9, [x2, #4] (left) */
	put_u32(buf, &n, 0xB940000Au); /* ldr w10, [x0] */
	put_u32(buf, &n, 0x0B09014Au); /* add w10, w10, w9 */
	put_u32(buf, &n, 0xB900000Au); /* str w10, [x0] */
	emit_mov32(buf, &n, 9u, nat);
	put_u32(buf, &n, 0xB9001049u); /* str w9, [x2, #16] (native) */
	emit_mov32(buf, &n, 9u, prb);
	put_u32(buf, &n, 0xB9002449u); /* str w9, [x2, #36] (probed) */
	emit_mov64(buf, &n, 9u, cell_addr);
	put_u32(buf, &n, 0xF9000449u); /* str x9, [x2, #8] (last) */
	put_u32(buf, &n, 0xF940012Au); /* ldr x10, [x9] (cell->entry) */
	put_u32(buf, &n, 0xB400004Au); /* cbz x10, +8 */
	put_u32(buf, &n, 0xD61F0140u); /* br x10 */
	emit_mov32(buf, &n, 0u, val);
	put_u32(buf, &n, 0xD65F03C0u); /* ret */
	return n;
}
static uint32_t emit_stub_ret(uint8_t *buf, uint32_t val)
{
	uint32_t n = 0;
	emit_mov32(buf, &n, 0u, val);
	put_u32(buf, &n, 0xD65F03C0u); /* ret */
	return n;
}
#define HAVE_NATIVE_CODE 1
#else
#define HAVE_NATIVE_CODE 0
#endif

/* Simple two-thread rendezvous barrier for coordinating stop-world resets (like units-rest). */
static pthread_mutex_t bar_mtx = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t bar_cv = PTHREAD_COND_INITIALIZER;
static uint32_t bar_count, bar_gen;

static void sync_two(void)
{
	pthread_mutex_lock(&bar_mtx);
	uint32_t g = bar_gen;
	if (++bar_count == 2u) {
		bar_count = 0u;
		bar_gen = g + 1u;
		pthread_cond_broadcast(&bar_cv);
	} else {
		while (bar_gen == g)
			pthread_cond_wait(&bar_cv, &bar_mtx);
	}
	pthread_mutex_unlock(&bar_mtx);
}

enum {
	EPOCHS = 8u,
	BLOCKS_PER_EPOCH = 64u,
	LINK_RACE_CELLS = 64u,
	COUNT_ITERS = 2000u
};

static uint64_t shared_stub_addr;
static uint64_t worker_link_addr0;
static uint32_t phase2_entry_a, phase2_entry_b, phase2_worker_blk;

static void *worker_main(void *arg)
{
	uint32_t ep, i;
	uint8_t buf[128];
	(void)arg;
	my_tid = 1u;

	/* Phase 0: race lazy CON_CODE_LINKS_ALLOC against main thread */
	sync_two();
	worker_link_addr0 = CTIL_N(host_code_link_at)(0u);
	sync_two();

	/* Phase 1: RSP-style worker unit concurrently compiling & executing blocks across stop-world resets */
	for (ep = 0; ep < EPOCHS; ep++) {
		uint32_t cpu_acc = 0u;
		uint32_t entries[BLOCKS_PER_EPOCH];
		sync_two(); /* epoch open */
		for (i = 0; i < BLOCKS_PER_EPOCH; i++) {
			uint32_t want = 0x20000u + ep * 1000u + i;
			uint32_t len = 16u;
#if HAVE_NATIVE_CODE
			len = emit_ret_block(buf, want);
#else
			memset(buf, (int)(want & 0xFFu), len);
#endif
			CTIL_N(host_rec_lock)();
			entries[i] = CTIL_N(host_code_commit)(buf, len);
			CTIL_N(host_rec_unlock)();
			CHECK(entries[i] != CODE_FULL, "worker commit fit");
			CHECK((entries[i] & 15u) == 0u, "worker commit 16-byte aligned");

			/* Verify per-thread pending state stays isolated from main thread */
			CTIL_N(host_rec_pending_set)(100u + i, 0xBEEF0000ull + i, ep + 10u);
			CHECK(CTIL_N(host_rec_pending_cell)() == 100u + i, "worker pending cell");
			CHECK(CTIL_N(host_rec_pending_pc)() == 0xBEEF0000ull + i, "worker pending pc");
			CHECK(CTIL_N(host_rec_pending_gen)() == ep + 10u, "worker pending gen");

#if HAVE_NATIVE_CODE
			{
				uint32_t got = (i & 1u) ? CTIL_N(host_code_run_rsp)(entries[i], &cpu_acc)
							: CTIL_N(host_code_run_vu)(entries[i], &cpu_acc);
				CHECK(got == want, "worker block returned exact epoch value");
			}
#endif
			CTIL_N(host_rec_count_add)(1u, 3u);
			CTIL_N(host_rec_count_add)(6u, 1u);
		}
		/* Re-run an earlier block from this epoch and verify the shared stub survives every reset */
#if HAVE_NATIVE_CODE
		{
			uint32_t (*sfn)(void) = (uint32_t (*)(void))(uintptr_t)shared_stub_addr;
			uint32_t want0 = 0x20000u + ep * 1000u;
			CHECK(CTIL_N(host_code_run)(entries[0], &cpu_acc) == want0, "worker re-run epoch block");
			CHECK(sfn() == 0x55AAu, "worker stub survives reset");
		}
#endif
		/* Park for stop-world reset (simulates units-rest) */
		sync_two();
		/* Main performs host_code_unlink + host_code_reset under host_rec_lock here */
		sync_two();
	}

	/* Phase 2: deterministic cross-thread block execution (verifies CON_CODE_ISYNC on both threads),
	 * then become second chained runner (code_runners: 1 -> 2), race link cells, verify TLS chain isolation */
	sync_two();
	{
		uint32_t cpu_acc = 0u;
		uint32_t c;
#if HAVE_NATIVE_CODE
		/* Run main's freshly committed phase2_entry_a before committing anything -> must trigger CON_CODE_ISYNC */
		{
			uint32_t before = __atomic_load_n(&isync_hits[1], __ATOMIC_RELAXED);
			CHECK(CTIL_N(host_code_run)(phase2_entry_a, &cpu_acc) == 0xAAAAu, "worker runs main's block");
			CHECK(__atomic_load_n(&isync_hits[1], __ATOMIC_RELAXED) == before + 1u,
			      "worker CON_CODE_ISYNC fired on cross-thread block");
		}
		{
			uint32_t wlen = emit_ret_block(buf, 0xCCCCu);
			CTIL_N(host_rec_lock)();
			phase2_worker_blk = CTIL_N(host_code_commit)(buf, wlen);
			CTIL_N(host_rec_unlock)();
			CHECK(phase2_worker_blk != CODE_FULL, "worker phase2 cross-thread block");
		}
		{
			uint32_t blk_len = emit_chain_block(buf, 0x7777u, 11u, 22u, CTIL_N(host_code_link_at)(200u));
			uint32_t blk;
			CTIL_N(host_rec_lock)();
			blk = CTIL_N(host_code_commit)(buf, blk_len);
			CTIL_N(host_rec_unlock)();
			CHECK(blk != CODE_FULL, "worker phase2 chain block");
			cpu_acc = 0u;
			CHECK(CTIL_N(host_code_run_chain)(blk, &cpu_acc, 55u) == 0x7777u, "worker chain miss");
			CHECK(cpu_acc == 55u, "worker chain left applied");
			CHECK(CTIL_N(host_code_last_cell)() == 200u, "worker chain last_cell");
			CHECK(CTIL_N(host_code_chain_native)() == 11u, "worker chain native");
			CHECK(CTIL_N(host_code_chain_probed)() == 22u, "worker chain probed");
		}
#endif
		sync_two(); /* both threads have now incremented code_runners to 2 */
		for (c = 0; c < LINK_RACE_CELLS; c++)
			CTIL_N(host_code_link)(c, phase2_entry_b, 0xB0000000ull + c, 200u + c);
		sync_two();
	}

	/* Phase 3: add known counters and leave cleanly before thread exit */
	for (i = 0; i < COUNT_ITERS; i++)
		CTIL_N(host_rec_count_add)(2u, 5u);
	con_counts_leave();
	return NULL;
}

int main(void)
{
	static uint8_t fake_mem[4096];
	pthread_t worker;
	uint8_t buf[128];
	uint32_t ep, i;
	uint64_t main_link_addr0;

	my_tid = 0u;
	CTIL_N(mem) = fake_mem;

	{
		int prot = PROT_READ | PROT_WRITE;
		int flags = MAP_PRIVATE | MAP_ANON;
#if HAVE_NATIVE_CODE
		prot |= PROT_EXEC;
#if defined(__APPLE__) && defined(MAP_JIT)
		flags |= MAP_JIT;
#endif
#endif
		code_region = (uint8_t *)mmap(NULL, CON_CODE_BYTES + CON_CODE_STUB_BYTES, prot, flags, -1, 0);
		CHECK(code_region != MAP_FAILED, "mmap code region");
	}

	/* Commit one stub before spawning worker (must survive all resets) */
	{
		uint32_t slen = 8u;
#if HAVE_NATIVE_CODE
		slen = emit_stub_ret(buf, 0x55AAu);
#else
		memset(buf, 0x55, slen);
#endif
		CTIL_N(host_rec_lock)();
		shared_stub_addr = CTIL_N(host_code_stub)(buf, slen);
		CTIL_N(host_rec_unlock)();
		CHECK(shared_stub_addr >= (uint64_t)(uintptr_t)(code_region + CON_CODE_BYTES), "stub placed after blocks");
	}

	CHECK(pthread_create(&worker, NULL, worker_main, NULL) == 0, "pthread_create worker");

	/* Phase 0: race lazy CON_CODE_LINKS_ALLOC against worker */
	sync_two();
	main_link_addr0 = CTIL_N(host_code_link_at)(0u);
	sync_two();
	CHECK(main_link_addr0 == worker_link_addr0, "both threads share the same lazily allocated link table");
	CHECK(__atomic_load_n(&links_alloc_calls, __ATOMIC_RELAXED) == 1u, "link table allocated exactly once");

	/* Phase 1: VR4300-style chained main unit + stop-world resets across EPOCHS */
	for (ep = 0; ep < EPOCHS; ep++) {
		uint32_t cpu_acc = 0u;
		uint32_t entries[BLOCKS_PER_EPOCH];
		uint32_t tgt_entry = 0u, tgt2_entry = 0u;
		uint64_t cell0 = CTIL_N(host_code_link_at)(0u);
		sync_two(); /* epoch open */

		/* Commit two link targets first */
		{
			uint32_t l1 = 16u, l2 = 16u;
			uint32_t v1 = 0x10000u + ep * 1000u + 901u;
			uint32_t v2 = 0x10000u + ep * 1000u + 902u;
#if HAVE_NATIVE_CODE
			l1 = emit_ret_block(buf, v1);
#else
			memset(buf, 0x11, l1);
#endif
			CTIL_N(host_rec_lock)();
			tgt_entry = CTIL_N(host_code_commit)(buf, l1);
			CTIL_N(host_rec_unlock)();
			CHECK(tgt_entry != CODE_FULL, "main target1 commit");
#if HAVE_NATIVE_CODE
			l2 = emit_ret_block(buf, v2);
#else
			memset(buf, 0x22, l2);
#endif
			CTIL_N(host_rec_lock)();
			tgt2_entry = CTIL_N(host_code_commit)(buf, l2);
			CTIL_N(host_rec_unlock)();
			CHECK(tgt2_entry != CODE_FULL, "main target2 commit");
		}

		for (i = 0; i < BLOCKS_PER_EPOCH; i++) {
			uint32_t want = 0x10000u + ep * 1000u + i;
			uint32_t len = 16u;
#if HAVE_NATIVE_CODE
			len = emit_chain_block(buf, want, 3u + i, 7u + i, cell0);
#else
			memset(buf, (int)(want & 0xFFu), len);
#endif
			CTIL_N(host_rec_lock)();
			entries[i] = CTIL_N(host_code_commit)(buf, len);
			CTIL_N(host_rec_unlock)();
			CHECK(entries[i] != CODE_FULL, "main commit fit");
			CHECK((entries[i] & 15u) == 0u, "main commit 16-byte aligned");

			CTIL_N(host_rec_pending_set)(i, 0xCAFE0000ull + i, ep);
			CHECK(CTIL_N(host_rec_pending_cell)() == i, "main pending cell");
			CHECK(CTIL_N(host_rec_pending_pc)() == 0xCAFE0000ull + i, "main pending pc");
			CHECK(CTIL_N(host_rec_pending_gen)() == ep, "main pending gen");

#if HAVE_NATIVE_CODE
			if (i == 0u) {
				/* Cell 0 starts empty -> miss, then fill target1 -> chain jump, then refill target2
				 * (allowed while code_runners == 1), then empty via host_code_unlink! */
				CHECK(CTIL_N(host_code_run_chain)(entries[0], &cpu_acc, 10u) == want, "main chain miss");
				CHECK(CTIL_N(host_code_last_cell)() == 0u, "main last_cell == 0");
				CHECK(CTIL_N(host_code_chain_native)() == 3u, "main chain native");
				CHECK(CTIL_N(host_code_chain_probed)() == 7u, "main chain probed");

				CTIL_N(host_code_link)(0u, tgt_entry, 0x40000000ull + ep * 0x100u, 4u);
				CHECK(CTIL_N(host_code_run_chain)(entries[0], &cpu_acc, 10u) == 0x10000u + ep * 1000u + 901u,
				      "main chained jump to target1");

				/* Single chained runner (code_runners == 1): refill cell 0 to target2 */
				CTIL_N(host_code_link)(0u, tgt2_entry, 0x40000000ull + ep * 0x100u + 4u, 5u);
				CHECK(CTIL_N(host_code_run_chain)(entries[0], &cpu_acc, 10u) == 0x10000u + ep * 1000u + 902u,
				      "main single-runner cell refill to target2");

				/* Unlink range containing cell 0 -> must empty it */
				CHECK(CTIL_N(host_code_unlink)(0x40000000ull, 0x40010000ull, 16u) == 1u, "unlink emptied cell 0");
				CHECK(CTIL_N(host_code_run_chain)(entries[0], &cpu_acc, 10u) == want, "unlinked cell misses again");
			} else {
				CHECK(CTIL_N(host_code_run_chain)(entries[i], &cpu_acc, 5u) == want, "main block exact value");
			}
#endif
			CTIL_N(host_rec_count_add)(0u, 2u);
			CTIL_N(host_rec_count_add)(1u, 1u);
		}

		/* Wait for worker to park (stop-world), verify profiler block directory sorted, then reset! */
		sync_two();
		CTIL_N(host_rec_lock)();
		{
			uint32_t bn = __atomic_load_n(&con_prof_blocks_n, __ATOMIC_ACQUIRE);
			uint32_t b;
			CHECK(bn == 2u * BLOCKS_PER_EPOCH + 2u, "prof block count exact");
			for (b = 1u; b < bn; b++) {
				CHECK(con_prof_blocks[b].at >= con_prof_blocks[b - 1u].at + con_prof_blocks[b - 1u].len,
				      "prof blocks strictly non-overlapping and sorted");
			}
		}
		CTIL_N(host_code_unlink)(0u, UINT64_MAX, CON_CODE_LINKS);
		CTIL_N(host_code_reset)();
		CHECK(CTIL_N(host_code_used)() == 0u, "used reset to 0");
		CHECK(CTIL_N(host_code_resets)() == ep + 1u, "resets incremented");
		CHECK(__atomic_load_n(&con_prof_blocks_n, __ATOMIC_ACQUIRE) == 0u, "prof blocks cleared on reset");
		CHECK(code_seen_epoch != __atomic_load_n(&code_epoch, __ATOMIC_RELAXED),
		      "host_code_reset leaves caller pending isync");
		CTIL_N(host_rec_unlock)();
#if HAVE_NATIVE_CODE
		if (ep == 0u) {
			uint32_t before = __atomic_load_n(&isync_hits[0], __ATOMIC_RELAXED);
			CHECK(CTIL_N(host_code_run)(CON_CODE_BYTES, &cpu_acc) == 0x55AAu,
			      "stub via host_code_run after reset");
			CHECK(__atomic_load_n(&isync_hits[0], __ATOMIC_RELAXED) == before + 1u,
			      "host_code_reset did not skip caller CON_CODE_ISYNC");
		}
#endif
		sync_two();
	}

	/* Phase 2: prepare two targets, let worker enter host_code_run_chain (code_runners == 2), race link cells */
	{
		uint32_t c;
		uint32_t len = 16u;
#if HAVE_NATIVE_CODE
		len = emit_ret_block(buf, 0xAAAAu);
#else
		memset(buf, 0xAA, len);
#endif
		CTIL_N(host_rec_lock)();
		phase2_entry_a = CTIL_N(host_code_commit)(buf, len);
#if HAVE_NATIVE_CODE
		len = emit_ret_block(buf, 0xBBBBu);
#else
		memset(buf, 0xBB, len);
#endif
		phase2_entry_b = CTIL_N(host_code_commit)(buf, len);
		CTIL_N(host_rec_unlock)();
		CHECK(phase2_entry_a != CODE_FULL && phase2_entry_b != CODE_FULL, "phase2 targets committed");

		sync_two(); /* worker runs phase2_entry_a, commits phase2_worker_blk & runs its chained block -> code_runners == 2 */
		sync_two(); /* main now deterministically runs worker's block -> triggers main CON_CODE_ISYNC, then races links */
#if HAVE_NATIVE_CODE
		{
			uint32_t cpu_acc = 0u;
			uint32_t before = __atomic_load_n(&isync_hits[0], __ATOMIC_RELAXED);
			CHECK(CTIL_N(host_code_run)(phase2_worker_blk, &cpu_acc) == 0xCCCCu, "main runs worker's block");
			CHECK(__atomic_load_n(&isync_hits[0], __ATOMIC_RELAXED) == before + 1u,
			      "main CON_CODE_ISYNC fired on cross-thread block");
		}
		CHECK(__atomic_load_n(&code_runners, __ATOMIC_ACQUIRE) == 2u, "code_runners == 2");
#endif
		for (c = 0; c < LINK_RACE_CELLS; c++)
			CTIL_N(host_code_link)(c, phase2_entry_a, 0xA0000000ull + c, 100u + c);
		sync_two();

		/* Verify every cell holds a coherent, non-torn tuple and refuses further overwrites while taken */
		{
			struct code_link *t = con_links_now();
			uint64_t ea = (uint64_t)(uintptr_t)(code_region + phase2_entry_a);
			uint64_t eb = (uint64_t)(uintptr_t)(code_region + phase2_entry_b);
			for (c = 0; c < LINK_RACE_CELLS; c++) {
				uint64_t got_e = __atomic_load_n(&t[c].entry, __ATOMIC_ACQUIRE);
				uint64_t got_pc = __atomic_load_n(&t[c].pc, __ATOMIC_RELAXED);
				uint32_t got_len = __atomic_load_n(&t[c].len, __ATOMIC_RELAXED);
				CHECK(__atomic_load_n(&t[c].taken, __ATOMIC_RELAXED) == 1u, "raced cell marked taken");
				if (got_e == ea) {
					CHECK(got_pc == 0xA0000000ull + c && got_len == 100u + c,
					      "raced cell A tuple coherent");
				} else if (got_e == eb) {
					CHECK(got_pc == 0xB0000000ull + c && got_len == 200u + c,
					      "raced cell B tuple coherent");
				} else {
					CHECK(0, "raced cell entry matched neither A nor B");
				}
#if HAVE_NATIVE_CODE
				/* Attempt overwrite while code_runners > 1: must be ignored! */
				CTIL_N(host_code_link)(c, phase2_entry_a, 0xDEADBEEFull, 999u);
				CHECK(__atomic_load_n(&t[c].entry, __ATOMIC_ACQUIRE) == got_e &&
				      __atomic_load_n(&t[c].pc, __ATOMIC_RELAXED) == got_pc &&
				      __atomic_load_n(&t[c].len, __ATOMIC_RELAXED) == got_len,
				      "multi-runner cell kept original target until emptied");
#endif
				/* Emptying with CODE_FULL must clear entry and taken */
				CTIL_N(host_code_link)(c, CODE_FULL, 0u, 0u);
				CHECK(__atomic_load_n(&t[c].entry, __ATOMIC_ACQUIRE) == 0u &&
				      __atomic_load_n(&t[c].taken, __ATOMIC_ACQUIRE) == 0u, "emptied cell cleared");
			}
		}
	}

	/* Phase 3: main counters + join worker + verify exact folded sums (no UAF on exited worker TLS) */
	for (i = 0; i < COUNT_ITERS; i++)
		CTIL_N(host_rec_count_add)(2u, 7u);
	CHECK(pthread_join(worker, NULL) == 0, "pthread_join worker");

	CHECK(CTIL_N(host_rec_count)(0u) == (uint64_t)EPOCHS * BLOCKS_PER_EPOCH * 2u, "count[0] exact");
	CHECK(CTIL_N(host_rec_count)(1u) == (uint64_t)EPOCHS * BLOCKS_PER_EPOCH * 4u, "count[1] exact");
	CHECK(CTIL_N(host_rec_count)(2u) == (uint64_t)COUNT_ITERS * 12u, "count[2] exact after worker exit");
	CHECK(CTIL_N(host_rec_count)(6u) == (uint64_t)EPOCHS * BLOCKS_PER_EPOCH, "count[6] exact after worker exit");
#if HAVE_NATIVE_CODE
	CHECK(__atomic_load_n(&isync_hits[0], __ATOMIC_RELAXED) > 0u, "main thread observed cross-thread CON_CODE_ISYNC");
	CHECK(__atomic_load_n(&isync_hits[1], __ATOMIC_RELAXED) > 0u, "worker thread observed cross-thread CON_CODE_ISYNC");
#endif
	con_counts_leave();
	free(links);
	munmap(code_region, CON_CODE_BYTES + CON_CODE_STUB_BYTES);

	printf("concode_mt: PASS (epochs=%u, resets=%u, lock_waits=%u, isync=%u/%u)\n",
	       EPOCHS, CTIL_N(host_code_resets)(),
	       __atomic_load_n(&rec_lock_waits, __ATOMIC_RELAXED),
	       __atomic_load_n(&isync_hits[0], __ATOMIC_RELAXED),
	       __atomic_load_n(&isync_hits[1], __ATOMIC_RELAXED));
	return 0;
}
