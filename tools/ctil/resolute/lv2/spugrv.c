/* spugrv.c - LV2 multi-SPU compute group runner for derived core:grv kernels (src/os/lv2/swspu.lisp).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Manages a persistent LV2 SPU thread group (up to 6 SPUs, gracefully stepping down if GameOS or plugins
 * reserve SPUs) running the build-time derived resident DMA runtime (*GSPU-RT-CODE*, src/rec/grvspugen.lisp).
 * All DMA buffers (resident image, per-SPU 128-byte job/mark slots, and the 1 MiB compiled kernel arena) are
 * allocated dynamically via lv2_alloc (64 KiB pages, 128-byte aligned), adding zero static ELF .bss bloat.
 */
#include "lv2.h"
#include "lv2core.h"

#ifdef CTIL_LV2_SPU_GRV

#include <string.h>

#define SPU_GRV_MAX_SPUS  6u
#define SPU_GRV_MAX_PIPES 512u
#define SPU_GRV_ARENA_BYTES (1024u * 1024u) /* 1 MiB dynamically allocated SPU kernel arena */
#define SPU_GRV_MIN_TIMEOUT_MS 500u         /* floor for per-dispatch SPU wait timeout */
#define SPU_GRV_MAX_TIMEOUT_MS 2000u        /* ceiling for adaptive per-dispatch SPU wait timeout */
#define SPU_GRV_PROGRESS_SEC   5u           /* wall-clock interval for SPU dispatch progress lines */

struct spu_grv_segment {
	uint32_t type, ls, size, pad;
	uint32_t addr, pad2;
};

struct spu_grv_image {
	uint32_t type, entry, segs;
	int32_t nsegs;
};

struct spu_grv_group_attr {
	uint32_t nsize, name, type, option;
};

struct spu_grv_thread_attr {
	uint32_t name, nsize, option;
};

/* Per-SPU 256-byte slot: first 128 bytes = job request (SPU reads via mfc-getllar),
 * second 128 bytes = completion mark (SPU writes word 0 via fenced mfc-put). */
struct spu_grv_slot {
	volatile uint32_t job[32];
	volatile uint32_t mark[32];
};

struct spu_grv_pipe {
	uint32_t ea;
	uint32_t bytes;
	uint32_t gen;
};

static uint32_t spu_grv_n;
static uint32_t spu_grv_group;
static uint32_t spu_grv_threads[SPU_GRV_MAX_SPUS];
static uint32_t spu_grv_seq;
static uint32_t spu_grv_gen;
static uint64_t spu_grv_dispatches;
static uint64_t spu_grv_ticks;
static uint64_t spu_grv_max_ticks;
static uint64_t spu_grv_last_log;

static uint8_t *spu_grv_rt_buf;
static struct spu_grv_slot *spu_grv_slots;
static uint8_t *spu_grv_arena;
static uint32_t spu_grv_arena_pos;
static struct spu_grv_pipe spu_grv_pipes[SPU_GRV_MAX_PIPES + 1];

static struct spu_grv_segment spu_grv_seg;
static struct spu_grv_image spu_grv_img;
static struct spu_grv_group_attr spu_grv_gattr;
static struct spu_grv_thread_attr spu_grv_tattr;
static uint64_t spu_grv_args[SPU_GRV_MAX_SPUS][4];
static const char spu_grv_name[8] = "grvspu";

static void spu_grv_put_u32(uint32_t v)
{
	char b[12];
	int i = 11;
	b[i] = 0;
	do
		b[--i] = (char)('0' + (v % 10u));
	while (v /= 10u);
	lv2_puts(b + i);
}

int32_t CTIL_N(host_spu_grv_open)(uint32_t *rt_code, uint32_t rt_words, uint32_t rt_at, uint32_t max_spus)
{
	int64_t err = 0;
	uint32_t rt_bytes = ((rt_words * 4u) + 15u) & ~15u;
	uint32_t want, n, i;

	if (spu_grv_n > 0)
		return (int32_t)spu_grv_n;
	if (!rt_code || rt_words == 0 || rt_bytes > 0x1F00u)
		return 0;

	/* Lazily allocate 64 KiB-aligned DMA buffers once (never freed on LV2). */
	if (!spu_grv_rt_buf) {
		uint8_t *ctrl = (uint8_t *)lv2_alloc(65536u, &err);
		if (!ctrl)
			return 0;
		spu_grv_rt_buf = ctrl;                                     /* +0x0000: resident image (<= 8 KiB) */
		spu_grv_slots = (struct spu_grv_slot *)(ctrl + 0x4000u);   /* +0x4000: 6 x 256B job+mark slots */
	}
	if (!spu_grv_arena) {
		spu_grv_arena = (uint8_t *)lv2_alloc(SPU_GRV_ARENA_BYTES, &err);
		if (!spu_grv_arena)
			return 0;
	}

	memset(spu_grv_slots, 0, sizeof(struct spu_grv_slot) * SPU_GRV_MAX_SPUS);
	memset(spu_grv_pipes, 0, sizeof(spu_grv_pipes));
	spu_grv_arena_pos = 0;
	spu_grv_seq = 0;
	spu_grv_gen = 0;
	spu_grv_dispatches = 0;
	spu_grv_ticks = 0;
	spu_grv_max_ticks = 0;
	spu_grv_last_log = lv2_ticks();
	memcpy(spu_grv_rt_buf, rt_code, rt_words * 4u);

	spu_grv_seg.type = 1u; /* SYS_SPU_SEGMENT_TYPE_COPY */
	spu_grv_seg.ls = rt_at;
	spu_grv_seg.size = rt_bytes;
	spu_grv_seg.pad = 0;
	spu_grv_seg.addr = lv2_ptr(spu_grv_rt_buf);
	spu_grv_seg.pad2 = 0;

	spu_grv_img.type = 0;
	spu_grv_img.entry = rt_at;
	spu_grv_img.segs = lv2_ptr(&spu_grv_seg);
	spu_grv_img.nsegs = 1;

	spu_grv_gattr.nsize = 7u;
	spu_grv_gattr.name = lv2_ptr(spu_grv_name);
	spu_grv_gattr.type = 0;
	spu_grv_gattr.option = 0;

	spu_grv_tattr.name = lv2_ptr(spu_grv_name);
	spu_grv_tattr.nsize = 7u;
	spu_grv_tattr.option = 0;

	want = max_spus;
	if (want == 0 || want > SPU_GRV_MAX_SPUS)
		want = SPU_GRV_MAX_SPUS;

	/* Initialize LV2 SPU threads (step down gracefully if fewer SPUs are available). */
	for (n = want; n >= 1u; n--) {
		int64_t r = LV2_SC(sys_spu_initialize, n, 0);
		if (r == 0 || (uint32_t)r == LV2_EBUSY)
			break;
	}
	if (n == 0)
		return 0;

	__asm__ __volatile__("sync" : : : "memory");

	for (; n >= 1u; n--) {
		uint32_t grp = 0;
		int64_t r = LV2_SC(sys_spu_thread_group_create, lv2_ptr(&grp), n, 100u, lv2_ptr(&spu_grv_gattr));
		if (r != 0)
			continue;
		lv2_spu_group_set(grp);
		for (i = 0; i < n; i++) {
			spu_grv_args[i][0] = (uint64_t)lv2_ptr(&spu_grv_slots[i]);
			spu_grv_args[i][1] = (uint64_t)i;
			spu_grv_args[i][2] = 0;
			spu_grv_args[i][3] = 0;
			r = LV2_SC(sys_spu_thread_initialize, lv2_ptr(&spu_grv_threads[i]), grp, i,
				   lv2_ptr(&spu_grv_img), lv2_ptr(&spu_grv_tattr), lv2_ptr(spu_grv_args[i]));
			if (r != 0)
				break;
		}
		if (i == n && LV2_SC(sys_spu_thread_group_start, grp) == 0) {
			spu_grv_group = grp;
			spu_grv_n = n;
			lv2_puts(CTIL_NAME ": Cell SPU grv compute: ");
			spu_grv_put_u32(n);
			lv2_puts(" SPU(s) ready\n");
			return (int32_t)n;
		}
		LV2_SC(sys_spu_thread_group_destroy, grp);
		lv2_spu_group_set(0);
	}
	return 0;
}

void CTIL_N(host_spu_grv_close)(void)
{
	uint32_t i, grp = spu_grv_group, n = spu_grv_n;
	int32_t cause = 0, status = 0;
	int64_t r;

	if (n == 0 || grp == 0)
		return;
	spu_grv_n = 0;
	spu_grv_group = 0;

	/* Ask all SPU threads to leave cleanly (cmd = 2). */
	spu_grv_seq++;
	if (spu_grv_seq == 0)
		spu_grv_seq = 1u;
	for (i = 0; i < n; i++)
		spu_grv_slots[i].job[1] = 2u;
	__asm__ __volatile__("sync" : : : "memory");
	for (i = 0; i < n; i++)
		spu_grv_slots[i].job[0] = spu_grv_seq;
	__asm__ __volatile__("sync" : : : "memory");

	for (uint32_t tries = 0; tries < 50u; tries++) {
		uint32_t done = 1u;
		for (i = 0; i < n; i++)
			if (spu_grv_slots[i].mark[0] != spu_grv_seq)
				done = 0;
		if (done)
			break;
		LV2_SC(sys_timer_usleep, 1000u);
	}

	r = LV2_SC(sys_spu_thread_group_terminate, grp, 0);
	if (r == 0 || (uint32_t)r == LV2_ESTAT)
		LV2_SC(sys_spu_thread_group_join, grp, lv2_ptr(&cause), lv2_ptr(&status));
	__asm__ __volatile__("sync" : : : "memory");
	LV2_SC(sys_spu_thread_group_destroy, grp);
	lv2_spu_group_set(0);
	if (spu_grv_dispatches > 0 && lv2_tick_hz > 0) {
		uint64_t ms = (spu_grv_ticks * 1000ull) / lv2_tick_hz;
		lv2_puts(CTIL_NAME ": Cell SPU grv compute: ");
		spu_grv_put_u32((uint32_t)spu_grv_dispatches);
		lv2_puts(" dispatches, ");
		spu_grv_put_u32((uint32_t)ms);
		lv2_puts(" ms total\n");
	}
}

uint32_t CTIL_N(host_spu_grv_store_pipe)(uint32_t handle, uint32_t *code, uint32_t words)
{
	uint32_t bytes;
	uint8_t *dst;

	if (spu_grv_n == 0 || !spu_grv_arena || handle == 0 || handle > SPU_GRV_MAX_PIPES ||
	    !code || words == 0 || words > 16384u)
		return 0;
	bytes = ((words * 4u) + 15u) & ~15u;
	if (spu_grv_arena_pos + bytes > SPU_GRV_ARENA_BYTES)
		return 0;
	dst = spu_grv_arena + spu_grv_arena_pos;
	spu_grv_arena_pos += bytes;
	memcpy(dst, code, words * 4u);
	__asm__ __volatile__("sync" : : : "memory");
	spu_grv_gen++;
	if (spu_grv_gen == 0)
		spu_grv_gen = 1u;
	spu_grv_pipes[handle].ea = lv2_ptr(dst);
	spu_grv_pipes[handle].bytes = bytes;
	spu_grv_pipes[handle].gen = spu_grv_gen;
	return 1u;
}

uint32_t CTIL_N(host_spu_grv_dispatch)(uint32_t *b0, uint32_t *b2, uint32_t *b3, uint32_t *meta)
{
	uint32_t handle, multi, w, h, gxn, strips;
	uint32_t b0_bytes, b2_off, b2_bytes, b3_bytes;
	uint32_t b0_ea, b2_ea, b3_ea;
	uint32_t use_n, i, seq, spins;
	uint64_t t0, t1, dt, min_lim, max_lim, lim;
	const struct spu_grv_pipe *p;

	if (spu_grv_n == 0 || !b0 || !b2 || !b3 || !meta)
		return 0;
	handle = meta[0];
	if (handle == 0 || handle > SPU_GRV_MAX_PIPES)
		return 0;
	p = &spu_grv_pipes[handle];
	if (p->bytes == 0)
		return 0;

	multi = meta[1];
	w = meta[2];
	h = meta[3];
	gxn = meta[4];
	strips = meta[5];
	b0_bytes = meta[6];
	b2_off = meta[7];
	b2_bytes = meta[8];
	b3_bytes = meta[9];

	b0_ea = lv2_ptr(b0);
	b2_ea = lv2_ptr(b2) + b2_off;
	b3_ea = lv2_ptr(b3);
	/* MFC DMA requires 16-byte alignment on all three bindings. */
	if (((b0_ea | b2_ea | b3_ea) & 15u) != 0 || h == 0 || gxn == 0 || strips == 0)
		return 0;

	use_n = (multi && (w & 3u) == 0) ? (h < spu_grv_n ? h : spu_grv_n) : 1u;
	min_lim = (lv2_tick_hz * SPU_GRV_MIN_TIMEOUT_MS) / 1000ull;
	max_lim = (lv2_tick_hz * SPU_GRV_MAX_TIMEOUT_MS) / 1000ull;
	lim = spu_grv_max_ticks * 16ull;
	if (lim < min_lim)
		lim = min_lim;
	if (lim > max_lim)
		lim = max_lim;
	t0 = lv2_ticks();

	spu_grv_seq++;
	if (spu_grv_seq == 0)
		spu_grv_seq = 1u;
	seq = spu_grv_seq;

	for (i = 0; i < use_n; i++) {
		volatile uint32_t *j = spu_grv_slots[i].job;
		uint32_t y0 = (i * h) / use_n;
		uint32_t y1 = ((i + 1u) * h) / use_n;
		uint32_t k;
		j[1] = 1u; /* cmd = dispatch */
		j[2] = p->ea;
		j[3] = p->bytes;
		j[4] = p->gen;
		j[5] = w;
		j[6] = y0;
		j[7] = y1;
		j[8] = gxn;
		j[9] = strips;
		j[10] = b0_ea;
		j[11] = b0_bytes;
		j[12] = b2_ea;
		j[13] = b2_bytes;
		j[14] = b3_ea;
		j[15] = b3_bytes;
		for (k = 0; k < 8u; k++)
			j[16u + k] = meta[10u + k];
	}
	/* Publish buffer data and job descriptors before waking SPUs with seq. */
	__asm__ __volatile__("sync" : : : "memory");
	for (i = 0; i < use_n; i++)
		spu_grv_slots[i].job[0] = seq;
	__asm__ __volatile__("sync" : : : "memory");

	/* Wait for every active SPU's completion mark with a bounded timeout.
	 * Never call lv2_heartbeat() while stalled so the watchdog remains truthful. */
	spins = 0;
	for (;;) {
		uint32_t stuck = use_n;
		for (i = 0; i < use_n; i++) {
			if (spu_grv_slots[i].mark[0] != seq) {
				stuck = i;
				break;
			}
		}
		if (stuck == use_n)
			break;
		if (lv2_stop)
			return 0;
		spins++;
		if (spins > 1024u) {
			t1 = lv2_ticks();
			dt = t1 - t0;
			if ((lim > 0 && dt >= lim) || (lim == 0 && spins > 100000u)) {
				uint32_t ms = lv2_tick_hz > 0 ? (uint32_t)((dt * 1000ull) / lv2_tick_hz) : 0u;
				uint32_t lim_ms = lv2_tick_hz > 0 ? (uint32_t)((lim * 1000ull) / lv2_tick_hz) : 0u;
				lv2_puts(CTIL_NAME ": Cell SPU grv timeout: spu ");
				spu_grv_put_u32(stuck);
				lv2_puts(" pipe ");
				spu_grv_put_u32(handle);
				lv2_puts(" (");
				spu_grv_put_u32(w);
				lv2_puts("x");
				spu_grv_put_u32(h);
				lv2_puts(", ");
				spu_grv_put_u32(ms);
				lv2_puts(" ms, limit ");
				spu_grv_put_u32(lim_ms);
				lv2_puts(" ms); closing SPU group for PPU fallback\n");
				CTIL_N(host_spu_grv_close)();
				return 0;
			}
			LV2_SC(sys_timer_usleep, 100u);
		}
	}
	__asm__ __volatile__("sync" : : : "memory");
	t1 = lv2_ticks();
	dt = t1 - t0;
	spu_grv_dispatches++;
	spu_grv_ticks += dt;
	if (dt > spu_grv_max_ticks)
		spu_grv_max_ticks = dt;
	if (lv2_tick_hz > 0 && (t1 - spu_grv_last_log) >= lv2_tick_hz * SPU_GRV_PROGRESS_SEC) {
		uint32_t total_ms = (uint32_t)((spu_grv_ticks * 1000ull) / lv2_tick_hz);
		uint32_t max_ms = (uint32_t)((spu_grv_max_ticks * 1000ull) / lv2_tick_hz);
		spu_grv_last_log = t1;
		lv2_puts(CTIL_NAME ": Cell SPU grv progress: ");
		spu_grv_put_u32((uint32_t)spu_grv_dispatches);
		lv2_puts(" dispatches, ");
		spu_grv_put_u32(total_ms);
		lv2_puts(" ms SPU (max ");
		spu_grv_put_u32(max_ms);
		lv2_puts(" ms)\n");
	}
	lv2_heartbeat();
	return 1u;
}

#endif
