/* rsxio.c - lv2rsx_host_io non-overlap, lv2rsx_host_submit RW semaphore/ref fence, flip_gen, and timeout dump (#4676); and
 * the ring of commands: lists given while the RSX stands still, until there is no room, are all run, none written over.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include "check.h"
#include "../../tools/ctil/resolute/window/lv2rsx.c"

/* a label that the processor opens, and labels that the lists write */
enum { GATE = 0x80, OPEN = 0x0BE9, MARKS = 0x200, MARK_BYTES = 16, MAX_MARKS = 64, BIG = LIST_WORDS / 8 & ~1 };

/* a list of BIG words that writes VALUE into mark K, at its end */
static int32_t give_mark(uint32_t k, uint32_t value)
{
	static uint32_t list[BIG];
	const uint32_t mark[] = { COMMAND(SET_LABELS), LABELS, COMMAND(LABEL_OFFSET), MARKS + k * MARK_BYTES, COMMAND(LABEL_WRITE), value };
	enum { MARK_WORDS = sizeof mark / sizeof mark[0] };
	uint32_t i;
	for (i = 0; i < BIG - MARK_WORDS; i += 2) {
		list[i] = COMMAND(0x0100); /* NV4097_NO_OPERATION */
		list[i + 1] = 0;
	}
	PUT((volatile uint32_t *)list + i, mark);
	return lv2rsx_host_submit(list, BIG);
}

static uint32_t mark(uint32_t k) { return word(reports_base + MARKS + k * MARK_BYTES); }

static void ring(void)
{
	static const uint32_t gate[] = { COMMAND(SET_LABELS), LABELS, COMMAND(LABEL_OFFSET), GATE, COMMAND(LABEL_ACQUIRE), OPEN };
	uint32_t n, k, last, at;
	int32_t rc;
	for (k = 0; k < MAX_MARKS; k++)
		set_word(reports_base + MARKS + k * MARK_BYTES, 0);
	/* behind a list that stands at the gate, as many as the ring takes; the one that it does not take is refused after a
	 * second, and not a word of it is written */
	set_word(reports_base + GATE, 0);
	rc = lv2rsx_host_submit(gate, sizeof gate / sizeof gate[0]);
	CHECK(rc == 0, rc);
	CHECK(!lv2rsx_host_done(lv2rsx_host_fence()), lv2rsx_host_fence());
	for (n = 0; n < MAX_MARKS && (rc = give_mark(n, 0x1000u + n)) == 0; n++)
		;
	CHECK(rc == -2, rc);
	CHECK(n >= 2 * LIST_WORDS / BIG - 2, n);
	last = lv2rsx_host_fence();
	rc = lv2rsx_host_submit(gate, sizeof gate / sizeof gate[0]);
	CHECK(rc == -2, rc);
	CHECK(mark(0) == 0, mark(0));
	set_word(reports_base + GATE, OPEN);
	CHECK(until(lv2rsx_host_done, last) == 0, word(reports_base + HOST_LABEL_OFF));
	CHECK(until(all_done, 0) == 0, word(control + 4));
	for (k = 0; k < n; k++)
		CHECK(mark(k) == 0x1000u + k, mark(k));
	/* then it takes lists again, some times around, with the RSX at work behind the processor */
	for (k = 0; k < 4 * n; k++) {
		at = head;
		rc = give_mark(k % n, 0x2000u + k);
		CHECK(rc == 0, rc);
		CHECK(head == at + (BIG + 10u) * 4u || head == COMMANDS + (BIG + 10u) * 4u, head);
	}
	rc = lv2rsx_host_wait(lv2rsx_host_fence());
	CHECK(rc == 0, rc);
	for (k = 0; k < n; k++)
		CHECK(mark(k) == 0x2000u + 3 * n + k, mark(k));
	/* an older fence is done with a later one, across the number's wrap too, which has no 0 */
	CHECK(lv2rsx_host_done(last), last);
	rc = lv2rsx_host_idle();
	CHECK(rc == 0, rc);
	host_fence = 0xFFFFFFFEu;
	for (k = 0; k < 3; k++) {
		rc = give_mark(k, k);
		CHECK(rc == 0, rc);
	}
	CHECK(lv2rsx_host_fence() == 2, lv2rsx_host_fence());
	rc = lv2rsx_host_wait(lv2rsx_host_fence());
	CHECK(rc == 0, rc);
	CHECK(lv2rsx_host_done(0xFFFFFFFFu), word(reports_base + HOST_LABEL_OFF));
	CHECK(!lv2rsx_host_done(3), word(reports_base + HOST_LABEL_OFF));
}

static int ranges_overlap(uint32_t a, uint32_t an, uint32_t b, uint32_t bn)
{
	return (uint64_t)a < (uint64_t)b + bn && (uint64_t)b < (uint64_t)a + an;
}

void CTIL_N(main)(void)
{
	uint32_t vram_bytes = 0, io_off = 0, io_bytes = 0, io_addr;
	uint32_t io_off2 = 0, io_bytes2 = 0, io_addr2;
	uint32_t pic1, pic2;
	static const uint32_t ok_cmd[] = {
		(1u << 18) | 0x0000u, 0x31337000u, /* NV4097_SET_OBJECT */
		(1u << 18) | 0x0100u, 0u           /* NV4097_NO_OPERATION */
	};
	static const uint32_t stall_cmd[] = {
		(1u << 18) | 0x0060u, 0x66616661u, /* NV406E_SET_CONTEXT_DMA_SEMAPHORE */
		(1u << 18) | 0x0064u, 0x0080u,     /* NV406E_SEMAPHORE_OFFSET (unused slot 8) */
		(1u << 18) | 0x0068u, 0x12345678u  /* NV406E_SEMAPHORE_ACQUIRE (never released) */
	};
	int32_t rc;
	uint32_t local = lv2win_open(&vram_bytes);
	CHECK(local != 0, local);
	CHECK(vram_bytes != 0, vram_bytes);
	io_addr = lv2rsx_host_io(&io_off, &io_bytes);
	CHECK(io_addr != 0, io_addr);
	CHECK(io_bytes >= 0x200000u, io_bytes);
	/* First picture asked after lv2rsx_host_io (1 MiB) must not overlap the RSX host IO arena. */
	pic1 = lv2win_picture(0x100000u);
	CHECK(pic1 != 0, pic1);
	CHECK(!ranges_overlap(io_addr, io_bytes, pic1, 0x100000u), pic1);
	/* A grown picture (2 MiB) must not overlap the RSX host IO arena or pic1 either. */
	pic2 = lv2win_picture(0x200000u);
	CHECK(pic2 != 0, pic2);
	CHECK(!ranges_overlap(io_addr, io_bytes, pic2, 0x200000u), pic2);
	CHECK(!ranges_overlap(pic1, 0x100000u, pic2, 0x200000u), pic2);
	/* Repeated lv2rsx_host_io returns the exact same mapped arena. */
	io_addr2 = lv2rsx_host_io(&io_off2, &io_bytes2);
	CHECK(io_addr2 == io_addr, io_addr2);
	CHECK(io_off2 == io_off, io_off2);
	CHECK(io_bytes2 == io_bytes, io_bytes2);
	/* flip_gen starts at 0 before any flip; empty submit is refused. */
	CHECK(lv2rsx_host_flip_gen() == 0, lv2rsx_host_flip_gen());
	rc = lv2rsx_host_submit(ok_cmd, 0);
	CHECK(rc == -1, rc);
	/* A valid NV4097 list completes through the RW semaphore handle (0x66606660) and REF fence. */
	rc = lv2rsx_host_submit(ok_cmd, 4);
	CHECK(rc == 0, rc);
	/* A second one right behind it too. */
	rc = lv2rsx_host_submit(ok_cmd, 4);
	CHECK(rc == 0, rc);
	rc = lv2rsx_host_wait(lv2rsx_host_fence());
	CHECK(rc == 0, rc);
	ring();
	/* A blocked semaphore times out at the wait, logs PUT/GET/REF and FIFO words ending at GET, and latches timeout: what was
	 * done before it is done, and nothing else is, nor taken. */
	rc = lv2rsx_host_submit(stall_cmd, 6);
	CHECK(rc == 0, rc);
	rc = lv2rsx_host_wait(lv2rsx_host_fence());
	CHECK(rc == -2, rc);
	rc = lv2rsx_host_wait(lv2rsx_host_fence() - 1u);
	CHECK(rc == 0, rc);
	rc = lv2rsx_host_submit(ok_cmd, 4);
	CHECK(rc == -2, rc);
	rc = lv2rsx_host_wait(lv2rsx_host_fence());
	CHECK(rc == -2, rc);
	check_end("rsxio");
}
