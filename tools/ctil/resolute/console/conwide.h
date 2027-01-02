/* conwide.h - the guest's wide space (src/core/mem.lisp, HOST-WMEM-*) on a console.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * A console gives a program no range of addresses as large as the space: Horizon's programs have 39 bits of them in all
 * (src/os/horizon), as many as the guest's own space, and LV2's 32. So nothing is reserved. The table of
 * ../common/wmem_soft.h is the space, and a page of 4 KiB gets memory where it is first touched (CTIL_WMEM_DEMAND, unix.h).
 * Every function of the space that a page table can do is done. What it cannot do answers that there is none of it, and the
 * first answer puts a line with the reason in the log: the write watch and the guard, which need a page that faults.
 *
 * Included once, after conhost.h, by a resolute whose kit_valloc may be called while the run goes on.
 */
#ifndef XSPE_RESOLUTE_CONWIDE_H
#define XSPE_RESOLUTE_CONWIDE_H

uint8_t ***CTIL_N(wmem_soft);
size_t CTIL_N(wmem_soft_n);
uint64_t CTIL_N(wmem_mask) = UINT64_MAX; /* before host_wmem_reserve: every access stops the run (wide_check) */
static uint64_t wmem_size; /* 0: not reserved */

/* (the console's lock: a thread that has it may take it again, and a fatal line is said from inside) */
#define SOFT_LOCK() CON_LOCK()
#define SOFT_UNLOCK() CON_UNLOCK()

/* valloc ends the run itself, and says what the system answered */
static void *soft_mem(size_t bytes, const char *what, const char *who)
{
	(void)what, (void)who;
	return CTIL_N(valloc)(bytes);
}

static inline uint8_t *soft_below(uint64_t ea) { return (void)ea, (uint8_t *)NULL; }

#include "../common/wmem_soft.h"

/* the N bytes at EA are in the space, and with PAGES whole pages of it; or the run ends and names them */
static void wide_check(uint64_t ea, uint64_t n, int pages, const char *who)
{
	if (wmem_size && ea < wmem_size && n <= wmem_size - ea && !(pages && ((ea | n) & 4095u)))
		return;
	CTIL_N(host_console_error)(1);
	CTIL_N(host_fresh_line)();
	text_puts(CTIL_NAME ": 0x");
	put_num(n, 16, 1);
	text_puts(" bytes at 0x");
	put_num(ea, 16, 1);
	text_puts(" of a wide space of 0x");
	put_num(wmem_size, 16, 1);
	con_putc('\n');
	con_fatal(!wmem_size ? "the wide space is used before host_wmem_reserve" :
		  pages	     ? "the range is not whole pages of the wide space" :
			       "the range is not in the wide space",
		  who);
}

uint8_t CTIL_N(host_wmem_is_identity)(void) { return 0; }

void CTIL_N(host_wmem_reserve)(uint8_t bits)
{
	if (wmem_size)
		return;
	if (bits < 12 || bits > 48)
		con_fatal("a wide space of fewer than 12 address bits or more than 48", "host_wmem_reserve");
	wmem_size = (uint64_t)1 << bits;
	CTIL_N(wmem_mask) = wmem_size - 1u;
}

/* the page at EA, which the table had not when the access looked (unix.h, wmem_bare) */
uint8_t *CTIL_N(wmem_page)(uint64_t ea)
{
	uint64_t pn = ea >> 12;
	uint8_t *pg;
	SOFT_LOCK();
	wide_check(ea, 1, 0, "an access");
	pg = wmem_soft_slot_fill(wmem_soft_slot_create(wmem_soft_ensure_l1("wmem_page"), pn, "wmem_page"), pn, "wmem_page");
	SOFT_UNLOCK();
	return pg + (ea & 4095u);
}

void CTIL_N(host_wmem_alias)(uint64_t to, uint64_t from, uint64_t size)
{
	if (size == 0)
		return;
	wide_check(to, size, 1, "host_wmem_alias");
	wide_check(from, size, 1, "host_wmem_alias");
	wmem_soft_alias(to, from, size, "host_wmem_alias");
}

void CTIL_N(host_wmem_unalias)(uint64_t to, uint64_t size)
{
	if (size == 0)
		return;
	wide_check(to, size, 1, "host_wmem_unalias");
	wmem_soft_unalias(to, size);
}

void CTIL_N(host_wmem_zero)(uint64_t to, uint64_t size)
{
	if (size == 0)
		return;
	wide_check(to, size, 0, "host_wmem_zero");
	wmem_soft_zero(to, size);
}

/* single pages are shared: nothing has to be made before the aliases, and nothing is left behind them */
void CTIL_N(host_wmem_share_zero)(uint64_t from, uint64_t size)
{
	if (size == 0)
		return;
	wide_check(from, size, 1, "host_wmem_share_zero");
	wmem_soft_unalias(from, size);
}

void CTIL_N(host_wmem_unshare)(uint64_t from, uint64_t size) { CTIL_N(host_wmem_unalias)(from, size); }

static void wmem_copy_check(uint64_t ea, uint32_t n, const char *who) { wide_check(ea, n, 0, who); }
#include "../common/wmem_flat.h"

/* any page of the space can be read and written at any time */
uint8_t CTIL_N(host_wmem_plain_p)(uint64_t ea, uint64_t len, uint8_t write)
{
	(void)write;
	return len == 0u || (ea < wmem_size && len <= wmem_size - ea) ? 1u : 0u;
}

/* ---- what needs a page that faults ---- */

#define WIDE_NO_FAULTS "this build takes no fault of its own pages, so "

int32_t CTIL_N(host_wmem_guard)(uint64_t ea, uint64_t size, uint8_t on)
{
	(void)ea;
	if (size == 0)
		return 0;
	if (on)
		CON_REFUSE(WIDE_NO_FAULTS "no page of the wide space can be closed to the processor (host_wmem_guard answers -1)");
	return -1;
}

uint32_t CTIL_N(host_wmem_watch_supported)(void)
{
	CON_REFUSE(WIDE_NO_FAULTS "a write to the wide space is not seen (host_wmem_watch_supported answers 0), and a copy of "
				  "guest memory for the graphics is made again for each use");
	return 0;
}
int32_t CTIL_N(host_wmem_watch_arm)(uint64_t pa, uint64_t bytes) { return (void)pa, (void)bytes, -1; }
/* (0: no point in time. Any other would say "not written since" to whoever finds it again, src/dev/gpu/nvgpu/puller.lisp) */
uint64_t CTIL_N(host_wmem_watch_clock)(void) { return 0; }
uint32_t CTIL_N(host_wmem_watch_written_since_p)(uint64_t pa, uint64_t bytes, uint64_t since)
{
	return (void)pa, (void)bytes, (void)since, 1;
}
void CTIL_N(host_wmem_watch_note_write)(uint64_t pa, uint64_t bytes) { (void)pa, (void)bytes; }
void CTIL_N(host_wmem_watch_reset)(void) {}

#include "../common/gpuown_mbox.h"

#endif
