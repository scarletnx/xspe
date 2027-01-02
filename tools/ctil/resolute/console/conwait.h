/* conwait.h - the waits of a program on a console (src/core/wait.lisp, HOST-WAIT-*): a sleep, a loop that looks at the
 * clock, or a sleep and then the loop, and how late a sleep ends there, which is measured once.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included once, by a resolute that has before it
 *
 *   uint64_t con_ticks(void)          the clock that only goes on
 *   uint64_t con_tick_hz(void)        its ticks a second
 *   void con_sleep_usec(uint64_t us)  the system's sleep, as it is: HOST-WAIT-LATE measures it
 */
#ifndef XSPE_RESOLUTE_CONWAIT_H
#define XSPE_RESOLUTE_CONWAIT_H

#include "../common/waitword.h"

static uint64_t wait_late_ns;
static uint32_t wait_late_done;

uint64_t CTIL_N(host_wait_late)(void)
{
	uint32_t st = __atomic_load_n(&wait_late_done, __ATOMIC_ACQUIRE);
	if (st == 2u)
		return wait_late_ns;
	st = 0u;
	if (__atomic_compare_exchange_n(&wait_late_done, &st, 1u, 0, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE)) {
		uint64_t late[7];
		int i, j;
		for (i = 0; i < 7; i++) {
			uint64_t t0 = CTIL_N(host_dev_now_ns)();
			con_sleep_usec(100u);
			uint64_t dt = CTIL_N(host_dev_now_ns)() - t0;
			late[i] = dt > 100000u ? dt - 100000u : 0u;
		}
		for (i = 1; i < 7; i++) {
			uint64_t v = late[i];
			for (j = i; j > 0 && late[j - 1] > v; j--)
				late[j] = late[j - 1];
			late[j] = v;
		}
		wait_late_ns = late[3];
		__atomic_store_n(&wait_late_done, 2u, __ATOMIC_RELEASE);
		return wait_late_ns;
	}
	while (__atomic_load_n(&wait_late_done, __ATOMIC_ACQUIRE) == 1u)
		con_sleep_usec(100u);
	return wait_late_ns;
}

static uint8_t never_changed(const void *what, uint32_t was)
{
	(void)what;
	(void)was;
	return 0u;
}

void CTIL_N(host_wait_run)(uint64_t ns, uint8_t way, uint32_t mhz)
{
	uint64_t end;
	(void)mhz;
	if (way == 1 || way < 1 || way > 5) {
		CTIL_N(host_sleep_usec)((ns + 999u) / 1000u);
		return;
	}
	end = ctil_wait_end(con_ticks(), ns, con_tick_hz());
	if (way == 4 || way == 5) {
		uint64_t late = CTIL_N(host_wait_late)();
		if (ns > late)
			CTIL_N(host_sleep_usec)((ns - late) / 1000u);
	}
	ctil_wait_loop(never_changed, NULL, 0, end, con_ticks);
}

/* a word of guest memory that no host address has as a whole */
static uint8_t guest_word_changed(const void *ea, uint32_t was)
{
	return CTIL_N(host_mem_read32)(*(const uint32_t *)ea) != was;
}

uint8_t CTIL_N(host_wait_word)(uint32_t ea, uint32_t expected, uint64_t ns, uint8_t way, uint32_t mhz)
{
	uint64_t end;
	if (CTIL_N(host_mem_read32)(ea) != expected)
		return 1u;
	if (ns == 0u)
		return 0u;
	if (way == 1u || way < 1u || way > 5u || mhz == 0u) {
		CTIL_N(host_sleep_usec)((ns + 999u) / 1000u);
		return CTIL_N(host_mem_read32)(ea) != expected ? 1u : 0u;
	}
	end = ctil_wait_end(con_ticks(), ns, con_tick_hz());
	if ((ea & 3u) == 0u && CTIL_MEM_FITS(ea, 4u)) {
		uint8_t *sp = CTIL_N(mem_span)(ea, 4u);
		if (CTIL_MEM_SPAN_OK(sp))
			return ctil_wait_loop(ctil_wait_word_changed, sp, CTIL_MEM_BE32(expected), end, con_ticks);
	}
	return ctil_wait_loop(guest_word_changed, &ea, expected, end, con_ticks);
}

#endif
