/* SPDX-License-Identifier: GPL-3.0-or-later */
/* The bitcode side of xcc_resolute (resolute.cmake): the unix resolute's header as a kit's C includes it,
 * built by xcc (__xspe_cc__) into an image whose CTIL_N(main) the resolute's main calls. What the clang-built
 * kit keeps in the host's thread-local objects, which an image cannot reach by name: the recompiler's
 * counters, from host threads at once and summed by the host, and the local code table's armed instance,
 * each thread its own; then the wide space's 16-byte compare-and-swap, which takes and gives structs, through
 * addresses. The kit's prefix (CTIL_PREFIX) comes from the command line, as the resolute's. */
#include <stdint.h>
#include "ctilrt.h"
#include "digits.h"
#include "unix.h"

#define THREADS 4
#define STEPS 10000

static uint32_t done, wrong;

/* the one object of a kit the resolute names (unix.c's state save and load, not run here): this image has no
 * kit state, so a function of that name stands for it, as in aothost.c */
void
CTIL_N(state)(void)
{
}

static void
say(const char *s, uint64_t v)
{
	CTIL_N(host_write_string)(s);
	CTIL_N(host_write_string)(" ");
	CTIL_N(host_write_host_string)(CTIL_UDEC(v));
	CTIL_N(host_write_host_string)("\n");
}

/* each host thread: its counts, and its own armed instance and mark through all of them */
void
CTIL_N(sched_thread)(uint32_t slot)
{
	uint32_t i;

	CTIL_N(host_lcode_arm)(100 + slot);
	CTIL_N(host_lcode_leave_set)((uint8_t)slot);
	for (i = 0; i < STEPS; i++) {
		CTIL_N(host_rec_count_add)(3, 1);
		CTIL_N(host_rec_count_add)(5, slot + 1);
		if (CTIL_N(host_lcode_unit)() != 100 + slot || CTIL_N(host_lcode_leave)() != slot)
			__atomic_fetch_add(&wrong, 1, __ATOMIC_SEQ_CST);
	}
	__atomic_fetch_add(&done, 1, __ATOMIC_SEQ_CST);
}

void
CTIL_N(main)(void)
{
	CTIL_N(u128) v, c, old;
	uint32_t slot;

	CTIL_N(host_lcode_arm)(7);
	CTIL_N(host_rec_count_add)(3, 2);
	for (slot = 0; slot < THREADS; slot++)
		if (CTIL_N(host_sched_start)(slot) != 0)
			say("no thread for slot", slot);
	while (__atomic_load_n(&done, __ATOMIC_SEQ_CST) < THREADS)
		CTIL_N(host_sleep_usec)(1000);
	say("count 3", CTIL_N(host_rec_count)(3));
	say("count 5", CTIL_N(host_rec_count)(5));
	say("steps whose instance or mark was another thread's", wrong);
	say("main's instance", CTIL_N(host_lcode_unit)());

	CTIL_N(host_wmem_reserve)(32);
	CTIL_N(host_wmem_write64)(16, 0x1111);
	CTIL_N(host_wmem_write64)(24, 0x2222);
	c = CTIL_N(mk128)(0x2222, 0x1111);
	v = CTIL_N(mk128)(0x4444, 0x3333);
	old = CTIL_N(host_wmem_cmpxchg128)(16, v, c);
	say("swapped, it held lo", old.lo);
	say("swapped, it held hi", old.hi);
	old = CTIL_N(host_wmem_cmpxchg128)(16, CTIL_N(mk128)(0x6666, 0x5555), c);
	say("not swapped, it holds lo", old.lo);
	say("not swapped, it holds hi", old.hi);
	say("at 16", CTIL_N(host_wmem_read64)(16));
	say("at 24", CTIL_N(host_wmem_read64)(24));
}
