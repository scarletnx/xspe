/* sched_pingpong.c - standalone LV2 host_sched_* PPU worker thread safety and latency test:
 * 10,000 ping-pong handoffs across main + 1 worker PPU thread, timed wait timeout, host_sched_broadcast,
 * TLS self/held checks, invalid-slot fallback, and clean worker join before sys_process_exit.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include "check.h"

enum {
	WHO_MAIN = 256u,
	WHO_WORKER = 257u, /* unit 0 slot */
	ROUNDS = 5000u,    /* 2 handoffs per round = 10,000 ping-pong handoffs */
	HANDOFFS_TARGET = ROUNDS * 2u
};

static uint32_t stage;
static uint32_t turn;
static uint32_t handoffs;
static uint32_t worker_ready;
static uint32_t worker_stage2;
static uint32_t worker_bcast_woke;
static uint32_t worker_done;
static uint32_t worker_slot_arg;
static uint32_t worker_self_seen;
static uint8_t worker_held_before;
static uint8_t worker_held_inside;

void CTIL_N(sched_thread)(uint32_t slot)
{
	worker_slot_arg = slot;
	worker_self_seen = CTIL_N(host_sched_self)();
	worker_held_before = CTIL_N(host_sched_held)();

	CTIL_N(host_sched_lock)();
	worker_held_inside = CTIL_N(host_sched_held)();
	worker_ready = 1;
	CTIL_N(host_sched_signal)(WHO_MAIN);

	/* Stage 0..1: 10,000 ping-pong handoffs (worker handles odd turns) */
	for (;;) {
		while (stage < 2u && turn != 1u)
			CTIL_N(host_sched_wait)(WHO_WORKER, 0);
		if (stage >= 2u)
			break;
		handoffs++;
		turn = 0;
		CTIL_N(host_sched_signal)(WHO_MAIN);
	}

	/* Stage 2: park until woken specifically by host_sched_broadcast() */
	worker_stage2 = 1;
	CTIL_N(host_sched_signal)(WHO_MAIN);
	while (stage == 2u)
		CTIL_N(host_sched_wait)(WHO_WORKER, 0);
	worker_bcast_woke = 1;

	worker_done = 1;
	CTIL_N(host_sched_signal)(WHO_MAIN);
	CTIL_N(host_sched_unlock)();
}

void CTIL_N(main)(void)
{
	uint64_t t0, t1, dt, tw0, tw1, tw, rate;
	uint32_t i;
	int32_t r;

	CHECK(CTIL_N(host_sched_self)() == WHO_MAIN, CTIL_N(host_sched_self)());
	CHECK(CTIL_N(host_sched_held)() == 0, CTIL_N(host_sched_held)());
	CHECK(CTIL_N(host_sched_affinity)(1u, 0u) == 0, CTIL_N(host_sched_affinity)(1u, 0u));
	CHECK(CTIL_N(host_sched_start)(WHO_MAIN) == -1, 0);
	CHECK(CTIL_N(host_sched_start)(999u) == -1, 0);

	CTIL_N(host_sched_lock)();
	CHECK(CTIL_N(host_sched_held)() == 1, CTIL_N(host_sched_held)());

	r = CTIL_N(host_sched_start)(WHO_WORKER);
	CHECK(r == 0, r);
	if (r != 0) {
		CTIL_N(host_sched_unlock)();
		check_end("sched_pingpong");
		return;
	}

	while (!worker_ready)
		CTIL_N(host_sched_wait)(WHO_MAIN, 0);

	/* 10,000 ping-pong handoffs */
	stage = 1;
	t0 = CTIL_N(host_sched_usec)();
	for (i = 0; i < ROUNDS; i++) {
		handoffs++;
		turn = 1;
		CTIL_N(host_sched_signal)(WHO_WORKER);
		while (turn != 0u)
			CTIL_N(host_sched_wait)(WHO_MAIN, 0);
	}
	t1 = CTIL_N(host_sched_usec)();
	dt = t1 > t0 ? t1 - t0 : 1u;
	CHECK(handoffs == HANDOFFS_TARGET, handoffs);
	CHECK(CTIL_N(host_sched_held)() == 1, CTIL_N(host_sched_held)());

	/* Timed wait timeout test: 5000 us while worker is parked on turn==0 */
	tw0 = CTIL_N(host_sched_usec)();
	CTIL_N(host_sched_wait)(WHO_MAIN, 5000u);
	tw1 = CTIL_N(host_sched_usec)();
	tw = tw1 > tw0 ? tw1 - tw0 : 0u;
	CHECK(CTIL_N(host_sched_held)() == 1, CTIL_N(host_sched_held)());
	CHECK(tw >= 4000u && tw < 200000u, tw);

	/* Broadcast wake test: move worker to stage 2, then wake with host_sched_broadcast() alone */
	stage = 2;
	CTIL_N(host_sched_signal)(WHO_WORKER);
	while (!worker_stage2)
		CTIL_N(host_sched_wait)(WHO_MAIN, 0);

	stage = 3;
	CTIL_N(host_sched_broadcast)();
	while (!worker_done)
		CTIL_N(host_sched_wait)(WHO_MAIN, 0);

	CTIL_N(host_sched_unlock)();
	CHECK(CTIL_N(host_sched_held)() == 0, CTIL_N(host_sched_held)());

	CHECK(worker_slot_arg == WHO_WORKER, worker_slot_arg);
	CHECK(worker_self_seen == WHO_WORKER, worker_self_seen);
	CHECK(worker_held_before == 0, worker_held_before);
	CHECK(worker_held_inside == 1, worker_held_inside);
	CHECK(worker_bcast_woke == 1, worker_bcast_woke);
	CHECK(worker_done == 1, worker_done);

	rate = (uint64_t)HANDOFFS_TARGET * 1000000ull / dt;
	lv2_puts("sched_pingpong: ");
	CTIL_N(host_write_host_string)(CTIL_UDEC(handoffs));
	lv2_puts(" handoffs in ");
	CTIL_N(host_write_host_string)(CTIL_UDEC(dt));
	lv2_puts(" usec (");
	CTIL_N(host_write_host_string)(CTIL_UDEC(rate));
	lv2_puts(" handoffs/s), timed_wait=");
	CTIL_N(host_write_host_string)(CTIL_UDEC(tw));
	lv2_puts(" usec\n");
	if (!check_failed)
		lv2_puts("PASS: 10000 ping-pong handoffs\n");
	check_end("sched_pingpong");
}
