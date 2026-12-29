/* schedbell.h - a bell for each who of the scheduler (src/core/sched/hosts.lisp): rung with no lock, waited for in place.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * A bell is a count in a cache line of its own. Who waits reads it, looks at what it waits for, and only then lingers: a ring
 * after the reading ends the wait at once, so none is lost. Nobody is woken by a ring but who lingers: a sleeper is the
 * machine lock's, by host_sched_signal.
 *
 * Included by a resolute after SCHED_WHO, with BELL_NOW() (monotonic nanoseconds), BELL_PAUSE() (a turn of a spin) and,
 * where a core can wait for a store, BELL_WATCH(p, seen, left): until *P is written or LEFT nanoseconds passed.
 */

static uint32_t sched_bell[SCHED_WHO][32] __attribute__((aligned(128)));

uint32_t CTIL_N(host_sched_bell)(uint32_t who)
{
	return who < SCHED_WHO ? __atomic_load_n(&sched_bell[who][0], __ATOMIC_SEQ_CST) : 0;
}

void CTIL_N(host_sched_ring)(uint32_t who)
{
	if (who < SCHED_WHO)
		__atomic_add_fetch(&sched_bell[who][0], 1u, __ATOMIC_SEQ_CST);
}

uint64_t CTIL_N(host_sched_linger)(uint32_t who, uint32_t seen, uint64_t ns)
{
	uint64_t t0 = BELL_NOW(), spent = 0;
	if (who >= SCHED_WHO)
		return 0;
	while (__atomic_load_n(&sched_bell[who][0], __ATOMIC_ACQUIRE) == seen && spent < ns) {
#ifdef BELL_WATCH
		BELL_WATCH(&sched_bell[who][0], seen, ns - spent);
#else
		BELL_PAUSE();
#endif
		spent = BELL_NOW() - t0;
	}
	return spent;
}
