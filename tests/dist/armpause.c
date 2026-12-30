/* SPDX-License-Identifier: GPL-3.0-or-later */
/* armpause.c - the spin pauses of a kit and of xcc assemble for an ARM older than version 7 (dist.sh's armel,
   ARMv5TE), which has no `yield`. Only assembled, for that processor, never run. */
#define CTIL_N(name) t_##name
int sched_yield(void); /* a freestanding unit has no <sched.h> */
#include "linestripe.h"

void armpause(void);
void armpause(void)
{
	ctil_line_spin_pause();
	ctil_wait_word_pause();
}
