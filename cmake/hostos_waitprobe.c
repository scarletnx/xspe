/* hostos_waitprobe.c - the facts of a sleep on a word of memory, for cmake/hostos.cmake (see hostos_probe.c).
 * SPDX-License-Identifier: GPL-3.0-or-later
 * Copyright 2026 the ScarletNX contributors
 *
 * Its own file: every kit with threads wants them, one with no network too, and an Android NDK of any level has these
 * headers. What a system lacks is left out, and the kit then waits on condition variables. */

#ifndef _GNU_SOURCE
#  define _GNU_SOURCE
#endif
#include <stddef.h>
#include <stdint.h>
#include <errno.h>
#if defined(__linux__)
#  include <sys/syscall.h>
#  include <linux/futex.h>
#elif defined(__FreeBSD__)
#  include <sys/types.h>
#  include <sys/umtx.h>
#  include <time.h>
#endif
#include "hostos_probe.h"

XABIU(long_bits, "long-bits", 8 * sizeof(long));
XABIS(eagain, "eagain", EAGAIN);
XABIS(eintr, "eintr", EINTR);
XABIS(etimedout, "etimedout", ETIMEDOUT);

/* src/hostisa/wait/futex.lisp. SYS_futex takes the kernel's old timespec, two longs; a machine whose kernel has the call
 * with 64-bit times alone has no SYS_futex. xcc's built-in <sys/syscall.h> gives x86-64 numbers on every target. */
#if defined(__linux__) && !(defined(__xspe_cc__) && !defined(__x86_64__)) && defined(SYS_futex) && defined(FUTEX_WAIT_PRIVATE) && defined(FUTEX_WAKE_PRIVATE)
XABIS(nr_futex, "nr-futex", SYS_futex);
XABIU(futex_wait, "futex-wait-private", FUTEX_WAIT_PRIVATE);
XABIU(futex_wake, "futex-wake-private", FUTEX_WAKE_PRIVATE);
XABIU(time_size, "time-size", 2 * sizeof(long));
XABIU(time_sec, "time-sec", 0);
XABIU(time_sec_bits, "time-sec-bits", 8 * sizeof(long));
XABIU(time_nsec, "time-nsec", sizeof(long));
XABIU(time_nsec_bits, "time-nsec-bits", 8 * sizeof(long));
#endif

/* src/hostisa/wait/umtx.lisp */
#if defined(__FreeBSD__) && defined(UMTX_OP_WAIT_UINT_PRIVATE) && defined(UMTX_OP_WAKE_PRIVATE)
XABIU(umtx_wait, "umtx-wait-uint-private", UMTX_OP_WAIT_UINT_PRIVATE);
XABIU(umtx_wake, "umtx-wake-private", UMTX_OP_WAKE_PRIVATE);
XABIU(time_size, "time-size", sizeof(struct _umtx_time));
XABIU(time_sec, "time-sec", offsetof(struct _umtx_time, _timeout.tv_sec));
XABIU(time_sec_bits, "time-sec-bits", 8 * sizeof(((struct _umtx_time *)0)->_timeout.tv_sec));
XABIU(time_nsec, "time-nsec", offsetof(struct _umtx_time, _timeout.tv_nsec));
XABIU(time_nsec_bits, "time-nsec-bits", 8 * sizeof(((struct _umtx_time *)0)->_timeout.tv_nsec));
XABIU(time_clock, "time-clock", offsetof(struct _umtx_time, _clockid));
XABIU(clock_monotonic, "clock-monotonic", CLOCK_MONOTONIC);
#endif

#if defined(XSPE_PROBE_MAIN)
int main(void) { return 0; }
#endif
