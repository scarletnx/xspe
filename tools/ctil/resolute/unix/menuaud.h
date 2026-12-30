/* menuaud.h - the unix resolute's sound in the menu's device (menuaud.c, XSPE_AUDIO_HOST=menu): a ring in the memory that
 * the menu which shows the kit's picture lends (window/menuscr.h). The calls keep pcmhost.h's contracts for a host that
 * keeps the ring.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef XSPE_MENUAUD_H
#define XSPE_MENUAUD_H

#include <poll.h>
#include <stddef.h>
#include <stdint.h>

struct menuscr;

struct mna_out {
	struct menuscr *m;              /* NULL: closed */
	unsigned rate, fmt, bpf;        /* FMT: 0 s16le, 1 s16be, 2 s8, 3 u8 */
	unsigned frag, frags, bytes;    /* a period, the ring's periods, the ring */
	int started, stalled;
	unsigned underruns;
	unsigned at;                    /* where in the ring the next byte goes */
	unsigned begun;                 /* the bytes of the period handed out */
	int idle, said;                 /* the menu's device takes nothing: the ring's overflow is dropped at the ring's rate */
	unsigned last_taken;            /* TAKEN at LAST_NS, when it last moved */
	uint64_t last_ns, idle_ns;
	uint64_t dropped;               /* bytes, while idle */
	unsigned dry_base;
	char why[160];
};

int mna_open(struct mna_out *o, const char *dev, unsigned fmt, unsigned rate, unsigned period, unsigned periods);
int mna_set_rate(struct mna_out *o, unsigned rate);
void *mna_begin(struct mna_out *o, unsigned bytes);
int mna_commit(struct mna_out *o, unsigned bytes);
int mna_start(struct mna_out *o);
uint64_t mna_taken(struct mna_out *o, uint64_t committed);
uint64_t mna_wait(struct mna_out *o, uint64_t want, uint64_t committed, unsigned timeout_ms);
int mna_write(struct mna_out *o, const void *p, size_t n);
int mna_delay(struct mna_out *o);
int mna_wait_fds(struct mna_out *o, struct pollfd *p, int max);
int mna_driver_underruns(struct mna_out *o);
void mna_describe(const struct mna_out *o, char *s, size_t n);
void mna_close(struct mna_out *o);

#endif
