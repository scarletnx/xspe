/* menuaud.c - a kit's sound in the device of the menu that shows its picture (XSPE_AUDIO_HOST=menu, docs/audio.md
 * "Hosts"; docs/window.md, "The menu's screen").
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * For a kit that can open no sound device of its own: one that the Android app made on the phone links none of Android's
 * libraries, and the kernel's PCM devices are not an app's. The ring is in the memory that the menu lends
 * (window/menuscr.h): the mixer stores each period there (PCM_STORE, pcmput.h), the menu's device takes from it on its own
 * thread, and two counts pass between them. No call waits for the menu: the wait for room sleeps, a period at most.
 *
 * The menu's device paces the machine, as a card does. It stops while the app is in the background, and there may be none:
 * then the ring stays full, and the machine must run on (window/winmenu.c). So once nothing was taken for twice the time of
 * the ring and of what the device takes at once, what has no room is dropped at the ring's own rate by the clock, until
 * the device takes again, and that is said (not for the time that the menu needs to open its device).
 *
 * Built only with XSPE_AUDIO_HOST=menu (CTIL_AUDIO_MENU), which needs XSPE_WINDOW_HOST=menu.
 */
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include "menuaud.h"
#include "../window/winmenu.h"

#include <limits.h>
#include <stdio.h>
#include <string.h>
#include <time.h>

static const char *const mna_fmt[4] = { "s16le", "s16be", "s8", "u8" };

static uint64_t now_ns(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000000u + (uint64_t)ts.tv_nsec;
}

static void sleep_ns(uint64_t ns)
{
	struct timespec ts = { (time_t)(ns / 1000000000u), (long)(ns % 1000000000u) };
	nanosleep(&ts, NULL);
}

/* the time of BYTES (at most the ring's 128 KiB, so no wrap) */
static uint64_t time_of(const struct mna_out *o, unsigned bytes)
{
	return (uint64_t)(bytes / o->bpf) * 1000000000u / o->rate;
}

/* the ring empty, at O's rate, for the menu to open its device */
static void announce(struct mna_out *o)
{
	struct menuscr_sound *s = &o->m->sound;
	menuscr_store(&s->rate, o->rate);
	menuscr_store(&s->format, o->fmt);
	menuscr_store(&s->frame_bytes, o->bpf);
	menuscr_store(&s->ring_bytes, o->bytes);
	menuscr_store(&s->base, s->given);
	menuscr_store(&s->serial, s->serial + 1);
	o->at = 0;
	o->begun = 0;
	o->idle = o->said = 0;
	o->last_taken = s->given;
	o->last_ns = now_ns();
	CTIL_N(menuscr_tell)(MENUSCR_MSG_SOUND);
}

/* the bytes in the ring that the menu's device has not taken */
static unsigned held(const struct mna_out *o)
{
	struct menuscr_sound *s = &o->m->sound;
	/* until the menu has seen this ring its count is the last one's */
	uint32_t from = menuscr_load(&s->serial_seen) == s->serial ? menuscr_load(&s->taken) : s->base;
	uint32_t n = s->given - from;
	return n <= o->bytes ? n : o->bytes;
}

/* the same, and what it says of the menu's device: taking, or idle */
static unsigned watch(struct mna_out *o)
{
	unsigned n = held(o);
	uint32_t taken = o->m->sound.given - n;
	uint64_t now = now_ns();
	int away = (menuscr_load(&o->m->flags) & MENUSCR_BACKGROUND) != 0;
	uint32_t state = menuscr_load(&o->m->sound.serial_seen) == o->m->sound.serial ? menuscr_load(&o->m->sound.state)
										     : MENUSCR_SOUND_WAITS;
	uint64_t patience = 2 * (time_of(o, o->bytes) + (uint64_t)menuscr_load(&o->m->sound.burst_us) * 1000);
	if (taken != o->last_taken || !n) {
		if (o->said)
			fprintf(stderr, "audio: menu: the menu's sound device plays again (%.1f s were dropped)\n",
				(double)(o->dropped / o->bpf) / o->rate);
		o->last_taken = taken;
		o->last_ns = now;
		o->idle = o->said = 0;
		o->dropped = 0;
	} else if (!o->idle && (state == MENUSCR_SOUND_NONE || now - o->last_ns > patience)) {
		o->idle = 1;
		o->idle_ns = now;
	}
	if (o->idle && !o->said && (state != MENUSCR_SOUND_WAITS || away)) {
		o->said = 1;
		if (state == MENUSCR_SOUND_NONE)
			snprintf(o->why, sizeof o->why, "the menu has no sound device (%.*s)", (int)sizeof o->m->sound.why - 1,
				 o->m->sound.why);
		else
			snprintf(o->why, sizeof o->why, "%s", away ? "the app is in the background: the menu's sound device stands still"
								   : "the menu's sound device takes nothing");
		fprintf(stderr, "audio: menu: %s: the machine runs on without sound\n", o->why);
	}
	return n;
}

int mna_open(struct mna_out *o, const char *dev, unsigned fmt, unsigned rate, unsigned period, unsigned periods)
{
	struct menuscr *m;
	memset(o, 0, sizeof *o);
	if (dev && *dev) {
		snprintf(o->why, sizeof o->why, "the menu's sound device has no name to choose by (--audio-dev %.60s)", dev);
		return -1;
	}
	if (fmt > 3 || !period || period > 8192 || periods < 2 || periods > 64) {
		snprintf(o->why, sizeof o->why, "format %u, %u periods of %u frames: 0 to 3, 2 to 64 and 1 to 8192 are taken", fmt,
			 periods, period);
		return -1;
	}
	m = CTIL_N(menuscr_lent)();
	if (!m) {
		snprintf(o->why, sizeof o->why, "no menu lent this kit its screen, whose sound this is");
		return -1;
	}
	o->rate = rate ? rate : 48000;  /* the menu's stream takes every rate: its device's own is not asked for */
	o->fmt = fmt;
	o->bpf = fmt >= 2 ? 2 : 4;
	o->frag = period * o->bpf;
	o->frags = periods * o->frag <= MENUSCR_SOUND ? periods : MENUSCR_SOUND / o->frag; /* 4 or more */
	o->bytes = o->frags * o->frag;
	o->m = m;
	o->dry_base = menuscr_load(&m->sound.dry);
	announce(o);
	return 0;
}

int mna_set_rate(struct mna_out *o, unsigned rate)
{
	if (!o->m || !rate)
		return -1;
	if (rate != o->rate) {
		o->rate = rate;
		announce(o);
	}
	return 0;
}

int mna_start(struct mna_out *o)
{
	if (!o->m)
		return -1;
	o->started = 1;         /* the menu's device runs from its opening on */
	return 0;
}

void *mna_begin(struct mna_out *o, unsigned bytes)
{
	if (!o->m || o->begun || !bytes || bytes > o->bytes - watch(o) || bytes > o->bytes - o->at)
		return NULL;
	o->begun = bytes;
	return o->m->sound_ring + o->at;
}

int mna_commit(struct mna_out *o, unsigned bytes)
{
	if (!o->m || !o->begun || bytes > o->begun)
		return -1;
	o->begun = 0;
	o->at = (o->at + bytes) % o->bytes;
	menuscr_store(&o->m->sound.given, o->m->sound.given + bytes);
	return 0;
}

uint64_t mna_taken(struct mna_out *o, uint64_t committed)
{
	uint64_t n = o->m ? watch(o) : 0;
	return n > committed ? 0 : committed - n;
}

uint64_t mna_wait(struct mna_out *o, uint64_t want, uint64_t committed, unsigned timeout_ms)
{
	uint64_t at;
	(void)timeout_ms;       /* a device that takes nothing is no failure here: idle (above) */
	if (!o->m)
		return committed;
	while ((at = mna_taken(o, committed)) < want && !o->idle) {
		uint64_t ns = time_of(o, want - at < o->frag ? (unsigned)(want - at) : o->frag);
		sleep_ns(ns > 200000 ? ns : 200000);
	}
	return at < want ? want : at;   /* idle: what has no room is written, and dropped in its time */
}

int mna_write(struct mna_out *o, const void *p, size_t n)
{
	const uint8_t *b = p;
	if (!o->m)
		return -1;
	while (n >= o->bpf) {
		unsigned room = o->bytes - watch(o), c = o->bytes - o->at;
		room -= room % o->bpf;
		if (c > room)
			c = room;
		if (c > n)
			c = (unsigned)(n - n % o->bpf);
		if (c) {
			memcpy(o->m->sound_ring + o->at, b, c);
			o->at = (o->at + c) % o->bytes;
			menuscr_store(&o->m->sound.given, o->m->sound.given + c);
		} else if (o->idle) {
			uint64_t now = now_ns();
			c = n < o->frag ? (unsigned)(n - n % o->bpf) : o->frag;
			o->idle_ns += time_of(o, c);
			if (o->idle_ns > now)
				sleep_ns(o->idle_ns - now);
			else
				o->idle_ns = now;
			o->dropped += c;
		} else {
			sleep_ns(time_of(o, o->frag) / 4 + 100000);
		}
		b += c;
		n -= c;
	}
	return 0;
}

int mna_delay(struct mna_out *o)
{
	return o->m ? (int)held(o) : -1;        /* what the menu's device holds after the ring is not known here */
}

int mna_wait_fds(struct mna_out *o, struct pollfd *p, int max)
{
	(void)o, (void)p, (void)max;
	return 0;
}

int mna_driver_underruns(struct mna_out *o)
{
	uint32_t n = o->m ? menuscr_load(&o->m->sound.dry) - o->dry_base : 0;
	return n > INT_MAX ? INT_MAX : (int)n;
}

void mna_describe(const struct mna_out *o, char *s, size_t n)
{
	snprintf(s, n, "the menu's sound device: %s stereo at %u Hz, %u periods of %u frames (%.1f ms ring)", mna_fmt[o->fmt],
		 o->rate, o->frags, o->frag / o->bpf, 1000.0 * (double)(o->bytes / o->bpf) / o->rate);
}

void mna_close(struct mna_out *o)
{
	if (!o->m)
		return;
	menuscr_store(&o->m->sound.frame_bytes, 0);
	menuscr_store(&o->m->sound.serial, o->m->sound.serial + 1);
	CTIL_N(menuscr_tell)(MENUSCR_MSG_SOUND);
	o->m = NULL;
	o->started = 0;
}
