/* SPDX-License-Identifier: GPL-3.0-or-later
   gscreen.h: the screen that the menu lends to a kit that has no window of its own (docs/window.md, "The menu's
   screen"): the shared memory of ../ctil/resolute/window/menuscr.h and a socket pair. The kit draws in it and reads
   its devices from it; what shows its pictures and writes the devices is the back end's (xplat.h xp_play). Linux and
   Android; elsewhere gs_open says that there is none. */
#ifndef GUI_GSCREEN_H
#define GUI_GSCREEN_H

#include <stddef.h>
#include <stdint.h>

#include "../ctil/resolute/window/menuscr.h"

typedef struct GScreen GScreen;

/* a screen of W x H dots, REFRESH_MHZ and DPI (0: unknown), whose pictures have at most SIDE dots in each direction,
   or half as many as often as it takes until they find room: then MSG says both numbers and why, else it is empty
   -> NULL with the reason in MSG */
GScreen *gs_open(int w, int h, int refresh_mhz, int dpi, int side, char *msg, size_t msgsize);
/* the two descriptors that the kit inherits (proc_start_fds), for its --menu-screen FD,FD */
void gs_child_fds(const GScreen *g, int fds[2]);
/* the kit has started, or did not: this side's copies of its descriptors are closed, so that its end is seen */
void gs_child_started(GScreen *g);
void gs_close(GScreen *g);

/* a socket that is readable at each picture, and ends with the kit */
int gs_sock(const GScreen *g);
/* 1 once the kit has shown a picture */
int gs_shown(const GScreen *g);
/* the newest picture, when there is one that gs_take has not given yet: its rows of W x H dots (R G B X bytes, packed),
   which stay as they are until the next call -> 1, 0 none, or -1 with what the kit did wrong in MSG */
int gs_take(GScreen *g, const uint32_t **px, int *w, int *h, char *msg, size_t msgsize);
/* the shape to show a picture of W x H dots in, AW to AH: the kit's word (a television's 4:3), else W to H */
void gs_shape(const GScreen *g, int w, int h, uint32_t *aw, uint32_t *ah);

/* the kit's sound: 1 when it opened its ring anew, or ended it (RATE 0), since the last call: s16le, s16be, s8 or u8
   (FORMAT 0 to 3), two channels. STOP(ARG) ends the device of the ring before, and returns once its thread takes no
   more: it is called first, since that thread reads what this changes. The device's answer: how much time it takes at
   once, or why there is none (WHY) */
int gs_sound(GScreen *g, int *rate, int *format, void (*stop)(void *arg), void *arg);
void gs_sound_device(GScreen *g, int burst_us, const char *why);
/* the device's thread: the next of the bytes in the ring, at most WANT, in one piece at *P -> their number, 0 none; and
   then that they are taken. LAST: the device wanted more than there was */
unsigned gs_sound_get(GScreen *g, const uint8_t **p, unsigned want);
void gs_sound_taken(GScreen *g, unsigned n, int last);

/* what the kit reads: the display's size and rate, the state (MENUSCR_FOCUS ...), a pad, an event (KIND, A, X, Y by
   menuscr.h; a key is marked in the keys down too), the wish that it ends. MENUSCR_FOCUS stays off while the menu is in
   front of the game (gs_front), whoever sets it: an app that comes back from behind another may show its menu */
void gs_display(GScreen *g, int w, int h, int refresh_mhz);
void gs_flags(GScreen *g, uint32_t clear, uint32_t set);
void gs_front(GScreen *g, int front);
void gs_pad(GScreen *g, int slot, int connected, uint32_t buttons, const int16_t axis[MENUSCR_AXES]);
void gs_event(GScreen *g, uint32_t kind, uint32_t a, int x, int y);
/* no key, no finger, no button is down any more (the menu is in front of the game) */
void gs_release(GScreen *g);
void gs_ask_close(GScreen *g);
/* 1 once a kit that was asked to close at ASKED (ms, 0 never) has had MS for its end by NOW. ASKED is made odd so
   that it is never 0, and can so be a moment after NOW */
static inline int gs_late(uint64_t asked, uint64_t now, uint32_t ms) { return asked && now > asked + ms; }

#endif
