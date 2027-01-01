/* menuscr.h - the screen that the menu lends a kit (XSPE_WINDOW_HOST=menu, docs/window.md "The menu's screen"): one
 * shared memory, laid out here for both sides, and one socket.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The kit's side is winmenu.c (its window), hid/hidmenu.c (its input) and unix/menuaud.c (its sound), compiled by the
 * kit's compiler; a menu's in C is tools/gui/gscreen.c. Neither links a library of the other's: on a phone a kit that xcc
 * made has none of the NDK's.
 *
 * The memory is a memfd that the menu makes, sealed against another size, and the kit inherits with one end of a socket
 * pair (SOCK_SEQPACKET); --menu-screen FD,FD names both. HEAD first, then MENUSCR_SLOTS pictures of SLOT_BYTES each from
 * AREA on. Each side writes its own fields alone, and no side waits for the other:
 *
 *   the pictures: three slots and the word MID. The kit owns one slot, the menu one, MID names the third with FRESH when
 *   the kit put a picture there. The kit draws into its own and swaps it with MID's; the menu swaps its own with MID's
 *   when FRESH. A picture half drawn is the kit's own slot still: a kit that dies in it leaves the last whole one.
 *   the socket: the kit sends a MENUSCR_MSG_SHOWN a picture (the menu's event), and each side sees the other's end close.
 *   the sound: a ring of bytes, whole periods. The kit counts the bytes GIVEN, the menu's device those TAKEN, both ever
 *   and modulo 2^32; the kit gives none that it has no room for. SERIAL counts the ring's openings: another rate or
 *   format, or 0 bytes a frame when the kit's sound ends.
 *   the input: PAD and KEYS are the state now, in place; EVENT is a ring of what order matters for (keys, fingers, the
 *   mouse), HEAD counting every one ever written: a reader keeps its own count, and has lost some when it lags by more
 *   than MENUSCR_EVENTS.
 *
 * The first five words keep their place in every version, so that a kit and a menu of different versions can say so.
 *
 * The places in version 1, for a reader with no C (32-bit words in the machine's byte order; tests/window/menuscr_layout.c
 * holds them):
 *
 *      0 magic         4 version       8 head_bytes   the menu writes these before the kit starts
 *     12 kit_version  16 kit_head_bytes               the kit's answer, 0 until it looked
 *     20 area         24 slot_bytes                   the pixels of slot K are at area + K x slot_bytes
 *     28 display      32 refresh_mhz  36 dpi          the menu's
 *     40 flags        the menu's: 1 focus, 2 background, 4 pause, 8 exit
 *     44 event_head   the menu's: the events ever written; number N is at 888 + 24 x (N mod 256)
 *     48 shape        the kit's: the shape to show its pictures in, w | h << 16 (4 and 3 for a television's); 0, and
 *                     every kit of before it, the pictures' own pixels
 *     56 pad[8]       of 40 bytes: connected, buttons, axis[6], ns (64 bits)
 *    376 keys[512]    bytes
 *    888 event[256]   of 24 bytes: kind, a, x, y, ns (64 bits)
 *   7032 shown        the kit's: the pictures ever given
 *   7036 mid          both sides', by an atomic exchange (or compare and swap): the slot passed on, + 4 when it is fresh
 *   7040 picture[3]   the kit's, of 24 bytes, slot K's: width, height, format, seq, ns (64 bits)
 *   7112 sound        struct menuscr_sound, 144 bytes
 *   7256 sound_ring   131072 bytes; the whole struct has 138328
 */
#ifndef CTIL_MENUSCR_H
#define CTIL_MENUSCR_H

#include <stdint.h>

enum {
	MENUSCR_MAGIC = 0x4D505358,     /* "XSPM" in memory */
	MENUSCR_VERSION = 1,
	MENUSCR_SLOTS = 3,
	MENUSCR_PADS = 8,               /* hid.h CTIL_HID_SLOTS */
	MENUSCR_AXES = 6,               /* lx ly rx ry lt rt, hid.h's */
	MENUSCR_KEYS = 512,             /* hid.h CTIL_HID_KEYS */
	MENUSCR_EVENTS = 256,           /* a power of two */
	MENUSCR_SOUND = 1 << 17,        /* the sound's ring in bytes: 0.68 s of 48 kHz s16 stereo */
	MENUSCR_FRESH = 4,              /* MID: the slot (bits 0 and 1) holds a picture that the menu has not taken */

	/* FLAGS, the menu's */
	MENUSCR_FOCUS = 1, MENUSCR_BACKGROUND = 2,
	MENUSCR_PAUSE = 4,              /* the machine stands still at its next turn, until this is 0 again */
	MENUSCR_EXIT = 8,               /* the run ends as at a window's close, and the process with it */

	/* a picture's FORMAT */
	MENUSCR_RGBX8 = 1,              /* bytes R G B X, rows packed */

	/* an event's kind; A, X and Y by it */
	MENUSCR_EV_KEY = 1,             /* A the key's HID usage | down << 16 | the modifiers' byte << 24 (hidb_key_event) */
	MENUSCR_EV_TOUCH_DOWN = 2, MENUSCR_EV_TOUCH_MOVE = 3, MENUSCR_EV_TOUCH_UP = 4, /* A the finger, at X, Y of DISPLAY */
	MENUSCR_EV_TOUCH_CANCEL = 5,    /* every finger */
	MENUSCR_EV_MOUSE = 6,           /* A the buttons held (1 left, 2 middle, 4 right), at X, Y of DISPLAY */

	/* the socket's packets (struct menuscr_msg) */
	MENUSCR_MSG_SHOWN = 1,          /* the kit's: a picture is in MID */
	MENUSCR_MSG_SOUND = 2,          /* the kit's: SERIAL is another */

	/* STATE of the menu's sound device, of the opening SERIAL_SEEN */
	MENUSCR_SOUND_WAITS = 0, MENUSCR_SOUND_PLAYS = 1, MENUSCR_SOUND_NONE = 2
};

/* a time: at a multiple of 8 on every machine, as it is here (i386 would put 4 into a struct's own alignment, and then
   its atomic load is a call) */
typedef uint64_t menuscr_ns __attribute__((aligned(8)));

struct menuscr_pad {
	uint32_t connected, buttons;    /* hid.h CTIL_HID_* */
	int32_t axis[MENUSCR_AXES];     /* -32768..32767, y down; lt and rt 0..32767 */
	menuscr_ns ns;                  /* its newest event, CLOCK_MONOTONIC */
};

struct menuscr_event {
	uint32_t kind, a;
	int32_t x, y;
	menuscr_ns ns;                  /* CLOCK_MONOTONIC */
};

struct menuscr_picture {
	uint32_t width, height;
	uint32_t format;                /* MENUSCR_RGBX8 */
	uint32_t seq;                   /* the picture's number: SHOWN once it was given, from 1 on */
	menuscr_ns ns;                  /* when the kit gave it, CLOCK_MONOTONIC */
};

struct menuscr_sound {
	/* the kit's */
	uint32_t serial;
	uint32_t rate, format, frame_bytes;     /* Hz; 0 s16le, 1 s16be, 2 s8, 3 u8 (pcmhost.h's PCM_FMT_); 0: closed */
	uint32_t ring_bytes;                    /* what of the ring is used: whole periods */
	uint32_t given, base;                   /* BASE: GIVEN at the opening, where TAKEN starts again */
	/* the menu's */
	uint32_t serial_seen, state;
	uint32_t burst_us;                      /* the time that its device takes at once */
	uint32_t taken;
	char why[96];                           /* MENUSCR_SOUND_NONE: the reason, written before STATE */
	uint32_t dry;                           /* the times that its device asked for more than there was */
};

struct menuscr {
	/* the five words of every version */
	uint32_t magic, version, head_bytes;    /* the menu's: its MENUSCR_VERSION and sizeof (struct menuscr) */
	uint32_t kit_version, kit_head_bytes;   /* the kit's, written before it looks at the menu's */

	/* the menu's */
	uint32_t area, slot_bytes;      /* where the pictures begin, and the bytes of each slot */
	uint32_t display;               /* the screen in pixels, w | h << 16 */
	uint32_t refresh_mhz, dpi;      /* 0: unknown */
	uint32_t flags;                 /* MENUSCR_FOCUS ... */
	uint32_t event_head;
	uint32_t shape;                 /* the kit's: its pictures' shape, w | h << 16; 0: their own pixels */
	uint32_t pad0;
	struct menuscr_pad pad[MENUSCR_PADS];
	uint8_t keys[MENUSCR_KEYS];     /* 1 while the key of that usage is down */
	struct menuscr_event event[MENUSCR_EVENTS];

	uint32_t shown;                 /* the kit's: pictures given */
	uint32_t mid;                   /* both sides': at the start slot 1, not fresh; the kit owns 0, the menu 2 */
	struct menuscr_picture picture[MENUSCR_SLOTS]; /* the kit's */

	/* each side's fields */
	struct menuscr_sound sound;
	uint8_t sound_ring[MENUSCR_SOUND];
};

struct menuscr_msg {
	uint32_t kind, a;
};

static inline uint32_t menuscr_load(const uint32_t *p) { return __atomic_load_n(p, __ATOMIC_ACQUIRE); }
static inline void menuscr_store(uint32_t *p, uint32_t v) { __atomic_store_n(p, v, __ATOMIC_RELEASE); }

/* 64-bit timestamp load/store: lock-free __atomic_*_n where the host has native 64-bit atomics;
   split into two 32-bit relaxed accesses on 32-bit targets without libatomic (armel, sh4, m68k, ppc, mipsel). */
static inline uint64_t menuscr_load_ns(const menuscr_ns *p)
{
#if defined(__GCC_ATOMIC_LLONG_LOCK_FREE) && __GCC_ATOMIC_LLONG_LOCK_FREE == 2
	return __atomic_load_n(p, __ATOMIC_RELAXED);
#else
	typedef uint32_t menuscr_u32_alias __attribute__((may_alias));
	const menuscr_u32_alias *w = (const menuscr_u32_alias *)(const void *)p;
	uint32_t a = __atomic_load_n(&w[0], __ATOMIC_RELAXED);
	uint32_t b = __atomic_load_n(&w[1], __ATOMIC_RELAXED);
#if defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__
	return ((uint64_t)a << 32) | (uint64_t)b;
#else
	return ((uint64_t)b << 32) | (uint64_t)a;
#endif
#endif
}

static inline void menuscr_store_ns(menuscr_ns *p, uint64_t v)
{
#if defined(__GCC_ATOMIC_LLONG_LOCK_FREE) && __GCC_ATOMIC_LLONG_LOCK_FREE == 2
	__atomic_store_n(p, v, __ATOMIC_RELAXED);
#else
	typedef uint32_t menuscr_u32_alias __attribute__((may_alias));
	menuscr_u32_alias *w = (menuscr_u32_alias *)(void *)p;
#if defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__
	__atomic_store_n(&w[0], (uint32_t)(v >> 32), __ATOMIC_RELAXED);
	__atomic_store_n(&w[1], (uint32_t)v, __ATOMIC_RELAXED);
#else
	__atomic_store_n(&w[0], (uint32_t)v, __ATOMIC_RELAXED);
	__atomic_store_n(&w[1], (uint32_t)(v >> 32), __ATOMIC_RELAXED);
#endif
#endif
}

/* the bytes of the whole memory with slots of SLOT_BYTES (AREA: the head's, up to whole pages of 64 KiB, which every
   machine's pages divide) */
static inline uint32_t menuscr_area(void) { return (uint32_t)((sizeof(struct menuscr) + 0xFFFFu) & ~(uint64_t)0xFFFFu); }
static inline uint64_t menuscr_total(uint32_t area, uint32_t slot_bytes)
{
	return (uint64_t)area + (uint64_t)slot_bytes * MENUSCR_SLOTS;
}

/* 1 when a picture of W x H fits a slot of SLOT_BYTES (W and H are at most 65535: no wrap in 64 bits) */
static inline int menuscr_fits(uint32_t w, uint32_t h, uint32_t slot_bytes)
{
	return w && h && w <= 0xFFFF && h <= 0xFFFF && (uint64_t)w * h * 4 <= slot_bytes;
}

/* one side's own slot OWN put into MID with FLAGS (MENUSCR_FRESH from the kit, 0 from the menu) -> MID's old value */
static inline uint32_t menuscr_swap(struct menuscr *m, uint32_t own, uint32_t flags)
{
	return __atomic_exchange_n(&m->mid, own | flags, __ATOMIC_ACQ_REL);
}
#endif
