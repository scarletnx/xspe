/* window.h - the window resolute: the abstract window state (src/lib/window.lisp, docs/window.md), read in place.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * One back end a build (XSPE_WINDOW_HOST, cmake/switch.cmake), chosen when the kit is built and never at run time:
 * CTIL_WINDOW_SDL winsdl.c, CTIL_WINDOW_X11 winx11.c, CTIL_WINDOW_WIN winwin.c, else none (window.c's own). Only
 * that back end's file is compiled; the GPU host's device layer (vulkan/present.c, screen/screen.c) and the input
 * back end (tools/ctil/resolute/hid) call it with no indirection.
 *
 * The state is a structure the back end writes and everything else reads in place: the description's reads are
 * the inline loads below (host-win-get, host-win-stamp, the ring's), its writes inline stores into the WANT
 * fields (host-win-want, host-win-title), which the next pump applies with the window system's calls. In a program
 * with threads the run's thread, the one that draws and the one that pumps may be three: every field that crosses
 * from one to another is read and written by the win_load and win_store below (the ring's entries: next paragraph),
 * and what the pump takes (a fit, a title) is counted by its writer and remembered by the pump, never cleared under
 * the writer. The pump (host-win-pump, CTIL_N(win_pump)) is the one call: it drains the window system without
 * waiting, updates the state through window.c's transitions (win_note) and hands what it does not use to the input
 * back end.
 *
 * The event ring: CTIL_WIN_RING entries (kind, arg, the host's monotonic nanoseconds), HEAD counting every event
 * ever noted. A reader keeps its own count, reads entries HEAD - its count back, and knows it lost the oldest when
 * that is more than CTIL_WIN_RING. HEAD is stored with release order and read with acquire order: an entry is whole
 * before HEAD counts it.
 */
#ifndef CTIL_WINDOW_H
#define CTIL_WINDOW_H

#include <stdint.h>

#include "ctilrt.h"

enum {
	CTIL_WIN_RING = 64,
	CTIL_WIN_TITLE = 384,

	/* host-win-get's WHAT (src/lib/window.lisp: win-flags ...) */
	CTIL_WIN_GET_FLAGS = 0, CTIL_WIN_GET_SIZE = 1, CTIL_WIN_GET_PIXELS = 2, CTIL_WIN_GET_SCALE = 3,
	CTIL_WIN_GET_DPI = 4, CTIL_WIN_GET_REFRESH = 5, CTIL_WIN_GET_MODE = 6, CTIL_WIN_GET_PRESENT = 7,
	CTIL_WIN_GET_RESIZES = 8, CTIL_WIN_GET_HEAD = 9, CTIL_WIN_GET_HOST = 10, CTIL_WIN_GET_WINDOWS = 11,
	CTIL_WIN_GET_DISPLAY = 12, CTIL_WIN_GET_SCREENS = 13,
	CTIL_WIN_GET_TAKER = 14,

	/* the flags */
	CTIL_WIN_OPEN = 1, CTIL_WIN_FOCUS = 2, CTIL_WIN_MINIMISED = 4, CTIL_WIN_CLOSE = 8, CTIL_WIN_OFFSCREEN = 16,
	CTIL_WIN_CURSOR_HIDDEN = 32, CTIL_WIN_CURSOR_CAPTURED = 64, CTIL_WIN_MAXIMISED = 128,
	CTIL_WIN_PAUSED = 256, /* what shows the window wants the machine to stand still (the menu's screen) */

	/* the modes */
	CTIL_WIN_WINDOWED = 0, CTIL_WIN_FULLSCREEN = 1, CTIL_WIN_BORDERLESS = 2,

	/* the present modes (the GPU host's swapchain, the picture's show): wait for the display's refresh with a
	   queue, with the newest only, or not at all */
	CTIL_WIN_FIFO = 0, CTIL_WIN_MAILBOX = 1, CTIL_WIN_IMMEDIATE = 2,

	/* the event kinds; ARG: RESIZE the pixels, w | h << 16; FOCUS, MINIMISE and MAXIMISE 0 or 1; MODE the mode;
	   SCALE the scale (q16); REFRESH mHz */
	CTIL_WIN_EV_RESIZE = 1, CTIL_WIN_EV_CLOSE = 2, CTIL_WIN_EV_FOCUS = 3, CTIL_WIN_EV_MINIMISE = 4,
	CTIL_WIN_EV_MODE = 5, CTIL_WIN_EV_SCALE = 6, CTIL_WIN_EV_REFRESH = 7, CTIL_WIN_EV_MAXIMISE = 8,

	/* host-win-want's WHAT: the mode, the present mode, the cursor (1 hidden, 2 captured: relative motion), a
	   logical size to fit (w | h << 16: that size, or the largest of its shape the display takes), and the OS
	   cursor shape (CTIL_WIN_CURSOR_*) */
	CTIL_WIN_WANT_MODE = 0, CTIL_WIN_WANT_PRESENT = 1, CTIL_WIN_WANT_CURSOR = 2, CTIL_WIN_WANT_FIT = 3,
	CTIL_WIN_WANT_SHAPE = 4,

	/* OS cursor shapes (CTIL_WIN_WANT_SHAPE) */
	CTIL_WIN_CURSOR_DEFAULT = 0, CTIL_WIN_CURSOR_POINTER = 1, CTIL_WIN_CURSOR_GRAB = 2,
	CTIL_WIN_CURSOR_GRABBING = 3, CTIL_WIN_CURSOR_TEXT = 4,

	/* host-win-stamp's WHAT: VSYNC the last shown picture's vblank (the window system's completion: X Present's
	   CompleteNotify UST, on the host's CLOCK_MONOTONIC), MSC that vblank's count (0 for none) */
	CTIL_WIN_STAMP_CLOSE = 0, CTIL_WIN_STAMP_RESIZE = 1, CTIL_WIN_STAMP_FOCUS = 2, CTIL_WIN_STAMP_VSYNC = 3,
	CTIL_WIN_STAMP_MSC = 4,

	/* win_open's flags */
	CTIL_WIN_OPEN_FULLSCREEN = 1, CTIL_WIN_OPEN_VULKAN = 2, CTIL_WIN_OPEN_PICTURE = 4, CTIL_WIN_OPEN_METAL = 8,
	CTIL_WIN_OPEN_SCANOUT = 16,

	/* the back ends, host-win-get 10 */
	CTIL_WIN_HOST_NONE = 0, CTIL_WIN_HOST_SDL = 1, CTIL_WIN_HOST_X11 = 2, CTIL_WIN_HOST_WIN = 3,
	CTIL_WIN_HOST_ANDROID = 4, CTIL_WIN_HOST_WAYLAND = 5, CTIL_WIN_HOST_LV2 = 6, CTIL_WIN_HOST_COCOA = 7,
	CTIL_WIN_HOST_KMS = 8, CTIL_WIN_HOST_MENU = 9,

	/* who takes the window system's events (win_pump), host-win-get 14 */
	CTIL_WIN_TAKER_ANY = 0, CTIL_WIN_TAKER_OPENER = 1
};

/* the X11 family (CTIL_WINDOW_X11): x11_xcb (winx11.c, CTIL_WINDOW_X11_XCB), x11_xlib (winxlib.c, which is winx11.c on
   Xlib's connection, CTIL_WINDOW_X11_XLIB), x11_raw (winxraw.c, the wire protocol of our own, CTIL_WINDOW_X11_RAW),
   x11_raw_iouring (winxraw.c + unix/uring.h, the same wire protocol on io_uring, CTIL_WINDOW_X11_RAW_IOURING) */
#if defined(CTIL_WINDOW_SDL)
#define CTIL_WIN_HOST CTIL_WIN_HOST_SDL
#elif defined(CTIL_WINDOW_COCOA)
#define CTIL_WIN_HOST CTIL_WIN_HOST_COCOA
#elif defined(CTIL_WINDOW_X11)
#define CTIL_WIN_HOST CTIL_WIN_HOST_X11
#elif defined(CTIL_WINDOW_WIN)
#define CTIL_WIN_HOST CTIL_WIN_HOST_WIN
#elif defined(CTIL_WINDOW_ANDROID)
#define CTIL_WIN_HOST CTIL_WIN_HOST_ANDROID
#elif defined(CTIL_WINDOW_WAYLAND)
#define CTIL_WIN_HOST CTIL_WIN_HOST_WAYLAND
#elif defined(CTIL_WINDOW_LV2)
#define CTIL_WIN_HOST CTIL_WIN_HOST_LV2
#elif defined(CTIL_WINDOW_KMS)
#define CTIL_WIN_HOST CTIL_WIN_HOST_KMS
#elif defined(CTIL_WINDOW_MENU)
#define CTIL_WIN_HOST CTIL_WIN_HOST_MENU
#else
#define CTIL_WIN_HOST CTIL_WIN_HOST_NONE
#endif
/* The thread that takes the window system's events: SDL's and AppKit's come to the thread that opened the window alone
   (win_pump does nothing on another). The other back ends read a connection or a queue that whichever thread shows the
   pictures may read, one at a time, or have a thread of their own for it (Win32's). */
#ifndef CTIL_WIN_TAKER
#if defined(CTIL_WINDOW_SDL) || defined(CTIL_WINDOW_COCOA)
#define CTIL_WIN_TAKER CTIL_WIN_TAKER_OPENER
#else
#define CTIL_WIN_TAKER CTIL_WIN_TAKER_ANY
#endif
#endif
/* the state is written by one thread and read by another in every program with threads: the pump is the opener's, the
   drawing thread's or Win32's own, the readers any. MS-DOS and LV2 (freestanding) have one thread for all of it */
#if __STDC_HOSTED__
#define CTIL_WIN_SHARED 1
#endif
/* 1 in a build with a window system, for the preprocessor (CTIL_WIN_HOST names an enumerator, which #if reads as 0) */
#if defined(CTIL_WINDOW_SDL) || defined(CTIL_WINDOW_X11) || defined(CTIL_WINDOW_WIN) || defined(CTIL_WINDOW_ANDROID) || \
    defined(CTIL_WINDOW_WAYLAND) || defined(CTIL_WINDOW_LV2) || defined(CTIL_WINDOW_COCOA) || defined(CTIL_WINDOW_KMS) || \
    defined(CTIL_WINDOW_MENU)
#define CTIL_WIN_SYSTEM 1
#else
#define CTIL_WIN_SYSTEM 0
#endif

/* A picture in memory (the screen resolute's, a GPU host with no window of its own: XSPE_GPU=sw ...) is stored in
 * the back end's own memory in the back end's pixel order, fixed at build time: B G R X bytes (X11's 24-bit
 * TrueColor, a Win32 DIB, Wayland's wl_shm XRGB8888, Cocoa IOSurface and Linux KMS XR24 on a little-endian host) or
 * R G B A (SDL's RGBA32 texture, Android's, the menu's screen, the none back end's, read back for a shot).
 * CTIL_WIN_PIC_BGRX says which; CTIL_WIN_PIC(c) turns the description's R-low pixel into it, one shuffle at the store, no pass of its own. */
#if defined(CTIL_WINDOW_X11) || defined(CTIL_WINDOW_WIN) || defined(CTIL_WINDOW_WAYLAND) || defined(CTIL_WINDOW_LV2) || \
    defined(CTIL_WINDOW_COCOA) || defined(CTIL_WINDOW_KMS)
#define CTIL_WIN_PIC_BGRX 1
#define CTIL_WIN_PIC(c) (((c) & 0xFF00FF00u) | ((c) & 0xFFu) << 16 | ((c) >> 16 & 0xFFu))
#else
#define CTIL_WIN_PIC_BGRX 0
#define CTIL_WIN_PIC(c) (c)
#endif

/* The windows: CTIL_WIN_N, the machine's screens in a build with XSPE_WINDOW_MUX (cmake/kit.cmake: one window a
 * screen, each with its own slot of the state), else 1. Every per-window field is an array of CTIL_WIN_N (a structure
 * of arrays: a field of all the windows together); with 1, CTIL_WIN_I folds every index to 0 and nothing of the
 * multiplexing is left in the code. The ring is the windows' one: an event's kind carries its window (bits 8-15). */
#ifndef CTIL_WIN_N
#define CTIL_WIN_N 1
#endif
#define CTIL_WIN_I(w) (CTIL_WIN_N == 1 ? 0u : (uint32_t)(w) < CTIL_WIN_N ? (uint32_t)(w) : 0u)

/* The machine's screens (XSPE_MACHINE_SCREENS, XSPE_MACHINE_SCREEN_RECTS in its machine.cmake; cmake/window.cmake):
 * CTIL_SCREENS, and each screen's place in the machine's picture (its native layout: the DS's top screen above the
 * bottom one in 256 x 384), in every build of a machine with several, multiplexed or not. 1 and no table for the
 * rest: nothing below is compiled for them. */
#ifndef CTIL_SCREENS
#define CTIL_SCREENS 1
#endif
struct ctil_win_rect {
	uint32_t x, y, w, h;
};

/* A layout (docs/window.md, "Layout"): the screens arranged for one display, W x H unscaled, AT each screen's place
 * in it; SCALE the largest whole scale it takes on the display (0: less than 1, or the display unknown). With the
 * multiplexer the windows are placed so (when no window manager places them); without it, or where the window
 * system honours none (one framebuffer: MS-DOS VBE), one picture stitches the screens so. */
enum { CTIL_LAYOUT_NATIVE = 0, CTIL_LAYOUT_ROW = 1, CTIL_LAYOUT_COLUMN = 2, CTIL_LAYOUT_COUNT = 3 };
struct ctil_win_layout {
	uint32_t kind, w, h, scale;
	struct ctil_win_rect at[CTIL_SCREENS];
};

/* a stamp, or a vblank's count: 64 bits that one load or store takes whole, on most hosts of 32 bits too, where a field
   of them may otherwise be aligned to 4 bytes alone */
typedef uint64_t ctil_win_u64 __attribute__((aligned(8)));
#if defined(CTIL_WIN_SHARED) && (UINTPTR_MAX > 0xFFFFFFFFu || __GCC_ATOMIC_LLONG_LOCK_FREE == 2)
#define CTIL_WIN_SHARED64 1
#endif

struct ctil_window_state {
	/* the display a window is on: its usable area, w | h << 16 (0 unknown: the native layout), the back end's */
	uint32_t display;
	/* what each window is: the back end's (through win_note) */
	uint32_t flags[CTIL_WIN_N], mode[CTIL_WIN_N], size[CTIL_WIN_N], pixels[CTIL_WIN_N], scale_q16[CTIL_WIN_N];
	uint32_t dpi[CTIL_WIN_N], refresh_mhz[CTIL_WIN_N], present[CTIL_WIN_N], resizes[CTIL_WIN_N];
	ctil_win_u64 close_ns[CTIL_WIN_N], resize_ns[CTIL_WIN_N], focus_ns[CTIL_WIN_N];
	/* the vsync stamp: the last completed show's vblank (UST, ns) and its count (MSC), where the window system says
	   them (x11_raw, x11_xcb with Present); no ring entry (one a frame) */
	ctil_win_u64 vsync_ns[CTIL_WIN_N], vsync_msc[CTIL_WIN_N];
	/* the ring: kind | window << 8, the argument, the stamp; HEAD the events noted ever */
	uint32_t head;
	uint16_t kind[CTIL_WIN_RING];
	uint32_t arg[CTIL_WIN_RING];
	ctil_win_u64 ns[CTIL_WIN_RING];
	/* what the run wants of each window: the description's and the device layer's, applied at the next pump.
	   WANT_SERIAL counts the stores, APPLIED the serial the pump last applied: one compare a pump when nothing
	   changed */
	uint32_t want[5][CTIL_WIN_N];
	uint32_t want_serial, applied;
	/* a fit is an order and not a state: FIT_SERIAL counts those given, FIT_APPLIED is the one the pump took last
	   (win_fit_take); WANT keeps the size */
	uint32_t fit_serial[CTIL_WIN_N], fit_applied[CTIL_WIN_N];
	/* a title: TITLE_IN collects it, TITLE_N characters so far, the writer's alone; its end copies it whole to
	   TITLE_OUT, TITLE_SERIAL odd meanwhile (0: no title yet); TITLE is the pump's own copy of the one it took last,
	   TITLE_APPLIED that one's serial (win_title_take) */
	char title_in[CTIL_WIN_N][CTIL_WIN_TITLE], title_out[CTIL_WIN_N][CTIL_WIN_TITLE], title[CTIL_WIN_N][CTIL_WIN_TITLE];
	uint32_t title_n[CTIL_WIN_N], title_serial[CTIL_WIN_N], title_applied[CTIL_WIN_N];
	/* desktop pointer hover and scroll wheel (host_pointer_hover, host_pointer_wheel):
	   ptr_hover: bit 32 inside window, bits 16..31 x (0..65535), bits 0..15 y (0..65535);
	   ptr_wheel_x, ptr_wheel_y: accumulated scroll deltas in 120ths of a notch (positive right / down) */
	ctil_win_u64 ptr_hover;
	int32_t ptr_wheel_x, ptr_wheel_y;
};
extern struct ctil_window_state CTIL_N(win);

/* ---- the description's side (src/lib/window.lisp's defhosts) ---- */

static inline uint32_t CTIL_N(win_load32)(const uint32_t *p)
{
#ifdef CTIL_WIN_SHARED
	return __atomic_load_n(p, __ATOMIC_ACQUIRE);
#else
	return *p;
#endif
}

static inline void CTIL_N(win_store32)(uint32_t *p, uint32_t v)
{
#ifdef CTIL_WIN_SHARED
	__atomic_store_n(p, v, __ATOMIC_RELEASE);
#else
	*p = v;
#endif
}

/* (on a host that has no such load the two halves may be of two stamps, for the one look that meets the store) */
static inline uint64_t CTIL_N(win_load64)(const ctil_win_u64 *p)
{
#ifdef CTIL_WIN_SHARED64
	return __atomic_load_n(p, __ATOMIC_ACQUIRE);
#else
	return *p;
#endif
}

static inline void CTIL_N(win_store64)(ctil_win_u64 *p, uint64_t v)
{
#ifdef CTIL_WIN_SHARED64
	__atomic_store_n(p, v, __ATOMIC_RELEASE);
#else
	*p = v;
#endif
}

/* one more in the count at P, which two threads may count */
static inline void CTIL_N(win_count)(uint32_t *p)
{
#ifdef CTIL_WIN_SHARED
	__atomic_add_fetch(p, 1u, __ATOMIC_RELEASE);
#else
	++*p;
#endif
}

/* window I's flags with CLEAR taken out and SET put in: the pump's and the opener's may change at once */
static inline void CTIL_N(win_flags)(uint32_t i, uint32_t clear, uint32_t set)
{
	uint32_t *p = &CTIL_N(win).flags[i];
#ifdef CTIL_WIN_SHARED
	uint32_t v = __atomic_load_n(p, __ATOMIC_RELAXED);
	while (!__atomic_compare_exchange_n(p, &v, (v & ~clear) | set, 1, __ATOMIC_RELEASE, __ATOMIC_RELAXED))
		;
#else
	*p = (*p & ~clear) | set;
#endif
}

/* window W's WHAT (CTIL_WIN_GET_*) */
static inline uint32_t CTIL_N(host_win_get)(uint32_t w, uint32_t what)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t i = CTIL_WIN_I(w);
	switch (what) {
	case CTIL_WIN_GET_FLAGS: return CTIL_N(win_load32)(&s->flags[i]);
	case CTIL_WIN_GET_SIZE: return CTIL_N(win_load32)(&s->size[i]);
	case CTIL_WIN_GET_PIXELS: return CTIL_N(win_load32)(&s->pixels[i]);
	case CTIL_WIN_GET_SCALE: return CTIL_N(win_load32)(&s->scale_q16[i]);
	case CTIL_WIN_GET_DPI: return CTIL_N(win_load32)(&s->dpi[i]);
	case CTIL_WIN_GET_REFRESH: return CTIL_N(win_load32)(&s->refresh_mhz[i]);
	case CTIL_WIN_GET_MODE: return CTIL_N(win_load32)(&s->mode[i]);
	case CTIL_WIN_GET_PRESENT: return CTIL_N(win_load32)(&s->present[i]);
	case CTIL_WIN_GET_RESIZES: return CTIL_N(win_load32)(&s->resizes[i]);
	case CTIL_WIN_GET_HEAD: return CTIL_N(win_load32)(&s->head);
	case CTIL_WIN_GET_HOST: return CTIL_WIN_HOST;
	case CTIL_WIN_GET_WINDOWS: return CTIL_WIN_N;
	case CTIL_WIN_GET_DISPLAY: return CTIL_N(win_load32)(&s->display);
	case CTIL_WIN_GET_SCREENS: return CTIL_SCREENS;
	case CTIL_WIN_GET_TAKER: return CTIL_WIN_TAKER;
	default: return 0;
	}
}

/* the stamp of window W's last close, resize or focus change (CTIL_WIN_STAMP_*), 0 for none */
static inline uint64_t CTIL_N(host_win_stamp)(uint32_t w, uint32_t what)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t i = CTIL_WIN_I(w);
	const ctil_win_u64 *p = what == CTIL_WIN_STAMP_CLOSE ? s->close_ns : what == CTIL_WIN_STAMP_RESIZE ? s->resize_ns
				: what == CTIL_WIN_STAMP_FOCUS ? s->focus_ns : what == CTIL_WIN_STAMP_VSYNC ? s->vsync_ns
				: what == CTIL_WIN_STAMP_MSC ? s->vsync_msc : 0;
	return p ? CTIL_N(win_load64)(&p[i]) : 0;
}

/* the back end's monotonic clock now, nanoseconds (its stamps') */
uint64_t CTIL_N(win_now_ns)(void);
static inline uint64_t CTIL_N(host_win_now)(void) { return CTIL_N(win_now_ns)(); }

/* the ring's event number I (counted from the first, its entry I mod CTIL_WIN_RING): its kind | window << 8 */
static inline uint32_t CTIL_N(host_win_ring_kind)(uint32_t i) { return CTIL_N(win).kind[i % CTIL_WIN_RING]; }
static inline uint32_t CTIL_N(host_win_ring_arg)(uint32_t i) { return CTIL_N(win).arg[i % CTIL_WIN_RING]; }
static inline uint64_t CTIL_N(host_win_ring_ns)(uint32_t i) { return CTIL_N(win).ns[i % CTIL_WIN_RING]; }

/* window W's WHAT (CTIL_WIN_WANT_*) is VALUE from the next pump on; a fit is asked for again by the same size */
static inline void CTIL_N(host_win_want)(uint32_t w, uint32_t what, uint32_t value)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t i = CTIL_WIN_I(w);
	if (what < 5 && (what == CTIL_WIN_WANT_FIT || CTIL_N(win_load32)(&s->want[what][i]) != value)) {
		CTIL_N(win_store32)(&s->want[what][i], value);
		if (what == CTIL_WIN_WANT_FIT)
			CTIL_N(win_count)(&s->fit_serial[i]);
		CTIL_N(win_count)(&s->want_serial);
	}
}

/* window W's title, a character a call: 0 ends it, and the next pump gives it to the window. One thread writes it */
static inline void CTIL_N(host_win_title)(uint32_t w, uint32_t c)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t i = CTIL_WIN_I(w), n = s->title_n[i], k;
	if (c) {
		if (n + 1 < CTIL_WIN_TITLE)
			s->title_in[i][s->title_n[i]++] = (char)c;
		return;
	}
	s->title_in[i][n] = 0;
	s->title_n[i] = 0;
#ifdef CTIL_WIN_SHARED
	{
		uint32_t serial = s->title_serial[i];
		__atomic_store_n(&s->title_serial[i], serial + 1, __ATOMIC_RELAXED);
		__atomic_thread_fence(__ATOMIC_RELEASE);
		for (k = 0; k <= n; k++)
			__atomic_store_n(&s->title_out[i][k], s->title_in[i][k], __ATOMIC_RELAXED);
		__atomic_store_n(&s->title_serial[i], serial + 2, __ATOMIC_RELEASE);
	}
#else
	for (k = 0; k <= n; k++)
		s->title_out[i][k] = s->title_in[i][k];
	s->title_serial[i] += 2;
#endif
}

/* the window system's events now, without waiting -> the events noted (window.c, the back end) */
uint32_t CTIL_N(host_win_pump)(void);

/* a window system's event of KIND | window << 8, as a test or a script makes one (the none back end's only
   events; every back end takes them, noted at the next pump); NS 0: the pump's now */
void CTIL_N(host_win_inject)(uint32_t kind, uint32_t arg, uint64_t ns);

/* window W opened for a program (src/lib/window.lisp, HOST-WIN-OPEN: win_open below) -> 0, or -1 said; closed */
int32_t CTIL_N(host_win_open)(uint32_t w, uint32_t width, uint32_t height, uint32_t flags);
void CTIL_N(host_win_close)(uint32_t w);

/* a program's scanout buffers (src/lib/window.lisp, HOST-WIN-SCANOUT-*, over win_scanout_get and _show below):
   buffer I of window W laid out as MODIFIER asks -> its dma-buf, or -1 said; what the back end gave by WHAT
   (CTIL_WIN_SCANOUT_STRIDE ... _SIZE: its stride, offset, layout and bytes); the show -> the release fence */
enum { CTIL_WIN_SCANOUT_STRIDE, CTIL_WIN_SCANOUT_OFFSET, CTIL_WIN_SCANOUT_MODIFIER, CTIL_WIN_SCANOUT_SIZE };
int32_t CTIL_N(host_win_scanout_get)(uint32_t w, uint32_t i, uint32_t width, uint32_t height, uint32_t fourcc,
				     uint64_t modifier);
uint64_t CTIL_N(host_win_scanout_info)(uint32_t w, uint32_t i, uint32_t what);
int32_t CTIL_N(host_win_scanout_show)(uint32_t w, uint32_t i, int32_t acquire_fence_fd);
int32_t CTIL_N(host_win_scanout_release)(uint32_t w, uint32_t i);

/* ---- the back end's side ---- */

/* the transitions (window.c): the back end's events into the state, with their stamps; a change is a ring entry,
   an event that changes nothing (a ConfigureNotify of a move) none -> 1 when noted */
int CTIL_N(win_note)(uint32_t w, uint32_t kind, uint32_t arg, uint64_t ns);
/* window I's size to fit when one was asked for since the last take, else 0: the pump's, once it can do it (a windowed
   window). The size is read after the count, so an order that comes meanwhile is a later take's, of the same or a
   newer size */
static inline uint32_t CTIL_N(win_fit_take)(uint32_t i)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t serial = CTIL_N(win_load32)(&s->fit_serial[i]);
	if (serial == s->fit_applied[i])
		return 0;
	s->fit_applied[i] = serial;
	return CTIL_N(win_load32)(&s->want[CTIL_WIN_WANT_FIT][i]);
}

/* window I's title to OUT when it is another than the one of the serial *TAKEN -> 1, *TAKEN its serial; 0: there is none,
   or one is just being written (OUT then holds no title, and a later look finds that one) */
static inline int CTIL_N(win_title_copy)(uint32_t i, uint32_t *taken, char *out)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t serial = CTIL_N(win_load32)(&s->title_serial[i]), k;
	if (serial == *taken || (serial & 1))
		return 0;
#ifdef CTIL_WIN_SHARED
	for (k = 0; k < CTIL_WIN_TITLE - 1; k++)
		if (!(out[k] = __atomic_load_n(&s->title_out[i][k], __ATOMIC_RELAXED)))
			break;
	out[k] = 0;
	__atomic_thread_fence(__ATOMIC_ACQUIRE);
	if (__atomic_load_n(&s->title_serial[i], __ATOMIC_RELAXED) != serial)
		return 0;
#else
	for (k = 0; k < CTIL_WIN_TITLE - 1 && (out[k] = s->title_out[i][k]); k++)
		;
	out[k] = 0;
#endif
	*taken = serial;
	return 1;
}

/* the same for the pump's own copy: 1 when window I has a new title, now in the state's TITLE */
static inline int CTIL_N(win_title_take)(uint32_t i)
{
	struct ctil_window_state *s = &CTIL_N(win);
	char t[CTIL_WIN_TITLE];
	uint32_t k = 0;
	if (!CTIL_N(win_title_copy)(i, &s->title_applied[i], t))
		return 0;
	do
		s->title[i][k] = t[k];
	while (t[k++]);
	return 1;
}

/* window W's slot as a window just opened, before its first event: 0, scale 1, 96 DPI; its wants and its title
   kept (a run may say them before the window opens), the ring as it is */
void CTIL_N(win_reset)(uint32_t w);
/* the injected events (host_win_inject) noted, in order -> how many changed the state; each back end's pump
   calls it first */
uint32_t CTIL_N(win_note_injected)(void);
/* (win_now_ns, above: the back end's monotonic clock, its stamps' and the input back end's, hidb_now) */

/* the logical size of PIXELS at the scale Q16: rounded to the nearest */
static inline uint32_t CTIL_N(win_logical_of)(uint32_t pixels, uint32_t q16)
{
	uint64_t w = pixels & 0xFFFF, h = pixels >> 16;
	if (q16 == 0 || q16 == 65536)
		return pixels;
	w = (w * 65536 + q16 / 2) / q16;
	h = (h * 65536 + q16 / 2) / q16;
	return (uint32_t)(w & 0xFFFF) | (uint32_t)(h & 0xFFFF) << 16;
}

/* the physical pixels of a logical size LOGICAL at the scale Q16: rounded to the nearest */
static inline uint32_t CTIL_N(win_pixels_of)(uint32_t logical, uint32_t q16)
{
	uint64_t w = logical & 0xFFFF, h = logical >> 16;
	if (q16 == 0 || q16 == 65536)
		return logical;
	w = (w * q16 + 32768) >> 16;
	h = (h * q16 + 32768) >> 16;
	return (uint32_t)(w & 0xFFFF) | (uint32_t)(h & 0xFFFF) << 16;
}

/* the usable area of the display a window opens on, logical w | h << 16 (0 unknown), noted in the state's DISPLAY
 * too; it may connect to the window system, and is asked before the first window opens (its layout: win_layout_pick).
 * The Android back ends, wayland_raw (its output's current mode) and linux_kms (the connector's mode) keep it in the
 * state alone */
#if defined(CTIL_WINDOW_ANDROID) || defined(CTIL_WINDOW_WAYLAND) || defined(CTIL_WINDOW_KMS)
static inline uint32_t CTIL_N(win_display_now)(void) { return CTIL_N(win).display; }
#else
uint32_t CTIL_N(win_display)(void);
static inline uint32_t CTIL_N(win_display_now)(void) { return CTIL_N(win_display)(); }
#endif

/* the machine's screens in its picture (CTIL_SCREEN_RECTS), and the picture's size: the rectangles' bound */
extern const struct ctil_win_rect CTIL_N(win_screens)[CTIL_SCREENS];
void CTIL_N(win_native_size)(uint32_t *w, uint32_t *h);
/* the layout for a display of DW x DH (0: unknown): of the native one, a row and a column of the screens (each
 * centred across the other axis), the one with the largest whole scale on the display, the native one on a tie;
 * when none takes scale 1, the largest fraction; written to *OUT and kept as the run's (win_layout_now) */
void CTIL_N(win_layout_pick)(uint32_t dw, uint32_t dh, struct ctil_win_layout *out);
/* the layout win_layout_pick takes from now on, by its name (native, row, column); NULL: the one that fits best -> 0;
 * -1: NAME is none of them, and the pick is free */
int CTIL_N(win_layout_ask)(const char *name);
/* the layout of KIND (CTIL_LAYOUT_*) to *OUT, kept as the run's: a platform that picks its own (MS-DOS's VBE: the
 * arrangement whose smallest mode it fills most) */
void CTIL_N(win_layout_set)(uint32_t kind, struct ctil_win_layout *out);
/* the layout picked last (the native one before any) */
const struct ctil_win_layout *CTIL_N(win_layout_now)(void);
/* the machine's one picture lies at X, Y, W x H of the window's pixels (a presenter's show_rect), W 0: all over it */
void CTIL_N(win_picture)(uint32_t x, uint32_t y, uint32_t w, uint32_t h);
/* the shape on the television, W to H, of the one picture that a back end scales into its window itself (Android's, the
 * menu's screen); 0 0: its own pixels. A console's dots are seldom square: 512 x 240 of them are 4:3 */
void CTIL_N(win_shape)(uint32_t w, uint32_t h);
/* the shape of a picture of PW x PH: win_shape's, else PW to PH (also for a layout of screens of our own) */
void CTIL_N(win_shape_of)(uint32_t pw, uint32_t ph, uint32_t *w, uint32_t *h);
/* window W's pixel (X, Y) of its WW x WH as a place in the machine's picture, 0..65535 across it each way (the
 * description's host-pointer: the DS's touch screen is its lower half) -> 0, or -1 off every screen; the input back
 * ends' mouse as a touch panel */
int CTIL_N(win_point)(uint32_t w, uint32_t x, uint32_t y, uint32_t ww, uint32_t wh, uint32_t *nx, uint32_t *ny);

/* Record desktop pointer hover position (PX, PY) in window W's pixels (mapped via win_point into 0..65535). */
static inline void CTIL_N(win_ptr_hover)(uint32_t w, int32_t px, int32_t py)
{
	uint32_t i = CTIL_WIN_I(w);
	uint32_t p = CTIL_N(win_load32)(&CTIL_N(win).pixels[i]), ww = p & 0xFFFFu, wh = p >> 16;
	uint32_t nx = 0, ny = 0;
	if (!ww || !wh) {
		CTIL_N(win_store64)(&CTIL_N(win).ptr_hover, 0);
		return;
	}
	px = px < 0 ? 0 : px >= (int32_t)ww ? (int32_t)ww - 1 : px;
	py = py < 0 ? 0 : py >= (int32_t)wh ? (int32_t)wh - 1 : py;
	if (CTIL_N(win_point)(i, (uint32_t)px, (uint32_t)py, ww, wh, &nx, &ny) == 0)
		CTIL_N(win_store64)(&CTIL_N(win).ptr_hover,
				    ((uint64_t)1u << 32) | ((uint64_t)(nx & 0xFFFFu) << 16) | (ny & 0xFFFFu));
	else
		CTIL_N(win_store64)(&CTIL_N(win).ptr_hover, 0);
}

static inline void CTIL_N(win_ptr_leave)(void)
{
	CTIL_N(win_store64)(&CTIL_N(win).ptr_hover, 0);
}

static inline void CTIL_N(win_ptr_wheel)(int32_t dx, int32_t dy)
{
#ifdef CTIL_WIN_SHARED
	if (dx)
		__atomic_fetch_add(&CTIL_N(win).ptr_wheel_x, dx, __ATOMIC_RELEASE);
	if (dy)
		__atomic_fetch_add(&CTIL_N(win).ptr_wheel_y, dy, __ATOMIC_RELEASE);
#else
	CTIL_N(win).ptr_wheel_x += dx;
	CTIL_N(win).ptr_wheel_y += dy;
#endif
}

static inline void CTIL_N(win_ptr_wheel_take)(int32_t *dx, int32_t *dy)
{
#ifdef CTIL_WIN_SHARED
	*dx = __atomic_exchange_n(&CTIL_N(win).ptr_wheel_x, 0, __ATOMIC_ACQ_REL);
	*dy = __atomic_exchange_n(&CTIL_N(win).ptr_wheel_y, 0, __ATOMIC_ACQ_REL);
#else
	*dx = CTIL_N(win).ptr_wheel_x;
	*dy = CTIL_N(win).ptr_wheel_y;
	CTIL_N(win).ptr_wheel_x = 0;
	CTIL_N(win).ptr_wheel_y = 0;
#endif
}
/* the layout picked, said once on stderr (a window host's build): the screens' places, for the run's log and the
 * window tests (tests/window/screens.py) */
void CTIL_N(win_layout_say)(void);
/* the size of window W for the machine's picture at WIDTH x HEIGHT (logical): with the multiplexer screen W's
 * share of it, without it the layout picked last at the picture's scale */
void CTIL_N(win_screen_size)(uint32_t w, uint32_t width, uint32_t height, uint32_t *ww, uint32_t *wh);
/* where window W (screen W of a multiplexer) of WIDTH x HEIGHT pixels goes on the display, as the layout picked
 * last places it: the arrangement at that window's scale, centred on the display (state's display); (0, 0) and
 * beside one another when the display is unknown. Back ends call it for a window no window manager places. */
void CTIL_N(win_place)(uint32_t w, uint32_t width, uint32_t height, int32_t *x, int32_t *y);

/* Centre a single window of outer size (win_w, win_h) in a monitor's work area [wa_left..wa_right, wa_top..wa_bottom],
 * clamping top-left inside the work area when the window is larger than it. */
static inline void ctil_win_center_in_work_area(int32_t wa_left, int32_t wa_top, int32_t wa_right, int32_t wa_bottom,
						int32_t win_w, int32_t win_h, int32_t *out_x, int32_t *out_y)
{
	int32_t x = wa_left + ((wa_right - wa_left) - win_w) / 2;
	int32_t y = wa_top + ((wa_bottom - wa_top) - win_h) / 2;
	if (x < wa_left)
		x = wa_left;
	if (y < wa_top)
		y = wa_top;
	*out_x = x;
	*out_y = y;
}

/* Fit a desired client size (w, h) into a monitor's work area of size (wa_w, wa_h) while reserving (frame_w, frame_h)
 * for non-client chrome (title bar and borders), keeping the client's aspect ratio. */
static inline void ctil_win_fit_client_in_work_area(uint32_t w, uint32_t h, int32_t wa_w, int32_t wa_h,
						    int32_t frame_w, int32_t frame_h, uint32_t *out_w, uint32_t *out_h)
{
	uint64_t cw = w ? w : 1;
	uint64_t ch = h ? h : 1;
	if (wa_w > 0 && wa_h > 0) {
		int64_t fw = frame_w > 0 ? frame_w : 0;
		int64_t fh = frame_h > 0 ? frame_h : 0;
		uint64_t aw = (int64_t)wa_w > fw ? (uint64_t)((int64_t)wa_w - fw) : 1;
		uint64_t ah = (int64_t)wa_h > fh ? (uint64_t)((int64_t)wa_h - fh) : 1;
		if (cw > aw || ch > ah) {
			if (cw * ah > ch * aw) {
				ch = ch * aw / cw;
				cw = aw;
			} else {
				cw = cw * ah / ch;
				ch = ah;
			}
		}
	}
	*out_w = cw ? (uint32_t)cw : 1;
	*out_h = ch ? (uint32_t)ch : 1;
}

/* Place a window of outer size (win_w, win_h) in a monitor's work area [wa_left..wa_right, wa_top..wa_bottom] after a
 * programmatic resize: re-centre if the user has not moved it, otherwise keep (cur_x, cur_y) clamped so the whole
 * window stays inside the work area. */
static inline void ctil_win_place_in_work_area(int32_t wa_left, int32_t wa_top, int32_t wa_right, int32_t wa_bottom,
					       int32_t cur_x, int32_t cur_y, int32_t win_w, int32_t win_h,
					       int user_moved, int32_t *out_x, int32_t *out_y)
{
	int64_t x, y;
	if (!user_moved) {
		ctil_win_center_in_work_area(wa_left, wa_top, wa_right, wa_bottom, win_w, win_h, out_x, out_y);
		return;
	}
	x = cur_x;
	y = cur_y;
	if (x + (int64_t)win_w > wa_right)
		x = (int64_t)wa_right - win_w;
	if (y + (int64_t)win_h > wa_bottom)
		y = (int64_t)wa_bottom - win_h;
	if (x < wa_left)
		x = wa_left;
	if (y < wa_top)
		y = wa_top;
	*out_x = (int32_t)x;
	*out_y = (int32_t)y;
}

/* Intersect a desktop-wide work area [wa_left..wa_right, wa_top..wa_bottom] with a single monitor's rectangle
 * [mon_left..mon_right, mon_top..mon_bottom]. Falls back to the monitor rectangle if the intersection is empty. */
static inline void ctil_win_clip_work_area(int32_t mon_left, int32_t mon_top, int32_t mon_right, int32_t mon_bottom,
					   int32_t wa_left, int32_t wa_top, int32_t wa_right, int32_t wa_bottom,
					   int32_t *out_left, int32_t *out_top, int32_t *out_right, int32_t *out_bottom)
{
	int32_t l = wa_left > mon_left ? wa_left : mon_left;
	int32_t t = wa_top > mon_top ? wa_top : mon_top;
	int32_t r = wa_right < mon_right ? wa_right : mon_right;
	int32_t b = wa_bottom < mon_bottom ? wa_bottom : mon_bottom;
	if (r <= l || b <= t) {
		l = mon_left;
		t = mon_top;
		r = mon_right;
		b = mon_bottom;
	}
	*out_left = l;
	*out_top = t;
	*out_right = r;
	*out_bottom = b;
}

/* 1 when a display is there (a window makes sense) */
int CTIL_N(win_available)(void);
/* window W (0 .. CTIL_WIN_N - 1) of WIDTH x HEIGHT (logical), with FLAGS (CTIL_WIN_OPEN_*) -> 0, or -1 said */
int CTIL_N(win_open)(uint32_t w, uint32_t width, uint32_t height, uint32_t flags);
void CTIL_N(win_close)(uint32_t w);
/* the window system's events, without waiting; the wants applied -> the events noted */
uint32_t CTIL_N(win_pump)(void);

/* a picture in memory: the back end's memory for the next picture of WIDTH x HEIGHT, rows packed, in its pixel
   order (CTIL_WIN_PIC) -> its pixels, or NULL (too large, no memory); then shown -> 0, or -1. A back end that
   cannot show one (no window) gives NULL; the screen resolute then keeps its own */
uint32_t *CTIL_N(win_pic_begin)(uint32_t w, uint32_t width, uint32_t height);
int CTIL_N(win_pic_show)(uint32_t w, uint32_t width, uint32_t height);

/* the window's native objects for a device layer or an input back end that needs them: WHAT 1 the XCB connection,
   2 the XCB window, 3 the root window, 4 the HWND, 5 the HINSTANCE, 6 the SDL_Window -> the object, or NULL where
   the back end has none */
enum { CTIL_WIN_NATIVE_XCB = 1, CTIL_WIN_NATIVE_XCB_WINDOW = 2, CTIL_WIN_NATIVE_XCB_ROOT = 3,
       CTIL_WIN_NATIVE_HWND = 4, CTIL_WIN_NATIVE_HINSTANCE = 5, CTIL_WIN_NATIVE_SDL = 6,
       CTIL_WIN_NATIVE_ANATIVEWINDOW = 7, CTIL_WIN_NATIVE_ASURFACECONTROL = 8, CTIL_WIN_NATIVE_AINPUTQUEUE = 9,
       CTIL_WIN_NATIVE_FD = 10, CTIL_WIN_NATIVE_XLIB_DISPLAY = 11,
       CTIL_WIN_NATIVE_NSWINDOW = 12, CTIL_WIN_NATIVE_NSVIEW = 13, CTIL_WIN_NATIVE_CAMETALLAYER = 14 };
void *CTIL_N(win_native)(uint32_t w, uint32_t what);

#ifdef VK_VERSION_1_0
/* the instance extensions a surface of the window needs (VK_KHR_surface and the platform's) */
const char *const *CTIL_N(win_vk_extensions)(uint32_t *count);
/* the window's surface -> 0, or -1 said */
int CTIL_N(win_vk_surface)(uint32_t w, VkInstance instance, VkSurfaceKHR *surface);
#endif

/* The other GPU hosts' hooks, declared for each back end, refused where not done (docs/window.md, "GPU hosts"):
 * a DXGI swapchain's window (dx12, XSPE_WINDOW_HOST=win), Metal's CAMetalLayer (cocoa, sdl), a raw GPU's dma-buf scanned
 * out by the window system (i915) -> 0 with *OUT set, or -1 said */
int CTIL_N(win_dxgi_hwnd)(uint32_t w, void **out);
#ifdef CTIL_WINDOW_WIN
/* a DXGI swapchain on window W (win_raw): attaches/detaches IDXGISwapChain *SWAPCHAIN (takes a COM reference via
 * AddRef and Releases it on replacement, NULL detach, or win_close; inspects DXGI_SWAP_CHAIN_DESC1 for
 * ALLOW_TEARING and FRAME_LATENCY_WAITABLE_OBJECT, configuring SetMaximumFrameLatency(1) and caching the
 * waitable handle), records a Present with its PRESENT_COUNT tagged via frame_next(), and updates frame_crtc /
 * frame_vblank from DXGI GetFrameStatistics -> 0, or -1 refused by name on stderr */
int CTIL_N(win_dxgi_swapchain)(uint32_t w, void *swapchain);
int CTIL_N(win_dxgi_presented)(uint32_t w, uint32_t present_count);
/* DXGI Flip Model + Independent Flip helpers (win_raw; refused in win_gdi):
 * - win_dxgi_tearing_supported: 1 if IDXGIFactory5::CheckFeatureSupport(DXGI_FEATURE_PRESENT_ALLOW_TEARING) is true
 * - win_dxgi_create_swapchain: creates a DXGI_SWAP_EFFECT_FLIP_DISCARD swapchain for window W's HWND on
 *   DEVICE_OR_QUEUE (using FACTORY_OR_NULL or creating one via CreateDXGIFactory1) with optional
 *   DXGI_SWAP_CHAIN_FLAG_FRAME_LATENCY_WAITABLE_OBJECT (SetMaximumFrameLatency(1) + GetFrameLatencyWaitableObject)
 *   and DXGI_SWAP_CHAIN_FLAG_ALLOW_TEARING, disables Alt+Enter (DXGI_MWA_NO_ALT_ENTER), and attaches via
 *   win_dxgi_swapchain -> 0, or -1 refused by name on stderr (win_raw owns *OUT_WAITABLE and closes it on
 *   detach or win_close; callers must not CloseHandle(*OUT_WAITABLE))
 * - win_dxgi_waitable: cached GetFrameLatencyWaitableObject HANDLE for window W's attached swapchain, or NULL
 * - win_dxgi_present_flags: DXGI_PRESENT_ALLOW_TEARING when VSYNC_OFF && swapchain has ALLOW_TEARING && !fullscreen */
int CTIL_N(win_dxgi_tearing_supported)(void);
int CTIL_N(win_dxgi_create_swapchain)(uint32_t w, void *factory_or_null, void *device_or_queue,
				      uint32_t width, uint32_t height, uint32_t format, uint32_t buffer_count,
				      int want_waitable, int want_tearing,
				      void **out_swapchain, uint32_t *out_flags, void **out_waitable);
void *CTIL_N(win_dxgi_waitable)(uint32_t w);
uint32_t CTIL_N(win_dxgi_present_flags)(uint32_t w, int vsync_off);
/* Direct kernel vsync and raster scanline via gdi32.dll D3DKMT (win_raw; refused by name in win_gdi):
 * - win_d3dkmt_wait_vblank: blocks on D3DKMTWaitForVerticalBlankEvent for window W's output, stamps win_vsync,
 *   and writes monotonic QPC ns to *OUT_NS (if non-NULL) -> 0, or -1 refused by name on stderr
 * - win_d3dkmt_scanline: queries D3DKMTGetScanLine for window W's output -> 0 with *IN_VBLANK and *SCANLINE, or -1 */
int CTIL_N(win_d3dkmt_wait_vblank)(uint32_t w, uint64_t *out_ns);
int CTIL_N(win_d3dkmt_scanline)(uint32_t w, int *in_vblank, uint32_t *scanline);
#endif
#ifdef CTIL_WINDOW_COCOA
void *CTIL_N(win_cocoa_drawable)(uint32_t w);
#endif
int CTIL_N(win_metal_layer)(uint32_t w, void **out);
int CTIL_N(win_dmabuf_present)(uint32_t w, int fd, uint32_t width, uint32_t height, uint32_t stride, uint32_t fourcc);

/* Scanout buffers the back end owns (x11 through DRI3 PixmapFromBuffers + Present, i915, android_kms, the
 * Android SurfaceControl): buffer I (0 .. 2) of window W, WIDTH x HEIGHT in FOURCC (DRM's), as a dma-buf, made at
 * the first call (again when the size, format or layout asked changes) -> 0 with its FD (the back end's: not closed by
 * the caller), STRIDE and OFFSET, its SIZE in bytes, or -1 said (a back end without them refuses). *MODIFIER is the
 * layout asked (DRM's: 0 linear, DRM_FORMAT_MOD_QCOM_COMPRESSED UBWC), then the one given, which the writer follows:
 * a back end that gives another says so. A GPU host renders into it (imported:
 * VK_EXT_external_memory_dma_buf) and shows it: buffer I shown once ACQUIRE_FENCE_FD (a sync file, -1 for none,
 * the back end's to close) signals -> the release fence (a sync file) of the buffer shown before it, the caller's
 * to wait on and close before writing that buffer again, or -1 (free now, or refused), or -2: buffer I is not there
 * (never taken, or gone with the window's surface, as an Android activity's goes behind another): take it again.
 * Then win_scanout_release(w, i) returns slot I's pending release fence (or -1 if already free / not deferred)
 * for the caller to wait on and close before writing buffer I again. No copy: the display
 * scans the buffer out, or the compositor samples it. */
int CTIL_N(win_scanout_get)(uint32_t w, uint32_t i, uint32_t width, uint32_t height, uint32_t fourcc, int *fd,
			    uint32_t *stride, uint32_t *offset, uint64_t *modifier, uint64_t *size);
int CTIL_N(win_scanout_show)(uint32_t w, uint32_t i, int acquire_fence_fd);
int CTIL_N(win_scanout_release)(uint32_t w, uint32_t i);

/* A GPU host's own dma-bufs shown with no WSI (x11_raw and x11_raw_iouring: DRI3 PixmapFromBuffers + Present;
 * wayland_raw and wayland_raw_iouring: zwp_linux_dmabuf_v1 + wp_linux_drm_syncobj_v1; linux_kms and atomic KMS:
 * PRIME_FD_TO_HANDLE + ADDFB2 + DRM_IOCTL_MODE_ATOMIC with IN_FENCE_FD; docs/window.md, "Vulkan without WSI"):
 * buffer I (0 .. 2, or 0 .. 7 on Wayland and KMS) of window W imported from FD (the caller's: not closed by the
 * back end, which takes a dup or kernel handle) of WIDTH x HEIGHT, plane 0 at OFFSET with STRIDE, FOURCC (DRM's)
 * and the DRM format MODIFIER -> 0, or -1 said; again when the buffer changes. Then shown: ACQUIRE_FENCE_FD (a sync
 * file, the back end's to close; -1 for none) latched into the compositor/display (syncobj acquire point, dma-buf
 * sync import or atomic IN_FENCE_FD; waited for only on X11 without syncobj), the buffer presented at the next
 * vblank -> 0, or -1. The buffer stays held until release (IdleNotify, syncobj release point / wl_buffer.release,
 * or flip complete): win_dmabuf_idle says without waiting -> 1 free, 0 held. Refused by WSI-only back ends. */
int CTIL_N(win_dmabuf_import)(uint32_t w, uint32_t i, int fd, uint32_t width, uint32_t height, uint32_t stride,
			      uint32_t offset, uint32_t fourcc, uint64_t modifier);
int CTIL_N(win_dmabuf_show)(uint32_t w, uint32_t i, int acquire_fence_fd);
int CTIL_N(win_dmabuf_idle)(uint32_t w, uint32_t i);

/* window W's last shown picture completed at UST_NS (CLOCK_MONOTONIC, ns), vblank MSC: the vsync stamp
   (window.c; no ring entry) */
void CTIL_N(win_vsync)(uint32_t w, uint64_t ust_ns, uint64_t msc);

#endif
