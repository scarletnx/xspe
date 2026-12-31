/* winmenu.c - the window back end on the menu's screen (XSPE_WINDOW_HOST=menu, docs/window.md "The menu's screen"): the
 * kit's pictures in memory that the menu which started it lends (menuscr.h), and the menu shows them in its own window.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * For a kit that can open no window of its own: one that the Android app's menu made on the phone with xcc links none of
 * Android's libraries, and only an activity of the app has a window. The menu gives the memory's descriptor and a
 * socket's (--menu-screen FD,FD); without them, or with a menu of another version, the window is refused with a text and
 * the run ends (src/run/machine.lisp): a game never runs where nobody sees it.
 *
 * The command ISA (docs/hostisa.md, src/hostisa/window/menu.lisp): the show swaps the slot drawn with the shared word
 * MID and sends one packet, neither waits; the pump reads the menu's words in place and the socket without a wait. The
 * menu behind another app: its pictures are not shown, and the machine runs on, as with every other window host, or
 * stands still when the menu asks for that too (a phone's does); which of the two is said. The menu gone: the socket's
 * end closes, and that is the window's close.
 *
 * Built only with XSPE_WINDOW_HOST=menu (CTIL_WINDOW_MENU).
 */
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include "window.h"
#include "winmenu.h"
#include "../common/setting.h" /* --menu-screen */

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <time.h>
#include <unistd.h>

#ifndef CTIL_WINDOW_NO_VULKAN
#include <vulkan/vulkan.h>
#endif

static struct {
	struct menuscr *m;
	uint64_t bytes;
	int sock, tried, opened;
	uint32_t back;              /* the kit's own slot */
	uint32_t display, refresh_mhz, flags; /* the menu's words as the last pump saw them */
	uint32_t width, height;     /* the picture begun in BACK */
	uint32_t shape;             /* the shape that the menu was told last, w | h << 16: the touch panel's place too */
	int too_large, gone;        /* said */
} wm = { .sock = -1 };

struct menuscr *CTIL_N(menuscr_now)(void) { return wm.opened ? wm.m : NULL; }

void CTIL_N(menuscr_tell)(uint32_t kind)
{
	struct menuscr_msg msg = { kind, 0 };
	/* a full queue has the menu's wake-up in it already, and it looks at every word then; its end closed is the
	   pump's to find */
	if (wm.sock >= 0)
		(void)!send(wm.sock, &msg, sizeof msg, MSG_DONTWAIT | MSG_NOSIGNAL);
}

uint64_t CTIL_N(win_now_ns)(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000000u + (uint64_t)ts.tv_nsec;
}

/* a window is what this kit is for: a run that asks for none says --headless */
int CTIL_N(win_available)(void) { return 1; }

static int refuse(const char *why)
{
	fprintf(stderr, "window: menu: %s\n", why);
	return -1;
}

/* the menu's memory mapped and its words checked, once -> 0, or -1 said */
static int menu_connect(void)
{
	const char *s = CTIL_N(setting)("MENU_SCREEN");
	char *end = NULL, why[256];
	long fd, sock;
	struct stat st;
	struct menuscr *m;
	uint64_t total;
	if (wm.m)
		return 0;
	if (wm.tried)
		return -1;
	wm.tried = 1;
	if (!s)
		return refuse("this kit shows its picture in the menu that starts it, and none gave it a screen "
			      "(--menu-screen): start it from the xspe app's menu (an app older than the kit's sources "
			      "has no such screen: install a newer one), or give --headless");
	fd = strtol(s, &end, 10);
	sock = end != s && *end == ',' ? strtol(end + 1, &end, 10) : -1;
	if (*end || fd < 0 || sock < 0 || fd > 0x7FFFFFFF || sock > 0x7FFFFFFF) {
		snprintf(why, sizeof why, "--menu-screen %.64s is not two descriptors, FD,FD", s);
		return refuse(why);
	}
	if (fstat((int)fd, &st)) {
		snprintf(why, sizeof why, "--menu-screen %.64s: descriptor %ld: %s", s, fd, strerror(errno));
		return refuse(why);
	}
	if ((uint64_t)st.st_size < sizeof *m) {
		snprintf(why, sizeof why, "the menu's screen has %llu bytes, and version %u has %u before its pictures",
			 (unsigned long long)st.st_size, (unsigned)MENUSCR_VERSION, (unsigned)sizeof *m);
		return refuse(why);
	}
	m = mmap(NULL, sizeof *m, PROT_READ | PROT_WRITE, MAP_SHARED, (int)fd, 0);
	if (m == MAP_FAILED) {
		snprintf(why, sizeof why, "the menu's screen does not map: %s", strerror(errno));
		return refuse(why);
	}
	/* the kit's own words first: the menu says the difference too */
	menuscr_store(&m->kit_head_bytes, (uint32_t)sizeof *m);
	menuscr_store(&m->kit_version, MENUSCR_VERSION);
	why[0] = 0;
	total = menuscr_total(m->area, m->slot_bytes);
	if (m->magic != MENUSCR_MAGIC)
		snprintf(why, sizeof why, "--menu-screen %.64s is no screen of the menu's (it begins with %08x, not %08x)", s,
			 (unsigned)m->magic, (unsigned)MENUSCR_MAGIC);
	else if (m->version != MENUSCR_VERSION || m->head_bytes != sizeof *m)
		snprintf(why, sizeof why, "the menu has version %u of the shared screen (%u bytes), this kit version %u (%u "
			 "bytes): make the kit again in the menu, or update the app", (unsigned)m->version,
			 (unsigned)m->head_bytes, (unsigned)MENUSCR_VERSION, (unsigned)sizeof *m);
	else if (m->area < sizeof *m || total > (uint64_t)st.st_size)
		snprintf(why, sizeof why, "the menu's screen has %llu bytes, and its pictures would end at %llu",
			 (unsigned long long)st.st_size, (unsigned long long)total);
	munmap(m, sizeof *m);
	if (why[0])
		return refuse(why);
	m = mmap(NULL, (size_t)total, PROT_READ | PROT_WRITE, MAP_SHARED, (int)fd, 0);
	if (m == MAP_FAILED) {
		snprintf(why, sizeof why, "the menu's screen of %llu bytes does not map: %s", (unsigned long long)total,
			 strerror(errno));
		return refuse(why);
	}
	close((int)fd);
	wm.m = m;
	wm.bytes = total;
	wm.sock = (int)sock;
	wm.back = 0;
	return 0;
}

struct menuscr *CTIL_N(menuscr_lent)(void) { return menu_connect() == 0 ? wm.m : NULL; }

uint32_t CTIL_N(win_display)(void)
{
	uint32_t d = menu_connect() == 0 ? menuscr_load(&wm.m->display) : 0;
	CTIL_N(win_store32)(&CTIL_N(win).display, d);
	return d;
}

/* the menu's words into the window's state, those that changed */
static void menu_words(uint64_t ns)
{
	struct menuscr *m = wm.m;
	uint32_t d = menuscr_load(&m->display), r = menuscr_load(&m->refresh_mhz), f = menuscr_load(&m->flags);
	if (d != wm.display) {
		wm.display = d;
		CTIL_N(win_store32)(&CTIL_N(win).display, d);
		CTIL_N(win_note)(0, CTIL_WIN_EV_RESIZE, d, ns);
		wm.shape = 0;   /* the picture's place in it is another */
	}
	if (r != wm.refresh_mhz) {
		wm.refresh_mhz = r;
		CTIL_N(win_note)(0, CTIL_WIN_EV_REFRESH, r, ns);
	}
	if ((f ^ wm.flags) & MENUSCR_FOCUS)
		CTIL_N(win_note)(0, CTIL_WIN_EV_FOCUS, (f & MENUSCR_FOCUS) != 0, ns);
	if ((f ^ wm.flags) & MENUSCR_BACKGROUND) {
		int away = (f & MENUSCR_BACKGROUND) != 0;
		CTIL_N(win_note)(0, CTIL_WIN_EV_MINIMISE, (uint32_t)away, ns);
		fprintf(stderr, "window: menu: the app is %s\n",
			!away		    ? "in front again"
			: f & MENUSCR_PAUSE ? "in the background: the machine stands still until it is back"
					    : "in the background: the machine runs on, its pictures are not shown");
	}
	if ((f ^ wm.flags) & MENUSCR_PAUSE)     /* the run loop's to obey (src/run/machine.lisp) */
		CTIL_N(win_flags)(0, f & MENUSCR_PAUSE ? 0 : CTIL_WIN_PAUSED, f & MENUSCR_PAUSE ? CTIL_WIN_PAUSED : 0);
	if (f & ~wm.flags & MENUSCR_EXIT)
		CTIL_N(win_note)(0, CTIL_WIN_EV_CLOSE, 0, ns);
	wm.flags = f;
}

/* the menu's end of the socket closed: nobody shows the pictures any more, and the run ends as at a window's close */
static void menu_gone(void)
{
	if (wm.gone)
		return;
	wm.gone = 1;
	fprintf(stderr, "window: menu: the menu that showed the pictures is gone: the run ends\n");
	CTIL_N(win_note)(0, CTIL_WIN_EV_CLOSE, 0, CTIL_N(win_now_ns)());
}

int CTIL_N(win_open)(uint32_t w, uint32_t width, uint32_t height, uint32_t flags)
{
	uint64_t ns = CTIL_N(win_now_ns)();
	uint32_t dpi;
	(void)width, (void)height;
	if (CTIL_WIN_I(w) != 0)
		return refuse("the menu's screen is one window");
	if (wm.opened)
		return 0;
	if (flags & (CTIL_WIN_OPEN_VULKAN | CTIL_WIN_OPEN_METAL))
		return refuse("the menu's screen takes pictures in memory, and no Vulkan or Metal surface is on it: a GPU host "
			      "that shows them (-DXSPE_GPU=adreno, sw)");
	if (menu_connect())
		return -1;
	CTIL_N(win_reset)(0);
	wm.display = wm.refresh_mhz = wm.flags = 0;
	menu_words(ns);
	if ((dpi = menuscr_load(&wm.m->dpi)) != 0)
		CTIL_N(win_store32)(&CTIL_N(win).dpi[0], dpi);
	CTIL_N(win_note)(0, CTIL_WIN_EV_MODE, CTIL_WIN_FULLSCREEN, ns);
	/* the show swaps in the newest picture and waits for nothing */
	CTIL_N(win_store32)(&CTIL_N(win).present[0], CTIL_WIN_MAILBOX);
	CTIL_N(win_flags)(0, 0, CTIL_WIN_OPEN);
	wm.opened = 1;
	return 0;
}

void CTIL_N(win_close)(uint32_t w)
{
	(void)w;
	if (!wm.opened)
		return;
	/* the memory stays mapped: the screen resolute still reads the picture shown last (--shot) */
	CTIL_N(win_flags)(0, CTIL_WIN_OPEN, 0);
	wm.opened = 0;
}

uint32_t CTIL_N(win_pump)(void)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t head = s->head;
	CTIL_N(win_note_injected)();
	if (wm.opened) {
		struct menuscr_msg msg;
		ssize_t n;
		menu_words(CTIL_N(win_now_ns)());
		/* the menu sends nothing in this version: the read finds its end closed */
		while ((n = recv(wm.sock, &msg, sizeof msg, MSG_DONTWAIT)) > 0)
			;
		if (n == 0 || (n < 0 && errno != EAGAIN && errno != EWOULDBLOCK && errno != EINTR))
			menu_gone();
		CTIL_N(win_title_take)(0);
	}
	return s->head - head;
}

static uint32_t *slot_pixels(uint32_t k)
{
	return (uint32_t *)(void *)((uint8_t *)wm.m + wm.m->area + (size_t)wm.m->slot_bytes * k);
}

uint32_t *CTIL_N(win_pic_begin)(uint32_t w, uint32_t width, uint32_t height)
{
	(void)w;
	if (!wm.opened)
		return NULL;
	if (!menuscr_fits(width, height, wm.m->slot_bytes)) {
		if (!wm.too_large && width && height) {
			wm.too_large = 1;
			fprintf(stderr, "window: menu: a picture of %ux%u needs %llu bytes, and the menu's screen has %u for one: it "
				"is not shown (a smaller internal resolution fits)\n", (unsigned)width, (unsigned)height,
				(unsigned long long)width * height * 4, (unsigned)wm.m->slot_bytes);
		}
		return NULL;
	}
	wm.width = width;
	wm.height = height;
	return slot_pixels(wm.back);
}

int CTIL_N(win_pic_show)(uint32_t w, uint32_t width, uint32_t height)
{
	struct menuscr_msg msg = { MENUSCR_MSG_SHOWN, 0 };
	uint32_t old, aw, ah;
	(void)w;
	if (!wm.opened || !width || width != wm.width || height != wm.height)
		return -1;
	CTIL_N(win_shape_of)(width, height, &aw, &ah);
	if (wm.shape != (aw | ah << 16)) {
		uint32_t r[4];
		wm.shape = aw | ah << 16;
		menuscr_store(&wm.m->shape, wm.shape);
		win_fit_rect(wm.display & 0xFFFF, wm.display >> 16, aw, ah, r);
		CTIL_N(win_picture)(r[0], r[1], r[2], r[3]);
	}
	wm.m->picture[wm.back].width = width;
	wm.m->picture[wm.back].height = height;
	wm.m->picture[wm.back].format = MENUSCR_RGBX8;
	wm.m->picture[wm.back].seq = menuscr_load(&wm.m->shown) + 1;
	wm.m->picture[wm.back].ns = CTIL_N(win_now_ns)();
	old = menuscr_swap(wm.m, wm.back, MENUSCR_FRESH) & 3;
	if (old >= MENUSCR_SLOTS) {
		wm.gone = 1;
		fprintf(stderr, "window: menu: the shared screen names slot %u of %u: the run ends\n", (unsigned)old,
			(unsigned)MENUSCR_SLOTS);
		CTIL_N(win_note)(0, CTIL_WIN_EV_CLOSE, 0, CTIL_N(win_now_ns)());
		return -1;
	}
	wm.back = old;
	__atomic_add_fetch(&wm.m->shown, 1, __ATOMIC_RELEASE);
	/* a full queue has the menu's wake-up in it already; its end closed is the pump's to find */
	if (send(wm.sock, &msg, sizeof msg, MSG_DONTWAIT | MSG_NOSIGNAL) < 0 && (errno == EPIPE || errno == ECONNRESET))
		menu_gone();
	return 0;
}

void *CTIL_N(win_native)(uint32_t w, uint32_t what)
{
	(void)w;
	if (what == CTIL_WIN_NATIVE_FD && wm.opened)
		return (void *)(intptr_t)(wm.sock + 1);
	return NULL;
}

#ifndef CTIL_WINDOW_NO_VULKAN
const char *const *CTIL_N(win_vk_extensions)(uint32_t *count)
{
	*count = 0;
	return NULL;
}

int CTIL_N(win_vk_surface)(uint32_t w, VkInstance instance, VkSurfaceKHR *surface)
{
	(void)w, (void)instance, (void)surface;
	return refuse("no Vulkan surface is on the menu's screen (no WSI)");
}
#endif

int CTIL_N(win_dxgi_hwnd)(uint32_t w, void **out)
{
	(void)w, (void)out;
	return -1;
}

int CTIL_N(win_metal_layer)(uint32_t w, void **out)
{
	(void)w, (void)out;
	return -1;
}

int CTIL_N(win_dmabuf_present)(uint32_t w, int fd, uint32_t width, uint32_t height, uint32_t stride, uint32_t fourcc)
{
	(void)w, (void)fd, (void)width, (void)height, (void)stride, (void)fourcc;
	return refuse("the menu's screen takes no dma-buf yet: the picture goes through the shared memory");
}

int CTIL_N(win_scanout_get)(uint32_t w, uint32_t i, uint32_t width, uint32_t height, uint32_t fourcc, int *fd,
			    uint32_t *stride, uint32_t *offset, uint64_t *modifier, uint64_t *size)
{
	(void)w, (void)i, (void)width, (void)height, (void)fourcc, (void)fd, (void)stride, (void)offset;
	(void)modifier, (void)size;
	return refuse("the menu's screen gives no scanout buffer yet: the picture goes through the shared memory");
}

int CTIL_N(win_scanout_show)(uint32_t w, uint32_t i, int acquire_fence_fd)
{
	(void)w, (void)i;
	if (acquire_fence_fd >= 0)
		close(acquire_fence_fd);
	return -1;
}

int CTIL_N(win_scanout_release)(uint32_t w, uint32_t i)
{
	(void)w, (void)i;
	return -1;
}

int CTIL_N(win_dmabuf_import)(uint32_t w, uint32_t i, int fd, uint32_t width, uint32_t height, uint32_t stride,
			      uint32_t offset, uint32_t fourcc, uint64_t modifier)
{
	(void)w, (void)i, (void)fd, (void)width, (void)height, (void)stride, (void)offset, (void)fourcc, (void)modifier;
	return refuse("the menu's screen takes no dma-buf yet: the picture goes through the shared memory");
}

int CTIL_N(win_dmabuf_show)(uint32_t w, uint32_t i, int acquire_fence_fd)
{
	(void)w, (void)i;
	if (acquire_fence_fd >= 0)
		close(acquire_fence_fd);  /* the back end's to close, refused or not (window.h) */
	return -1;
}

int CTIL_N(win_dmabuf_idle)(uint32_t w, uint32_t i)
{
	(void)w, (void)i;
	return 1;
}
