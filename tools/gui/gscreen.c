/* SPDX-License-Identifier: GPL-3.0-or-later
   gscreen.c: the screen that the menu lends to a kit (gscreen.h). The memory is a sealed memfd: the kit cannot shorten
   it under this program, and only the pages that a picture touches exist. Every number that the kit writes is checked
   before it is used: a kit that dies in the middle of a picture leaves its own slot half drawn, which nobody shows. */
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include "port.h"
#include "gscreen.h"

#include <stdio.h>

#ifdef __linux__
#include <errno.h>
#include <fcntl.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/socket.h>
#include <sys/syscall.h>
#include <time.h>
#include <unistd.h>

#ifndef MFD_CLOEXEC
#define MFD_CLOEXEC 1u
#endif
#ifndef MFD_ALLOW_SEALING
#define MFD_ALLOW_SEALING 2u
#endif
#ifndef F_ADD_SEALS
#define F_ADD_SEALS 1033
#define F_SEAL_SEAL 1
#define F_SEAL_SHRINK 2
#define F_SEAL_GROW 4
#endif

struct GScreen {
	struct menuscr *m;
	size_t bytes;
	uint32_t slot_bytes, area; /* as given: the shared words are the kit's to spoil */
	int fd, sock, kit_sock;
	uint32_t own;		   /* the slot that this side reads */
	uint32_t event_head;
	int bad;
	int front;		   /* the game has the window, not the menu: read on the system's thread too */
	struct {
		uint32_t serial, ring, frame, at, taken; /* the kit's opening as checked, where in its ring this side is */
	} snd;
};

static uint64_t now_ns(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000000u + (uint64_t)ts.tv_nsec;
}

/* the memory for three pictures of SIDE x SIDE dots -> 0, or -1 with the reason in WHY. A program of 32 bits has 4 GiB of
   addresses, and the kit maps the same memory beside its guest's: the pictures take an eighth of them at most */
static int gs_map(GScreen *g, int side, char *why, size_t whysize)
{
	uint32_t slot = ((uint32_t)side * (uint32_t)side * 4u + 0xFFFFu) & ~0xFFFFu;
	uint64_t total = menuscr_total(g->area, slot);
	void *p;
	if (total > SIZE_MAX / 8) {
		snprintf(why, whysize, "%llu bytes are more than an eighth of this program's addresses", (unsigned long long)total);
		return -1;
	}
	if (ftruncate(g->fd, (off_t)total)) {
		snprintf(why, whysize, "a shared memory of %llu bytes: %s", (unsigned long long)total, strerror(errno));
		return -1;
	}
	p = mmap(NULL, (size_t)total, PROT_READ | PROT_WRITE, MAP_SHARED, g->fd, 0);
	if (p == MAP_FAILED) {
		snprintf(why, whysize, "%llu bytes do not map: %s", (unsigned long long)total, strerror(errno));
		return -1;
	}
	g->m = p, g->bytes = (size_t)total, g->slot_bytes = slot;
	return 0;
}

GScreen *gs_open(int w, int h, int refresh_mhz, int dpi, int side, char *msg, size_t msgsize)
{
	GScreen *g = calloc(1, sizeof *g);
	int sv[2] = {-1, -1}, got;
	char why[160] = "", again[160];
	if (msgsize)
		msg[0] = 0;
	if (!g) {
		snprintf(msg, msgsize, "no memory");
		return NULL;
	}
	g->fd = g->sock = g->kit_sock = -1;
	g->front = 1;
	/* a slot holds the largest picture that can be shown; its words are 32 bits, so 32767 x 32767 at most */
	if (side < 1 || side > 32767)
		side = side < 1 ? 1 : 32767;
	g->area = menuscr_area();
	g->fd = (int)syscall(SYS_memfd_create, "xspe-screen", MFD_CLOEXEC | MFD_ALLOW_SEALING);
	if (g->fd < 0) {
		snprintf(msg, msgsize, "memfd_create: %s", strerror(errno));
		goto fail;
	}
	for (got = side; gs_map(g, got, got == side ? why : again, sizeof why); got /= 2)
		if (got == 1) {
			snprintf(msg, msgsize, "no room for pictures of %dx%d dots (%s), nor for any smaller", side, side, why);
			goto fail;
		}
	if (got != side)
		snprintf(msg, msgsize, "the game's pictures have at most %dx%d dots, not %dx%d: %s", got, got, side, side, why);
	if (fcntl(g->fd, F_ADD_SEALS, F_SEAL_SHRINK | F_SEAL_GROW | F_SEAL_SEAL)) {
		snprintf(msg, msgsize, "the shared memory cannot be sealed: %s", strerror(errno));
		goto fail;
	}
	if (socketpair(AF_UNIX, SOCK_SEQPACKET | SOCK_CLOEXEC, 0, sv)) {
		snprintf(msg, msgsize, "socketpair: %s", strerror(errno));
		goto fail;
	}
	g->sock = sv[0], g->kit_sock = sv[1];
	g->m->magic = MENUSCR_MAGIC;
	g->m->version = MENUSCR_VERSION;
	g->m->head_bytes = (uint32_t)sizeof *g->m;
	g->m->area = g->area;
	g->m->slot_bytes = g->slot_bytes;
	g->m->dpi = (uint32_t)(dpi > 0 ? dpi : 0);
	g->m->flags = MENUSCR_FOCUS;
	g->m->mid = 1; /* the kit draws in 0, this side has 2 */
	g->own = 2;
	gs_display(g, w, h, refresh_mhz);
	return g;
fail:
	gs_close(g);
	return NULL;
}

void gs_child_fds(const GScreen *g, int fds[2]) { fds[0] = g->fd, fds[1] = g->kit_sock; }

void gs_child_started(GScreen *g)
{
	if (g->fd >= 0)
		close(g->fd), g->fd = -1;
	if (g->kit_sock >= 0)
		close(g->kit_sock), g->kit_sock = -1;
}

void gs_close(GScreen *g)
{
	if (!g)
		return;
	gs_child_started(g);
	if (g->sock >= 0)
		close(g->sock);
	if (g->m)
		munmap(g->m, g->bytes);
	free(g);
}

int gs_sock(const GScreen *g) { return g->sock; }
int gs_shown(const GScreen *g) { return menuscr_load(&g->m->shown) != 0; }

int gs_take(GScreen *g, const uint32_t **px, int *w, int *h, char *msg, size_t msgsize)
{
	uint32_t v, n, old, pw, ph;
	if (g->bad)
		return -1;
	v = menuscr_load(&g->m->kit_version), n = menuscr_load(&g->m->kit_head_bytes);
	if (v && (v != MENUSCR_VERSION || n != sizeof *g->m)) {
		snprintf(msg, msgsize, "the kit has version %u of the shared screen (%u bytes), this menu version %u (%u bytes): "
			 "make the kit again, or update xspe", (unsigned)v, (unsigned)n, (unsigned)MENUSCR_VERSION,
			 (unsigned)sizeof *g->m);
		g->bad = 1;
		return -1;
	}
	if (!(menuscr_load(&g->m->mid) & MENUSCR_FRESH))
		return 0;
	old = menuscr_swap(g->m, g->own, 0);
	if ((old & ~(uint32_t)MENUSCR_FRESH) >= MENUSCR_SLOTS) {
		snprintf(msg, msgsize, "the kit names slot %u of the shared screen's %u", (unsigned)(old & ~(uint32_t)MENUSCR_FRESH),
			 (unsigned)MENUSCR_SLOTS);
		g->bad = 1;
		return -1;
	}
	g->own = old & ~(uint32_t)MENUSCR_FRESH;
	pw = menuscr_load(&g->m->picture[g->own].width), ph = menuscr_load(&g->m->picture[g->own].height);
	if (!menuscr_fits(pw, ph, g->slot_bytes)) {
		snprintf(msg, msgsize, "the kit shows a picture of %ux%u, and the shared screen has %u bytes for one", (unsigned)pw,
			 (unsigned)ph, (unsigned)g->slot_bytes);
		g->bad = 1;
		return -1;
	}
	if ((v = menuscr_load(&g->m->picture[g->own].format)) != MENUSCR_RGBX8) {
		snprintf(msg, msgsize, "the kit shows a picture of format %u, and this menu knows format %u alone", (unsigned)v,
			 (unsigned)MENUSCR_RGBX8);
		g->bad = 1;
		return -1;
	}
	*px = (const uint32_t *)(const void *)((const uint8_t *)g->m + g->area + (size_t)g->slot_bytes * g->own);
	*w = (int)pw, *h = (int)ph;
	return 1;
}

void gs_shape(const GScreen *g, int w, int h, uint32_t *aw, uint32_t *ah)
{
	uint32_t s = menuscr_load(&g->m->shape);
	int own = (s & 0xFFFF) == 0 || s >> 16 == 0;
	*aw = own ? (uint32_t)w : s & 0xFFFF;
	*ah = own ? (uint32_t)h : s >> 16;
}

int gs_sound(GScreen *g, int *rate, int *format, void (*stop)(void *arg), void *arg)
{
	struct menuscr_sound *s = &g->m->sound;
	uint32_t serial = menuscr_load(&s->serial), r, f, b, ring;
	if (serial == g->snd.serial)
		return 0;
	stop(arg);
	g->snd.serial = serial;
	g->snd.ring = 0;
	*rate = 0;
	r = menuscr_load(&s->rate), f = menuscr_load(&s->format), b = menuscr_load(&s->frame_bytes);
	ring = menuscr_load(&s->ring_bytes);
	if (b && r && r <= 768000 && f <= 3 && b == (f >= 2 ? 2u : 4u) && ring && ring <= MENUSCR_SOUND && !(ring % b)) {
		g->snd.ring = ring, g->snd.frame = b, g->snd.at = 0;
		g->snd.taken = menuscr_load(&s->base);
		*rate = (int)r, *format = (int)f;
	}
	return 1;
}

void gs_sound_device(GScreen *g, int burst_us, const char *why)
{
	struct menuscr_sound *s = &g->m->sound;
	menuscr_store(&s->burst_us, burst_us > 0 ? (uint32_t)burst_us : 0);
	snprintf(s->why, sizeof s->why, "%s", why ? why : "");
	menuscr_store(&s->taken, g->snd.taken);
	menuscr_store(&s->state, why ? MENUSCR_SOUND_NONE : MENUSCR_SOUND_PLAYS);
	menuscr_store(&s->serial_seen, g->snd.serial);
}

unsigned gs_sound_get(GScreen *g, const uint8_t **p, unsigned want)
{
	uint32_t n = menuscr_load(&g->m->sound.given) - g->snd.taken;
	/* a ring that the kit opened anew meanwhile is another device's; a count past the ring is no count */
	if (!g->snd.ring || menuscr_load(&g->m->sound.serial) != g->snd.serial || n > g->snd.ring)
		return 0;
	if (n > want)
		n = want;
	if (n > g->snd.ring - g->snd.at)
		n = g->snd.ring - g->snd.at;
	n -= n % g->snd.frame;
	*p = g->m->sound_ring + g->snd.at;
	return n;
}

void gs_sound_taken(GScreen *g, unsigned n, int last)
{
	if (n) {
		g->snd.at = (g->snd.at + n) % g->snd.ring;
		g->snd.taken += n;
		menuscr_store(&g->m->sound.taken, g->snd.taken);
	}
	if (last && g->snd.taken != menuscr_load(&g->m->sound.base))
		menuscr_store(&g->m->sound.dry, menuscr_load(&g->m->sound.dry) + 1);
}

void gs_display(GScreen *g, int w, int h, int refresh_mhz)
{
	uint32_t uw = w < 0 ? 0 : w > 0xFFFF ? 0xFFFF : (uint32_t)w, uh = h < 0 ? 0 : h > 0xFFFF ? 0xFFFF : (uint32_t)h;
	menuscr_store(&g->m->display, uw | uh << 16);
	menuscr_store(&g->m->refresh_mhz, (uint32_t)(refresh_mhz > 0 ? refresh_mhz : 0));
}

void gs_flags(GScreen *g, uint32_t clear, uint32_t set)
{
	/* the back end's thread and its system's (the app goes to the background) write it, each change whole */
	uint32_t old = __atomic_load_n(&g->m->flags, __ATOMIC_SEQ_CST), f;
	do
		f = (old & ~clear) | (set & ~(__atomic_load_n(&g->front, __ATOMIC_SEQ_CST) ? 0 : (uint32_t)MENUSCR_FOCUS));
	while (!__atomic_compare_exchange_n(&g->m->flags, &old, f, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST));
	/* the menu came in front meanwhile, and took the focus away before this gave it */
	if ((f & MENUSCR_FOCUS) && !__atomic_load_n(&g->front, __ATOMIC_SEQ_CST))
		__atomic_fetch_and(&g->m->flags, ~(uint32_t)MENUSCR_FOCUS, __ATOMIC_SEQ_CST);
}

void gs_front(GScreen *g, int front)
{
	__atomic_store_n(&g->front, front, __ATOMIC_SEQ_CST);
	gs_flags(g, front ? 0 : MENUSCR_FOCUS, front ? MENUSCR_FOCUS : 0);
}

void gs_pad(GScreen *g, int slot, int connected, uint32_t buttons, const int16_t axis[MENUSCR_AXES])
{
	if (slot < 0 || slot >= MENUSCR_PADS)
		return;
	struct menuscr_pad *p = &g->m->pad[slot];
	for (int i = 0; i < MENUSCR_AXES; i++)
		__atomic_store_n(&p->axis[i], connected ? axis[i] : 0, __ATOMIC_RELAXED);
	__atomic_store_n(&p->ns, now_ns(), __ATOMIC_RELAXED);
	menuscr_store(&p->buttons, connected ? buttons : 0);
	menuscr_store(&p->connected, connected != 0);
}

void gs_event(GScreen *g, uint32_t kind, uint32_t a, int x, int y)
{
	struct menuscr_event *e = &g->m->event[g->event_head % MENUSCR_EVENTS];
	e->kind = kind, e->a = a, e->x = x, e->y = y, e->ns = now_ns();
	if (kind == MENUSCR_EV_KEY && (a & 0xFFFF) < MENUSCR_KEYS)
		__atomic_store_n(&g->m->keys[a & 0xFFFF], (uint8_t)(a >> 16 & 1), __ATOMIC_RELAXED);
	menuscr_store(&g->m->event_head, ++g->event_head);
}

void gs_release(GScreen *g)
{
	for (uint32_t k = 0; k < MENUSCR_KEYS; k++)
		if (g->m->keys[k])
			gs_event(g, MENUSCR_EV_KEY, k, 0, 0);
	gs_event(g, MENUSCR_EV_TOUCH_CANCEL, 0, 0, 0);
	gs_event(g, MENUSCR_EV_MOUSE, 0, 0, 0);
	for (int i = 0; i < MENUSCR_PADS; i++)
		if (menuscr_load(&g->m->pad[i].connected)) {
			static const int16_t still[MENUSCR_AXES];
			gs_pad(g, i, 1, 0, still);
		}
}

void gs_ask_close(GScreen *g) { gs_flags(g, 0, MENUSCR_EXIT); }

#else /* no memfd, no such kits */

GScreen *gs_open(int w, int h, int refresh_mhz, int dpi, int side, char *msg, size_t msgsize)
{
	(void)w, (void)h, (void)refresh_mhz, (void)dpi, (void)side;
	snprintf(msg, msgsize, "a kit that shows its picture in the menu runs on Linux and Android only");
	return NULL;
}
void gs_child_fds(const GScreen *g, int fds[2]) { (void)g, fds[0] = fds[1] = -1; }
void gs_child_started(GScreen *g) { (void)g; }
void gs_close(GScreen *g) { (void)g; }
int gs_sock(const GScreen *g) { return (void)g, -1; }
int gs_shown(const GScreen *g) { return (void)g, 0; }
int gs_take(GScreen *g, const uint32_t **px, int *w, int *h, char *msg, size_t msgsize)
{
	(void)g, (void)px, (void)w, (void)h;
	snprintf(msg, msgsize, "no screen");
	return -1;
}
void gs_shape(const GScreen *g, int w, int h, uint32_t *aw, uint32_t *ah)
{
	(void)g, *aw = (uint32_t)w, *ah = (uint32_t)h;
}
int gs_sound(GScreen *g, int *rate, int *format, void (*stop)(void *arg), void *arg)
{
	return (void)g, (void)rate, (void)format, (void)stop, (void)arg, 0;
}
void gs_sound_device(GScreen *g, int burst_us, const char *why) { (void)g, (void)burst_us, (void)why; }
unsigned gs_sound_get(GScreen *g, const uint8_t **p, unsigned want) { return (void)g, (void)p, (void)want, 0; }
void gs_sound_taken(GScreen *g, unsigned n, int last) { (void)g, (void)n, (void)last; }
void gs_display(GScreen *g, int w, int h, int refresh_mhz) { (void)g, (void)w, (void)h, (void)refresh_mhz; }
void gs_flags(GScreen *g, uint32_t clear, uint32_t set) { (void)g, (void)clear, (void)set; }
void gs_front(GScreen *g, int front) { (void)g, (void)front; }
void gs_pad(GScreen *g, int slot, int connected, uint32_t buttons, const int16_t axis[MENUSCR_AXES])
{
	(void)g, (void)slot, (void)connected, (void)buttons, (void)axis;
}
void gs_event(GScreen *g, uint32_t kind, uint32_t a, int x, int y) { (void)g, (void)kind, (void)a, (void)x, (void)y; }
void gs_release(GScreen *g) { (void)g; }
void gs_ask_close(GScreen *g) { (void)g; }
#endif
