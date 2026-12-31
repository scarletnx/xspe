/* menuscr.c - the menu's screen (docs/window.md, "The menu's screen"), both sides at once: the menu's gscreen.c and
 * proc.c here, the kit's winmenu.c and hidmenu.c in a child of this same program, as the app's menu starts a kit.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The child runs a CASE and says on its output what it saw; no window, no SDL, no phone.
 */
#define _GNU_SOURCE
#include <errno.h>
#include <poll.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/resource.h>
#include <sys/socket.h>
#include <unistd.h>

#include "window.h"
#include "hid.h"
#include "../unix/menuaud.h"
#include "../../tools/gui/gscreen.h"
#include "../../tools/gui/proc.h"

static const char *given; /* the kit's --menu-screen */
const char *CTIL_N(setting)(const char *name) { return !strcmp(name, "MENU_SCREEN") ? given : NULL; }
uint64_t CTIL_N(host_real_usec)(void) { return CTIL_N(win_now_ns)() / 1000; }

void CTIL_N(hidb_pump)(void);
int CTIL_N(hidb_pad)(uint32_t slot, uint32_t *buttons, int16_t axis[6]);
const unsigned char *CTIL_N(hidb_keys)(void);
int CTIL_N(hidb_key_event)(uint32_t *event);
int CTIL_N(hidb_pointer)(uint32_t panel, uint32_t *x, uint32_t *y);

static int fails;
#define CHECK(c, ...) do { if (!(c)) { fails++; printf("FAIL %s:%d: ", __FILE__, __LINE__); printf(__VA_ARGS__); printf("\n"); } } while (0)

/* ---- the kit ---- */

/* until the menu's words bring an event of KIND: how the menu says "go on" here */
static void kit_wait(uint32_t kind)
{
	uint32_t seen = 0;
	while (!seen) {
		uint32_t h = CTIL_N(win).head, i;
		CTIL_N(hidb_pump)();
		for (i = h; i != CTIL_N(win).head; i++)
			seen |= (CTIL_N(host_win_ring_kind)(i) & 0xFF) == kind;
		usleep(1000);
	}
}

static int kit_show(uint32_t w, uint32_t h, uint32_t first)
{
	uint32_t *p = CTIL_N(win_pic_begin)(0, w, h), i;
	if (!p)
		return -1;
	for (i = 0; i < w * h; i++)
		p[i] = first + i;
	return CTIL_N(win_pic_show)(0, w, h);
}

/* N frames of a count that goes on in *AT, a period at a time as the mixer stores them -> the periods that found no room
   and were waited for, or -1 */
static int kit_sound(struct mna_out *o, uint64_t *put, uint16_t *at, unsigned periods)
{
	int waits = 0;
	while (periods--) {
		uint8_t *b = mna_begin(o, o->frag);
		if (!b) {
			waits++;
			mna_wait(o, *put + o->frag - o->bytes, *put, 1000);
			b = mna_begin(o, o->frag);
		}
		if (!b)
			return -1;
		for (unsigned i = 0; i < o->frag; i += 4, ++*at)
			b[i] = (uint8_t)*at, b[i + 1] = (uint8_t)(*at >> 8), b[i + 2] = b[i], b[i + 3] = b[i + 1];
		if (mna_commit(o, o->frag))
			return -1;
		*put += o->frag;
	}
	return waits;
}

static int kit(const char *what)
{
	uint32_t b = 0, x = 0, y = 0, e = 0, i;
	int16_t ax[6];
	int r = CTIL_N(win_open)(0, 640, 480, 0);
	setvbuf(stdout, NULL, _IOLBF, 0);
	printf("open %d available %d\n", r, CTIL_N(win_available)());
	if (r)
		return 2;
	if (!strcmp(what, "pictures")) {
		printf("display %u x %u\n", CTIL_N(win_display)() & 0xFFFF, CTIL_N(win_display)() >> 16);
		for (i = 0; i < 1000; i++) /* never waits for the menu, which takes none of the first ones */
			if (kit_show(64, 48, i << 16))
				return 3;
		printf("shown\n");
		kit_wait(CTIL_WIN_EV_CLOSE);
		printf("large %d\n", kit_show(4096, 4096, 0));
		CTIL_N(win_shape)(4, 3); /* a mode of another shape than its dots */
		printf("other %d\n", kit_show(512, 240, 7u << 16));
	} else if (!strcmp(what, "input")) {
		CTIL_N(win_shape)(4, 3);
		kit_show(512, 240, 0); /* the panel is the picture's place in the display: 4:3, whatever its dots */
		CTIL_N(hidb_pump)();   /* what came before this is not the machine's */
		printf("ready\n");
		kit_wait(CTIL_WIN_EV_CLOSE);
		r = CTIL_N(hidb_pad)(0, &b, ax);
		printf("pad0 %d %x %d %d %d %d %d %d\n", r, b, ax[0], ax[1], ax[2], ax[3], ax[4], ax[5]);
		r = CTIL_N(hidb_pad)(1, &b, ax);
		printf("pad1 %d %x\n", r, b);
		printf("pad2 %d\n", CTIL_N(hidb_pad)(2, &b, ax));
		printf("key4 %d key5 %d\n", CTIL_N(hidb_keys)()[4], CTIL_N(hidb_keys)()[5]);
		while (!CTIL_N(hidb_key_event)(&e))
			printf("event %x\n", e);
		r = CTIL_N(hidb_pointer)(0, &x, &y);
		printf("finger %d %u %u\n", r, x, y);
		r = CTIL_N(hidb_pointer)(2, &x, &y);
		printf("second %d\n", r);
		/* more events than the ring has: the fingers are up, not stuck */
		kit_wait(CTIL_WIN_EV_REFRESH);
		CTIL_N(hidb_pointer)(0, &x, &y);
		printf("after the flood %d\n", CTIL_N(hidb_pointer)(0, &x, &y));
	} else if (!strcmp(what, "dies")) {
		uint32_t *p;
		kit_show(64, 48, 1u << 16);
		p = CTIL_N(win_pic_begin)(0, 64, 48);
		for (i = 0; i < 64 * 24; i++)
			p[i] = 0xDEAD;
		kill(getpid(), SIGKILL);
	} else if (!strcmp(what, "orphan")) {
		kit_show(64, 48, 0);
		kit_wait(CTIL_WIN_EV_CLOSE); /* the menu's end closed is a close */
		printf("ended\n");
	} else if (!strcmp(what, "paused")) {
		kit_show(64, 48, 0);
		while (!(CTIL_N(host_win_get)(0, CTIL_WIN_GET_FLAGS) & CTIL_WIN_PAUSED))
			CTIL_N(hidb_pump)(), usleep(1000);
		printf("paused\n");
		while (CTIL_N(host_win_get)(0, CTIL_WIN_GET_FLAGS) & CTIL_WIN_PAUSED)
			CTIL_N(hidb_pump)(), usleep(1000);
		printf("goes on\n");
		kit_wait(CTIL_WIN_EV_CLOSE);
	} else if (!strcmp(what, "sound")) {
		static struct mna_out o;
		static uint8_t silence[4 * 4800];
		uint64_t put = 0, t;
		uint16_t at = 0;
		printf("named %d", mna_open(&o, "hw:0", 0, 48000, 480, 4));
		printf(" %s\n", o.why);
		printf("sound %d\n", mna_open(&o, NULL, 0, 48000, 480, 4));
		mna_start(&o);
		r = kit_sound(&o, &put, &at, 100); /* 1 s through a ring of 40 ms: the menu's device paces it */
		printf("waited %d\n", r > 0);
		while (mna_taken(&o, put) != put)
			usleep(1000);
		printf("all taken, underruns %d\n", mna_driver_underruns(&o));
		/* the menu stops taking here: 0.5 s of sound go in 0.5 s, not for ever, and not at once */
		kit_wait(CTIL_WIN_EV_MINIMISE);
		t = CTIL_N(win_now_ns)();
		for (i = 0; i < 5; i++)
			mna_write(&o, silence, sizeof silence);
		t = (CTIL_N(win_now_ns)() - t) / 1000000;
		printf("ran on %d\n", t > 300 && t < 5000);
		printf("rate %d\n", mna_set_rate(&o, 44100));
		at = 0, put = 0;
		kit_wait(CTIL_WIN_EV_MINIMISE);
		printf("again %d\n", kit_sound(&o, &put, &at, 50) >= 0);
		while (mna_taken(&o, put) != put)
			usleep(1000);
		mna_close(&o);
		printf("closed\n");
		kit_wait(CTIL_WIN_EV_CLOSE);
	} else if (!strcmp(what, "away")) {
		kit_show(64, 48, 0);
		kit_wait(CTIL_WIN_EV_MINIMISE);
		printf("flags %x\n", CTIL_N(host_win_get)(0, CTIL_WIN_GET_FLAGS) & (CTIL_WIN_FOCUS | CTIL_WIN_MINIMISED));
		printf("shows %d\n", kit_show(64, 48, 0));
		kit_wait(CTIL_WIN_EV_MINIMISE);
		printf("flags %x\n", CTIL_N(host_win_get)(0, CTIL_WIN_GET_FLAGS) & (CTIL_WIN_FOCUS | CTIL_WIN_MINIMISED));
		kit_wait(CTIL_WIN_EV_FOCUS);
		printf("in front %x\n", CTIL_N(host_win_get)(0, CTIL_WIN_GET_FLAGS) & (CTIL_WIN_FOCUS | CTIL_WIN_MINIMISED));
	}
	return 0;
}

/* ---- the menu ---- */

static char said[8192];
static size_t nsaid;

/* the kit's output until LINE is in it (NULL: its end) */
static void hear(int fd, const char *line)
{
	while (!line || !strstr(said, line)) {
		ssize_t n = read(fd, said + nsaid, sizeof said - 1 - nsaid);
		if (n <= 0)
			break;
		said[nsaid += (size_t)n] = 0;
	}
	CHECK(!line || strstr(said, line), "the kit did not say \"%s\", but: %s", line ? line : "", said);
}

static const char *self;

static Proc start(GScreen *g, const char *what, int *fd)
{
	char fds[32], msg[256] = "";
	int keep[2];
	gs_child_fds(g, keep);
	snprintf(fds, sizeof fds, "%d,%d", keep[0], keep[1]);
	char *argv[] = {(char *)self, "--kit", (char *)what, fds, NULL};
	Proc p = proc_start_fds(argv, NULL, PROC_MERGE, fd, NULL, keep, 2, msg, sizeof msg);
	CHECK(p, "%s", msg);
	gs_child_started(g);
	nsaid = 0, said[0] = 0;
	return p;
}

/* one packet of the kit's -> 1, 0 when its end closed */
static int packet(GScreen *g)
{
	struct menuscr_msg m;
	return recv(gs_sock(g), &m, sizeof m, 0) > 0;
}

#define SAYS(s) CHECK(strstr(said, s), "wanted \"%s\" in: %s", s, said)

static GScreen *screen(int side)
{
	char msg[256] = "";
	GScreen *g = gs_open(1280, 720, 60000, 160, side, msg, sizeof msg);
	if (!g) {
		printf("FAIL gs_open: %s\n", msg);
		exit(1);
	}
	CHECK(!msg[0], "said of a screen with room: %s", msg);
	return g;
}

/* a program with ROOM bytes of addresses left asks for pictures of SIDE dots -> the screen, or NULL, with the words */
static GScreen *cramped(size_t room, int side, char *msg, size_t msgsize)
{
	struct rlimit was, l;
	unsigned long pages = 0;
	FILE *f = fopen("/proc/self/statm", "r");
	GScreen *g;
	if (!f || fscanf(f, "%lu", &pages) != 1 || getrlimit(RLIMIT_AS, &was)) {
		printf("FAIL no size of this program\n");
		exit(1);
	}
	fclose(f);
	l = was, l.rlim_cur = (rlim_t)pages * (rlim_t)sysconf(_SC_PAGESIZE) + room;
	CHECK(!setrlimit(RLIMIT_AS, &l), "setrlimit: %s", strerror(errno));
	g = gs_open(1280, 720, 60000, 160, side, msg, msgsize);
	setrlimit(RLIMIT_AS, &was);
	return g;
}

/* the menu's device: BYTES taken in bites of BITE, each frame the count that goes on in *AT -> 0, or -1 with none for 5 s */
static int listen_to(GScreen *g, unsigned bytes, unsigned bite, uint16_t *at)
{
	int idle = 0;
	while (bytes) {
		const uint8_t *b = NULL;
		unsigned n = gs_sound_get(g, &b, bytes < bite ? bytes : bite), i;
		if (!n) {
			if (++idle == 5000)
				return -1;
			usleep(1000);
			continue;
		}
		for (idle = 0, i = 0; i < n; i += 4, ++*at)
			if ((b[i] | b[i + 1] << 8) != *at || (b[i + 2] | b[i + 3] << 8) != *at) {
				CHECK(0, "frame %u of the sound is %d %d", *at, b[i] | b[i + 1] << 8, b[i + 2] | b[i + 3] << 8);
				return -1;
			}
		gs_sound_taken(g, n, 0);
		bytes -= n;
	}
	return 0;
}

/* a device whose thread is between gs_sound_get and gs_sound_taken, with HELD bytes, when it is told to stop */
struct device {
	GScreen *g;
	unsigned held;
	int stops;
};
static void device_stop(void *arg)
{
	struct device *d = arg;
	d->stops++;
	gs_sound_taken(d->g, d->held, 0);
	d->held = 0;
}

/* the kit's next ring -> its rate */
static int ring(struct device *d, int *format)
{
	int rate = -1, stops = d->stops;
	for (int i = 0; i < 5000 && !gs_sound(d->g, &rate, format, device_stop, d); i++) {
		CHECK(d->stops == stops, "a device stopped with no new ring");
		usleep(1000);
	}
	CHECK(d->stops == stops + 1, "the device was stopped %d times", d->stops - stops);
	return rate;
}

static void words_poke(GScreen *g, uint32_t version, uint32_t head)
{
	int keep[2];
	gs_child_fds(g, keep);
	uint32_t *m = mmap(NULL, 4096, PROT_READ | PROT_WRITE, MAP_SHARED, keep[0], 0);
	m[1] = version, m[2] = head;
	munmap(m, 4096);
	CHECK(ftruncate(keep[0], 4096) && errno == EPERM, "the kit could shorten the menu's memory");
}

int main(int argc, char **argv)
{
	const uint32_t *px = NULL;
	uint32_t aw, ah;
	int fd, w, h, n, st;
	char msg[512], want[160];
	GScreen *g;
	Proc p;
	if (argc == 4 && !strcmp(argv[1], "--kit")) {
		given = argv[3];
		return kit(argv[2]);
	}
	self = argv[0];
	setvbuf(stdout, NULL, _IOLBF, 0); /* what failed is said even when the alarm ends a wait */
	signal(SIGALRM, SIG_DFL);
	alarm(60);

	/* the pictures: the newest one, whole; the kit waits for none of them to be taken */
	g = screen(1024);
	CHECK(gs_take(g, &px, &w, &h, msg, sizeof msg) == 0 && !gs_shown(g), "a picture before the kit ran");
	p = start(g, "pictures", &fd);
	hear(fd, "shown\n");
	SAYS("open 0 available 1");
	SAYS("display 1280 x 720");
	/* the time a kit has for its end: a stop asked for on an even millisecond is kept as the next one */
	CHECK(!gs_late(0, 9000, 5000) && !gs_late(1001, 1000, 5000) && !gs_late(1001, 6001, 5000) && gs_late(1001, 6002, 5000),
	      "the time for the end: %d %d", gs_late(1001, 1000, 5000), gs_late(1001, 6002, 5000));
	CHECK(gs_shown(g), "no picture counted");
	n = gs_take(g, &px, &w, &h, msg, sizeof msg);
	CHECK(n == 1 && w == 64 && h == 48 && px[0] == 999u << 16 && px[64 * 48 - 1] == (999u << 16) + 64 * 48 - 1,
	      "the newest picture: %d %dx%d %x", n, w, h, n == 1 ? (unsigned)px[0] : 0);
	CHECK(gs_take(g, &px, &w, &h, msg, sizeof msg) == 0, "the same picture twice");
	gs_shape(g, w, h, &aw, &ah);
	CHECK(aw == 64 && ah == 48, "the shape of a kit that says none: %u to %u", (unsigned)aw, (unsigned)ah);
	gs_ask_close(g);
	hear(fd, NULL);
	SAYS("large -1");
	snprintf(want, sizeof want, "a picture of 4096x4096 needs 67108864 bytes, and the menu's screen has %u", 1024u * 1024 * 4);
	SAYS(want);
	SAYS("other 0");
	n = gs_take(g, &px, &w, &h, msg, sizeof msg);
	CHECK(n == 1 && w == 512 && h == 240 && px[1] == (7u << 16) + 1, "a picture of another size: %d %dx%d", n, w, h);
	gs_shape(g, w, h, &aw, &ah);
	CHECK(aw == 4 && ah == 3, "its shape: %u to %u", (unsigned)aw, (unsigned)ah);
	st = proc_wait(p);
	CHECK(st == 0, "exit %d", st);
	while (packet(g))
		;
	close(fd);
	gs_close(g);

	/* the devices */
	g = screen(1024);
	p = start(g, "input", &fd);
	gs_event(g, MENUSCR_EV_KEY, 9 | 1u << 16, 0, 0);
	gs_event(g, MENUSCR_EV_KEY, 9, 0, 0);
	hear(fd, "ready\n");
	{
		static const int16_t ax0[6] = {-32768, 32767, 5, -6, 7, 32767}, ax1[6];
		gs_pad(g, 0, 1, CTIL_HID_SOUTH | CTIL_HID_R2, ax0);
		gs_pad(g, 1, 1, CTIL_HID_START, ax1);
		gs_event(g, MENUSCR_EV_KEY, 4 | 1u << 16 | 2u << 24, 0, 0);
		gs_event(g, MENUSCR_EV_KEY, 5 | 1u << 16, 0, 0);
		gs_event(g, MENUSCR_EV_KEY, 5, 0, 0);
		/* the picture of 512x240 is at 160,0 and 960x720 of the display: a quarter of it each way */
		gs_event(g, MENUSCR_EV_TOUCH_DOWN, 0, 400, 180);
		gs_ask_close(g);
	}
	hear(fd, "second");
	SAYS("pad1 0 8\n");
	SAYS("pad2 -1\n");
	SAYS("key4 1 key5 0\n");
	SAYS("event 2010004\nevent 10005\nevent 5\n");
	SAYS("finger 1 16"); /* 1: a finger, no mouse */
	SAYS("second -1");
	CHECK(!strstr(said, "event 10009"), "a key of before the machine ran: %s", said);
	{
		const char *q = strstr(said, "pad0 0 ");
		int a[6] = {0};
		unsigned b = 0;
		CHECK(q && sscanf(q, "pad0 0 %x %d %d %d %d %d %d", &b, a, a + 1, a + 2, a + 3, a + 4, a + 5) == 7 &&
			      (b & (CTIL_HID_SOUTH | CTIL_HID_R2)) == (CTIL_HID_SOUTH | CTIL_HID_R2) && a[2] == 5 && a[3] == -6 &&
			      a[5] == 32767, "pad 0: %s", q ? q : said);
	}
	for (n = 0; n < 2 * MENUSCR_EVENTS; n++)
		gs_event(g, MENUSCR_EV_MOUSE, 0, n, n);
	gs_display(g, 1280, 720, 90000);
	hear(fd, NULL);
	SAYS("after the flood -1");
	CHECK((st = proc_wait(p)) == 0, "exit %d: %s", st, said);
	close(fd);
	gs_close(g);

	/* the kit dies in the middle of a picture: the last whole one stays, and its end is seen */
	g = screen(1024);
	p = start(g, "dies", &fd);
	hear(fd, NULL);
	CHECK((st = proc_wait(p)) == 128 + SIGKILL, "exit %d", st);
	CHECK(packet(g) && !packet(g), "one picture's packet, then the kit's end");
	n = gs_take(g, &px, &w, &h, msg, sizeof msg);
	CHECK(n == 1 && px[0] == 1u << 16 && px[64 * 24] == (1u << 16) + 64 * 24, "the last whole picture: %d", n);
	CHECK(gs_take(g, &px, &w, &h, msg, sizeof msg) == 0, "a half picture came");
	gs_ask_close(g);
	close(fd);
	gs_close(g);

	/* the menu dies: the kit's run ends as at its window's close */
	g = screen(1024);
	p = start(g, "orphan", &fd);
	packet(g);
	gs_close(g);
	hear(fd, NULL);
	SAYS("the menu that showed the pictures is gone");
	SAYS("ended");
	CHECK((st = proc_wait(p)) == 0, "exit %d", st);
	close(fd);

	/* the app in the background: the machine runs on, which it says, and comes back; to the menu first, which had been
	   in front of the game when the app went, so the keys are not the game's until its picture has the window */
	g = screen(1024);
	p = start(g, "away", &fd);
	packet(g);
	gs_front(g, 0);
	gs_flags(g, MENUSCR_FOCUS, MENUSCR_BACKGROUND);
	hear(fd, "shows 0\n");
	snprintf(want, sizeof want, "flags %x\n", (unsigned)CTIL_WIN_MINIMISED);
	SAYS(want);
	SAYS("the app is in the background: the machine runs on");
	gs_flags(g, MENUSCR_BACKGROUND, MENUSCR_FOCUS);
	hear(fd, "in front again\nflags 0\n");
	gs_front(g, 1);
	hear(fd, NULL);
	snprintf(want, sizeof want, "in front %x\n", (unsigned)CTIL_WIN_FOCUS);
	SAYS(want);
	CHECK((st = proc_wait(p)) == 0, "exit %d", st);
	close(fd);
	gs_close(g);

	/* the flags PAUSE and EXIT: the window's state has the first, the second is its close. A phone's app that goes to the
	   background asks for the pause with it, and the words are of a machine that stands still */
	g = screen(1024);
	p = start(g, "paused", &fd);
	gs_flags(g, MENUSCR_FOCUS, MENUSCR_BACKGROUND | MENUSCR_PAUSE);
	hear(fd, "paused\n");
	SAYS("window: menu: the app is in the background: the machine stands still until it is back\n");
	CHECK(!strstr(said, "runs on"), "a machine that stands still runs on: %s", said);
	gs_flags(g, MENUSCR_BACKGROUND | MENUSCR_PAUSE, MENUSCR_FOCUS);
	hear(fd, "goes on\n");
	gs_flags(g, 0, MENUSCR_EXIT);
	hear(fd, NULL);
	CHECK((st = proc_wait(p)) == 0, "exit %d", st);
	close(fd);
	gs_close(g);

	/* the sound: every frame once and in order, at the menu's pace; no device that stands still holds the machine */
	g = screen(1024);
	p = start(g, "sound", &fd);
	{
		uint16_t at = 0;
		int f = -1;
		struct device d = {g, 0, 0};
		const uint8_t *b;
		CHECK((n = ring(&d, &f)) == 48000 && f == 0, "the ring's rate %d, format %d", n, f);
		gs_sound_device(g, 10000, NULL);
		CHECK(!listen_to(g, 100 * 480 * 4, 1000, &at), "the sound stopped at frame %u", at);
		hear(fd, "underruns 0\n");
		gs_flags(g, MENUSCR_FOCUS, MENUSCR_BACKGROUND);
		/* its thread took a piece, and has not said so yet when the kit opens the next ring */
		for (n = 0; n < 5000 && !(d.held = gs_sound_get(g, &b, 1024)); n++)
			usleep(1000);
		CHECK(d.held, "no sound after the first second");
		hear(fd, "rate 0\n");
		CHECK((n = ring(&d, &f)) == 44100 && f == 0, "the second ring's rate %d, format %d", n, f);
		gs_sound_device(g, 10000, NULL);
		gs_flags(g, MENUSCR_BACKGROUND, MENUSCR_FOCUS);
		at = 0;
		CHECK(!listen_to(g, 50 * 480 * 4, 4096, &at), "the second ring stopped at frame %u", at);
		hear(fd, "closed\n");
		CHECK((n = ring(&d, &f)) == 0, "the ended sound's rate %d", n);
	}
	gs_ask_close(g);
	hear(fd, NULL);
	SAYS("named -1 the menu's sound device has no name to choose by (--audio-dev hw:0)");
	SAYS("sound 0\nwaited 1\n");
	SAYS("the app is in the background: the menu's sound device stands still: the machine runs on without sound");
	SAYS("ran on 1\n");
	SAYS("again 1\n");
	CHECK((st = proc_wait(p)) == 0, "exit %d: %s", st, said);
	close(fd);
	gs_close(g);

	/* another version: each side says both numbers, and neither goes on */
	g = screen(1024);
	words_poke(g, 77, 1234);
	p = start(g, "pictures", &fd);
	hear(fd, NULL);
	SAYS("open -1");
	snprintf(want, sizeof want, "the menu has version 77 of the shared screen (1234 bytes), this kit version %d (%u bytes)",
		 MENUSCR_VERSION, (unsigned)sizeof(struct menuscr));
	SAYS(want);
	CHECK((st = proc_wait(p)) == 2, "exit %d", st);
	close(fd);
	gs_close(g);
	g = screen(1024);
	{
		int keep[2];
		gs_child_fds(g, keep);
		uint32_t *m = mmap(NULL, 4096, PROT_READ | PROT_WRITE, MAP_SHARED, keep[0], 0);
		m[3] = 78, m[4] = 4321; /* the kit's words */
		munmap(m, 4096);
	}
	n = gs_take(g, &px, &w, &h, msg, sizeof msg);
	snprintf(want, sizeof want, "the kit has version 78 of the shared screen (4321 bytes), this menu version %d (%u bytes)",
		 MENUSCR_VERSION, (unsigned)sizeof(struct menuscr));
	CHECK(n == -1 && strstr(msg, want), "the menu's words: %d %s", n, msg);
	gs_close(g);

	/* the pictures of a card's largest texture find no room: the largest that do, and both numbers are said */
	g = cramped((size_t)900 << 20, 16384, msg, sizeof msg);
	n = sizeof(void *) == 4 ? 4096 : 8192; /* three of 768 MiB fit in 900, and are more than an eighth of 4 GiB */
	snprintf(want, sizeof want, "the game's pictures have at most %dx%d dots, not 16384x16384: 32", n, n);
	CHECK(g && !strncmp(msg, want, strlen(want)), "a screen in 900 MiB: %s", msg);
	gs_close(g);
	g = cramped(65536, 16384, msg, sizeof msg);
	CHECK(!g && strstr(msg, "no room for pictures of 16384x16384 dots (32") && strstr(msg, "nor for any smaller"),
	      "a screen in 64 KiB: %s", msg);
	gs_close(g);

	/* no screen at all */
	fflush(stdout);
	{
		char *av[] = {argv[0], "--kit", "pictures", "", NULL};
		nsaid = 0, said[0] = 0;
		p = proc_start(av, NULL, PROC_MERGE, &fd, NULL, msg, sizeof msg);
		hear(fd, NULL);
		SAYS("open -1");
		SAYS("is not two descriptors");
		CHECK((st = proc_wait(p)) == 2, "exit %d", st);
		close(fd);
	}
	printf("menuscr: %s\n", fails ? "FAILED" : "PASS");
	return fails != 0;
}
