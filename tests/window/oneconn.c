/* oneconn.c - a raw window back end's connection between two threads: one shows pictures, the other pumps, as a
 * guest's look at its pad does. The server at the other end of a socket pair lets each buffer go at once, so its
 * answer is there before the call that showed the buffer is over.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Red when a buffer stays busy for good, and when a request reaches the server torn or out of its bounds.
 * The back end's file is included, its connection set up by hand: no display and no window.
 */
#ifndef _DEFAULT_SOURCE
#define _DEFAULT_SOURCE 1
#endif
#include <fcntl.h>
#include <pthread.h>

enum { SHOWS = 200000, SLOTS = 3, WINDOW = 0x100, BUFFER = 0x200, WIDTH = 640, HEIGHT = 480, SECONDS = 20 };

#ifdef CTIL_WINDOW_WAYLAND
#include "winwlraw.c"
#define CONN WL

/* the aim of a frame (common/hostframe.h): none here */
uint64_t CTIL_N(frame_aimed)(void) { return 0; }

static int conn_by_hand(int fd)
{
	uint32_t k;
	WL.fd = fd;
	WL.next_id = 0x1000;
	connected = opened = 1;
	surface[0] = WINDOW;
	toplevel[0] = WINDOW + 1;
	configured[0] = 1;
	cur_w[0] = WIDTH;
	cur_h[0] = HEIGHT;
	for (k = 0; k < SLOTS; k++) {
		gbufs[0][k].buffer = BUFFER + k;
		gbufs[0][k].w = WIDTH;
		gbufs[0][k].h = HEIGHT;
		gbufs[0][k].fd = -1;
	}
#ifdef CTIL_WINDOW_WAYLAND_RAW_IOURING
	WL.ev_fd = -1;
	if (uring_open(&WL.ring, WL_URING_SQ) < 0)
		return -1;
	WL.ring_open = 1;
#endif
	return 0;
}

/* a request at P, N bytes in hand -> its bytes (0: not all here yet, -1 none of ours), and in E the answer's */
static int32_t request(const uint32_t *p, uint32_t n, uint32_t *e, uint32_t *answer)
{
	static uint32_t attached;
	uint32_t len, op;
	if (n < 8)
		return 0;
	len = p[1] >> 16;
	op = p[1] & 0xFFFF;
	if (p[0] != WINDOW || !((op == WL_SURFACE_ATTACH && len == 20) || (op == WL_SURFACE_DAMAGE_BUFFER && len == 24) ||
				(op == WL_SURFACE_COMMIT && len == 8)))
		return -1;
	if (n < len)
		return 0;
	if (op == WL_SURFACE_ATTACH)
		attached = p[2];
	if (op == WL_SURFACE_ATTACH && (attached < BUFFER || attached >= BUFFER + SLOTS))
		return -1;
	if (op == WL_SURFACE_COMMIT) {
		e[0] = attached;
		e[1] = 8u << 16 | WL_BUFFER_RELEASE;
		*answer = 8;
	}
	return (int32_t)len;
}
#else
#include "winxraw.c"
#define CONN X

enum { PRESENT_MAJOR = 148 };

static int conn_by_hand(int fd)
{
	uint32_t k;
	fcntl(fd, F_SETFL, O_NONBLOCK);
	X.fd = fd;
	X.out = malloc(XR_OUT);
	X.in = malloc(XR_IN);
	X.in_cap = XR_IN;
	XF.ext[XE_PRESENT].present = 1;
	XF.ext[XE_PRESENT].major = PRESENT_MAJOR;
	connected = opened = 1;
	has_wm = 0;
	window[0] = WINDOW;
	for (k = 0; k < SLOTS; k++)
		buf_pixmap[0][k] = BUFFER + k;
#ifdef CTIL_WINDOW_X11_RAW_IOURING
	if (uring_open(&X.ring, XR_URING_SQ) < 0)
		return -1;
	X.ring_open = 1;
#endif
	return 0;
}

/* a request at Q, N bytes in hand -> its bytes (0: not all here yet, -1 none of ours), and in ANS the answer's */
static int32_t request(const uint32_t *q, uint32_t n, uint32_t *ans, uint32_t *answer)
{
	static uint32_t served;
	const uint8_t *p = (const uint8_t *)q;
	uint8_t *e = (uint8_t *)ans;
	if (n < 4)
		return 0;
	if (p[0] != PRESENT_MAJOR || p[1] != 1 || get16(p + 2) != 18)
		return -1;
	if (n < 72)
		return 0;
	if (get32(p + 4) != WINDOW || get32(p + 8) < BUFFER || get32(p + 8) >= BUFFER + SLOTS)
		return -1;
	e[0] = 35;
	e[1] = PRESENT_MAJOR;
	put16(e + 2, ++served);
	put32(e + 4, 2);
	put16(e + 8, 2);                  /* PresentIdleNotify */
	put32(e + 16, WINDOW);
	put32(e + 24, get32(p + 8));
	*answer = 40;
	return 72;
}
#endif

/* the settings a kit's platform keeps (common/setting.h): none given here */
const char *CTIL_N(setting)(const char *name) { (void)name; return NULL; }

static int server_fd, stop, torn;

static void *server(void *arg)
{
	static union { uint8_t b[1 << 18]; uint32_t w[1 << 16]; } in;
	uint32_t n = 0;
	(void)arg;
	for (;;) {
		uint32_t at = 0;
		ssize_t k = recv(server_fd, in.b + n, sizeof in.b - n, 0);
		if (k <= 0)
			return NULL;
		n += (uint32_t)k;
		for (;;) {
			uint32_t e[10] = { 0 }, answer = 0;
			int32_t len = request(in.w + at / 4, n - at, e, &answer);
			if (len < 0) {
				__atomic_store_n(&torn, 1, __ATOMIC_RELAXED);
				return NULL;
			}
			if (len == 0)
				break;
			at += (uint32_t)len;
			if (answer && send(server_fd, e, answer, MSG_NOSIGNAL) != (ssize_t)answer)
				return NULL;
		}
		memmove(in.b, in.b + at, n - at);
		n -= at;
	}
}

static void *pumps(void *arg)
{
	(void)arg;
	while (!__atomic_load_n(&stop, __ATOMIC_RELAXED))
		CTIL_N(host_win_pump)();
	return NULL;
}

int main(void)
{
	pthread_t s, p;
	int sv[2];
	uint32_t shown, next = 0, k, n;
	uint64_t start, free_ns;
	const char *fail = NULL;
	if (socketpair(AF_UNIX, SOCK_STREAM, 0, sv)) {
		perror("socketpair");
		return 1;
	}
	server_fd = sv[1];
	if (conn_by_hand(sv[0])) {
		printf("skipped: no io_uring here\n");
		return 77;
	}
	pthread_create(&s, NULL, server, NULL);
	pthread_create(&p, NULL, pumps, NULL);
	start = free_ns = CTIL_N(win_now_ns)();
	for (shown = 0; shown < SHOWS && !fail; ) {
		uint64_t now = CTIL_N(win_now_ns)();
		for (n = 0, k = next; n < SLOTS && !CTIL_N(win_dmabuf_idle)(0, k); n++)
			k = (k + 1) % SLOTS;
		if (n < SLOTS) {
			if (CTIL_N(win_dmabuf_show)(0, k, -1))
				fail = "a show was refused";
			next = (k + 1) % SLOTS;
			free_ns = now;
			shown++;
		} else if (now - free_ns > 1000000000u) {
			fail = "every buffer busy for a second";
		} else {
			CTIL_N(host_win_pump)();
		}
		if (__atomic_load_n(&torn, __ATOMIC_RELAXED))
			fail = "the server read a torn request";
		if (CONN.lost)
			fail = "the connection was lost";
		if (now - start > SECONDS * 1000000000ull)
			break;   /* a slow machine: what was shown by now is enough */
	}
	__atomic_store_n(&stop, 1, __ATOMIC_RELAXED);
	pthread_join(p, NULL);
	shutdown(sv[0], SHUT_RDWR);
	pthread_join(s, NULL);
	if (fail)
		printf("FAIL: %s, after %u shows\n", fail, shown);
	else
		printf("ok: %u shows beside another thread's pump, every buffer let go\n", shown);
	return fail != NULL;
}
