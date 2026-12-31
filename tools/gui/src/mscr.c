/* mscr.c - Lisp frontend bridge to the menu's shared screen (tools/gui/gscreen.h, window/menuscr.h).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Reuses tools/gui/gscreen.c directly so the Lisp menu shares the exact memfd/socketpair protocol,
 * 32-bit address-space halving, sound-stop-before-reconfig rule, and MENUSCR_FOCUS gating tested
 * by window_menuscr and window_menuscr_32.
 */
#include "port.h"
#ifdef GUI_MSCR_MOCK
#include "ctilrt.h"
extern uint64_t CTIL_N(mem_room)(uint32_t ea);
extern void CTIL_N(mem_copy_to)(uint32_t ea, const uint8_t *src, uint32_t n);
extern void CTIL_N(mem_copy_from)(uint8_t *dst, uint32_t ea, uint32_t n);
#elif defined(_WIN32)
#include "win32.h"
#else
#include "unix.h"
#endif
#include "gscreen.h"

#include <stdint.h>
#include <stdio.h>
#include <string.h>

#ifdef __linux__
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>
#endif

enum { MSCR_STOP_MS = 5000 };

static GScreen *mscr_g = NULL;
#ifdef __linux__
static pid_t mscr_pid = 0;
static int mscr_pfd = -1;
static int mscr_reaped = 0;
static int mscr_reaped_st = 0;
static uint64_t mscr_stop_ms = 0;
static int mscr_killed = 0;

static uint64_t mscr_now_ms(void)
{
	struct timespec ts;
	if (clock_gettime(CLOCK_MONOTONIC, &ts) != 0)
		return 1;
	return ((uint64_t)ts.tv_sec * 1000u + (uint64_t)(ts.tv_nsec / 1000000l)) | 1u;
}
#endif

static void mscr_copy_msg(uint32_t dst_ea, uint32_t dst_max, const char *msg)
{
	uint64_t room;
	size_t n;
	if (!dst_ea || dst_max == 0)
		return;
	room = CTIL_N(mem_room)(dst_ea);
	if (room == 0)
		return;
	if (dst_max > room)
		dst_max = (uint32_t)room;
	n = msg ? strlen(msg) : 0;
	if (n >= dst_max)
		n = dst_max - 1;
	if (n > 0)
		CTIL_N(mem_copy_to)(dst_ea, (const uint8_t *)msg, (uint32_t)n);
	uint8_t z = 0;
	CTIL_N(mem_copy_to)(dst_ea + (uint32_t)n, &z, 1);
}

static void mscr_snd_stop(void *arg)
{
	(void)arg;
	/* xspe_xmb_lisp builds with CTIL_AUDIO_NONE; when an audio output thread is attached,
	 * it must be stopped and joined here before gs_sound updates the shared ring parameters. */
}

int32_t CTIL_N(host_mscr_open)(uint32_t w, uint32_t h, uint32_t refresh_mhz, uint32_t dpi, uint32_t side,
			       uint32_t msg_ea, uint32_t msg_max)
{
	char msg[384] = "";
	if (mscr_g) {
		gs_close(mscr_g);
		mscr_g = NULL;
	}
	mscr_g = gs_open((int)w, (int)h, (int)refresh_mhz, (int)dpi, (int)side, msg, sizeof msg);
	mscr_copy_msg(msg_ea, msg_max, msg);
	return mscr_g ? 1 : 0;
}

int32_t CTIL_N(host_mscr_start)(uint32_t ea, uint32_t len)
{
#ifdef __linux__
	enum { MSCR_ARGS = 128, MSCR_BYTES = 16384 };
	char buf[MSCR_BYTES], *args[MSCR_ARGS], fdbuf[32];
	int fds[2] = {-1, -1}, pfd[2] = {-1, -1}, ep[2] = {-1, -1};
	uint32_t n = 0, at = 0;
	pid_t pid;
	char errb = 0;
	ssize_t nr;
	if (!mscr_g || mscr_pid > 0)
		return -2;
	if (len == 0 || len >= MSCR_BYTES || len > CTIL_N(mem_room)(ea))
		return -1;
	CTIL_N(mem_copy_from)((uint8_t *)buf, ea, len);
	buf[len] = 0;
	while (at < len && n + 3 < MSCR_ARGS) {
		args[n++] = buf + at;
		while (at < len && buf[at] != 0)
			at++;
		at++;
	}
	if (n == 0 || !args[0][0])
		return -1;
	gs_child_fds(mscr_g, fds);
	if (fds[0] < 0 || fds[1] < 0)
		return -1;
	snprintf(fdbuf, sizeof fdbuf, "%d,%d", fds[0], fds[1]);
	args[n++] = "--menu-screen";
	args[n++] = fdbuf;
	args[n] = NULL;
	if (pipe(pfd) != 0)
		return -1;
	(void)fcntl(pfd[0], F_SETFD, FD_CLOEXEC);
	(void)fcntl(pfd[1], F_SETFD, FD_CLOEXEC);
	(void)fcntl(pfd[0], F_SETFL, O_NONBLOCK);
	if (pipe(ep) != 0) {
		close(pfd[0]);
		close(pfd[1]);
		return -1;
	}
	(void)fcntl(ep[0], F_SETFD, FD_CLOEXEC);
	(void)fcntl(ep[1], F_SETFD, FD_CLOEXEC);
	fflush(stdout);
	fflush(stderr);
	pid = fork();
	if (pid == 0) {
		int none;
		(void)setpgid(0, 0);
		(void)fcntl(fds[0], F_SETFD, 0);
		(void)fcntl(fds[1], F_SETFD, 0);
		none = open("/dev/null", O_RDONLY);
		if (none >= 0) {
			(void)dup2(none, 0);
			if (none > 2)
				close(none);
		}
		(void)dup2(pfd[1], 1);
		(void)dup2(pfd[1], 2);
		execv(args[0], args);
		errb = 1;
		(void)!write(ep[1], &errb, 1);
		_exit(127);
	}
	close(pfd[1]);
	close(ep[1]);
	gs_child_started(mscr_g);
	do {
		nr = pid < 0 ? 1 : read(ep[0], &errb, 1);
	} while (nr < 0 && errno == EINTR);
	close(ep[0]);
	if (nr > 0) {
		close(pfd[0]);
		if (pid > 0)
			while (waitpid(pid, NULL, 0) < 0 && errno == EINTR)
				;
		return -1;
	}
	mscr_pid = pid;
	mscr_pfd = pfd[0];
	mscr_reaped = 0;
	mscr_reaped_st = 0;
	mscr_stop_ms = 0;
	mscr_killed = 0;
	return 0;
#else
	(void)ea, (void)len;
	return -3;
#endif
}

int32_t CTIL_N(host_mscr_read)(uint32_t ea, uint32_t max)
{
#ifdef __linux__
	uint8_t buf[4096];
	ssize_t n;
	if (mscr_pid <= 0 || mscr_pfd < 0 || max == 0 || max > CTIL_N(mem_room)(ea))
		return -1;
	do {
		n = read(mscr_pfd, buf, max < sizeof buf ? max : sizeof buf);
	} while (n < 0 && errno == EINTR);
	if (n < 0)
		return (errno == EAGAIN || errno == EWOULDBLOCK) ? 0 : -1;
	if (n == 0)
		return -1;
	CTIL_N(mem_copy_to)(ea, buf, (uint32_t)n);
	return (int32_t)n;
#else
	(void)ea, (void)max;
	return -1;
#endif
}

void CTIL_N(host_mscr_stop)(void);

int32_t CTIL_N(host_mscr_end)(void)
{
#ifdef __linux__
	int st = 0;
	if (mscr_pid <= 0)
		return -1;
	if (mscr_reaped) {
		st = mscr_reaped_st;
		mscr_reaped = 0;
	} else if (mscr_stop_ms != 0) {
		/* Menu exit / stop path: keep stdout pipe open and drained while the kit flushes saves
		 * so it does not hit SIGPIPE or block on a full pipe during its MSCR_STOP_MS window. */
		for (;;) {
			if (mscr_pfd >= 0) {
				uint8_t sink[1024];
				while (read(mscr_pfd, sink, sizeof sink) > 0)
					;
			}
			pid_t r = waitpid(mscr_pid, &st, WNOHANG);
			if (r == mscr_pid)
				break;
			if (r < 0 && errno != EINTR) {
				if (mscr_pfd >= 0) {
					close(mscr_pfd);
					mscr_pfd = -1;
				}
				mscr_pid = 0;
				mscr_stop_ms = 0;
				mscr_killed = 0;
				return -1;
			}
			CTIL_N(host_mscr_stop)();
			if (mscr_reaped) {
				st = mscr_reaped_st;
				mscr_reaped = 0;
				break;
			}
			usleep(5000);
		}
	} else {
		while (waitpid(mscr_pid, &st, 0) < 0)
			if (errno != EINTR) {
				if (mscr_pfd >= 0) {
					close(mscr_pfd);
					mscr_pfd = -1;
				}
				mscr_pid = 0;
				mscr_stop_ms = 0;
				mscr_killed = 0;
				return -1;
			}
	}
	if (mscr_pfd >= 0) {
		close(mscr_pfd);
		mscr_pfd = -1;
	}
	mscr_pid = 0;
	mscr_stop_ms = 0;
	mscr_killed = 0;
	return WIFEXITED(st) ? WEXITSTATUS(st) : 128 + WTERMSIG(st);
#else
	return -1;
#endif
}

void CTIL_N(host_mscr_stop)(void)
{
#ifdef __linux__
	if (mscr_pid <= 0 || mscr_reaped)
		return;
	if (mscr_stop_ms == 0) {
		mscr_stop_ms = mscr_now_ms();
		if (mscr_g)
			gs_ask_close(mscr_g);
	}
	{
		int st = 0;
		pid_t r = waitpid(mscr_pid, &st, WNOHANG);
		if (r == mscr_pid) {
			mscr_reaped = 1;
			mscr_reaped_st = st;
			return;
		}
	}
	{
		uint64_t now = mscr_now_ms();
		if (now - mscr_stop_ms >= (uint64_t)MSCR_STOP_MS) {
			(void)kill(-mscr_pid, mscr_killed ? SIGKILL : SIGTERM);
			mscr_killed = 1;
			mscr_stop_ms = now;
		}
	}
#else
	if (mscr_g)
		gs_ask_close(mscr_g);
#endif
}

uint32_t CTIL_N(host_mscr_shown)(void)
{
	return (uint32_t)(mscr_g && gs_shown(mscr_g) ? 1 : 0);
}

int32_t CTIL_N(host_mscr_take)(uint32_t dst_ea, uint32_t dst_w, uint32_t dst_h, uint32_t msg_ea, uint32_t msg_max)
{
	const uint32_t *px = NULL;
	int fw = 0, fh = 0, r;
	char msg[384] = "";
	uint32_t row_buf[4096];
	uint64_t need;
	uint32_t rw, rh, ox, oy, aw, ah;
	if (!mscr_g || dst_w == 0 || dst_h == 0 || dst_w > 4096)
		return 0;
	r = gs_take(mscr_g, &px, &fw, &fh, msg, sizeof msg);
	if (r < 0) {
		mscr_copy_msg(msg_ea, msg_max, msg);
		return -1;
	}
	if (r == 0 || !px || fw <= 0 || fh <= 0)
		return 0;
	need = (uint64_t)dst_w * (uint64_t)dst_h * 4u;
	if (need > CTIL_N(mem_room)(dst_ea))
		return -1;
	gs_shape(mscr_g, fw, fh, &aw, &ah);
	/* Aspect-preserving fit inside dst_w x dst_h with opaque black letterbox bars. */
	if ((uint64_t)dst_w * (uint64_t)ah <= (uint64_t)dst_h * (uint64_t)aw) {
		rw = dst_w;
		rh = (uint32_t)(((uint64_t)dst_w * (uint64_t)ah) / (uint64_t)aw);
	} else {
		rh = dst_h;
		rw = (uint32_t)(((uint64_t)dst_h * (uint64_t)aw) / (uint64_t)ah);
	}
	if (rw == 0)
		rw = 1;
	if (rh == 0)
		rh = 1;
	ox = (dst_w - rw) / 2;
	oy = (dst_h - rh) / 2;
	for (uint32_t y = 0; y < dst_h; y++) {
		if (y < oy || y >= oy + rh) {
			for (uint32_t x = 0; x < dst_w; x++)
				row_buf[x] = 0xFF000000u;
		} else {
			uint32_t sy = (uint32_t)(((uint64_t)(y - oy) * (uint64_t)fh) / (uint64_t)rh);
			const uint32_t *srow = px + (size_t)sy * (size_t)fw;
			for (uint32_t x = 0; x < ox; x++)
				row_buf[x] = 0xFF000000u;
			for (uint32_t x = 0; x < rw; x++) {
				uint32_t sx = (uint32_t)(((uint64_t)x * (uint64_t)fw) / (uint64_t)rw);
				row_buf[ox + x] = srow[sx] | 0xFF000000u;
			}
			for (uint32_t x = ox + rw; x < dst_w; x++)
				row_buf[x] = 0xFF000000u;
		}
		CTIL_N(mem_copy_to)(dst_ea + y * dst_w * 4u, (const uint8_t *)row_buf, dst_w * 4u);
	}
	return 1;
}

void CTIL_N(host_mscr_sync)(uint32_t w, uint32_t h, uint32_t refresh_mhz, uint32_t front, uint32_t bg, uint32_t pause)
{
	uint32_t clear = 0, set = 0;
	if (!mscr_g)
		return;
	gs_display(mscr_g, (int)w, (int)h, (int)refresh_mhz);
	gs_front(mscr_g, front ? 1 : 0);
	if (bg)
		set |= MENUSCR_BACKGROUND;
	else
		clear |= MENUSCR_BACKGROUND;
	if (pause)
		set |= MENUSCR_PAUSE;
	else
		clear |= MENUSCR_PAUSE;
	gs_flags(mscr_g, clear, set);
}

void CTIL_N(host_mscr_pad)(uint32_t slot, uint32_t connected, uint32_t buttons, int32_t lx, int32_t ly, int32_t rx,
			   int32_t ry, int32_t lt, int32_t rt)
{
	int16_t axes[MENUSCR_AXES];
	if (!mscr_g)
		return;
	axes[0] = (int16_t)lx;
	axes[1] = (int16_t)ly;
	axes[2] = (int16_t)rx;
	axes[3] = (int16_t)ry;
	axes[4] = (int16_t)lt;
	axes[5] = (int16_t)rt;
	gs_pad(mscr_g, (int)slot, connected ? 1 : 0, buttons, axes);
}

void CTIL_N(host_mscr_event)(uint32_t kind, uint32_t a, int32_t x, int32_t y)
{
	if (!mscr_g)
		return;
	gs_event(mscr_g, kind, a, (int)x, (int)y);
}

void CTIL_N(host_mscr_release)(void)
{
	if (mscr_g)
		gs_release(mscr_g);
}

void CTIL_N(host_mscr_sound)(void)
{
	int rate = 0, fmt = 0;
	if (!mscr_g)
		return;
	if (gs_sound(mscr_g, &rate, &fmt, mscr_snd_stop, NULL)) {
		if (rate > 0)
			gs_sound_device(mscr_g, 0, "menu built without audio output");
	}
}

void CTIL_N(host_mscr_close)(void)
{
	if (mscr_g) {
		mscr_snd_stop(NULL);
		gs_close(mscr_g);
		mscr_g = NULL;
	}
}
