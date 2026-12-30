/* evdev.c - the evdev input back end (XSPE_INPUT_HOST=evdev: rooted Android, bare Linux, FreeBSD's evdev(4);
 * also compiled with CTIL_EVDEV_PADS_ONLY as the gamepad layer of x11_raw_evdev and wayland_raw_evdev): the
 * abstract HID state (tools/ctil/resolute/hid) from the kernel's input devices, /dev/input/event* [LINUX-INPUT]
 * [LINUX-GAMEPAD] (docs/hid.md, "Back ends"; docs/android.md, "Input").
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The devices: --input-dev (paths, comma separated), else every /dev/input/event0 to event31 that opens. Each is
 * opened read-only and non-blocking; its kind is asked once (EVIOCGBIT): a keyboard (it has KEY_A), a gamepad
 * (BTN_SOUTH), a touch panel (ABS_MT_POSITION_X, or ABS_X with BTN_TOUCH), or, where the device does not answer
 * (a pipe in a test), all of them. --input-grab 1 takes each one alone (EVIOCGRAB: no other reader, the console
 * and SurfaceFlinger's InputReader included). Its stamps are asked on CLOCK_MONOTONIC (EVIOCSCLOCKID), the clock of
 * hidb_now, so that an event's age is a subtraction.
 *
 * The pump (one call, never a wait): each device read until EAGAIN, in batches of 64 events. The poll that a
 * multiplexed wait would want is each device's descriptor (evdev_fds), named for the command ISA (docs/hostisa.md).
 *
 * In place: the keyboard's state is the array down[] by HID usage, written by each key event and read by the state as
 * its keys (hidb_keys); a key's usage comes from its Linux code by the table below [HID-UT]. A gamepad's buttons and
 * axes are kept by slot as the events leave them, and read at the guest's sample. The slots: slot 0 is the first
 * gamepad and the keyboard as a pad (hidsdl.c's keys); slot k the (k+1)th gamepad, in the order the devices opened.
 *
 * With CTIL_HIDRAW_EVDEV (x11_raw_hidraw, wayland_raw_hidraw) it is pads-only and looks for no device itself: hidraw.c
 * hands it the event node and the slot of each pad whose hidraw node doesn't open (evdev_pad_take, hid/evpad.h).
 *
 * Built only with XSPE_INPUT_HOST=evdev (CTIL_INPUT_EVDEV).
 */
#define _GNU_SOURCE
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <time.h>
#include <unistd.h>

#if defined(__FreeBSD__) || defined(__DragonFly__)
#include <dev/evdev/input.h>
#else
#include <linux/input.h>
#endif
/* A 32-bit target with a 64-bit time_t has no member `time` in struct input_event: these two names are the
   members, whatever their spelling. Headers older than Linux 4.16 and FreeBSD's may lack them. */
#ifndef input_event_sec
#define input_event_sec time.tv_sec
#define input_event_usec time.tv_usec
#endif

#include "../hid/hid.h"
#include "../common/setting.h" /* --input-dev, --input-grab: the platform's store */
#ifdef CTIL_HIDRAW_EVDEV
#include "../hid/evpad.h"
#ifndef CTIL_EVDEV_PADS_ONLY
#define CTIL_EVDEV_PADS_ONLY
#endif
#endif

#ifndef BTN_SOUTH
#define BTN_SOUTH 0x130
#define BTN_EAST 0x131
#define BTN_NORTH 0x133
#define BTN_WEST 0x134
#endif
/* what a kernel's headers before 2.6.30 (multitouch) and 3.4 (EVIOCSCLOCKID) do not have [LINUX-INPUT]: an old
   NDK's (r10e's android-3) */
#ifndef ABS_MT_SLOT
#define ABS_MT_SLOT 0x2f
#endif
#ifndef ABS_MT_POSITION_X
#define ABS_MT_POSITION_X 0x35
#define ABS_MT_POSITION_Y 0x36
#endif
#ifndef ABS_MT_TRACKING_ID
#define ABS_MT_TRACKING_ID 0x39
#endif
#ifndef EVIOCSCLOCKID
#define EVIOCSCLOCKID _IOW('E', 0xa0, int)
#endif
#ifndef BTN_DPAD_UP
#define BTN_DPAD_UP 0x220
#define BTN_DPAD_DOWN 0x221
#define BTN_DPAD_LEFT 0x222
#define BTN_DPAD_RIGHT 0x223
#endif

enum { EVDEV_MAX = 32, EVDEV_KEYBOARD = 1, EVDEV_PAD = 2, EVDEV_TOUCH = 4 };

#ifndef CTIL_EVDEV_PADS_ONLY
#include "../hid/hidevdev.h"
#include "../hid/touchslots.h"
#endif

/* the abstract buttons (src/lib/hid.lisp *HID-CONTROLS*), as hidsdl.c's */
enum { SELECT = 0x01, L3 = 0x02, R3 = 0x04, START = 0x08, UP = 0x10, RIGHT = 0x20, DOWN = 0x40, LEFT = 0x80,
       L2 = 0x100, R2 = 0x200, L1 = 0x400, R1 = 0x800, TRIANGLE = 0x1000, CIRCLE = 0x2000, CROSS = 0x4000,
       SQUARE = 0x8000, HOME = 0x10000 };

/* the Linux gamepad's buttons by place [LINUX-GAMEPAD] */
static const struct { uint16_t code; uint32_t bit; } evdev_buttons[] = {
	{BTN_SOUTH, CROSS}, {BTN_EAST, CIRCLE}, {BTN_WEST, SQUARE}, {BTN_NORTH, TRIANGLE}, {BTN_TL, L1}, {BTN_TR, R1},
	{BTN_TL2, L2}, {BTN_TR2, R2}, {BTN_SELECT, SELECT}, {BTN_START, START}, {BTN_MODE, HOME}, {BTN_THUMBL, L3},
	{BTN_THUMBR, R3}, {BTN_DPAD_UP, UP}, {BTN_DPAD_DOWN, DOWN}, {BTN_DPAD_LEFT, LEFT}, {BTN_DPAD_RIGHT, RIGHT},
};

#ifndef CTIL_EVDEV_PADS_ONLY
/* the keyboard as slot 0's pad, as hidsdl.c's (usages) */
static const struct { uint8_t usage; uint32_t bit; } evdev_keypad[] = {
	{0x52, UP}, {0x51, DOWN}, {0x50, LEFT}, {0x4F, RIGHT}, {0x1B, CROSS}, {0x06, CIRCLE}, {0x1D, SQUARE},
	{0x19, TRIANGLE}, {0x14, L1}, {0x08, R1}, {0x1E, L2}, {0x20, R2}, {0x09, L3}, {0x0B, R3}, {0x28, START},
	{0x2A, SELECT},
};
#endif

static struct {
	int n;
#ifdef CTIL_HIDRAW_EVDEV
	struct ctil_evpad map[EVDEV_MAX];
#else
	int opened, pads;
#endif
	int fd[EVDEV_MAX], kind[EVDEV_MAX], slot[EVDEV_MAX];
	int32_t lo[EVDEV_MAX][64], hi[EVDEV_MAX][64];
	uint32_t buttons[CTIL_HID_SLOTS];
	int16_t axis[CTIL_HID_SLOTS][6];
	uint64_t stamp[CTIL_HID_SLOTS];
#ifndef CTIL_EVDEV_PADS_ONLY
	unsigned char down[CTIL_HID_KEYS];
	uint32_t key_q[256];
	unsigned key_at, key_n;
	int32_t tx, ty;
	struct ctil_touch_state touch;
	int mt_slot[EVDEV_MAX], mt_used[EVDEV_MAX];
	int32_t mt_x[EVDEV_MAX][CTIL_TOUCH_MAX], mt_y[EVDEV_MAX][CTIL_TOUCH_MAX];
	int panel_orient; /* 0 normal, 1 right-side-up (90 CW), 2 upside-down (180), 3 left-side-up (90 CCW) */
#endif
} ev;

#ifndef CTIL_EVDEV_PADS_ONLY
static uint64_t evdev_clock(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000000u + (uint64_t)ts.tv_nsec;
}

#ifdef __linux__
static int evdev_orient_from_str(const char *s)
{
	if (!strncmp(s, "Right Side Up", 13))
		return 1;
	if (!strncmp(s, "Upside Down", 11))
		return 2;
	if (!strncmp(s, "Left Side Up", 12))
		return 3;
	return 0;
}
#endif

/* Read Linux DRM connector panel_orientation from sysfs (no device-specific checks) */
static int evdev_probe_orient(void)
{
#ifdef __linux__
	DIR *d = opendir("/sys/class/drm");
	struct dirent *de;
	int orient = 0;
	if (!d)
		return 0;
	while ((de = readdir(d)) != NULL) {
		char path[320], buf[64];
		int fd;
		ssize_t r;
		if (strncmp(de->d_name, "card", 4) != 0 || !strchr(de->d_name, '-'))
			continue;
		if (snprintf(path, sizeof path, "/sys/class/drm/%s/panel_orientation", de->d_name) >= (int)sizeof path)
			continue;
		fd = open(path, O_RDONLY | O_CLOEXEC);
		if (fd < 0)
			continue;
		r = read(fd, buf, sizeof buf - 1);
		close(fd);
		if (r > 0) {
			buf[r] = 0;
			orient = evdev_orient_from_str(buf);
			if (orient)
				break;
		}
	}
	closedir(d);
	return orient;
#else
	return 0;
#endif
}

static void evdev_orient_apply(int orient, uint32_t *x, uint32_t *y)
{
	uint32_t ox = *x, oy = *y;
	switch (orient) {
	case 1: *x = oy; *y = 65535u - ox; break;          /* Right Side Up (90 CW) */
	case 2: *x = 65535u - ox; *y = 65535u - oy; break; /* Upside Down (180) */
	case 3: *x = 65535u - oy; *y = ox; break;          /* Left Side Up (90 CCW) */
	default: break;
	}
}

void CTIL_N(evdev_set_orient)(int orient)
{
	ev.panel_orient = orient;
}
#endif

static int bit_of(const unsigned long *bits, unsigned n)
{
	return (int)(bits[n / (8 * sizeof(long))] >> (n % (8 * sizeof(long))) & 1);
}

/* the device's kind, and its axes' ranges */
static int evdev_kind(int i)
{
	unsigned long evb[(EV_MAX + 8 * sizeof(long)) / (8 * sizeof(long))] = { 0 };
	unsigned long keyb[(KEY_MAX + 8 * sizeof(long)) / (8 * sizeof(long))] = { 0 };
	unsigned long absb[(ABS_MAX + 8 * sizeof(long)) / (8 * sizeof(long))] = { 0 };
	int fd = ev.fd[i], k = 0, a;
	for (a = 0; a < 64; a++) {
		ev.lo[i][a] = -32768;
		ev.hi[i][a] = 32767;
	}
	if (ioctl(fd, EVIOCGBIT(0, sizeof evb), evb) < 0)
		return EVDEV_KEYBOARD | EVDEV_PAD | EVDEV_TOUCH;  /* it does not say (a pipe): all */
	if (bit_of(evb, EV_KEY))
		ioctl(fd, EVIOCGBIT(EV_KEY, sizeof keyb), keyb);
	if (bit_of(evb, EV_ABS))
		ioctl(fd, EVIOCGBIT(EV_ABS, sizeof absb), absb);
	if (bit_of(keyb, KEY_A))
		k |= EVDEV_KEYBOARD;
	if (bit_of(keyb, BTN_SOUTH))
		k |= EVDEV_PAD;
	if (bit_of(absb, ABS_MT_POSITION_X) || (bit_of(absb, ABS_X) && bit_of(keyb, BTN_TOUCH)))
		k |= EVDEV_TOUCH;
	for (a = 0; a < 64 && a <= ABS_MAX; a++) {
		struct input_absinfo ai;
		if (bit_of(absb, (unsigned)a) && ioctl(fd, EVIOCGABS(a), &ai) == 0 && ai.maximum > ai.minimum) {
			ev.lo[i][a] = ai.minimum;
			ev.hi[i][a] = ai.maximum;
		}
	}
	return k;
}

/* PATH opened as device ev.n, which it is once evdev_keep counts it -> 0, or the errno */
static int evdev_try(const char *path)
{
	int fd, i = ev.n, clk = CLOCK_MONOTONIC;
	if (i == EVDEV_MAX)
		return EMFILE;
	if ((fd = open(path, O_RDONLY | O_NONBLOCK | O_CLOEXEC)) < 0)
		return errno;
	ev.fd[i] = fd;
	ioctl(fd, EVIOCSCLOCKID, &clk);
	ev.kind[i] = evdev_kind(i);
	return 0;
}

static void evdev_keep(const char *path, int slot)
{
	const char *grab = CTIL_N(setting)("INPUT_GRAB");
	if (grab && !strcmp(grab, "1") && ioctl(ev.fd[ev.n], EVIOCGRAB, 1) < 0)
		fprintf(stderr, CTIL_NAME ": input: %s: EVIOCGRAB: %s (read beside its other readers)\n", path,
			strerror(errno));
	ev.slot[ev.n++] = slot;
}

#ifdef CTIL_HIDRAW_EVDEV

int CTIL_N(evdev_pad_take)(const char *path, uint32_t slot, const struct ctil_evpad *map)
{
	int e = evdev_try(path);
	if (e)
		return e;
	ev.kind[ev.n] = EVDEV_PAD;      /* hidraw.c chose the node: a pad without BTN_SOUTH (a joystick) too */
	ev.map[ev.n] = *map;
	evdev_keep(path, (int)slot);
	return 0;
}

#else

static void evdev_add(const char *path)
{
	int i = ev.n;
	if (evdev_try(path))
		return;
#ifdef CTIL_EVDEV_PADS_ONLY
	ev.kind[i] &= EVDEV_PAD;
#endif
	if (!ev.kind[i]) {
		close(ev.fd[i]);
		return;
	}
	evdev_keep(path, (ev.kind[i] & EVDEV_PAD) && ev.pads < CTIL_HID_SLOTS ? ev.pads++ : -1);
}

static void evdev_open(void)
{
	const char *list = CTIL_N(setting)("INPUT_DEV");
	char path[256];
	int i;
	ev.opened = 1;
#ifndef CTIL_EVDEV_PADS_ONLY
	ev.panel_orient = evdev_probe_orient();
#endif
	if (list && *list) {
		while (*list) {
			size_t n = strcspn(list, ",");
			if (n && n < sizeof path) {
				memcpy(path, list, n);
				path[n] = 0;
				evdev_add(path);
			}
			list += n + (list[n] == ',');
		}
	} else
		for (i = 0; i < EVDEV_MAX; i++) {
			snprintf(path, sizeof path, "/dev/input/event%d", i);
			evdev_add(path);
		}
#ifdef CTIL_EVDEV_PADS_ONLY
	if (!ev.n && list && *list)
		fprintf(stderr, CTIL_NAME ": input: no evdev gamepad opened (%s)\n", list);
#else
	if (!ev.n)
		fprintf(stderr, CTIL_NAME ": input: no evdev device opened (%s): the pad script alone\n",
			list && *list ? list : "/dev/input/event*: root, or the input group");
#endif
}

#endif

/* an axis's value as the state's: sticks -32768..32767, triggers 0..32767 */
static int16_t evdev_scale(int i, int a, int32_t v, int trigger)
{
	int64_t lo = ev.lo[i][a], hi = ev.hi[i][a], s;
	if (v < lo)
		v = (int32_t)lo;
	if (v > hi)
		v = (int32_t)hi;
	if (trigger)
		return (int16_t)((v - lo) * 32767 / (hi - lo));
	s = (int64_t)(v - lo) * 65535 / (hi - lo) - 32768;
	return (int16_t)s;
}

#ifndef CTIL_EVDEV_PADS_ONLY
/* the finger in slot SL of device I, a number of its own among all devices' */
static uint32_t evdev_finger(int i, int sl)
{
	return (uint32_t)(i * CTIL_TOUCH_MAX + sl + 1);
}
#endif

static void evdev_key(int i, unsigned code, int value, uint64_t ns)
{
	int s = ev.slot[i];
	size_t b;
#ifndef CTIL_EVDEV_PADS_ONLY
	if ((ev.kind[i] & EVDEV_KEYBOARD) && code < 256 && ctil_usage_of_evdev[code] && value != 2) {
		uint8_t u = ctil_usage_of_evdev[code];
		ev.down[u] = value != 0;
		ev.stamp[0] = ns;
		if (ev.key_n < 256) {
			uint32_t mods = 0;
			unsigned m;
			for (m = 0; m < 8; m++)
				mods |= ev.down[0xE0 + m] ? 1u << m : 0;
			ev.key_q[(ev.key_at + ev.key_n++) & 255] = u | (value ? 1u << 16 : 0) | mods << 24;
		}
	}
	if (code == BTN_TOUCH && (ev.kind[i] & EVDEV_TOUCH)) {
		if (!ev.mt_used[i]) {
			if (value)
				ctil_touch_down(&ev.touch, evdev_finger(i, 0), 0, ev.tx, ev.ty);
			else
				ctil_touch_up(&ev.touch, evdev_finger(i, 0));
		}
	}
#endif
	if (s < 0)
		return;
#ifdef CTIL_HIDRAW_EVDEV
	if (ev.map[i].numbered) {
		for (b = 0; b < (size_t)ev.map[i].keys; b++)
			if (ev.map[i].key[b].code == code) {
				if (value)
					ev.buttons[s] |= ev.map[i].key[b].bit;
				else
					ev.buttons[s] &= ~ev.map[i].key[b].bit;
				ev.stamp[s] = ns;
			}
		return;
	}
#endif
	for (b = 0; b < sizeof evdev_buttons / sizeof evdev_buttons[0]; b++)
		if (evdev_buttons[b].code == code) {
			if (value)
				ev.buttons[s] |= evdev_buttons[b].bit;
			else
				ev.buttons[s] &= ~evdev_buttons[b].bit;
			ev.stamp[s] = ns;
		}
}

static void evdev_abs(int i, unsigned code, int32_t value, uint64_t ns)
{
	int s = ev.slot[i];
#ifndef CTIL_EVDEV_PADS_ONLY
	if (ev.kind[i] & EVDEV_TOUCH) {
		if (code == ABS_MT_SLOT) {
			ev.mt_slot[i] = value;
			return;
		}
		if ((code == ABS_MT_TRACKING_ID || code == ABS_MT_POSITION_X || code == ABS_MT_POSITION_Y) &&
		    (ev.mt_slot[i] < 0 || ev.mt_slot[i] >= CTIL_TOUCH_MAX))
			return;         /* a finger more than there are panels */
		if (code == ABS_MT_TRACKING_ID) {
			int sl = ev.mt_slot[i];
			ev.mt_used[i] = 1;
			if (value >= 0)
				ctil_touch_down(&ev.touch, evdev_finger(i, sl), 0, ev.mt_x[i][sl], ev.mt_y[i][sl]);
			else
				ctil_touch_up(&ev.touch, evdev_finger(i, sl));
			return;
		}
		if (code == ABS_MT_POSITION_X) {
			int sl = ev.mt_slot[i];
			ev.mt_x[i][sl] = (int32_t)((int64_t)(value - ev.lo[i][code]) * 65535 / (ev.hi[i][code] - ev.lo[i][code]));
			ctil_touch_move(&ev.touch, evdev_finger(i, sl), ev.mt_x[i][sl], ev.mt_y[i][sl]);
			return;
		}
		if (code == ABS_MT_POSITION_Y) {
			int sl = ev.mt_slot[i];
			ev.mt_y[i][sl] = (int32_t)((int64_t)(value - ev.lo[i][code]) * 65535 / (ev.hi[i][code] - ev.lo[i][code]));
			ctil_touch_move(&ev.touch, evdev_finger(i, sl), ev.mt_x[i][sl], ev.mt_y[i][sl]);
			return;
		}
		if (s < 0 && code == ABS_X) {
			ev.tx = (int32_t)((int64_t)(value - ev.lo[i][code]) * 65535 / (ev.hi[i][code] - ev.lo[i][code]));
			if (!ev.mt_used[i])
				ctil_touch_move(&ev.touch, evdev_finger(i, 0), ev.tx, ev.ty);
			return;
		}
		if (s < 0 && code == ABS_Y) {
			ev.ty = (int32_t)((int64_t)(value - ev.lo[i][code]) * 65535 / (ev.hi[i][code] - ev.lo[i][code]));
			if (!ev.mt_used[i])
				ctil_touch_move(&ev.touch, evdev_finger(i, 0), ev.tx, ev.ty);
			return;
		}
	}
#endif
	if (s < 0 || code >= 64)
		return;
	ev.stamp[s] = ns;
#ifdef CTIL_HIDRAW_EVDEV
	if (ev.map[i].numbered && code != ABS_HAT0X && code != ABS_HAT0Y) {
		int a = ev.map[i].axis[code];
		if (a >= 0)
			ev.axis[s][a] = evdev_scale(i, (int)code, value, a >= 4);
		return;
	}
#endif
	switch (code) {
	case ABS_X: ev.axis[s][0] = evdev_scale(i, ABS_X, value, 0); break;
	case ABS_Y: ev.axis[s][1] = evdev_scale(i, ABS_Y, value, 0); break;
	case ABS_RX: ev.axis[s][2] = evdev_scale(i, ABS_RX, value, 0); break;
	case ABS_RY: ev.axis[s][3] = evdev_scale(i, ABS_RY, value, 0); break;
	case ABS_Z: case ABS_BRAKE: ev.axis[s][4] = evdev_scale(i, (int)code, value, 1); break;
	case ABS_RZ: case ABS_GAS: ev.axis[s][5] = evdev_scale(i, (int)code, value, 1); break;
	case ABS_HAT0X:
		ev.buttons[s] = (ev.buttons[s] & ~(uint32_t)(LEFT | RIGHT)) | (value < 0 ? LEFT : value > 0 ? RIGHT : 0);
		break;
	case ABS_HAT0Y:
		ev.buttons[s] = (ev.buttons[s] & ~(uint32_t)(UP | DOWN)) | (value < 0 ? UP : value > 0 ? DOWN : 0);
		break;
	default: break;
	}
}

static void evdev_pump_impl(void)
{
	struct input_event e[64];
	int i;
#ifndef CTIL_HIDRAW_EVDEV
	if (!ev.opened)
		evdev_open();
#endif
	for (i = 0; i < ev.n; i++) {
		ssize_t r;
		if (ev.fd[i] < 0)
			continue;
		while ((r = read(ev.fd[i], e, sizeof e)) > 0) {
			size_t k, n = (size_t)r / sizeof e[0];
			for (k = 0; k < n; k++) {
				uint64_t ns = (uint64_t)e[k].input_event_sec * 1000000000u + (uint64_t)e[k].input_event_usec * 1000u;
				if (e[k].type == EV_KEY)
					evdev_key(i, e[k].code, e[k].value, ns);
				else if (e[k].type == EV_ABS)
					evdev_abs(i, e[k].code, e[k].value, ns);
			}
		}
		if (r == 0 || (r < 0 && errno != EAGAIN && errno != EINTR)) {
			/* the device went away (unplugged; a pipe's writer closed) */
			close(ev.fd[i]);
			ev.fd[i] = -1;
			if (ev.slot[i] >= 0) {
				/* no button and no stick stays where it was */
				ev.buttons[ev.slot[i]] = 0;
				memset(ev.axis[ev.slot[i]], 0, sizeof ev.axis[0]);
			}
#ifndef CTIL_EVDEV_PADS_ONLY
			{
				int sl;
				for (sl = 0; sl < CTIL_TOUCH_MAX; sl++)
					ctil_touch_up(&ev.touch, evdev_finger(i, sl));
			}
#endif
		}
	}
}

static int evdev_pad_impl(uint32_t slot, uint32_t *digital, int16_t axis[6])
{
	uint32_t d = 0;
	size_t i;
	int any = 0, k;
	for (k = 0; k < ev.n; k++)
		any |= ev.slot[k] == (int)slot && ev.fd[k] >= 0;
	for (i = 0; i < 6; i++)
		axis[i] = slot < CTIL_HID_SLOTS ? ev.axis[slot][i] : 0;
	if (slot < CTIL_HID_SLOTS)
		d = ev.buttons[slot];
	if (slot < CTIL_HID_SLOTS && axis[4] > 16384)
		d |= L2;
	if (slot < CTIL_HID_SLOTS && axis[5] > 16384)
		d |= R2;
	*digital = d;
	return any ? 0 : -1;
}

#ifdef CTIL_EVDEV_PADS_ONLY

void CTIL_N(evdev_pad_pump)(void)
{
	evdev_pump_impl();
}

int CTIL_N(evdev_pad_read)(uint32_t slot, uint32_t *digital, int16_t axis[6])
{
	return evdev_pad_impl(slot, digital, axis);
}

uint64_t CTIL_N(evdev_pad_stamp)(uint32_t slot)
{
	return slot < CTIL_HID_SLOTS ? ev.stamp[slot] : 0;
}

#else

void CTIL_N(hidb_pump)(void)
{
	evdev_pump_impl();
}

int CTIL_N(hidb_pad)(uint32_t slot, uint32_t *digital, int16_t axis[6])
{
	uint32_t d = 0;
	size_t i;
	int any = evdev_pad_impl(slot, &d, axis) == 0;
	if (slot == 0) {
		for (i = 0; i < sizeof evdev_keypad / sizeof evdev_keypad[0]; i++)
			if (ev.down[evdev_keypad[i].usage])
				d |= evdev_keypad[i].bit;
		any = 1;
	}
	*digital = d;
	return any ? 0 : -1;
}

const unsigned char *CTIL_N(hidb_keys)(void)
{
	return ev.down;
}

int CTIL_N(hidb_key_event)(uint32_t *event)
{
	if (!ev.key_n)
		CTIL_N(hidb_pump)();
	if (!ev.key_n)
		return -1;
	*event = ev.key_q[ev.key_at];
	ev.key_at = (ev.key_at + 1) & 255;
	ev.key_n--;
	return 0;
}

int CTIL_N(hidb_pointer)(uint32_t panel, uint32_t *x, uint32_t *y)
{
	uint32_t w = 0;
	int32_t px = 0, py = 0;
	if (!ctil_touch_sample(&ev.touch, panel, &w, &px, &py))
		return -1;
	*x = (uint32_t)(px < 0 ? 0 : px > 65535 ? 65535 : px);
	*y = (uint32_t)(py < 0 ? 0 : py > 65535 ? 65535 : py);
	evdev_orient_apply(ev.panel_orient, x, y);
	return 1;
}

uint64_t CTIL_N(hidb_now)(void)
{
	return evdev_clock();
}

uint64_t CTIL_N(hidb_stamp)(uint32_t slot)
{
	return slot < CTIL_HID_SLOTS ? ev.stamp[slot] : 0;
}

#endif

/* the devices' descriptors, for a wait that multiplexes them (the command ISA's poll, docs/hostisa.md) -> how many */
int CTIL_N(evdev_fds)(int *fds, int max)
{
	int i, n = 0;
	for (i = 0; i < ev.n && n < max; i++)
		if (ev.fd[i] >= 0)
			fds[n++] = ev.fd[i];
	return n;
}
