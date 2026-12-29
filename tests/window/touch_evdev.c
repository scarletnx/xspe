/* touch_evdev.c - synthetic Linux evdev MT Type-B, quick-tap latch, and DRM panel orientation tests.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#define _GNU_SOURCE
#include <fcntl.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#if defined(__FreeBSD__) || defined(__DragonFly__)
#include <dev/evdev/input.h>
#else
#include <linux/input.h>
#endif

#include "hid.h"

static char dev_path[64];
const char *t_setting(const char *k)
{
	if (!strcmp(k, "INPUT_DEV"))
		return dev_path;
	return NULL;
}

void t_evdev_set_orient(int orient);

static void send_ev(int fd, uint16_t type, uint16_t code, int32_t value)
{
	struct input_event e;
	memset(&e, 0, sizeof e);
	e.type = type;
	e.code = code;
	e.value = value;
	if (write(fd, &e, sizeof e) != (ssize_t)sizeof e) {
		perror("write");
		exit(1);
	}
}

static void chk(const char *name, int cond)
{
	if (!cond) {
		fprintf(stderr, "FAIL %s\n", name);
		exit(1);
	}
	printf("ok %s\n", name);
}

int main(void)
{
	int pfd[2];
	uint32_t x = 0, y = 0;
	if (pipe(pfd) != 0) {
		perror("pipe");
		return 1;
	}
	snprintf(dev_path, sizeof dev_path, "/proc/self/fd/%d", pfd[0]);
	/* First pump opens the pipe (defaults: lo=-32768, hi=32767 -> 0 maps to 32768) */
	t_hidb_pump();
	t_evdev_set_orient(0);

	/* 1. MT Type-B quick tap between polls: tracking_id >= 0, pos, then tracking_id = -1 */
	send_ev(pfd[1], EV_ABS, ABS_MT_SLOT, 0);
	send_ev(pfd[1], EV_ABS, ABS_MT_TRACKING_ID, 42);
	send_ev(pfd[1], EV_ABS, ABS_MT_POSITION_X, 0);
	send_ev(pfd[1], EV_ABS, ABS_MT_POSITION_Y, 0);
	send_ev(pfd[1], EV_ABS, ABS_MT_TRACKING_ID, -1);
	t_hidb_pump();
	chk("evdev MT quick tap seen once", t_hidb_pointer(0, &x, &y) == 1 && x >= 32700 && x <= 32850 && y >= 32700 && y <= 32850);
	chk("evdev MT quick tap released on next poll", t_hidb_pointer(0, &x, &y) < 0);

	/* 2. Two simultaneous MT Type-B fingers on slots 0 and 1 (panels 0 and 2) */
	send_ev(pfd[1], EV_ABS, ABS_MT_SLOT, 0);
	send_ev(pfd[1], EV_ABS, ABS_MT_TRACKING_ID, 100);
	send_ev(pfd[1], EV_ABS, ABS_MT_POSITION_X, -16384); /* ~0.25 -> ~16384 */
	send_ev(pfd[1], EV_ABS, ABS_MT_POSITION_Y, -16384);
	send_ev(pfd[1], EV_ABS, ABS_MT_SLOT, 1);
	send_ev(pfd[1], EV_ABS, ABS_MT_TRACKING_ID, 101);
	send_ev(pfd[1], EV_ABS, ABS_MT_POSITION_X, 16384);  /* ~0.75 -> ~49151 */
	send_ev(pfd[1], EV_ABS, ABS_MT_POSITION_Y, 16384);
	t_hidb_pump();
	chk("evdev finger 0 at ~0.25", t_hidb_pointer(0, &x, &y) == 1 && x >= 16200 && x <= 16600 && y >= 16200 && y <= 16600);
	chk("evdev finger 1 at ~0.75", t_hidb_pointer(2, &x, &y) == 1 && x >= 49000 && x <= 49300 && y >= 49000 && y <= 49300);

	/* 3. DRM panel orientation rotation (Right Side Up: (x, y) -> (y, 65535 - x)) */
	t_evdev_set_orient(1);
	send_ev(pfd[1], EV_ABS, ABS_MT_SLOT, 0);
	send_ev(pfd[1], EV_ABS, ABS_MT_POSITION_X, -32768); /* raw x=0 */
	send_ev(pfd[1], EV_ABS, ABS_MT_POSITION_Y, 16384);  /* raw y=~49152 */
	t_hidb_pump();
	chk("evdev Right Side Up rotates (0, 49152) -> (49152, 65535)", t_hidb_pointer(0, &x, &y) == 1 && x >= 49000 && x <= 49300 && y >= 65400);

	/* 4. A finger in a slot past the last panel changes none of the others */
	t_evdev_set_orient(0);
	send_ev(pfd[1], EV_ABS, ABS_MT_SLOT, 4);
	send_ev(pfd[1], EV_ABS, ABS_MT_TRACKING_ID, 102);
	send_ev(pfd[1], EV_ABS, ABS_MT_POSITION_X, 32767);
	send_ev(pfd[1], EV_ABS, ABS_MT_TRACKING_ID, -1);
	t_hidb_pump();
	chk("evdev a fifth finger is not the first", t_hidb_pointer(0, &x, &y) == 1 && x <= 100);

	/* Release both fingers */
	send_ev(pfd[1], EV_ABS, ABS_MT_SLOT, 0);
	send_ev(pfd[1], EV_ABS, ABS_MT_TRACKING_ID, -1);
	send_ev(pfd[1], EV_ABS, ABS_MT_SLOT, 1);
	send_ev(pfd[1], EV_ABS, ABS_MT_TRACKING_ID, -1);
	t_hidb_pump();
	chk("evdev both fingers released", t_hidb_pointer(0, &x, &y) < 0 && t_hidb_pointer(2, &x, &y) < 0);

	/* 5. The device goes with a finger down: the finger goes too, once it was read */
	send_ev(pfd[1], EV_ABS, ABS_MT_SLOT, 0);
	send_ev(pfd[1], EV_ABS, ABS_MT_TRACKING_ID, 200);
	t_hidb_pump();
	chk("evdev a finger before the device goes", t_hidb_pointer(0, &x, &y) == 1);
	close(pfd[1]);
	close(pfd[0]);
	t_hidb_pump();
	chk("evdev the device gone, no finger stays", t_hidb_pointer(0, &x, &y) < 0);

	printf("window_touch_evdev: all passed\n");
	return 0;
}
