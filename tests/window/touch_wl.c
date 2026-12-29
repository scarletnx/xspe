/* touch_wl.c - synthetic Wayland wl_touch, mouse, multi-touch, and quick-tap latch tests for hidwlraw.c.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#include "window.h"
#include "hid.h"

const char *t_setting(const char *k) { (void)k; return NULL; }
uint64_t t_host_real_usec(void) { return 1000; }

void t_wlraw_input_ptr_enter(uint32_t w, int32_t x, int32_t y, uint64_t ns);
void t_wlraw_input_ptr_leave(uint64_t ns);
void t_wlraw_input_ptr_button(uint32_t button, int down, uint64_t ns);
void t_wlraw_input_touch_down(uint32_t w, int32_t id, int32_t x, int32_t y, uint64_t ns);
void t_wlraw_input_touch_motion(int32_t id, int32_t x, int32_t y, uint64_t ns);
void t_wlraw_input_touch_up(int32_t id, uint64_t ns);
void t_wlraw_input_touch_cancel(uint64_t ns);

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
	uint32_t x = 0, y = 0;
	t_win.flags[0] = CTIL_WIN_OPEN | CTIL_WIN_FOCUS;
	t_win.pixels[0] = 1280u | (800u << 16);
	t_win_picture(0, 40, 1280, 720);

	/* 1. Quick tap between frames is latched once then released */
	t_wlraw_input_touch_down(0, 1, 640, 400, 1000);
	t_wlraw_input_touch_up(1, 2000);
	chk("wl_touch quick tap seen on first poll", t_hidb_pointer(0, &x, &y) == 0 && x >= 32500 && x <= 33000 && y >= 32500 && y <= 33000);
	chk("wl_touch quick tap released on second poll", t_hidb_pointer(0, &x, &y) < 0);

	/* 2. Multi-touch + motion + cancel */
	t_wlraw_input_touch_down(0, 5, 320, 220, 3000);
	t_wlraw_input_touch_down(0, 6, 960, 580, 4000);
	t_wlraw_input_touch_motion(5, 640, 400, 5000);
	chk("wl_touch finger 0 moved to center", t_hidb_pointer(0, &x, &y) == 0 && x >= 32500 && x <= 33000);
	chk("wl_touch finger 1 at (0.75, 0.75)", t_hidb_pointer(2, &x, &y) == 0 && x >= 48800 && x <= 49600 && y >= 48800 && y <= 49600);
	t_wlraw_input_touch_cancel(6000);
	chk("wl_touch cancel clears all fingers", t_hidb_pointer(0, &x, &y) < 0 && t_hidb_pointer(2, &x, &y) < 0);

	/* 3. Mouse click still works with quick-click latch */
	t_wlraw_input_ptr_enter(0, 640, 400, 7000);
	t_wlraw_input_ptr_button(0x110u, 1, 8000);
	t_wlraw_input_ptr_button(0x110u, 0, 9000);
	chk("wl_pointer quick click latched once", t_hidb_pointer(0, &x, &y) == 0 && x >= 32500 && x <= 33000);
	chk("wl_pointer quick click released", t_hidb_pointer(0, &x, &y) < 0);

	/* 4. The pointer leaves with its button down and unread: nothing is held any more */
	t_wlraw_input_ptr_button(0x110u, 1, 10000);
	t_wlraw_input_ptr_leave(11000);
	chk("no click left behind", t_hidb_pointer(0, &x, &y) < 0);

	printf("window_touch_wl: all passed\n");
	return 0;
}
