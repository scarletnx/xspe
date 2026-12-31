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
void t_wlraw_input_ptr_motion(int32_t x, int32_t y, uint64_t ns);
void t_wlraw_input_ptr_button(uint32_t button, int down, uint64_t ns);
void t_wlraw_input_ptr_wheel(int32_t dx, int32_t dy, uint64_t ns);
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
	chk("wl_touch quick tap seen on first poll", t_hidb_pointer(0, &x, &y) == 1 && x >= 32500 && x <= 33000 && y >= 32500 && y <= 33000);
	chk("wl_touch quick tap released on second poll", t_hidb_pointer(0, &x, &y) < 0);

	/* 2. Multi-touch + motion + cancel */
	t_wlraw_input_touch_down(0, 5, 320, 220, 3000);
	t_wlraw_input_touch_down(0, 6, 960, 580, 4000);
	t_wlraw_input_touch_motion(5, 640, 400, 5000);
	chk("wl_touch finger 0 moved to center", t_hidb_pointer(0, &x, &y) == 1 && x >= 32500 && x <= 33000);
	chk("wl_touch finger 1 at (0.75, 0.75)", t_hidb_pointer(2, &x, &y) == 1 && x >= 48800 && x <= 49600 && y >= 48800 && y <= 49600);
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
	chk("hover cleared on pointer leave", t_win.ptr_hover == 0);

	/* 5. Hover coordinates without holding a button, letterbox clip, scroll wheel accumulate/take, and cursor shape want */
	t_wlraw_input_ptr_enter(0, 640, 400, 12000);
	chk("hover set on enter without button",
	    ((t_win.ptr_hover >> 32) & 1u) == 1u &&
	    ((t_win.ptr_hover >> 16) & 0xFFFFu) >= 32500u && ((t_win.ptr_hover >> 16) & 0xFFFFu) <= 33000u &&
	    (t_win.ptr_hover & 0xFFFFu) >= 32500u && (t_win.ptr_hover & 0xFFFFu) <= 33000u);
	t_wlraw_input_ptr_motion(640, 20, 12500);
	chk("hover cleared on letterbox bar", t_win.ptr_hover == 0);
	t_wlraw_input_ptr_wheel(60, 120, 13000);
	t_wlraw_input_ptr_wheel(-20, 120, 13500);
	{
		int32_t dx = 0, dy = 0;
		t_win_ptr_wheel_take(&dx, &dy);
		chk("wheel deltas accumulated", dx == 40 && dy == 240);
		t_win_ptr_wheel_take(&dx, &dy);
		chk("wheel deltas cleared after take", dx == 0 && dy == 0);
	}
	{
		uint32_t s0 = t_win.want_serial;
		t_host_win_want(0, CTIL_WIN_WANT_SHAPE, CTIL_WIN_CURSOR_POINTER);
		chk("cursor shape stored and counted",
		    t_win.want[CTIL_WIN_WANT_SHAPE][0] == CTIL_WIN_CURSOR_POINTER && t_win.want_serial == s0 + 1);
	}

	printf("window_touch_wl: all passed\n");
	return 0;
}
