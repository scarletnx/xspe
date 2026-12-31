/* touch_x11.c - synthetic XI 2.2 touch, mouse, no-double-input, and quick-tap latch tests for hidxraw.c/hidx11.c.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "window.h"
#include "hid.h"

/* Stubs for platform hooks used by window.c */
const char *t_setting(const char *k) { (void)k; return NULL; }
uint64_t t_host_real_usec(void) { return 1000; }

void t_xraw_input(const uint8_t *p, uint32_t len, int w, uint64_t ns);
extern int t_xraw_xi2;

static void wr16(uint8_t *p, uint16_t v) { memcpy(p, &v, 2); }
static void wr32(uint8_t *p, uint32_t v) { memcpy(p, &v, 4); }

static void send_xi_touch(uint16_t ev, uint32_t tid, int w, int32_t px, int32_t py)
{
	uint8_t buf[64];
	memset(buf, 0, sizeof buf);
	buf[0] = 35; /* GenericEvent */
	wr16(buf + 8, ev);
	wr32(buf + 16, tid);
	wr32(buf + 40, (uint32_t)(px << 16));
	wr32(buf + 44, (uint32_t)(py << 16));
	t_xraw_input(buf, sizeof buf, w, 2000000);
}

static void send_xi_raw_btn(uint16_t ev, uint32_t btn, uint32_t flags)
{
	uint8_t buf[64];
	memset(buf, 0, sizeof buf);
	buf[0] = 35;
	wr16(buf + 8, ev);
	wr32(buf + 16, btn);
	wr32(buf + 24, flags);
	t_xraw_input(buf, sizeof buf, -1, 2000000);
}

static void send_core_motion(int w, int16_t px, int16_t py)
{
	uint8_t buf[32];
	memset(buf, 0, sizeof buf);
	buf[0] = 6; /* MotionNotify */
	wr16(buf + 24, (uint16_t)px);
	wr16(buf + 26, (uint16_t)py);
	t_xraw_input(buf, sizeof buf, w, 2000000);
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
	uint32_t x = 0, y = 0;
	t_xraw_xi2 = 1;
	/* Window 0: 1280x800 with 16:9 picture (1280x720 centered, 40px letterbox top/bottom, as Steam Deck) */
	t_win.flags[0] = CTIL_WIN_OPEN | CTIL_WIN_FOCUS;
	t_win.pixels[0] = 1280u | (800u << 16);
	t_win_picture(0, 40, 1280, 720);

	/* 1. Quick tap (TouchBegin + TouchEnd between polls) is latched until read once, then released */
	send_xi_touch(18, 10, 0, 640, 400); /* center of 1280x800 = center of 1280x720 picture */
	send_xi_touch(20, 10, 0, 640, 400);
	chk("quick tap seen on first poll", t_hidb_pointer(0, &x, &y) == 1);
	chk("quick tap center x near 32768", x >= 32500 && x <= 33000);
	chk("quick tap center y near 32768", y >= 32500 && y <= 33000);
	chk("quick tap released on second poll", t_hidb_pointer(0, &x, &y) < 0);

	/* 2. Pointer-emulated XI_RawButtonPress (XIPointerEmulated bit 16) does not double-trigger */
	send_xi_raw_btn(15, 1, 1u << 16);
	chk("emulated raw button ignored", t_hidb_pointer(0, &x, &y) < 0);

	/* 3. Multi-touch: two simultaneous fingers on panel 0 and panel 2 */
	send_xi_touch(18, 21, 0, 320, 220); /* x=0.25, y=(220-40)/720=0.25 */
	send_xi_touch(18, 22, 0, 960, 580); /* x=0.75, y=(580-40)/720=0.75 */
	chk("finger 0 reported on panel 0", t_hidb_pointer(0, &x, &y) == 1 && x >= 16000 && x <= 16800 && y >= 16000 && y <= 16800);
	chk("finger 1 reported on panel 2", t_hidb_pointer(2, &x, &y) == 1 && x >= 48800 && x <= 49600 && y >= 48800 && y <= 49600);
	/* Lifting finger 0 while finger 1 stays down */
	send_xi_touch(20, 21, 0, 320, 220);
	chk("finger 0 released after seen", t_hidb_pointer(0, &x, &y) < 0);
	chk("finger 1 still down on panel 2", t_hidb_pointer(2, &x, &y) == 1);
	send_xi_touch(20, 22, 0, 960, 580);
	chk("finger 1 released", t_hidb_pointer(2, &x, &y) < 0);

	/* 4. Real mouse click (no XIPointerEmulated) still works and latches quick clicks */
	send_core_motion(0, 640, 400);
	send_xi_raw_btn(15, 1, 0);
	send_xi_raw_btn(16, 1, 0);
	chk("mouse quick click latched on first poll", t_hidb_pointer(0, &x, &y) == 0 && x >= 32500 && x <= 33000);
	chk("mouse quick click released on second poll", t_hidb_pointer(0, &x, &y) < 0);

	/* 5. A place on the bar beside the picture is none of it; without a rectangle the whole window is the picture */
	send_xi_touch(18, 30, 0, 640, 20);
	chk("a finger on the bar is off the picture", t_hidb_pointer(0, &x, &y) < 0);
	t_win_picture(0, 0, 0, 0);
	chk("no rectangle: the whole window", t_hidb_pointer(0, &x, &y) == 1 && y >= 1600 && y <= 1680);
	send_xi_touch(20, 30, 0, 640, 20);
	chk("finger released", t_hidb_pointer(0, &x, &y) < 0);

	/* 6. A second finger's tap that nobody reads (a machine of one touch point) does not block the mouse, and the next
	   finger is the first again */
	send_xi_touch(18, 40, 0, 320, 200);
	send_xi_touch(18, 41, 0, 960, 600);
	send_xi_touch(20, 41, 0, 960, 600);
	chk("first finger down", t_hidb_pointer(0, &x, &y) == 1);
	send_xi_touch(20, 40, 0, 320, 200);
	chk("first finger up", t_hidb_pointer(0, &x, &y) < 0);
	send_xi_raw_btn(15, 1, 0);
	chk("the mouse still presses", t_hidb_pointer(0, &x, &y) == 0);
	send_xi_raw_btn(16, 1, 0);
	chk("and lets go", t_hidb_pointer(0, &x, &y) < 0);
	send_xi_touch(18, 42, 0, 640, 400);
	chk("the next finger is panel 0's", t_hidb_pointer(0, &x, &y) == 1 && t_hidb_pointer(2, &x, &y) < 0);
	send_xi_touch(20, 42, 0, 640, 400);

	/* 7. The focus goes with no key down: a button and a finger held go with it, and their events after it change nothing */
	send_xi_raw_btn(15, 1, 0);
	send_xi_touch(18, 50, 0, 640, 400);
	t_hidb_pump();
	chk("a finger before the focus goes", t_hidb_pointer(0, &x, &y) == 1);
	t_win.flags[0] = CTIL_WIN_OPEN;
	t_hidb_pump();
	chk("the focus gone, no finger and no button", t_hidb_pointer(0, &x, &y) < 0);
	send_xi_touch(20, 50, 0, 640, 400);
	t_win.flags[0] = CTIL_WIN_OPEN | CTIL_WIN_FOCUS;
	t_hidb_pump();
	chk("nothing comes back with it", t_hidb_pointer(0, &x, &y) < 0);
	send_xi_raw_btn(15, 1, 0);
	t_hidb_pump();
	t_win.flags[0] = CTIL_WIN_OPEN;
	t_hidb_pump();
	chk("a held mouse button goes too", t_hidb_pointer(0, &x, &y) < 0);

	/* 8. Hover motion + leave, and mouse wheel buttons 4/5/6/7 */
	t_win.flags[0] = CTIL_WIN_OPEN | CTIL_WIN_FOCUS;
	send_core_motion(0, 640, 400);
	chk("x11 hover active on core motion",
	    ((t_win.ptr_hover >> 32) & 1u) == 1u &&
	    ((t_win.ptr_hover >> 16) & 0xFFFFu) >= 32500u && ((t_win.ptr_hover >> 16) & 0xFFFFu) <= 33000u);
	{
		uint8_t leave[32];
		memset(leave, 0, sizeof leave);
		leave[0] = 8; /* LeaveNotify */
		t_xraw_input(leave, sizeof leave, 0, 2000000);
		chk("x11 hover cleared on LeaveNotify", t_win.ptr_hover == 0);
	}
	send_xi_raw_btn(15, 5, 0); /* wheel down -> +120 */
	send_xi_raw_btn(15, 5, 0); /* wheel down -> +120 */
	send_xi_raw_btn(15, 4, 0); /* wheel up -> -120 */
	send_xi_raw_btn(15, 7, 0); /* wheel right -> +120 */
	{
		int32_t dx = 0, dy = 0;
		t_win_ptr_wheel_take(&dx, &dy);
		chk("x11 wheel buttons accumulate into 120ths", dx == 120 && dy == 120);
		t_win_ptr_wheel_take(&dx, &dy);
		chk("x11 wheel cleared after take", dx == 0 && dy == 0);
	}

	printf("window_touch_x11: all passed\n");
	return 0;
}
