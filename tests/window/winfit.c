/* winfit.c - winfit.h's rectangle and buffer held to cases a phone shows, and to what any size must keep.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The cases: a 16:9 picture in a landscape phone (bars left and right), in the same phone in portrait (bars above
 * and below), in a 16:9 window (none), a window not given yet. Then every window and picture size of a grid: the
 * rectangle inside the window, touching two opposite sides, its aspect the picture's to a pixel; the buffer holding
 * the picture whole, its aspect the window's to a pixel. Prints each case and "winfit: PASS".
 */
#include <stdio.h>
#include <stdlib.h>
#include "winfit.h"

static int fails;

static void want(const char *what, const uint32_t *got, uint32_t a, uint32_t b, uint32_t c, uint32_t d)
{
	int ok = got[0] == a && got[1] == b && got[2] == c && got[3] == d;
	printf("%s: %u %u %u %u%s\n", what, got[0], got[1], got[2], got[3], ok ? "" : " (wrong)");
	fails += !ok;
}

static int64_t absd(int64_t x) { return x < 0 ? -x : x; }

int main(void)
{
	uint32_t r[4], b[4];
	win_fit_rect(2400, 1080, 1280, 720, r);
	want("rect, landscape phone", r, 240, 0, 1920, 1080);
	win_fit_buffer(2400, 1080, 1280, 720, b);
	want("buffer, landscape phone", b, 1600, 720, 160, 0);
	win_fit_rect(1080, 2400, 1280, 720, r);
	want("rect, portrait phone", r, 0, 896, 1080, 607);
	win_fit_buffer(1080, 2400, 1280, 720, b);
	want("buffer, portrait phone", b, 1280, 2845, 0, 1062);
	win_fit_rect(1920, 1080, 1280, 720, r);
	want("rect, a 16:9 window", r, 0, 0, 1920, 1080);
	win_fit_buffer(1920, 1080, 1280, 720, b);
	want("buffer, a 16:9 window", b, 1280, 720, 0, 0);
	win_fit_rect(0, 0, 1280, 720, r);
	want("rect, no window yet", r, 0, 0, 0, 0);
	win_fit_buffer(0, 0, 1280, 720, b);
	want("buffer, no window yet", b, 1280, 720, 0, 0);
	for (uint32_t ww = 100; ww <= 3000; ww += 97)
		for (uint32_t wh = 100; wh <= 3000; wh += 89)
			for (uint32_t pw = 160; pw <= 1920; pw += 160)
				for (uint32_t ph = 120; ph <= 1080; ph += 120) {
					win_fit_rect(ww, wh, pw, ph, r);
					win_fit_buffer(ww, wh, pw, ph, b);
					int bad = r[0] + r[2] > ww || r[1] + r[3] > wh || (r[2] != ww && r[3] != wh) ||
						  absd((int64_t)r[2] * ph - (int64_t)r[3] * pw) > (int64_t)(pw > ph ? pw : ph) ||
						  b[0] < pw || b[1] < ph || b[2] + pw > b[0] || b[3] + ph > b[1] ||
						  absd((int64_t)b[0] * wh - (int64_t)b[1] * ww) > (int64_t)(ww > wh ? ww : wh);
					if (bad && fails < 8)
						printf("window %ux%u, picture %ux%u: rect %u %u %u %u, buffer %u %u %u %u (wrong)\n", ww,
						       wh, pw, ph, r[0], r[1], r[2], r[3], b[0], b[1], b[2], b[3]);
					fails += bad;
				}
	printf("winfit: %s\n", fails ? "FAIL" : "PASS");
	return fails != 0;
}
