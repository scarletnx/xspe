/* winfit.h - a picture of PW x PH shown in a window of WW x WH in its aspect: the rectangle it lands on, and the
 * buffer that holds it between bars where the window's composer scales a buffer to the whole window (Android's).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * winand.c's two paths: android_sc's scanout buffer is the picture's size and its geometry the rectangle
 * (WIN_FIT_RECT); the CPU picture's buffer is the window's aspect with the picture centred (WIN_FIT_BUFFER). A
 * size of 0 gives the whole window, or the picture as it is. tests/window/winfit.c holds them to their cases.
 */
#ifndef CTIL_WINFIT_H
#define CTIL_WINFIT_H
#include <stdint.h>

/* R: the picture's x, y, width and height in the window's pixels, its aspect kept, centred */
static inline void win_fit_rect(uint32_t ww, uint32_t wh, uint32_t pw, uint32_t ph, uint32_t r[4])
{
	uint32_t dw = ww, dh = wh;
	if (ww && wh && pw && ph) {
		if ((uint64_t)ww * ph > (uint64_t)wh * pw)
			dw = (uint32_t)((uint64_t)pw * wh / ph);
		else
			dh = (uint32_t)((uint64_t)ph * ww / pw);
	}
	r[0] = (ww - dw) / 2;
	r[1] = (wh - dh) / 2;
	r[2] = dw;
	r[3] = dh;
}

/* B: a buffer of the window's aspect (rounded up) holding the picture: its width and height, the picture's corner */
static inline void win_fit_buffer(uint32_t ww, uint32_t wh, uint32_t pw, uint32_t ph, uint32_t b[4])
{
	uint32_t bw = pw, bh = ph;
	if (ww && wh && pw && ph) {
		if ((uint64_t)ww * ph > (uint64_t)wh * pw)
			bw = (uint32_t)(((uint64_t)ph * ww + wh - 1) / wh);
		else if ((uint64_t)ww * ph < (uint64_t)wh * pw)
			bh = (uint32_t)(((uint64_t)pw * wh + ww - 1) / ww);
	}
	b[0] = bw;
	b[1] = bh;
	b[2] = (bw - pw) / 2;
	b[3] = (bh - ph) / 2;
}
#endif
