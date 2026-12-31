/* winfit.h - a picture of PW x PH shown in a window of WW x WH in its shape AW to AH (window.h win_shape_of: the
 * television's 4:3 for 512 x 240 dots, or the dots' own count): the rectangle it lands on, and the buffer that holds it between bars where the window's composer scales a buffer to the whole window (Android's).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * winand.c's two paths: android_sc's scanout buffer is the picture's size and its geometry the rectangle
 * (WIN_FIT_RECT); the CPU picture's buffer is the window's aspect with the picture centred (WIN_FIT_BUFFER). A
 * size of 0 gives the whole window, or the picture as it is. tests/window/winfit.c holds them to their cases.
 */
#ifndef CTIL_WINFIT_H
#define CTIL_WINFIT_H
#include <stdint.h>

/* R: the picture's x, y, width and height in the window's pixels, its shape kept, centred */
static inline void win_fit_rect(uint32_t ww, uint32_t wh, uint32_t aw, uint32_t ah, uint32_t r[4])
{
	uint32_t dw = ww, dh = wh;
	if (ww && wh && aw && ah) {
		if ((uint64_t)ww * ah > (uint64_t)wh * aw)
			dw = (uint32_t)((uint64_t)aw * wh / ah);
		else
			dh = (uint32_t)((uint64_t)ah * ww / aw);
	}
	r[0] = (ww - dw) / 2;
	r[1] = (wh - dh) / 2;
	r[2] = dw;
	r[3] = dh;
}

/* B: a buffer that holds the picture, bars beside it, so that stretched over the whole window it leaves the picture in
 * its shape (rounded up): its width and height, the picture's corner. AW to AH is PW to PH for square dots */
static inline void win_fit_buffer(uint32_t ww, uint32_t wh, uint32_t pw, uint32_t ph, uint32_t aw, uint32_t ah,
				  uint32_t b[4])
{
	uint32_t bw = pw, bh = ph;
	if (ww && wh && pw && ph && aw && ah) {
		uint64_t wide = (uint64_t)ww * ah, tall = (uint64_t)wh * aw;
		if (wide > tall)
			bw = (uint32_t)((pw * wide + tall - 1) / tall);
		else if (wide < tall)
			bh = (uint32_t)((ph * tall + wide - 1) / wide);
	}
	b[0] = bw;
	b[1] = bh;
	b[2] = (bw - pw) / 2;
	b[3] = (bh - ph) / 2;
}
#endif
