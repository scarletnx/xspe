/* touchwin.h - hidb_pointer of a back end with windows (hidx11.c, hidwlraw.c): a finger, else the mouse, as a touch panel.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef CTIL_TOUCHWIN_H
#define CTIL_TOUCHWIN_H

#include "touchslots.h"
#include "../window/window.h"

/* PANEL (0 the first finger or the left button, 1 the right button, 2 to 4 the further fingers): 1 for a finger and 0
   for the mouse, with X and Y the place in the machine's picture (window.c win_point), or -1. The mouse is over window
   MW at (MX, MY), its BUTTONS held as bit 0 left and bit 2 right */
static inline int ctil_touch_pointer(struct ctil_touch_state *ts, uint32_t panel, uint32_t buttons, uint32_t mw,
				     int32_t mx, int32_t my, uint32_t *x, uint32_t *y)
{
	uint32_t k = 0, p, w, h;
	int finger;
	int32_t px = 0, py = 0;
	finger = ctil_touch_sample(ts, panel, &k, &px, &py);
	if (!finger) {
		if (panel > 1 || (panel == 0 && ctil_touch_any(ts)) || !ctil_mouse_held(ts, buttons, panel ? 4u : 1u))
			return -1;
		k = mw, px = mx, py = my;
	}
	if (k >= CTIL_WIN_N)
		k = 0;
	p = CTIL_N(win_load32)(&CTIL_N(win).pixels[k]);
	w = p & 0xFFFF;
	h = p >> 16;
	if (!w || !h)
		return -1;
	px = px < 0 ? 0 : px >= (int32_t)w ? (int32_t)w - 1 : px;
	py = py < 0 ? 0 : py >= (int32_t)h ? (int32_t)h - 1 : py;
	return CTIL_N(win_point)(k, (uint32_t)px, (uint32_t)py, w, h, x, y) == 0 ? finger : -1;
}

#endif
