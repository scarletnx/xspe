/* touchslots.h - shared multi-touch slots (4 fingers: panels 0, 2, 3, 4) and quick-tap latch.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Used by hidx11.c (X11 XI 2.2), hidwlraw.c (Wayland wl_touch), and evdev.c (Linux MT Type-B/A).
 * A finger or mouse button that goes down and up between two host_pointer() polls stays latched
 * until read once, then clears on the next poll so fast taps at low frame rates are never lost.
 */
#ifndef CTIL_TOUCHSLOTS_H
#define CTIL_TOUCHSLOTS_H

#include <stdint.h>
#include <string.h>

enum { CTIL_TOUCH_MAX = 4 };

struct ctil_touch_slot {
	uint32_t id;        /* backend tracking/touch id */
	uint32_t win;       /* window index (0 for raw evdev) */
	int32_t x, y;       /* window pixels or normalized 0..65535 */
	uint8_t active;     /* 1 while finger is physically down */
	uint8_t latched;    /* 1 while finger is down OR waiting for its press to be read once */
	uint8_t seen;       /* 1 once hidb_pointer has returned this press at least once */
};

struct ctil_touch_state {
	struct ctil_touch_slot slot[CTIL_TOUCH_MAX];
	uint32_t btn_latched; /* mouse button tap-latch (bit 0 = left/panel 0, bit 2 = right/panel 1) */
	uint32_t btn_seen;
};

static inline int ctil_touch_panel_to_slot(uint32_t panel)
{
	if (panel == 0)
		return 0;
	if (panel >= 2 && panel <= 4)
		return (int)(panel - 1);
	return -1;
}

static inline void ctil_touch_clear(struct ctil_touch_state *ts)
{
	memset(ts, 0, sizeof *ts);
}

/* a finger is down, or the first one's tap still waits for its read. The further fingers' taps do not count: a machine
   with one touch point never reads them, and the mouse would stay blocked */
static inline int ctil_touch_any(const struct ctil_touch_state *ts)
{
	int i;
	for (i = 0; i < CTIL_TOUCH_MAX; i++)
		if (ts->slot[i].active)
			return 1;
	return ts->slot[0].latched;
}

static inline void ctil_touch_down(struct ctil_touch_state *ts, uint32_t id, uint32_t win, int32_t x, int32_t y)
{
	int i, free_i = -1, down = 0;
	for (i = 0; i < CTIL_TOUCH_MAX; i++)
		down |= ts->slot[i].active;
	if (!down)      /* the first finger is always slot 0: a tap that nobody read gives way to it */
		memset(ts->slot, 0, sizeof ts->slot);
	for (i = 0; i < CTIL_TOUCH_MAX; i++) {
		if ((ts->slot[i].active || ts->slot[i].latched) && ts->slot[i].id == id) {
			free_i = i;
			break;
		}
		if (free_i < 0 && !ts->slot[i].active && !ts->slot[i].latched)
			free_i = i;
	}
	if (free_i < 0)
		return;
	ts->slot[free_i].id = id;
	ts->slot[free_i].win = win;
	ts->slot[free_i].x = x;
	ts->slot[free_i].y = y;
	ts->slot[free_i].active = 1;
	ts->slot[free_i].latched = 1;
	ts->slot[free_i].seen = 0;
}

/* a finger keeps the window that it went down on; a tap that waits for its read keeps its place */
static inline void ctil_touch_move(struct ctil_touch_state *ts, uint32_t id, int32_t x, int32_t y)
{
	int i;
	for (i = 0; i < CTIL_TOUCH_MAX; i++) {
		if (ts->slot[i].active && ts->slot[i].id == id) {
			ts->slot[i].x = x;
			ts->slot[i].y = y;
			return;
		}
	}
}

static inline void ctil_touch_up(struct ctil_touch_state *ts, uint32_t id)
{
	int i;
	for (i = 0; i < CTIL_TOUCH_MAX; i++) {
		if ((ts->slot[i].active || ts->slot[i].latched) && ts->slot[i].id == id) {
			ts->slot[i].active = 0;
			if (ts->slot[i].seen)
				ts->slot[i].latched = 0;
			return;
		}
	}
}

static inline void ctil_touch_cancel_all(struct ctil_touch_state *ts)
{
	int i;
	for (i = 0; i < CTIL_TOUCH_MAX; i++) {
		ts->slot[i].active = 0;
		ts->slot[i].latched = 0;
		ts->slot[i].seen = 0;
	}
}

/* Sample touch slot for PANEL (0, 2, 3, 4). Returns 1 with (*win, *x, *y) if down or latched, else 0. */
static inline int ctil_touch_sample(struct ctil_touch_state *ts, uint32_t panel, uint32_t *win, int32_t *x, int32_t *y)
{
	int i = ctil_touch_panel_to_slot(panel);
	if (i < 0)
		return 0;
	if (!ts->slot[i].active && !ts->slot[i].latched)
		return 0;
	*win = ts->slot[i].win;
	*x = ts->slot[i].x;
	*y = ts->slot[i].y;
	ts->slot[i].seen = 1;
	if (!ts->slot[i].active)
		ts->slot[i].latched = 0;
	return 1;
}

static inline void ctil_mouse_btn(struct ctil_touch_state *ts, uint32_t *buttons, uint32_t bit, int down)
{
	if (down) {
		*buttons |= bit;
		ts->btn_latched |= bit;
		ts->btn_seen &= ~bit;
	} else {
		*buttons &= ~bit;
		if (ts->btn_seen & bit)
			ts->btn_latched &= ~bit;
	}
}

/* the mouse left the window: no button is held, and no click waits for its read */
static inline void ctil_mouse_clear(struct ctil_touch_state *ts, uint32_t *buttons)
{
	*buttons = ts->btn_latched = ts->btn_seen = 0;
}

static inline int ctil_mouse_held(struct ctil_touch_state *ts, uint32_t buttons, uint32_t bit)
{
	if (!((buttons | ts->btn_latched) & bit))
		return 0;
	ts->btn_seen |= bit;
	if (!(buttons & bit))
		ts->btn_latched &= ~bit;
	return 1;
}

#endif
