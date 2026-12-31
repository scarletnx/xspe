/* hidmenu.c - the input back end on the menu's screen (XSPE_INPUT_HOST=menu, docs/hid.md): the gamepads, the keyboard,
 * the fingers and the mouse that the menu which shows the kit's picture writes into the shared memory (menuscr.h).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The pads and the keys down are read in place at the guest's sample: no event, no queue, nothing between the menu's
 * write and the guest's read. What order matters for (a guest keyboard's FIFO, a tap that comes and goes between two
 * samples) is the menu's event ring, read by a count of our own.
 *
 * Slots: slot k is the menu's k-th gamepad, and slot 0 the keyboard as a pad too (hid.h ctil_hid_keypad), always there.
 * Built only with XSPE_INPUT_HOST=menu, which goes with XSPE_WINDOW_HOST=menu (cmake/switch.cmake).
 */
#include <stdint.h>

#include "hid.h"
#include "touchwin.h"
#include "../window/winmenu.h"

/* the menu's sizes are hid.h's: a copy of one side's change is refused here */
_Static_assert((int)MENUSCR_PADS == (int)CTIL_HID_SLOTS && (int)MENUSCR_KEYS == (int)CTIL_HID_KEYS,
	       "menuscr.h's pads and keys are hid.h's");

static struct ctil_touch_state fingers;
static uint32_t ev_seen, started;                /* the menu's events read; 0 until the first look */
static uint32_t mouse_buttons;
static int32_t mouse_x, mouse_y;
static uint64_t kb_stamp;                        /* the newest key's, finger's or mouse's */
static uint32_t keys_queued[MENUSCR_EVENTS];     /* the key events not yet asked for, oldest first */
static uint32_t keys_at, keys_n;

static void take_event(const struct menuscr_event *e)
{
	uint32_t bit;
	kb_stamp = e->ns;
	switch (e->kind) {
	case MENUSCR_EV_KEY:
		if (keys_n == MENUSCR_EVENTS)      /* a guest with no keyboard asks for none: the oldest goes */
			keys_at = (keys_at + 1) % MENUSCR_EVENTS, keys_n--;
		keys_queued[(keys_at + keys_n++) % MENUSCR_EVENTS] = e->a;
		return;
	case MENUSCR_EV_TOUCH_DOWN: ctil_touch_down(&fingers, e->a, 0, e->x, e->y); return;
	case MENUSCR_EV_TOUCH_MOVE: ctil_touch_move(&fingers, e->a, e->x, e->y); return;
	case MENUSCR_EV_TOUCH_UP: ctil_touch_up(&fingers, e->a); return;
	case MENUSCR_EV_TOUCH_CANCEL: ctil_touch_cancel_all(&fingers); return;
	case MENUSCR_EV_MOUSE:
		mouse_x = e->x;
		mouse_y = e->y;
		CTIL_N(win_ptr_hover)(0, mouse_x, mouse_y);
		for (bit = 1; bit <= 4; bit <<= 1)
			if ((e->a ^ mouse_buttons) & bit)
				ctil_mouse_btn(&fingers, &mouse_buttons, bit, (e->a & bit) != 0);
		return;
	default:
		return;
	}
}

void CTIL_N(hidb_pump)(void)
{
	struct menuscr *m;
	uint32_t head;
	CTIL_N(host_win_pump)();
	m = CTIL_N(menuscr_now)();
	if (!m)
		return;
	head = menuscr_load(&m->event_head);
	if (!started) {                 /* what was pressed before the machine ran is not the machine's */
		started = 1;
		ev_seen = head;
	}
	if (head - ev_seen > MENUSCR_EVENTS) {
		/* a finger's end may be among the lost ones: none is down until the next one goes down */
		ctil_touch_cancel_all(&fingers);
		ev_seen = head - MENUSCR_EVENTS;
	}
	while (ev_seen != head) {
		struct menuscr_event e = m->event[ev_seen % MENUSCR_EVENTS];
		ev_seen++;
		take_event(&e);
	}
}

static const struct menuscr_pad *menu_pad(uint32_t slot)
{
	struct menuscr *m = CTIL_N(menuscr_now)();
	return m && slot < MENUSCR_PADS && menuscr_load(&m->pad[slot].connected) ? &m->pad[slot] : NULL;
}

int CTIL_N(hidb_pad)(uint32_t slot, uint32_t *buttons, int16_t axis[6])
{
	const struct menuscr_pad *p = menu_pad(slot);
	const unsigned char *k = CTIL_N(hidb_keys)();
	uint32_t d = p ? menuscr_load(&p->buttons) : 0;
	int i;
	for (i = 0; i < MENUSCR_AXES; i++)
		axis[i] = p ? (int16_t)__atomic_load_n(&p->axis[i], __ATOMIC_RELAXED) : 0;
	if (slot == 0 && k)
		ctil_hid_keypad(k, &d, axis);
	*buttons = d;
	return slot == 0 || p ? 0 : -1;
}

const unsigned char *CTIL_N(hidb_keys)(void)
{
	struct menuscr *m = CTIL_N(menuscr_now)();
	return m ? m->keys : NULL;
}

int CTIL_N(hidb_key_event)(uint32_t *event)
{
	if (!keys_n)
		CTIL_N(hidb_pump)();
	if (!keys_n)
		return -1;
	*event = keys_queued[keys_at];
	keys_at = (keys_at + 1) % MENUSCR_EVENTS;
	keys_n--;
	return 0;
}

int CTIL_N(hidb_pointer)(uint32_t panel, uint32_t *x, uint32_t *y)
{
	return ctil_touch_pointer(&fingers, panel, mouse_buttons, 0, mouse_x, mouse_y, x, y);
}

uint64_t CTIL_N(hidb_now)(void) { return CTIL_N(win_now_ns)(); }

uint64_t CTIL_N(hidb_stamp)(uint32_t slot)
{
	const struct menuscr_pad *p = menu_pad(slot);
	uint64_t a = p ? __atomic_load_n(&p->ns, __ATOMIC_RELAXED) : 0, b = slot == 0 ? kb_stamp : 0;
	return a > b ? a : b;
}
