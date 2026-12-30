/* hidbits.h - the abstract HID state's sizes and buttons (hid.h), alone: for the menu too, which gives a kit its devices
 * (window/menuscr.h) and has none of the kit's state.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef CTIL_HIDBITS_H
#define CTIL_HIDBITS_H

enum { CTIL_HID_SLOTS = 8, CTIL_HID_AXES = 8, CTIL_HID_KEYS = 512 };

/* the abstract buttons (src/lib/hid.lisp *HID-CONTROLS*: CellPadData's digital1 | digital2 << 8) */
enum {
	CTIL_HID_SELECT = 0x01, CTIL_HID_L3 = 0x02, CTIL_HID_R3 = 0x04, CTIL_HID_START = 0x08, CTIL_HID_UP = 0x10,
	CTIL_HID_RIGHT = 0x20, CTIL_HID_DOWN = 0x40, CTIL_HID_LEFT = 0x80, CTIL_HID_L2 = 0x100, CTIL_HID_R2 = 0x200,
	CTIL_HID_L1 = 0x400, CTIL_HID_R1 = 0x800, CTIL_HID_NORTH = 0x1000, CTIL_HID_EAST = 0x2000,
	CTIL_HID_SOUTH = 0x4000, CTIL_HID_WEST = 0x8000, CTIL_HID_HOME = 0x10000, CTIL_HID_MISC1 = 0x20000
};
#endif
