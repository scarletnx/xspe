/* evpad.h - a pad that unix/hidraw.c finds but can't open, handed to unix/evdev.c by its event node
 * (CTIL_HIDRAW_EVDEV: both files in one kit, x11_raw_hidraw and wayland_raw_hidraw; docs/hid.md, "The hidraw back end").
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef CTIL_EVPAD_H
#define CTIL_EVPAD_H

#include <stdint.h>

#include "hid.h"

enum { CTIL_EVPAD_KEYS = 64, CTIL_EVPAD_AXES = 64 };

/* what the codes of one device's events are. NUMBERED 0: the kernel's driver names them by place [LINUX-GAMEPAD], and the
   rest is not read. NUMBERED 1: the driver numbered them as the device does [LINUX-HIDINPUT], so the report descriptor
   says which button (a CTIL_HID_* mask by key code) and which axis (0 to 5 by axis code, else -1) each one is */
struct ctil_evpad {
	int numbered, keys;
	struct { uint16_t code; uint32_t bit; } key[CTIL_EVPAD_KEYS];
	int8_t axis[CTIL_EVPAD_AXES];
};

/* the event node PATH read as the pad in SLOT -> 0, or the errno of the open that failed */
int CTIL_N(evdev_pad_take)(const char *path, uint32_t slot, const struct ctil_evpad *map);
void CTIL_N(evdev_pad_pump)(void);
int CTIL_N(evdev_pad_read)(uint32_t slot, uint32_t *digital, int16_t axis[6]);
uint64_t CTIL_N(evdev_pad_stamp)(uint32_t slot);

#endif
