/* padsdl.h - SDL's gamepad and keyboard modifiers as the abstract HID state's (hidbits.h): the kit's own SDL 3 input host
 * (hidsdl.c) and the menu that reads the gamepads for a kit (tools/gui/sdlfe.c).
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef CTIL_PADSDL_H
#define CTIL_PADSDL_H

#include <stddef.h>
#include <stdint.h>

#include <SDL3/SDL.h>

#include "../hid/hidbits.h"

/* SDL's modifiers as the HID boot report's byte: left Ctrl, Shift, Alt, GUI, then the right ones */
static inline uint32_t ctil_sdl_mods(SDL_Keymod m)
{
	return (m & SDL_KMOD_LCTRL ? 0x01u : 0) | (m & SDL_KMOD_LSHIFT ? 0x02u : 0) | (m & SDL_KMOD_LALT ? 0x04u : 0) |
	       (m & SDL_KMOD_LGUI ? 0x08u : 0) | (m & SDL_KMOD_RCTRL ? 0x10u : 0) | (m & SDL_KMOD_RSHIFT ? 0x20u : 0) |
	       (m & SDL_KMOD_RALT ? 0x40u : 0) | (m & SDL_KMOD_RGUI ? 0x80u : 0);
}

/* SDL's standard gamepad, by place [SDL3PAD] -> its buttons (CTIL_HID_*), its sticks and triggers into AXIS (hid.h's order) */
static inline uint32_t ctil_sdl_pad(SDL_Gamepad *g, int16_t axis[6])
{
	static const struct { SDL_GamepadButton b; uint32_t bit; } buttons[] = {
		{SDL_GAMEPAD_BUTTON_DPAD_UP, CTIL_HID_UP}, {SDL_GAMEPAD_BUTTON_DPAD_DOWN, CTIL_HID_DOWN},
		{SDL_GAMEPAD_BUTTON_DPAD_LEFT, CTIL_HID_LEFT}, {SDL_GAMEPAD_BUTTON_DPAD_RIGHT, CTIL_HID_RIGHT},
		{SDL_GAMEPAD_BUTTON_SOUTH, CTIL_HID_SOUTH}, {SDL_GAMEPAD_BUTTON_EAST, CTIL_HID_EAST},
		{SDL_GAMEPAD_BUTTON_WEST, CTIL_HID_WEST}, {SDL_GAMEPAD_BUTTON_NORTH, CTIL_HID_NORTH},
		{SDL_GAMEPAD_BUTTON_LEFT_SHOULDER, CTIL_HID_L1}, {SDL_GAMEPAD_BUTTON_RIGHT_SHOULDER, CTIL_HID_R1},
		{SDL_GAMEPAD_BUTTON_LEFT_STICK, CTIL_HID_L3}, {SDL_GAMEPAD_BUTTON_RIGHT_STICK, CTIL_HID_R3},
		{SDL_GAMEPAD_BUTTON_START, CTIL_HID_START}, {SDL_GAMEPAD_BUTTON_BACK, CTIL_HID_SELECT},
		{SDL_GAMEPAD_BUTTON_GUIDE, CTIL_HID_HOME}, {SDL_GAMEPAD_BUTTON_MISC1, CTIL_HID_MISC1},
	};
	uint32_t d = 0;
	size_t i;
	for (i = 0; i < sizeof buttons / sizeof buttons[0]; i++)
		if (SDL_GetGamepadButton(g, buttons[i].b))
			d |= buttons[i].bit;
	axis[0] = SDL_GetGamepadAxis(g, SDL_GAMEPAD_AXIS_LEFTX);
	axis[1] = SDL_GetGamepadAxis(g, SDL_GAMEPAD_AXIS_LEFTY);
	axis[2] = SDL_GetGamepadAxis(g, SDL_GAMEPAD_AXIS_RIGHTX);
	axis[3] = SDL_GetGamepadAxis(g, SDL_GAMEPAD_AXIS_RIGHTY);
	axis[4] = SDL_GetGamepadAxis(g, SDL_GAMEPAD_AXIS_LEFT_TRIGGER);
	axis[5] = SDL_GetGamepadAxis(g, SDL_GAMEPAD_AXIS_RIGHT_TRIGGER);
	if (axis[4] > 16384)
		d |= CTIL_HID_L2;
	if (axis[5] > 16384)
		d |= CTIL_HID_R2;
	return d;
}
#endif
