/* pausewin.c - what shows the window asks the machine to stand still, or no more (tests/run/goeson.lisp): the flag that
 * the menu's screen sets (window/winmenu.c), which nothing else can ask for.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "../../tools/ctil/resolute/window/window.h"

void CTIL_N(host_test_pause)(unsigned on)
{
	CTIL_N(win_flags)(0, on ? 0 : CTIL_WIN_PAUSED, on ? CTIL_WIN_PAUSED : 0);
}
