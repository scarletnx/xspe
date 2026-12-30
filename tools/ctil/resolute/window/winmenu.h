/* winmenu.h - the menu's screen as the kit's other back ends reach it (winmenu.c owns it): the input's and the sound's.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef CTIL_WINMENU_H
#define CTIL_WINMENU_H

#include "ctilrt.h"
#include "menuscr.h"
#include "winfit.h"

/* the screen that the menu lent, while the window is open; else NULL */
struct menuscr *CTIL_N(menuscr_now)(void);
/* the same whether or not a window is open yet; NULL (said) when the menu lent none that this kit can use */
struct menuscr *CTIL_N(menuscr_lent)(void);
/* one packet of KIND to the menu; none waits */
void CTIL_N(menuscr_tell)(uint32_t kind);
#endif
