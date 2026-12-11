/* SPDX-License-Identifier: GPL-3.0-or-later
   sdlfe.h: what the two SDL front ends (dumb.c, xmb.c) share and front.c cannot hold, because it is SDL's: the
   canvas on the window, the file dialogs, the presses of --shot, and the command line with its tools (--build,
   --options, -P, -E, --machine-options). */
#ifndef GUI_SDLFE_H
#define GUI_SDLFE_H

#include "draw.h"
#include "front.h"

#include <SDL3/SDL.h>

/* the canvas onto the window: SDL's window surface when it is 32-bit XRGB (no copy), else its own pixels and a
   blit. PREV: the last picture, kept for a fade */
typedef struct {
	SDL_Window *win;
	Canvas cv;
	uint32_t *own, *prev;
} SdlView;

/* the canvas for the next picture, and the window's surface (NULL: none) -> 1 when its size changed */
int sv_begin(SdlView *v, SDL_Surface **sp);
void sv_present(SdlView *v, SDL_Surface *s);
/* set the window's icon from dist/mascot.svg when built with GUI_HAVE_ICON */
void sv_set_icon(SDL_Window *win);

/* the file dialogs answer on their own thread, maybe: the answer waits for the loop, which gets the event
   sv_pick_event() and calls sv_pick_take */
void sv_pick_init(void);
Uint32 sv_pick_event(void);
/* the dialog for a->pick_key: a folder (FOLDER) or a file; for the games (pick_key "") it starts in their folder */
void sv_pick(Fe *a, SDL_Window *win, int folder);
/* the answer, given to fe_picked -> FE_PICK_* */
int sv_pick_take(Fe *a);

/* a press of the left button at (X, Y), as --click makes it */
void sv_click(int x, int y);

enum { SV_MAXCLICK = 16 };

/* the command line of an SDL front end */
typedef struct {
	const char *src, *shot, *games, *font, *logp, *screen, *dialog, *machine, *mode, *conf;
	int w, h, wait_ms, more, game, nclick, click_xy[2 * SV_MAXCLICK];
	double scale;
	char srcbuf[PATH_MAX], self[PATH_MAX];
} SvArgs;

/* PROG's command line: the window's options into O -> -1, or the exit status when it was a tool's (the build,
   the options, cmake -P/-E, --machine-options, --help) or wrong. SCREENS: the names of --screen, DIALOGS: those
   of --dialog, for --help. W, H: the size of the window when --size does not give one */
int sv_args(int argc, char **argv, const char *prog, const char *screens, const char *dialogs, SvArgs *o);

#endif
