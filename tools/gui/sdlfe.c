/* SPDX-License-Identifier: GPL-3.0-or-later
   sdlfe.c: the SDL parts that dumb.c and xmb.c share (sdlfe.h). */
#include "port.h"
#include "sdlfe.h"
#include "cmk.h"

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef GUI_HAVE_ICON
#include "xspe_icon.h"
#endif

void sv_set_icon(SDL_Window *win)
{
#ifdef GUI_HAVE_ICON
	if (!win)
		return;
	SDL_IOStream *io = SDL_IOFromConstMem(xspe_icon_png, sizeof xspe_icon_png);
	if (!io)
		return;
	SDL_Surface *icon = SDL_LoadPNG_IO(io, true);
	if (icon) {
		SDL_SetWindowIcon(win, icon);
		SDL_DestroySurface(icon);
	}
#else
	(void)win;
#endif
}

/* ---- the canvas on the window ---- */

int sv_begin(SdlView *v, SDL_Surface **sp)
{
	SDL_Surface *s = SDL_GetWindowSurface(v->win);
	*sp = s;
	int w = s ? s->w : v->cv.w, h = s ? s->h : v->cv.h, resized = 0;
	int direct = s && s->format == SDL_PIXELFORMAT_XRGB8888 && s->pitch == w * 4 && !SDL_MUSTLOCK(s);
	if (w != v->cv.w || h != v->cv.h || !v->prev) {
		free(v->prev);
		v->prev = xmalloc((size_t)w * (size_t)h * 4);
		memset(v->prev, 0, (size_t)w * (size_t)h * 4);
		free(v->own);
		v->own = NULL;
		resized = 1;
	}
	if (direct) {
		v->cv.px = s->pixels;
	} else {
		if (!v->own)
			v->own = xmalloc((size_t)w * (size_t)h * 4);
		v->cv.px = v->own;
	}
	v->cv.w = w, v->cv.h = h;
	return resized;
}

void sv_present(SdlView *v, SDL_Surface *s)
{
	if (!s)
		return;
	if (v->cv.px != s->pixels) {
		SDL_Surface *f = SDL_CreateSurfaceFrom(v->cv.w, v->cv.h, SDL_PIXELFORMAT_XRGB8888, v->cv.px, v->cv.w * 4);
		if (f) {
			SDL_BlitSurface(f, NULL, s, NULL);
			SDL_DestroySurface(f);
		}
	}
	SDL_UpdateWindowSurface(v->win);
}

/* ---- the file dialogs ---- */

static SDL_Mutex *pick_lock;
static char pick_path[PATH_MAX];
static int pick_state; /* 1: a path, 2: cancelled, 3: an error */
static Uint32 pick_event;

void sv_pick_init(void)
{
	pick_lock = SDL_CreateMutex();
	pick_event = SDL_RegisterEvents(1);
}

Uint32 sv_pick_event(void) { return pick_event; }

static void SDLCALL picked(void *user, const char *const *files, int filter)
{
	(void)user, (void)filter;
	SDL_LockMutex(pick_lock);
	if (!files) {
		pick_state = 3;
		snprintf(pick_path, sizeof pick_path, "%s", SDL_GetError());
	} else if (!files[0]) {
		pick_state = 2;
	} else {
		pick_state = 1;
		snprintf(pick_path, sizeof pick_path, "%s", files[0]);
#ifdef _WIN32
		for (char *c = pick_path; *c; c++) /* the tree's paths have / between their names (win/winport.c) */
			if (*c == '\\')
				*c = '/';
#endif
	}
	SDL_UnlockMutex(pick_lock);
	SDL_Event e;
	SDL_zero(e);
	e.type = pick_event;
	SDL_PushEvent(&e);
}

void sv_pick(Fe *a, SDL_Window *win, int folder)
{
	const char *start = a->pick_key[0] ? NULL : a->games[0] ? a->games : getenv("HOME");
	if (folder)
		SDL_ShowOpenFolderDialog(picked, NULL, win, start, false);
	else
		SDL_ShowOpenFileDialog(picked, NULL, win, NULL, 0, start, false);
}

int sv_pick_take(Fe *a)
{
	char path[PATH_MAX];
	SDL_LockMutex(pick_lock);
	int st = pick_state;
	pick_state = 0;
	snprintf(path, sizeof path, "%s", pick_path);
	SDL_UnlockMutex(pick_lock);
	return fe_picked(a, st, path);
}

void sv_click(int x, int y)
{
	SDL_Event e;
	SDL_zero(e);
	e.type = SDL_EVENT_MOUSE_MOTION;
	e.motion.x = (float)x, e.motion.y = (float)y;
	SDL_PushEvent(&e);
	SDL_zero(e);
	e.type = SDL_EVENT_MOUSE_BUTTON_DOWN;
	e.button.button = SDL_BUTTON_LEFT, e.button.down = true, e.button.x = (float)x, e.button.y = (float)y;
	SDL_PushEvent(&e);
	e.type = SDL_EVENT_MOUSE_BUTTON_UP;
	e.button.down = false;
	SDL_PushEvent(&e);
}

/* ---- the command line ---- */

static void usage(FILE *f, const char *prog, const char *screens, const char *dialogs)
{
	fprintf(f,
		"usage: %s [--src DIR] [--games DIR] [--conf FILE] [--font FILE] [--scale F]   the window (SDL 3)\n"
		"       %s --shot FILE.ppm [--screen %s] [--machine M]\n"
		"           [--mode M] [--more] [--dialog %s] [--game N] [--log FILE] [--size WxH]\n"
		"           [--click X,Y]... [--wait MS]   the window drawn into a PPM file (SDL's offscreen driver\n"
		"           unless SDL_VIDEODRIVER says another): the presses in turn, then WAIT ms (400)\n"
		"       %s --build MACHINE [MODE] [--src DIR] [--out DIR] [--jobs N] [--vk-limits spec|device]\n"
		"           [-D NAME=VALUE]...   the build without a window, as gui --build\n"
		"       %s --machine-options MACHINE FEATURES   the console's own options, read from its description\n"
		"       %s --options MACHINE [MODE] [--format lh|gui|panel]   the build's options, as gui --options\n"
		"       %s -P SCRIPT | -E COMMAND...   the build's own `cmake -P` and `cmake -E`\n"
		"The source tree is --src, else the working folder or one above it that has src/sys, else the tree the\n"
		"program was built in. The games folder is --games, else the one chosen last time.\n"
		"The choices are kept in --conf FILE, else $XDG_CONFIG_HOME/xspe/%s.cfg (~/.config/xspe/%s.cfg).\n"
		"--shot reads them only from --conf, and never writes them.\n",
		prog, prog, screens, dialogs, prog, prog, prog, prog, prog, prog);
}

int sv_args(int argc, char **argv, const char *prog, const char *screens, const char *dialogs, SvArgs *o)
{
	self_path(argv[0], o->self, sizeof o->self);
	/* the build calls this program as cmake: -P SCRIPT, -E COMMAND, and -DNAME=VALUE... -P SCRIPT (as gui) */
	if (argc > 1 && argv[1][0] == '-' && argv[1][1] && strchr("DPE", argv[1][1]))
		return cmk_main(argc, argv, o->self);
	const char *out = NULL, *vk = "spec", *optfmt = NULL, *mopt_m = NULL, *mopt_f = NULL;
	int build = 0, jobs = 0, vkset = 0, ndefs = 0;
	if (!o->w)
		o->w = 1280, o->h = 760;
	o->wait_ms = 400;
	const char **defs = calloc((size_t)argc + 1, sizeof *defs);
	for (int i = 1; i < argc; i++) {
		const char *s = argv[i];
		int more_args = i + 1 < argc;
		if (!strcmp(s, "--help") || !strcmp(s, "-h")) {
			usage(stdout, prog, screens, dialogs);
			return 0;
		} else if (!strcmp(s, "--src") && more_args) {
			o->src = argv[++i];
		} else if (!strcmp(s, "--out") && more_args) {
			out = argv[++i];
		} else if (!strcmp(s, "--jobs") && more_args) {
			jobs = atoi(argv[++i]);
		} else if (!strcmp(s, "--vk-limits") && more_args) {
			vk = argv[++i], vkset = 1;
		} else if (!strncmp(s, "-D", 2) && (s[2] || more_args)) {
			const char *d = s[2] ? s + 2 : argv[++i];
			if (!strchr(d, '=')) {
				fprintf(stderr, "%s: -D wants NAME=VALUE, not %s\n", prog, d);
				return 2;
			}
			defs[ndefs++] = d;
		} else if (!strcmp(s, "--build") && more_args) {
			build = 1;
			o->machine = argv[++i];
			if (i + 1 < argc && argv[i + 1][0] != '-')
				o->mode = argv[++i];
		} else if (!strcmp(s, "--machine-options") && i + 2 < argc) {
			mopt_m = argv[++i];
			mopt_f = argv[++i];
		} else if (!strcmp(s, "--options") && more_args) {
			/* the build's options, as gui --options (the GPU back ends of More are read so) */
			build = 2;
			o->machine = argv[++i];
			if (i + 1 < argc && argv[i + 1][0] != '-')
				o->mode = argv[++i];
			optfmt = optfmt ? optfmt : "lh";
			vkset = vkset ? vkset : 2;
		} else if (!strcmp(s, "--format") && more_args) {
			optfmt = argv[++i];
		} else if (!strcmp(s, "--conf") && more_args) {
			o->conf = argv[++i];
		} else if (!strcmp(s, "--games") && more_args) {
			o->games = argv[++i];
		} else if (!strcmp(s, "--font") && more_args) {
			o->font = argv[++i];
		} else if (!strcmp(s, "--scale") && more_args) {
			o->scale = atof(argv[++i]);
		} else if (!strcmp(s, "--shot") && more_args) {
			o->shot = argv[++i];
		} else if (!strcmp(s, "--screen") && more_args) {
			o->screen = argv[++i];
		} else if (!strcmp(s, "--machine") && more_args) {
			o->machine = argv[++i];
		} else if (!strcmp(s, "--mode") && more_args) {
			o->mode = argv[++i];
		} else if (!strcmp(s, "--more")) {
			o->more = 1;
		} else if (!strcmp(s, "--dialog") && more_args) {
			o->dialog = argv[++i];
		} else if (!strcmp(s, "--game") && more_args) {
			o->game = atoi(argv[++i]);
		} else if (!strcmp(s, "--log") && more_args) {
			o->logp = argv[++i];
		} else if (!strcmp(s, "--wait") && more_args) {
			o->wait_ms = atoi(argv[++i]);
		} else if (!strcmp(s, "--click") && more_args) {
			if (o->nclick < SV_MAXCLICK &&
			    sscanf(argv[++i], "%d,%d", &o->click_xy[2 * o->nclick], &o->click_xy[2 * o->nclick + 1]) == 2)
				o->nclick++;
		} else if (!strcmp(s, "--size") && more_args) {
			if (sscanf(argv[++i], "%dx%d", &o->w, &o->h) != 2 || o->w < 320 || o->h < 240) {
				fprintf(stderr, "%s: --size wants WxH, at least 320x240\n", prog);
				return 2;
			}
		} else {
			fprintf(stderr, "%s: %s is not an option here\n", prog, s);
			usage(stderr, prog, screens, dialogs);
			return 2;
		}
	}
	if (o->src) {
		if (!realpath(o->src, o->srcbuf)) {
			fprintf(stderr, "%s: %s: %s\n", prog, o->src, strerror(errno));
			return 1;
		}
	} else {
		default_src(o->srcbuf, sizeof o->srcbuf);
	}
	if (mopt_m)
		return front_machine_options(o->srcbuf, mopt_m, mopt_f);
	if (build) {
		if (!is_tree(o->srcbuf)) {
			fprintf(stderr, "%s: %s is not an xspe source tree (no CMakeLists.txt and src/sys): give --src\n",
				prog, o->srcbuf);
			return 1;
		}
		return front_build(o->self, o->srcbuf, o->machine, o->mode, out, jobs, vk, vkset, 0, defs,
				   build == 2 ? optfmt : NULL);
	}
	free(defs);
	return -1;
}
