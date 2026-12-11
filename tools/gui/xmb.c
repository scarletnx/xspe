/* SPDX-License-Identifier: GPL-3.0-or-later
   Parts of this file (the layout values, the item positions, the easings and their times, the Electric Blue
   theme's colours, the simple ribbon, the text shadow, the dark layer) are ported from RetroArch v1.22.2
   ([RETROARCH] in docs/refs.md): menu/drivers/xmb.c, gfx/gfx_animation.c, gfx/gfx_display.c, gfx/drivers/gl2.c
   and the simple ribbon's shaders in gfx/drivers/gl_shaders/, GPL-3.0-or-later, with these copyright lines:
     Copyright (C) 2010-2014 - Hans-Kristian Arntzen
     Copyright (C) 2011-2018 - Daniel De Matteis
     Copyright (C) 2012-2015 - Michael Lelli
     Copyright (C) 2014-2018 - Jean-Andre Santoni
     Copyright (C) 2016-2019 - Brad Parker
     Copyright (C) 2018 - Alfredo Monclus
   No icon, picture or font of RetroArch or of its assets is in it: the icons are drawn here in code.

   xmb.c: the cross-bar front end (README.md, "The cross-bar GUI"): the categories on one horizontal line, the
   items of the chosen category in a column under it, the items before it above the line. A choice opens a panel
   at the side (a sheet from the bottom on a narrow screen). It does what dumb.c does, with the same shell
   (front.c: the consoles, the kits, the games, the build, a game, the options) and the same SDL parts (sdlfe.c);
   only the look and the input are its own. The look is RetroArch's legacy XMB: its PS3 layout, the Electric Blue
   theme with the simple ribbon, its monochrome style of icons (drawn here in code), its tweens of 166.67 ms. The keyboard, the mouse, touch (SDL's
   mouse events from a finger, and drags) and an SDL gamepad move it. */
#include "port.h"
#include "front.h"
#include "proc.h"
#include "cmk.h"
#include "mach.h"
#include "draw.h"
#include "metro.h"
#include "ftext.h"
#include "icons.h"
#include "mopts.h"
#include "sdlfe.h"

#include <errno.h>
#include <math.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <SDL3/SDL.h>

/* ---- the state ---- */

enum { C_GAMES, C_CONSOLES, C_MAKE, C_MESSAGES, C_SETTINGS, NCAT };
static const char *const cat_name[NCAT] = {"Games", "Consoles", "Making", "Messages", "Settings"};

/* what an item or a row does */
enum {
	A_NONE, A_PICK_GAMES, A_GAME, A_STOP_GAME, A_CONSOLE, A_ALLCONS, A_TO_CONSOLES, A_LOG, A_BUILD_STOP,
	A_BUILD_AGAIN, A_LOG_CLEAR, A_JOBS, A_VK, A_QUIT,
	/* the rows of a panel */
	P_MODE, P_MAKE, P_PROGRESS, P_TOGAMES, P_GPU, P_FLAG, P_PATH, P_CLEAR, P_PLAY
};
/* the panels */
enum { PN_NONE, PN_CONSOLE, PN_PLAY, PN_LOG };
enum { DL_NONE, DL_QUIT, DL_MSG, DL_NEED };
/* the glyphs of the items that are not a game or a console */
enum { G_GAMES, G_CONSOLES, G_MAKE, G_MESSAGES, G_SETTINGS, G_FOLDER, G_STOP, G_AGAIN, G_PAGE, G_CLEAR, G_JOBS,
       G_LIMITS, G_QUIT, G_MORE, G_DISC, G_BOX, G_CART, G_WINDOW, G_RADIO, G_RADIO_ON, G_SWITCH, G_SWITCH_ON,
       G_ARROW };
/* an icon: a glyph, a game's kind, or a console's name */
enum { IK_GLYPH, IK_GAME, IK_CONSOLE };
/* the rows of a panel */
enum { R_HEAD, R_INFO, R_ITEM };

/* what can be pressed: a kind and an index */
enum { H_CAT = 1, H_ITEM, H_ROW, H_DBTN, H_BACK, H_SHADE };
#define HID(k, i) ((k) << 16 | ((i) & 0xffff))

enum { MAXHOT = 512, MAXITEM = 4200, MAXROW = 160 };

typedef struct {
	int act, arg, icon, glyph, kind;
	const char *ext;
	char title[200], sub[240];
	uint32_t col;
} Item;

typedef struct {
	int kind, act, arg, on, en, tag; /* tag: 1 Needed (a file), 2 the usual choice */
	char label[300], value[300];
} Row;

typedef struct {
	int id;
	Rect r;
} Hot;

/* a tween ([RETROARCH] gfx_animation_push): from FROM at T0 to TO */
typedef struct {
	double from, to, t0, last;
	int on;
} Tw;

typedef struct {
	SdlView v;
	Fe f;
	double scale, t, last; /* t: the clock of the animations (a picture's in --shot: 1/60 s each) */
	int quit, shot, narrow;

	int cat, isel[NCAT], all; /* all: every console, not only those whose games the library has */
	double catpos, itempos[NCAT], intro;
	Tw tw_cat, tw_item[NCAT], tw_row, tw_panel, tw_dlg, tw_intro;
	Item *items;
	int nitems;

	int panel, panel_for, psel, nrows; /* panel_for: the console or the game of the panel */
	double panelv, ppos; /* panelv: how far the list is open, 0 to 1, linear */
	Row rows[MAXROW];
	int logback; /* the lines from the end that the log panel is scrolled */

	int dlg, dsel, ndbtn;
	double dlgv;

	Hot hot[MAXHOT];
	int nhot;
	int down, dragging, downx, downy, mx, my;
	double dragx, dragy;

	char toast[256];
	double toast_t;
	SDL_Gamepad *pad;
	int padx, pady; /* the left stick's last direction, for one step each time it leaves the middle */

	int nclick, click_xy[2 * SV_MAXCLICK];
} App;

static double now_s(void) { return (double)SDL_GetTicks() / 1000.0; }
static int S(const App *a, double v) { return (int)(v * a->scale + 0.5); }
static int inside(Rect r, int x, int y) { return x >= r.x && y >= r.y && x < r.x + r.w && y < r.y + r.h; }
static double clampd(double v, double lo, double hi) { return v < lo ? lo : v > hi ? hi : v; }

static void hot(App *a, int id, Rect r)
{
	if (a->nhot < MAXHOT)
		a->hot[a->nhot++] = (Hot){id, r};
}

/* ---- the drawing: discs, rings and the background, all our own ---- */

/* a disc of radius R at (CX, CY), its edge smoothed */
static void disc(Canvas *c, double cx, double cy, double r, uint32_t col, int a)
{
	int x0 = (int)floor(cx - r - 1), x1 = (int)ceil(cx + r + 1), y0 = (int)floor(cy - r - 1),
	    y1 = (int)ceil(cy + r + 1);
	for (int y = y0; y <= y1; y++)
		for (int x = x0; x <= x1; x++) {
			double dx = x + 0.5 - cx, dy = y + 0.5 - cy, k = r + 0.5 - sqrt(dx * dx + dy * dy);
			if (k > 0)
				mt_dot(c, x, y, col, k >= 1 ? a : (int)(a * k));
		}
}

/* a ring of radius R (its outer edge) and thickness T */
static void ring(Canvas *c, double cx, double cy, double r, double t, uint32_t col, int a)
{
	int x0 = (int)floor(cx - r - 1), x1 = (int)ceil(cx + r + 1), y0 = (int)floor(cy - r - 1),
	    y1 = (int)ceil(cy + r + 1);
	for (int y = y0; y <= y1; y++)
		for (int x = x0; x <= x1; x++) {
			double dx = x + 0.5 - cx, dy = y + 0.5 - cy, d = sqrt(dx * dx + dy * dy);
			double k = fmin(r + 0.5 - d, d - (r - t) + 0.5);
			if (k > 0)
				mt_dot(c, x, y, col, k >= 1 ? a : (int)(a * k));
		}
}

/* a rectangle with round corners of radius RAD */
static void rrect(Canvas *c, Rect r, int rad, uint32_t col, int a)
{
	if (rad * 2 > r.h)
		rad = r.h / 2;
	if (rad * 2 > r.w)
		rad = r.w / 2;
	mt_fill(c, (Rect){r.x + rad, r.y, r.w - 2 * rad, r.h}, col, a);
	mt_fill(c, (Rect){r.x, r.y + rad, rad, r.h - 2 * rad}, col, a);
	mt_fill(c, (Rect){r.x + r.w - rad, r.y + rad, rad, r.h - 2 * rad}, col, a);
	for (int y = 0; y < rad; y++)
		for (int x = 0; x < rad; x++) {
			double dx = rad - x - 0.5, dy = rad - y - 0.5, k = rad + 0.5 - sqrt(dx * dx + dy * dy);
			if (k <= 0)
				continue;
			int al = k >= 1 ? a : (int)(a * k);
			mt_dot(c, r.x + x, r.y + y, col, al);
			mt_dot(c, r.x + r.w - 1 - x, r.y + y, col, al);
			mt_dot(c, r.x + x, r.y + r.h - 1 - y, col, al);
			mt_dot(c, r.x + r.w - 1 - x, r.y + r.h - 1 - y, col, al);
		}
}

/* a triangle, filled: its points in XY */
static void tri(Canvas *c, const double *p, uint32_t col, int a)
{
	double y0 = fmin(p[1], fmin(p[3], p[5])), y1 = fmax(p[1], fmax(p[3], p[5]));
	for (int y = (int)floor(y0); y <= (int)ceil(y1); y++) {
		double yc = y + 0.5, lo = 1e9, hi = -1e9;
		for (int e = 0; e < 3; e++) {
			const double *u = p + 2 * e, *v = p + 2 * ((e + 1) % 3);
			if ((u[1] <= yc && v[1] > yc) || (v[1] <= yc && u[1] > yc)) {
				double x = u[0] + (yc - u[1]) * (v[0] - u[0]) / (v[1] - u[1]);
				lo = fmin(lo, x), hi = fmax(hi, x);
			}
		}
		for (int x = (int)floor(lo); x < (int)ceil(hi); x++) {
			double cov = fmin(1, fmin(x + 1 - lo, hi - x));
			if (cov > 0)
				mt_dot(c, x, y, col, (int)(a * cov));
		}
	}
}

/* the Electric Blue colour theme, RetroArch's default ([RETROARCH] menu/drivers/xmb.c, gradient_electric_blue,
   XMB_THEME_ELECTRIC_BLUE, DEFAULT_XMB_THEME): the four corners of the background's quad, in the order of
   gl2_vertexes (gfx/drivers/gl2.c: (0,0), (1,0), (0,1), (1,1), y up): the lower left, the lower right, the upper
   left, the upper right */
static const int theme_corner[4][3] = {{1, 2, 67}, {1, 73, 183}, {1, 93, 194}, {3, 162, 254}};
/* the letters on a white console box */
static const uint32_t theme_ink = 0x01247a;

/* ---- the simple ribbon ([RETROARCH] gfx/drivers/gl_shaders/legacy_pipeline_xmb_ribbon_simple.glsl.vert.h and
   pipeline_xmb_ribbon_simple.glsl.frag.h; menu/drivers/xmb.c, xmb_init_ribbon; gfx/drivers/gl2.c,
   gfx_display_gl2_draw_pipeline) ----

   RetroArch draws a strip of 64 x 64 vertices over the screen. Each vertex (x, z), both from -1 to 1, gets the
   height y = -cos((x + z/3 + time) * 2) / 10 - noise(x + time/2, 0, 3z) / 4, and each of its triangles adds 5%
   to the colour under it (the colour 0.05 blended with GL_DST_COLOR, GL_ONE: dst * 1.05). time grows by 0.01 at
   each picture. Here the same vertices are computed (4096 a picture, as RetroArch's vertex shader does); between
   two columns of vertices a band of the strip is the space between two straight lines, so each column of pixels
   gets, for each band, the span of rows it covers. The spans go into a table of differences, which the pass over
   the rows adds up: each pixel is written once, with the gradient times 1.05 to the power of the bands over it. */

enum { RB_ROWS = 64, RB_COLS = 64 };

static double fract(double v) { return v - floor(v); }
static double iqhash(double n) { return fract(sin(n) * 43758.5453); }

static double noise3(double x, double y, double z)
{
	double px = floor(x), py = floor(y), pz = floor(z);
	double fx = x - px, fy = y - py, fz = z - pz;
	fx = fx * fx * (3 - 2 * fx), fy = fy * fy * (3 - 2 * fy), fz = fz * fz * (3 - 2 * fz);
	double n = px + py * 57 + 113 * pz;
#define MIX(a, b, k) ((a) + ((b) - (a)) * (k))
	return MIX(MIX(MIX(iqhash(n + 0), iqhash(n + 1), fx), MIX(iqhash(n + 57), iqhash(n + 58), fx), fy),
		   MIX(MIX(iqhash(n + 113), iqhash(n + 114), fx), MIX(iqhash(n + 170), iqhash(n + 171), fx), fy), fz);
#undef MIX
}

static double ribbon_y(double x, double z, double time)
{
	return -cos((x + z / 3 + time) * 2) / 10 - noise3(x + time / 2, 0, z * 3) / 4;
}

static void background(App *a)
{
	Canvas *c = &a->v.cv;
	int w = c->w, h = c->h;
	static short *diff, *acc;
	static int dw, dh;
	if (w != dw || h != dh) {
		free(diff), free(acc);
		diff = calloc((size_t)w * (size_t)(h + 2), sizeof *diff);
		acc = calloc((size_t)w, sizeof *acc);
		dw = w, dh = h;
	}
	/* the vertices: their heights, in rows of pixels (y up in GL) */
	static float vy[RB_ROWS][RB_COLS];
	double time = a->t * 0.6; /* 0.01 a picture at 60 pictures a second */
	for (int r = 0; r < RB_ROWS; r++)
		for (int k = 0; k < RB_COLS; k++) {
			double x = (double)k / (RB_COLS - 1) * 2 - 1, z = (double)r / (RB_ROWS - 1) * 2 - 1;
			vy[r][k] = (float)((1 - ribbon_y(x, z, time)) / 2 * h);
		}
	/* the bands: for each column of pixels, the rows that each band covers; YMIN to YMAX holds them all */
	int ymin = h, ymax = -1;
	for (int x = 0; x < w; x++) {
		double fc = (x + 0.5) / w * (RB_COLS - 1);
		int c0 = (int)fc;
		if (c0 > RB_COLS - 2)
			c0 = RB_COLS - 2;
		float k = (float)(fc - c0), prev = 0;
		for (int r = 0; r < RB_ROWS; r++) {
			float y = vy[r][c0] + (vy[r][c0 + 1] - vy[r][c0]) * k;
			if (r) {
				float lo = y < prev ? y : prev, hi = y < prev ? prev : y;
				int y0 = (int)ceilf(lo - 0.5f), y1 = (int)floorf(hi - 0.5f);
				y0 = y0 < 0 ? 0 : y0, y1 = y1 >= h ? h - 1 : y1;
				if (y0 <= y1) {
					ymin = y0 < ymin ? y0 : ymin, ymax = y1 > ymax ? y1 : ymax;
					diff[(size_t)y0 * w + x]++;
					diff[(size_t)(y1 + 1) * w + x]--;
				}
			}
			prev = y;
		}
	}
	/* 1.05 to the power of 0 to 63, in 8.8 */
	static int32_t pw[RB_ROWS];
	if (!pw[0])
		for (int i = 0; i < RB_ROWS; i++)
			pw[i] = (int32_t)(256 * pow(1.05, i) + 0.5);
	/* the gradient: two triangles of the quad, each colour affine in each (the lower left below the diagonal
	   from the lower right to the upper left), in 16.16 */
	const int(*q)[3] = theme_corner;
	for (int y = 0; y < h; y++) {
		uint32_t *p = c->px + (size_t)y * (size_t)w;
		short *d = diff + (size_t)y * w;
		double v = 1 - (y + 0.5) / h, du = 1.0 / w;
		int split = (int)ceil((1 - v) * w - 0.5); /* the first x of the upper right triangle */
		split = split < 0 ? 0 : split > w ? w : split;
		for (int part = 0; part < 2; part++) {
			int x0 = part ? split : 0, x1 = part ? w : split;
			if (x0 >= x1)
				continue;
			int32_t col[3], step[3];
			double u = (x0 + 0.5) / w;
			for (int ch = 0; ch < 3; ch++) {
				double cv, dc;
				if (!part)
					cv = q[0][ch] + u * (q[1][ch] - q[0][ch]) + v * (q[2][ch] - q[0][ch]), dc = q[1][ch] - q[0][ch];
				else
					cv = q[3][ch] + (1 - u) * (q[2][ch] - q[3][ch]) + (1 - v) * (q[1][ch] - q[3][ch]),
					dc = q[3][ch] - q[2][ch];
				col[ch] = (int32_t)(cv * 65536), step[ch] = (int32_t)(dc * du * 65536);
			}
			int32_t r = col[0], g = col[1], b = col[2];
			if (y < ymin || y > ymax + 1) {
				/* no band here: the gradient alone */
				for (int x = x0; x < x1; x++) {
					p[x] = (uint32_t)(r >> 16) << 16 | (uint32_t)(g >> 16) << 8 | (uint32_t)(b >> 16);
					r += step[0], g += step[1], b += step[2];
				}
				continue;
			}
			for (int x = x0; x < x1; x++) {
				int k = acc[x] += d[x];
				d[x] = 0;
				int32_t f = pw[k < 0 ? 0 : k >= RB_ROWS ? RB_ROWS - 1 : k];
				/* 8.8 times 8.8: below 2^31 */
				int32_t rr = (r >> 8) * f >> 16, gg = (g >> 8) * f >> 16, bb = (b >> 8) * f >> 16;
				p[x] = (uint32_t)(rr > 255 ? 255 : rr) << 16 | (uint32_t)(gg > 255 ? 255 : gg) << 8 |
				       (uint32_t)(bb > 255 ? 255 : bb);
				r += step[0], g += step[1], b += step[2];
			}
		}
	}
	/* the last row's ends, so that the table is all zero for the next picture */
	for (int x = 0; x < w; x++)
		diff[(size_t)h * w + x] = 0, acc[x] = 0;
}

/* ---- the icons: drawn in code ---- */

static void glyph(App *a, int g, double cx, double cy, double sz, uint32_t col, int al)
{
	Canvas *c = &a->v.cv;
	double r = sz / 2, t = fmax(1.5, sz / 16);
	switch (g) {
	case G_GAMES: {
		ring(c, cx, cy, r, t, col, al);
		double p[6] = {cx - r * 0.28, cy - r * 0.42, cx - r * 0.28, cy + r * 0.42, cx + r * 0.46, cy};
		tri(c, p, col, al);
		break;
	}
	case G_CONSOLES: {
		Rect b = {(int)(cx - r), (int)(cy - r * 0.45), (int)(2 * r), (int)(r * 0.9)};
		rrect(c, b, (int)(r * 0.18), col, al);
		Rect s = {(int)(cx - r * 0.7), (int)(cy - r * 0.12), (int)(r * 0.8), (int)fmax(2, r * 0.12)};
		mt_fill(c, s, 0x101014, al);
		disc(c, cx + r * 0.55, cy, r * 0.12, 0x101014, al);
		break;
	}
	case G_MAKE: {
		/* a cog: a ring with eight teeth */
		ring(c, cx, cy, r * 0.62, r * 0.26, col, al);
		for (int i = 0; i < 8; i++) {
			double an = i * M_PI / 4;
			mt_line(c, (int)(cx + cos(an) * r * 0.6), (int)(cy + sin(an) * r * 0.6), (int)(cx + cos(an) * r * 0.92),
				(int)(cy + sin(an) * r * 0.92), (int)fmax(2, r * 0.22), col, al);
		}
		break;
	}
	case G_MESSAGES:
	case G_PAGE: {
		Rect b = {(int)(cx - r * 0.75), (int)(cy - r * 0.85), (int)(r * 1.5), (int)(r * 1.7)};
		rrect(c, b, (int)(r * 0.15), col, al);
		for (int i = 0; i < 4; i++)
			mt_fill(c, (Rect){(int)(cx - r * 0.5), (int)(cy - r * 0.5 + i * r * 0.32), (int)(r * (i == 3 ? 0.6 : 1.0)),
					  (int)fmax(2, r * 0.1)},
				0x101014, al);
		break;
	}
	case G_SETTINGS:
	case G_JOBS:
	case G_LIMITS:
		for (int i = 0; i < 3; i++) {
			double y = cy - r * 0.6 + i * r * 0.6, kx = cx + r * (i == 1 ? 0.35 : i ? -0.1 : -0.45);
			mt_fill(c, (Rect){(int)(cx - r), (int)(y - t / 2), (int)(2 * r), (int)t}, col, al);
			disc(c, kx, y, r * 0.2, col, al);
		}
		break;
	case G_FOLDER: {
		rrect(c, (Rect){(int)(cx - r), (int)(cy - r * 0.6), (int)(r * 0.9), (int)(r * 0.4)}, (int)(r * 0.1), col, al);
		rrect(c, (Rect){(int)(cx - r), (int)(cy - r * 0.4), (int)(2 * r), (int)(r * 1.1)}, (int)(r * 0.12), col, al);
		break;
	}
	case G_STOP:
		rrect(c, (Rect){(int)(cx - r * 0.6), (int)(cy - r * 0.6), (int)(r * 1.2), (int)(r * 1.2)}, (int)(r * 0.15), col,
		      al);
		break;
	case G_AGAIN: {
		ring(c, cx, cy, r * 0.8, t * 1.4, col, al);
		double p[6] = {cx + r * 0.5, cy - r * 0.95, cx + r * 1.05, cy - r * 0.45, cx + r * 0.35, cy - r * 0.25};
		tri(c, p, col, al);
		break;
	}
	case G_CLEAR:
		mt_line(c, (int)(cx - r * 0.6), (int)(cy - r * 0.6), (int)(cx + r * 0.6), (int)(cy + r * 0.6), (int)(t * 1.6),
			col, al);
		mt_line(c, (int)(cx + r * 0.6), (int)(cy - r * 0.6), (int)(cx - r * 0.6), (int)(cy + r * 0.6), (int)(t * 1.6),
			col, al);
		break;
	case G_QUIT:
		ring(c, cx, cy, r * 0.8, t * 1.4, col, al);
		mt_fill(c, (Rect){(int)(cx - t), (int)(cy - r), (int)(2 * t), (int)r}, col, al);
		break;
	case G_MORE:
		for (int i = -1; i <= 1; i++)
			disc(c, cx + i * r * 0.6, cy, r * 0.18, col, al);
		break;
	case G_DISC:
		ring(c, cx, cy, r * 0.9, r * 0.6, col, al);
		break;
	case G_BOX:
		mt_fill(c, (Rect){(int)(cx - r * 0.8), (int)(cy - r * 0.5), (int)(r * 1.6), (int)(r * 1.3)}, col, al);
		mt_fill(c, (Rect){(int)(cx - r * 0.9), (int)(cy - r * 0.8), (int)(r * 1.8), (int)(r * 0.22)}, col, al);
		break;
	case G_CART:
		/* a cartridge: its shell, the label's window and the contacts' edge */
		mt_frame(c, (Rect){(int)(cx - r * 0.7), (int)(cy - r * 0.85), (int)(r * 1.4), (int)(r * 1.45)},
			 (int)fmax(1, t * 1.3), col, al);
		mt_fill(c, (Rect){(int)(cx - r * 0.45), (int)(cy - r * 0.6), (int)(r * 0.9), (int)(r * 0.6)}, col, al);
		mt_fill(c, (Rect){(int)(cx - r * 0.5), (int)(cy + r * 0.6), (int)(r * 1.0), (int)(r * 0.25)}, col, al);
		break;
	case G_WINDOW:
		mt_frame(c, (Rect){(int)(cx - r * 0.9), (int)(cy - r * 0.7), (int)(r * 1.8), (int)(r * 1.4)}, (int)fmax(1, t),
			 col, al);
		mt_fill(c, (Rect){(int)(cx - r * 0.9), (int)(cy - r * 0.7), (int)(r * 1.8), (int)(r * 0.3)}, col, al);
		break;
	case G_RADIO:
	case G_RADIO_ON:
		ring(c, cx, cy, r * 0.55, fmax(1.5, r * 0.12), col, al);
		if (g == G_RADIO_ON)
			disc(c, cx, cy, r * 0.3, col, al);
		break;
	case G_SWITCH:
	case G_SWITCH_ON:
		rrect(c, (Rect){(int)(cx - r * 0.8), (int)(cy - r * 0.4), (int)(r * 1.6), (int)(r * 0.8)}, (int)(r * 0.4), col,
		      g == G_SWITCH_ON ? al : al / 3);
		disc(c, cx + (g == G_SWITCH_ON ? r * 0.4 : -r * 0.4), cy, r * 0.3, col, al);
		break;
	case G_ARROW: {
		double p[6] = {cx - r * 0.3, cy - r * 0.5, cx - r * 0.3, cy + r * 0.5, cx + r * 0.5, cy};
		tri(c, p, col, al);
		break;
	}
	}
}

/* a console's icon: a rounded box with its short name */
static void console_icon(App *a, const char *name, double cx, double cy, double sz, uint32_t col, int al)
{
	Canvas *c = &a->v.cv;
	Rect b = {(int)(cx - sz / 2), (int)(cy - sz * 0.36), (int)sz, (int)(sz * 0.72)};
	rrect(c, b, (int)(sz * 0.12), col, al);
	char up[16];
	size_t n = 0;
	for (; name[n] && n < 6; n++)
		up[n] = (char)(name[n] >= 'a' && name[n] <= 'z' ? name[n] - 32 : name[n]);
	up[n] = 0;
	int px = (int)(sz * (n > 4 ? 0.2 : 0.26));
	int tw = ft_width(up, -1, FT_BOLD, px);
	ft_draw(c, (int)(cx - tw / 2.0), (int)(cy - ft_line(FT_BOLD, px) / 2.0), up, -1, FT_BOLD, px, theme_ink, al);
}

static void item_icon(App *a, const Item *it, double cx, double cy, double sz, int al)
{
	if (it->icon == IK_GAME) {
		static const int kg[IC_NKINDS] = {G_DISC, G_BOX, G_CART, G_WINDOW};
		glyph(a, kg[it->kind >= 0 && it->kind < IC_NKINDS ? it->kind : IC_PROGRAM], cx, cy, sz * 0.8, 0xffffff, al);
	} else if (it->icon == IK_CONSOLE) {
		console_icon(a, it->ext, cx, cy, sz, it->col, al);
	} else {
		glyph(a, it->glyph, cx, cy, sz * 0.8, 0xffffff, al); /* the monochrome style: all white */
	}
}

/* ---- the items of each category, made again for each picture from the shell's state ---- */

static Item *add(App *a, int act, int arg, int icon, int g)
{
	if (a->nitems == MAXITEM)
		return &a->items[MAXITEM - 1];
	Item *it = &a->items[a->nitems++];
	memset(it, 0, sizeof *it);
	it->act = act, it->arg = arg, it->icon = icon, it->glyph = g, it->col = 0xffffff;
	return it;
}

static int building(const App *a) { return a->f.b.pid != 0; }

static void make_items(App *a, int cat)
{
	Fe *f = &a->f;
	a->nitems = 0;
	char t[128];
	switch (cat) {
	case C_GAMES:
		if (f->r.pid) {
			Item *it = add(a, A_STOP_GAME, 0, IK_GLYPH, G_STOP);
			snprintf(it->title, sizeof it->title, "Stop %.190s", f->rgame);
			snprintf(it->sub, sizeof it->sub, "It runs on the %s.", f->rcons);
			it->col = M_RED;
		}
		for (int i = 0; i < f->ng; i++) {
			Item *it = add(a, A_GAME, i, IK_GAME, 0);
			it->kind = f->gv[i].ext->kind, it->ext = f->gv[i].ext->ext;
			snprintf(it->title, sizeof it->title, "%s", f->gv[i].name);
			snprintf(it->sub, sizeof it->sub, "%s, .%s", icon_words(it->kind), it->ext);
		}
		{
			Item *it = add(a, A_PICK_GAMES, 0, IK_GLYPH, G_FOLDER);
			snprintf(it->title, sizeof it->title, "%s", f->games[0] ? "Change the games folder" : "Choose the games folder");
			snprintf(it->sub, sizeof it->sub, "%.230s",
				 f->games[0] ? f->games : "xspe lists the games in a folder. It never changes them.");
			it->col = f->games[0] ? 0xffffff : M_VIOLET;
		}
		break;
	case C_CONSOLES: {
		int hidden = 0;
		for (int i = 0; i < f->nmach; i++) {
			if (!fe_listed(f, i, a->all)) {
				hidden++;
				continue;
			}
			const MachInfo *m = &f->machs[i];
			Item *it = add(a, A_CONSOLE, i, IK_CONSOLE, 0);
			it->ext = m->name;
			fe_title(m, it->title, sizeof it->title);
			int ready = fe_kit_for(f, m->name, NULL) != NULL;
			it->col = 0xffffff;
			snprintf(it->sub, sizeof it->sub, "%s",
				 m->refused[0]		    ? "Not finished in xspe yet."
				 : building(a) && f->bmach == i ? "Being made now."
				 : ready			    ? "Ready to play."
								    : "Not made yet. Open it to make it.");
		}
		Item *it = add(a, A_ALLCONS, 0, IK_GLYPH, G_MORE);
		snprintf(it->title, sizeof it->title, "%s", a->all ? "Show fewer consoles" : "Show all consoles");
		snprintf(it->sub, sizeof it->sub, a->all ? "Only those whose games the library lists."
							 : "%d more, some not finished.",
			 hidden);
		break;
	}
	case C_MAKE:
		if (f->phase == B_NONE && !building(a)) {
			Item *it = add(a, A_TO_CONSOLES, 0, IK_GLYPH, G_MAKE);
			snprintf(it->title, sizeof it->title, "Nothing is being made");
			snprintf(it->sub, sizeof it->sub, "Open a console in Consoles, then Make it.");
		} else {
			char buf[96];
			fe_title(&f->machs[f->bmach], t, sizeof t);
			Item *it = add(a, A_LOG, 0, IK_GLYPH, G_MAKE);
			snprintf(it->title, sizeof it->title, "%s %s", building(a) ? "Making" : "The emulator of the", t);
			snprintf(it->sub, sizeof it->sub, "%s", fe_phase_words(f, buf, sizeof buf));
			it->col = f->phase == B_DONE ? M_GREEN : f->phase == B_FAILED ? M_RED : M_YELLOW;
			if (building(a)) {
				it = add(a, A_BUILD_STOP, 0, IK_GLYPH, G_STOP);
				snprintf(it->title, sizeof it->title, "Stop");
				snprintf(it->sub, sizeof it->sub, "What is made so far stays: the next time is faster.");
				it->col = M_RED;
			} else {
				it = add(a, A_BUILD_AGAIN, 0, IK_GLYPH, G_AGAIN);
				snprintf(it->title, sizeof it->title, "Make it again");
				snprintf(it->sub, sizeof it->sub, "%s, the mode %s.", t, f->bmode);
			}
			it = add(a, A_LOG, 0, IK_GLYPH, G_PAGE);
			snprintf(it->title, sizeof it->title, "See what it says");
			snprintf(it->sub, sizeof it->sub, "%.230s", f->lastline[0] ? f->lastline : "The messages of the build.");
		}
		break;
	case C_MESSAGES: {
		Item *it = add(a, A_LOG, 0, IK_GLYPH, G_PAGE);
		snprintf(it->title, sizeof it->title, "All the messages");
		snprintf(it->sub, sizeof it->sub, "%d line%s from the builds and the games.", f->nlog, f->nlog == 1 ? "" : "s");
		it = add(a, A_LOG_CLEAR, 0, IK_GLYPH, G_CLEAR);
		snprintf(it->title, sizeof it->title, "Clear the messages");
		snprintf(it->sub, sizeof it->sub, "The file log.txt of each build keeps them.");
		break;
	}
	case C_SETTINGS: {
		Item *it = add(a, A_JOBS, 0, IK_GLYPH, G_JOBS);
		snprintf(it->title, sizeof it->title, "Jobs at once: %d", f->jobs);
		snprintf(it->sub, sizeof it->sub, "How many parts the build makes at the same time. Left and right change it.");
		it = add(a, A_VK, 0, IK_GLYPH, G_LIMITS);
		snprintf(it->title, sizeof it->title, "Graphics limits: %s", f->vkdev ? "this computer's" : "standard");
		snprintf(it->sub, sizeof it->sub, "Standard limits make an emulator that runs on any computer.");
		it = add(a, A_QUIT, 0, IK_GLYPH, G_QUIT);
		snprintf(it->title, sizeof it->title, "Quit");
		snprintf(it->sub, sizeof it->sub, "Close xspe.");
		break;
	}
	}
}

/* ---- the panels: rows made again for each picture ---- */

static Row *row(App *a, int kind, int act, int arg, const char *label, const char *value)
{
	if (a->nrows == MAXROW)
		return &a->rows[MAXROW - 1];
	Row *r = &a->rows[a->nrows++];
	memset(r, 0, sizeof *r);
	r->kind = kind, r->act = act, r->arg = arg, r->en = 1;
	snprintf(r->label, sizeof r->label, "%s", label);
	snprintf(r->value, sizeof r->value, "%s", value ? value : "");
	return r;
}

static const char *cur_mode(const App *a) { return fe_cur_mode(&a->f); }

static void make_rows(App *a)
{
	Fe *f = &a->f;
	a->nrows = 0;
	char t[128], v[PATH_MAX + 64];
	if (a->panel == PN_PLAY) {
		if (a->panel_for < 0 || a->panel_for >= f->ng)
			return;
		const Game *g = &f->gv[a->panel_for];
		row(a, R_HEAD, 0, 0, g->name, NULL);
		int ch[64], hinted, n = fe_play_choices(f, g, ch, 64, &hinted);
		if (!n) {
			row(a, R_INFO, 0, 0,
			    "No emulator that can play it is made yet. Make one in Consoles: it takes some minutes, once.",
			    NULL);
			row(a, R_ITEM, A_TO_CONSOLES, 0, "Go to Consoles", NULL);
			return;
		}
		row(a, R_INFO, 0, 0, "Play it on:", NULL);
		for (int i = 0; i < n; i++) {
			fe_title(&f->machs[ch[i]], t, sizeof t);
			Row *r = row(a, R_ITEM, P_PLAY, ch[i], t, i < hinted ? "Its file is one of this console's." : NULL);
			r->tag = i < hinted ? 2 : 0;
			r->en = !f->r.pid;
		}
		if (f->r.pid)
			row(a, R_INFO, 0, 0, "A game runs now. Stop it first, in Games.", NULL);
		return;
	}
	if (a->panel != PN_CONSOLE || f->cur < 0)
		return;
	const MachInfo *m = &f->machs[f->cur];
	const char *mode = cur_mode(a), *kit = fe_kit_for(f, m->name, mode);
	int mine = building(a) && f->bmach == f->cur;
	fe_title(m, t, sizeof t);
	row(a, R_HEAD, 0, 0, t, NULL);
	if (m->refused[0]) {
		row(a, R_INFO, 0, 0, "xspe cannot make this console yet:", m->refused);
		return;
	}
	row(a, R_INFO, 0, 0,
	    kit ? "You can play its games now. Make it again after you update xspe."
		: "Before you can play its games, xspe makes an emulator for it on this computer. This takes some minutes.",
	    NULL);
	if (mine)
		row(a, R_ITEM, P_PROGRESS, 0, "See the progress", NULL);
	else
		row(a, R_ITEM, P_MAKE, 0, kit ? "Make it again" : "Make it", NULL)->en = !building(a);
	if (kit && !mine)
		row(a, R_ITEM, P_TOGAMES, 0, "Play a game", NULL);
	if (m->nmodes > 1) {
		row(a, R_HEAD, 0, 0, "What do you want to play?", NULL);
		for (int i = 0; i < m->nmodes; i++) {
			Row *r = row(a, R_ITEM, P_MODE, i, fe_mode_title(m->modes[i]), fe_mode_words(m->modes[i]));
			r->on = i == f->modei;
			r->en = !building(a);
		}
	}
	fe_opts_request(f);
	row(a, R_HEAD, 0, 0, "Graphics", NULL);
	if (f->ostate == 1)
		row(a, R_INFO, 0, 0, "Reading the choices...", NULL);
	else if (f->ostate == 3)
		row(a, R_INFO, 0, 0, "xspe could not read them:", f->oerr);
	else {
		char gk[64];
		snprintf(gk, sizeof gk, "gpu.%s", m->name);
		const char *gsel = fe_conf_get(f, gk);
		for (int i = 0; i < f->ngpu; i++) {
			if (!f->gpuok[i])
				continue;
			int def = !strcmp(f->gpuv[i], f->gpudef);
			Row *r = row(a, R_ITEM, P_GPU, i, fe_gpu_words(f->gpuv[i]), def ? "The usual choice." : NULL);
			r->on = gsel ? !strcmp(gsel, f->gpuv[i]) : def;
			r->en = !building(a);
			r->tag = def ? 2 : 0;
		}
	}
	fe_mo_refresh(f, m, mode, kit);
	int mbit = mopts_mode_bit(mode), needed, shown = fe_opts_shown(f, mode, &needed);
	row(a, R_HEAD, 0, 0, "Files and options", NULL);
	if (f->mostate == 0)
		row(a, R_INFO, 0, 0, "Reading them...", NULL);
	else if (f->mostate == 2)
		row(a, R_INFO, 0, 0, "xspe could not read them:", f->moerr);
	else if (!shown)
		row(a, R_INFO, 0, 0, "This console needs nothing more.", NULL);
	else
		row(a, R_INFO, 0, 0,
		    needed ? "You can leave all of these as they are, except a file marked Needed."
			   : "You can leave all of these as they are.",
		    NULL);
	for (int pass = 0; f->mostate == 1 && pass < 2; pass++)
		for (int i = 0; i < f->mo.n; i++) {
			const MOpt *o = &f->mo.v[i];
			int need = (o->needs & mbit) != 0;
			if (o->kind == MO_OTHER || (o->needs && !need) || need != (pass == 0))
				continue;
			char key[160];
			snprintf(key, sizeof key, "opt.%s.%s.%s", m->name, mode, o->name);
			const char *val = fe_conf_get(f, key);
			if (o->kind == MO_FLAG) {
				Row *r = row(a, R_ITEM, P_FLAG, i, o->what, val ? "On" : "Off");
				r->on = val != NULL;
			} else {
				const char *base = val ? strrchr(val, '/') : NULL;
				Row *r = row(a, R_ITEM, P_PATH, i, o->what, val ? (base ? base + 1 : val) : "Not chosen");
				r->tag = need ? 1 : 0;
				r->on = val != NULL;
				if (val)
					row(a, R_ITEM, P_CLEAR, i, "Clear the file above", NULL);
			}
		}
	row(a, R_HEAD, 0, 0, "Details", NULL);
	snprintf(v, sizeof v, "%s (the mode %s)", m->name, mode);
	row(a, R_INFO, 0, 0, "Short name", v);
	const char *kn = fe_kit_name(f, m, mode);
	row(a, R_INFO, 0, 0, "Emulator file", kn[0] ? kn : "(not known)");
	default_out(f->src, m->name, mode, v, sizeof v);
	row(a, R_INFO, 0, 0, "Folder", v);
}

/* ---- the actions ---- */

static void open_panel(App *a, int p, int arg)
{
	a->panel = p, a->panel_for = arg, a->psel = -1, a->logback = 0;
	make_rows(a);
	for (int i = 0; i < a->nrows && a->psel < 0; i++)
		if (a->rows[i].kind == R_ITEM && a->rows[i].en)
			a->psel = i;
}

static void close_panel(App *a) { a->panel = PN_NONE; }

static void open_dialog(App *a, int d)
{
	a->dlg = d, a->dsel = 0;
}

static void go_cat(App *a, int c)
{
	a->cat = c < 0 ? 0 : c >= NCAT ? NCAT - 1 : c;
	close_panel(a);
}

static void act_item(App *a, const Item *it)
{
	Fe *f = &a->f;
	switch (it->act) {
	case A_PICK_GAMES:
		f->pick_key[0] = 0;
		sv_pick(f, a->v.win, 1);
		break;
	case A_GAME:
		f->gsel = it->arg;
		open_panel(a, PN_PLAY, it->arg);
		break;
	case A_STOP_GAME:
		if (f->r.pid)
			child_kill(f->r.pid);
		break;
	case A_CONSOLE:
		fe_choose(f, it->arg);
		open_panel(a, PN_CONSOLE, it->arg);
		break;
	case A_ALLCONS:
		a->all = !a->all;
		break;
	case A_TO_CONSOLES:
		go_cat(a, C_CONSOLES);
		break;
	case A_LOG:
		open_panel(a, PN_LOG, 0);
		break;
	case A_BUILD_STOP:
		fe_build_stop(f);
		break;
	case A_BUILD_AGAIN:
		fe_choose_name(f, f->machs[f->bmach].name, f->bmode);
		fe_build_start(f);
		break;
	case A_LOG_CLEAR:
		fe_log_clear(f);
		break;
	case A_JOBS:
		f->jobs = f->jobs >= 64 ? 1 : f->jobs + 1;
		break;
	case A_VK:
		f->vkdev = !f->vkdev;
		break;
	case A_QUIT:
		open_dialog(a, DL_QUIT);
		break;
	}
}

static void act_row(App *a, const Row *r)
{
	Fe *f = &a->f;
	if (r->kind != R_ITEM || !r->en)
		return;
	const MachInfo *m = f->cur >= 0 ? &f->machs[f->cur] : NULL;
	char key[160];
	switch (r->act) {
	case A_TO_CONSOLES:
		go_cat(a, C_CONSOLES);
		break;
	case P_PLAY: {
		char t[128];
		fe_title(&f->machs[r->arg], t, sizeof t);
		close_panel(a);
		fe_game_start(f, a->panel_for, fe_kit_for(f, f->machs[r->arg].name, NULL), t);
		break;
	}
	case P_MAKE:
		fe_build_start(f);
		go_cat(a, C_MAKE);
		break;
	case P_PROGRESS:
		go_cat(a, C_MAKE);
		break;
	case P_TOGAMES:
		go_cat(a, C_GAMES);
		break;
	case P_MODE:
		f->modei = r->arg;
		f->kitname[0] = 0;
		break;
	case P_GPU: {
		char gk[64];
		snprintf(gk, sizeof gk, "gpu.%s", m->name);
		fe_conf_put(f, gk, !strcmp(f->gpuv[r->arg], f->gpudef) ? NULL : f->gpuv[r->arg]);
		break;
	}
	case P_FLAG:
	case P_PATH:
	case P_CLEAR: {
		const MOpt *o = &f->mo.v[r->arg];
		snprintf(key, sizeof key, "opt.%s.%s.%s", m->name, cur_mode(a), o->name);
		if (r->act == P_FLAG)
			fe_conf_put(f, key, r->on ? NULL : "1");
		else if (r->act == P_CLEAR)
			fe_conf_put(f, key, NULL);
		else {
			snprintf(f->pick_key, sizeof f->pick_key, "%s", key);
			f->need_go = 0;
			sv_pick(f, a->v.win, strstr(o->meta, "DIR") && !strstr(o->meta, "FILE"));
		}
		break;
	}
	}
}

/* the buttons of the dialog: their words, and what each does */
static int dlg_buttons(const App *a, const char **b)
{
	switch (a->dlg) {
	case DL_QUIT:
		b[0] = "Quit", b[1] = "Stay";
		return 2;
	case DL_NEED:
		b[0] = "Choose file", b[1] = "Cancel";
		return 2;
	case DL_MSG:
		b[0] = "OK";
		return 1;
	}
	return 0;
}

static void dlg_press(App *a, int i)
{
	Fe *f = &a->f;
	if (a->dlg == DL_QUIT && i == 0)
		a->quit = 1;
	if (a->dlg == DL_NEED && i == 0) {
		snprintf(f->pick_key, sizeof f->pick_key, "%s", f->need_key);
		f->need_go = 1;
		sv_pick(f, a->v.win, 0);
	}
	a->dlg = DL_NONE;
}

/* ---- the layout: RetroArch's legacy XMB ([RETROARCH] menu/drivers/xmb.c, xmb_layout_ps3 and xmb_layout_psp) ----

   The values are those of a 1920-wide screen, times the scale. The PS3 layout is for a screen wider than it is
   high, at width / 1920. A screen held upright gets the PSP layout, at width / 1920 * 1.5 (RetroArch takes it
   only for a screen of 320x240 or less), with a floor on the scale and the letters, so that a phone can read
   them (README.md, "The cross-bar GUI"). */

typedef struct {
	double sf;			    /* the scale */
	double icon, sh, sv, top, left;	    /* the icon, the spacings, the margins */
	double label_left, setting_left;    /* the label after the icon, the value after the label */
	double above, active, under;	    /* the item offsets: above_item_offset, active_item_factor, ... */
	int font, font2;		    /* the label's and the sublabel's size */
	double shadow;			    /* the text's shadow: 4 * scale, from 1 to 2 */
	double cx, cy;			    /* the chosen category's centre */
} Lay;

static Lay layout(const App *a)
{
	const Canvas *c = &a->v.cv;
	Lay l;
	int ps3 = c->w >= c->h;
	l.sf = ps3 ? c->w / 1920.0 : fmax(c->w / 1920.0 * 1.5, 0.42);
	l.sf *= a->scale;
	l.icon = 128 * l.sf;
	l.sh = (ps3 ? 192 : 250) * l.sf;
	l.sv = (ps3 ? 64 : 82) * l.sf;
	l.top = (256 + 16) * l.sf;
	l.left = (ps3 ? 336 : 136) * l.sf;
	l.label_left = 85 * l.sf;
	l.setting_left = (ps3 ? 670 : 540) * l.sf;
	l.above = -1, l.active = ps3 ? 3 : 2, l.under = ps3 ? 5 : 3;
	l.font = (int)fmax((ps3 ? 32 : 26) * l.sf, ps3 ? 12 : S(a, 15));
	l.font2 = (int)fmax((ps3 ? 22 : 18) * l.sf, ps3 ? 10 : S(a, 12));
	l.shadow = clampd(4 * l.sf, 1, 2);
	l.cx = l.left + l.sh;
	l.cy = l.top;
	return l;
}

/* the y of an item's centre, at D items from the chosen one ([RETROARCH] xmb_item_y): between two whole steps
   on a straight line, as RetroArch's tween of each item's y makes it */
static double item_y1(const Lay *l, int d)
{
	if (d < 0)
		return l->top + l->sv * (d + l->above);
	if (d == 0)
		return l->top + l->sv * l->active;
	return l->top + l->sv * (d + l->under);
}

static double item_y(const Lay *l, double d)
{
	double f = floor(d), k = d - f;
	return item_y1(l, (int)f) + (item_y1(l, (int)f + 1) - item_y1(l, (int)f)) * k;
}

/* ---- the tweens: RetroArch's animations ([RETROARCH] gfx/gfx_animation.c, easing_out_quad and
   easing_out_circ; menu/drivers/xmb.c, XMB_DELAY 166.67 ms, XMB_EASING_XY out-quad, XMB_EASING_ALPHA
   out-circ) ---- */

#define XMB_DELAY (166.66667 / 1000.0)

static double out_quad(double t) { return t <= 0 ? 0 : t >= 1 ? 1 : -t * (t - 2); }
static double out_circ(double t)
{
	double b = clampd(t, 0, 1) - 1;
	return sqrt(1 - b * b);
}

/* the value that follows TARGET: a new tween from where it is when the target changes, or when something else
   moved the value (a drag) */
static double follow(Tw *w, double cur, double target, double t, double dur, int quad, int *moving)
{
	if (!w->on || target != w->to || cur != w->last)
		w->from = cur, w->to = target, w->t0 = t, w->on = 1;
	double k = (t - w->t0) / dur;
	double v = k >= 1 ? target : w->from + (target - w->from) * (quad ? out_quad(k) : k);
	*moving |= v != target;
	w->last = v;
	return v;
}

/* ---- the picture ---- */

/* text with RetroArch's drop shadow: the colour times 0.3, at (+shadow, +shadow) ([RETROARCH] gfx/drivers/gl2.c,
   drop_mod; gfx/gfx_display.h, GFX_SHADOW_ALPHA 1) */
static int text(App *a, const Lay *l, int x, int y, int w, const char *s, int face, int px, int al)
{
	Canvas *c = &a->v.cv;
	int o = (int)(l->shadow + 0.5);
	ft_draw_fit(c, x + o, y + o, w, s, face, px, 0x4c4c4c, al);
	return ft_draw_fit(c, x, y, w, s, face, px, 0xffffff, al);
}

static int depth_x(const Lay *l, double p) { return (int)(-l->icon * 2 * out_quad(p)); }

static void draw_cats(App *a, const Lay *l, int al)
{
	Canvas *c = &a->v.cv;
	double p = a->panelv;
	int ca0 = (int)(al * (1 - out_circ(p)));
	for (int k = 0; k < NCAT; k++) {
		double d = k - a->catpos, x = l->cx + d * l->sh + a->dragx + depth_x(l, p);
		if (x < -l->sh || x > c->w + l->sh)
			continue;
		double near = 1 - fmin(1, fabs(d));
		/* categories_passive_zoom 0.5 and _alpha 0.75; active 1 and 1 */
		double sz = l->icon * (0.5 + 0.5 * near);
		int ca = (int)(ca0 * (0.75 + 0.25 * near));
		if (k == a->cat && p > 0)
			ca = al; /* the open category stays, as RetroArch's does */
		glyph(a, k, x, l->cy, sz * 0.8, 0xffffff, ca);
		if (!a->panel)
			hot(a, HID(H_CAT, k), (Rect){(int)(x - l->sh / 2), (int)(l->cy - l->icon / 2), (int)l->sh, (int)l->icon});
	}
}

/* one entry of a column: its icon (or none), label, value and sublabel at the centre (X, Y) */
static void entry(App *a, const Lay *l, const Item *it, const char *label, const char *value, const char *sub,
		  double x, double y, double near, int al, int lal)
{
	Canvas *c = &a->v.cv;
	/* items_passive_zoom 0.5 and _alpha 0.75 */
	double sz = l->icon * (0.5 + 0.5 * near);
	int ia = (int)(al * (0.75 + 0.25 * near));
	if (it)
		item_icon(a, it, x, y, sz, ia);
	int lx = (int)(x + l->label_left), lw = c->w - lx - (int)(16 * l->sf) - 8;
	int vx = lx + (int)l->setting_left, ty = (int)(y - ft_line(FT_REG, l->font) / 2.0);
	if (!lal)
		return;
	int la = lal * (int)(0.75 * 255 + 0.25 * 255 * near) / 255;
	if (value && value[0] && vx + S(a, 80) < c->w && !a->narrow) {
		text(a, l, lx, ty, vx - lx - (int)(16 * l->sf), label, FT_REG, l->font, la);
		text(a, l, vx, ty, c->w - vx - 8, value, FT_REG, l->font, la);
	} else {
		text(a, l, lx, ty, lw, label, FT_REG, l->font, la);
		if (value && value[0] && !sub)
			sub = value;
	}
	/* the sublabel: the chosen entry's only ([RETROARCH] sublabel_y, label_top * 3.5 under the label) */
	if (sub && sub[0] && near > 0.5)
		text(a, l, lx, ty + l->font * 7 / 6, lw, sub, FT_REG, l->font2, (int)(la * (near - 0.5) * 2));
}

static void draw_items(App *a, const Lay *l, int al)
{
	Canvas *c = &a->v.cv;
	int k = (int)floor(a->catpos + 0.5);
	double off = fabs(k - a->catpos);
	if (off > 0.5)
		return;
	/* a category's column fades as the bar moves to the next ([RETROARCH] xmb_list_switch: alpha 0 to 1) */
	int ia = (int)(al * out_circ(1 - off * 2));
	if (k != a->cat)
		make_items(a, k);
	double p = a->panelv, pos = a->itempos[k] - a->dragy / l->sv;
	double x = l->cx + (k - a->catpos) * l->sh + a->dragx + depth_x(l, p);
	int lal = (int)(ia * (1 - out_circ(p))); /* the labels go when a list opens ([RETROARCH] xmb_list_open_old) */
	for (int i = 0; i < a->nitems; i++) {
		double d = i - pos, y = item_y(l, d);
		if (y < -l->icon || y > c->h + l->icon)
			continue;
		double near = 1 - fmin(1, fabs(d));
		int a1 = i == a->isel[k] ? ia : (int)(ia * (1 - out_circ(p)));
		if (a1 <= 0)
			continue;
		const Item *it = &a->items[i];
		entry(a, l, it, it->title, NULL, it->sub, x, y, near, a1, lal);
		if (k == a->cat && it->act == A_LOG && a->cat == C_MAKE && i == 0 && a->f.total > 0 &&
		    a->f.phase == B_STEPS && near > 0.5) {
			int lx = (int)(x + l->label_left), bw = (int)fmin(c->w - lx - 16, 400 * l->sf);
			int by = (int)(y + l->font * 2.4);
			mt_fill(c, (Rect){lx, by, bw, S(a, 4)}, 0xffffff, lal / 4);
			mt_fill(c, (Rect){lx, by, (int)(bw * (double)a->f.step / a->f.total), S(a, 4)}, 0xffffff, lal);
		}
		if (k == a->cat && !a->panel)
			hot(a, HID(H_ITEM, i), (Rect){(int)(x - l->icon / 2), (int)(y - l->sv / 2), c->w, (int)l->sv});
	}
	if (k != a->cat)
		make_items(a, a->cat);
}

static void draw_log(App *a, Rect r, int al)
{
	Canvas *c = &a->v.cv;
	int px = S(a, a->narrow ? 11 : 13), lh = ft_line(FT_MONO, px), rows = r.h / (lh ? lh : 1);
	int maxback = a->f.nlog > rows ? a->f.nlog - rows : 0;
	a->logback = a->logback > maxback ? maxback : a->logback < 0 ? 0 : a->logback;
	int first = a->f.nlog - rows - a->logback;
	if (first < 0)
		first = 0;
	cv_clip(c, r);
	if (!a->f.nlog)
		ft_draw(c, r.x, r.y, "No messages yet.", -1, FT_REG, S(a, 15), 0xffffff, al);
	for (int i = 0; i < rows && first + i < a->f.nlog; i++) {
		const LogLine *ln = &a->f.log[first + i];
		/* the theme is one colour: the kinds of line differ by their opacity */
		int k = ln->kind == L_ERROR || ln->kind == L_WARN || ln->kind == L_GOOD ? 255 : ln->kind == L_CMD ? 210 : 170;
		ft_draw(c, r.x, r.y + i * lh, ln->s, -1, FT_MONO, px, 0xffffff, al * k / 255);
	}
	cv_noclip(c);
}

/* a list opened from an item: it comes from the right and fades in ([RETROARCH] xmb_list_open_new: x from
   icon_size * 2 to 0) */
static void draw_panel(App *a, const Lay *l)
{
	double p = a->panelv;
	if (p <= 0.001)
		return;
	Canvas *c = &a->v.cv;
	int al = (int)(255 * out_circ(p));
	double x = l->cx + l->icon * 2 * (1 - out_quad(p));
	/* the back arrow, for a finger and a mouse: at the place of the categories */
	if (a->panel) {
		int bs = (int)fmax(l->icon * 0.5, S(a, 36));
		Rect back = {(int)(l->cx - l->icon * 2 - bs / 2), (int)(l->cy - bs / 2), bs, bs};
		double q[6] = {back.x + bs * 0.65, back.y + bs * 0.2, back.x + bs * 0.65, back.y + bs * 0.8, back.x + bs * 0.25,
			       back.y + bs * 0.5};
		tri(c, q, 0xffffff, al * 3 / 4);
		hot(a, HID(H_BACK, 0), back);
	}
	if (a->panel == PN_LOG) {
		int lx = (int)(x - l->icon / 2);
		draw_log(a, (Rect){lx, (int)(l->cy + l->icon * 0.6), c->w - lx - 16, c->h - (int)(l->cy + l->icon * 0.6) - 16},
			 al);
		return;
	}
	make_rows(a);
	if (a->psel >= a->nrows)
		a->psel = a->nrows - 1;
	for (int i = 0; i < a->nrows; i++) {
		const Row *r = &a->rows[i];
		double d = i - a->ppos - a->dragy / l->sv, y = item_y(l, d);
		if (y < -l->icon || y > c->h + l->icon)
			continue;
		double near = i == a->psel ? 1 - fmin(1, fabs(d)) : 0;
		int lx = (int)(x + l->label_left), lw = c->w - lx - 16;
		if (r->kind == R_HEAD) {
			/* a heading: the list's title is in the header; the others are dim words */
			if (i)
				text(a, l, lx, (int)(y - ft_line(FT_BOLD, l->font2) / 2.0), lw, r->label, FT_BOLD, l->font2, al * 3 / 5);
			continue;
		}
		if (r->kind == R_INFO) {
			char s[640];
			snprintf(s, sizeof s, "%s%s%s", r->label, r->value[0] ? " " : "", r->value);
			ft_draw_wrap(c, lx + 1, (int)(y - l->font2) + 1, lw, s, FT_REG, l->font2, 0x4c4c4c, al * 4 / 5, 2);
			ft_draw_wrap(c, lx, (int)(y - l->font2), lw, s, FT_REG, l->font2, 0xffffff, al * 4 / 5, 2);
			continue;
		}
		Item it = {0};
		it.icon = IK_GLYPH;
		it.col = 0xffffff;
		it.glyph = r->act == P_MODE || r->act == P_GPU ? (r->on ? G_RADIO_ON : G_RADIO)
			   : r->act == P_FLAG		    ? (r->on ? G_SWITCH_ON : G_SWITCH)
			   : r->act == P_PATH		    ? G_FOLDER
			   : r->act == P_CLEAR		    ? G_CLEAR
							    : G_ARROW;
		char sub[64] = "";
		if (r->tag)
			snprintf(sub, sizeof sub, "%s", r->tag == 1 ? (r->on ? "Needed: chosen" : "Needed: choose it") : "Usual");
		entry(a, l, &it, r->label, r->value, sub[0] ? sub : NULL, x, y, near, r->en ? al : al / 3, r->en ? al : al / 3);
		hot(a, HID(H_ROW, i), (Rect){(int)(x - l->icon / 2), (int)(y - l->sv / 2), c->w, (int)l->sv});
	}
}

/* a dialog: RetroArch's dark layer (black at 0.75, [RETROARCH] xmb_draw_dark_layer) and the words in the
   middle, with the choices on one line */
static void draw_dialog(App *a, const Lay *l)
{
	double p = a->dlgv;
	if (p <= 0.001)
		return;
	Canvas *c = &a->v.cv;
	Fe *f = &a->f;
	int al = (int)(255 * out_circ(p));
	mt_fill(c, (Rect){0, 0, c->w, c->h}, 0x000000, (int)(191 * out_circ(p)));
	if (!a->dlg)
		return;
	a->nhot = 0; /* a dialog takes all the presses */
	char title[128], body[1200], small[700] = "";
	const char *b[2];
	int nb = dlg_buttons(a, b);
	if (a->dlg == DL_QUIT) {
		snprintf(title, sizeof title, "Quit xspe?");
		snprintf(body, sizeof body, "%s",
			 f->b.pid && f->r.pid ? "A build and a game run now. Quit stops both."
			 : f->b.pid	  ? "An emulator is being made now. Quit stops it; what is made so far stays."
			 : f->r.pid	  ? "A game runs now. Quit stops it."
					  : "Your choices are kept for the next time.");
	} else if (a->dlg == DL_NEED) {
		snprintf(title, sizeof title, "One file first");
		snprintf(body, sizeof body,
			 "%s needs a file from your own console before a game can start. Choose it once: xspe keeps it.",
			 f->need_cons);
		snprintf(small, sizeof small, "%s (%s)", f->need.what, f->need.name);
	} else {
		snprintf(title, sizeof title, "xspe");
		snprintf(body, sizeof body, "%s", f->msg);
	}
	int w = (int)fmin(c->w - 2 * l->font, l->font * 26), x = (c->w - w) / 2;
	int h = ft_line(FT_BOLD, l->font) + l->font / 2 + ft_draw_wrap(NULL, 0, 0, w, body, FT_REG, l->font2, 0, 0, 6) +
		(small[0] ? ft_draw_wrap(NULL, 0, 0, w, small, FT_REG, l->font2, 0, 0, 3) : 0) + l->font * 3;
	int y = (c->h - h) / 2;
	int tw = ft_width(title, -1, FT_BOLD, l->font);
	text(a, l, (c->w - tw) / 2, y, w, title, FT_BOLD, l->font, al);
	y += ft_line(FT_BOLD, l->font) + l->font / 2;
	y += ft_draw_wrap(c, x, y, w, body, FT_REG, l->font2, 0xffffff, al, 6);
	if (small[0])
		y += ft_draw_wrap(c, x, y, w, small, FT_REG, l->font2, 0xffffff, al * 3 / 4, 3);
	y += l->font;
	a->ndbtn = nb;
	int bw = w / nb;
	for (int i = 0; i < nb; i++) {
		Rect br = {x + i * bw, y, bw, l->font * 2};
		int on = i == a->dsel, lw = ft_width(b[i], -1, FT_BOLD, l->font);
		text(a, l, br.x + (bw - lw) / 2, br.y + l->font / 2, bw, b[i], on ? FT_BOLD : FT_REG, l->font,
		     on ? al : al * 3 / 4);
		if (on)
			mt_fill(c, (Rect){br.x + (bw - lw) / 2, br.y + l->font * 7 / 4, lw, (int)fmax(2, 3 * l->sf)}, 0xffffff,
				al);
		hot(a, HID(H_DBTN, i), br);
	}
}

/* the header: the title at the top left ([RETROARCH] margins_title_left and _top: 5 + 4 and 5, at the label's
   size), the state of the build and the game at the top right */
static void draw_status(App *a, const Lay *l)
{
	Canvas *c = &a->v.cv;
	Fe *f = &a->f;
	char title[200];
	if (a->panel == PN_LOG)
		snprintf(title, sizeof title, "Messages");
	else if (a->panel) {
		make_rows(a);
		snprintf(title, sizeof title, "%.190s", a->nrows ? a->rows[0].label : cat_name[a->cat]);
	} else
		snprintf(title, sizeof title, "%s", cat_name[a->cat]);
	int tx = (int)((5 + 4) * l->sf) + 8, ty = (int)(5 * l->sf) + 6;
	int half = c->w / 2;
	text(a, l, tx, ty, half - tx, title, FT_REG, l->font, 255);
	char s[300], buf[96];
	s[0] = 0;
	if (f->b.pid) {
		char t[128];
		fe_title(&f->machs[f->bmach], t, sizeof t);
		snprintf(s, sizeof s, "Making %s: %s", t, fe_phase_words(f, buf, sizeof buf));
	} else if (f->r.pid)
		snprintf(s, sizeof s, "Playing %.200s", f->rgame);
	if (s[0] && !a->narrow) {
		int w = (int)fmin(ft_width(s, -1, FT_REG, l->font2), half - 16);
		text(a, l, c->w - w - tx, ty + (l->font - l->font2) / 2, w, s, FT_REG, l->font2, 230);
	} else if (s[0])
		text(a, l, tx, ty + ft_line(FT_REG, l->font), c->w - 2 * tx, s, FT_REG, l->font2, 230);
	if (a->toast[0]) {
		double k = a->t - a->toast_t;
		if (k > 4) {
			a->toast[0] = 0;
			return;
		}
		int ta = (int)(255 * fmin(1, fmin(k / XMB_DELAY, (4 - k) * 2)));
		int tw = (int)fmin(ft_width(a->toast, -1, FT_REG, l->font2) + l->font2 * 2, c->w - 16);
		Rect r = {(c->w - tw) / 2, c->h - l->font2 * 4, tw, l->font2 * 2};
		mt_fill(c, r, 0x000000, ta * 3 / 5);
		ft_draw_fit(c, r.x + l->font2, r.y + (r.h - ft_line(FT_REG, l->font2)) / 2, tw - l->font2 * 2, a->toast, FT_REG,
			    l->font2, 0xffffff, ta);
	}
}

static void frame(App *a)
{
	Canvas *c = &a->v.cv;
	a->narrow = c->w < c->h;
	a->nhot = 0;
	mt_layer = 255;
	cv_noclip(c);
	background(a);
	Lay l = layout(a);
	/* the start: the list fades in ([RETROARCH] xmb_animation_list_alpha: XMB_DELAY * 4, out-circ) */
	int al = (int)(255 * out_circ(a->intro));
	make_items(a, a->cat);
	draw_cats(a, &l, al);
	draw_items(a, &l, al);
	draw_panel(a, &l);
	draw_status(a, &l);
	draw_dialog(a, &l);
}

/* ---- the motion ---- */

static int step(App *a)
{
	int m = 0;
	a->catpos = follow(&a->tw_cat, a->catpos, a->cat, a->t, XMB_DELAY, 1, &m);
	for (int i = 0; i < NCAT; i++)
		a->itempos[i] = follow(&a->tw_item[i], a->itempos[i], a->isel[i], a->t, XMB_DELAY, 1, &m);
	a->ppos = follow(&a->tw_row, a->ppos, a->psel < 0 ? 0 : a->psel, a->t, XMB_DELAY, 1, &m);
	/* linear here; the drawing eases x by out-quad and alpha by out-circ, as RetroArch's two tweens do */
	a->panelv = follow(&a->tw_panel, a->panelv, a->panel ? 1 : 0, a->t, XMB_DELAY, 0, &m);
	a->dlgv = follow(&a->tw_dlg, a->dlgv, a->dlg ? 1 : 0, a->t, XMB_DELAY, 0, &m);
	a->intro = follow(&a->tw_intro, a->intro, 1, a->t, XMB_DELAY * 4, 0, &m);
	return m;
}

/* ---- the input ---- */

static void clamp_sel(App *a)
{
	make_items(a, a->cat);
	if (a->isel[a->cat] >= a->nitems)
		a->isel[a->cat] = a->nitems - 1;
	if (a->isel[a->cat] < 0)
		a->isel[a->cat] = 0;
}

static void row_step(App *a, int d)
{
	make_rows(a);
	for (int i = a->psel + d; i >= 0 && i < a->nrows; i += d)
		if (a->rows[i].kind == R_ITEM && a->rows[i].en) {
			a->psel = i;
			return;
		}
}

/* the moves: from the keys, the gamepad and the wheel */
enum { K_LEFT, K_RIGHT, K_UP, K_DOWN, K_OK, K_BACK, K_PGUP, K_PGDN };

static void nav(App *a, int k)
{
	if (a->dlg) {
		if (k == K_LEFT || k == K_UP)
			a->dsel = a->dsel > 0 ? a->dsel - 1 : 0;
		else if (k == K_RIGHT || k == K_DOWN)
			a->dsel = a->dsel + 1 < a->ndbtn ? a->dsel + 1 : a->dsel;
		else if (k == K_OK)
			dlg_press(a, a->dsel);
		else if (k == K_BACK)
			a->dlg = DL_NONE;
		return;
	}
	if (a->panel == PN_LOG) {
		if (k == K_UP || k == K_PGUP)
			a->logback += k == K_UP ? 1 : 20;
		else if (k == K_DOWN || k == K_PGDN)
			a->logback -= k == K_DOWN ? 1 : 20;
		else if (k == K_BACK || k == K_LEFT || k == K_OK)
			close_panel(a);
		return;
	}
	if (a->panel) {
		if (k == K_UP || k == K_DOWN)
			row_step(a, k == K_UP ? -1 : 1);
		else if (k == K_PGUP || k == K_PGDN)
			for (int i = 0; i < 6; i++)
				row_step(a, k == K_PGUP ? -1 : 1);
		else if (k == K_OK && a->psel >= 0) {
			make_rows(a);
			act_row(a, &a->rows[a->psel]);
		} else if (k == K_BACK || (k == K_LEFT && !a->narrow))
			close_panel(a);
		return;
	}
	make_items(a, a->cat);
	int *s = &a->isel[a->cat];
	switch (k) {
	case K_LEFT:
	case K_RIGHT:
		if (a->cat == C_SETTINGS && a->items[*s].act == A_JOBS) {
			a->f.jobs += k == K_LEFT ? -1 : 1;
			a->f.jobs = a->f.jobs < 1 ? 1 : a->f.jobs > 256 ? 256 : a->f.jobs;
			break;
		}
		go_cat(a, a->cat + (k == K_LEFT ? -1 : 1));
		break;
	case K_UP:
	case K_DOWN:
	case K_PGUP:
	case K_PGDN:
		*s += (k == K_UP ? -1 : k == K_DOWN ? 1 : k == K_PGUP ? -8 : 8);
		clamp_sel(a);
		break;
	case K_OK:
		if (*s < a->nitems)
			act_item(a, &a->items[*s]);
		break;
	case K_BACK:
		open_dialog(a, DL_QUIT);
		break;
	}
}

static void press_at(App *a, int x, int y)
{
	int id = 0;
	for (int i = a->nhot - 1; i >= 0 && !id; i--)
		if (inside(a->hot[i].r, x, y))
			id = a->hot[i].id;
	int kind = id >> 16, i = id & 0xffff;
	if (a->dlg) {
		if (kind == H_DBTN)
			dlg_press(a, i);
		return;
	}
	if (a->panel) {
		if (kind == H_ROW) {
			a->psel = i;
			make_rows(a);
			act_row(a, &a->rows[i]);
		} else if (kind == H_BACK || (kind == H_SHADE && i == 0))
			close_panel(a);
		return;
	}
	if (kind == H_CAT) {
		go_cat(a, i);
	} else if (kind == H_ITEM) {
		a->isel[a->cat] = i;
		make_items(a, a->cat);
		if (i < a->nitems)
			act_item(a, &a->items[i]);
	}
}

/* the end of a drag: the bar and the column move by the steps it crossed */
static void drag_end(App *a)
{
	Lay l = layout(a);
	if (a->panel == PN_LOG) {
		a->logback += (int)(a->dragy / ft_line(FT_MONO, S(a, 13)));
	} else if (a->panel) {
		int n = (int)floor(-a->dragy / l.sv + 0.5);
		a->ppos -= a->dragy / l.sv;
		for (int i = 0; i < abs(n); i++)
			row_step(a, n < 0 ? -1 : 1);
	} else if (fabs(a->dragx) > fabs(a->dragy)) {
		int n = (int)floor(-a->dragx / l.sh + 0.5);
		a->catpos += a->dragx / l.sh;
		go_cat(a, a->cat + n);
	} else {
		int n = (int)floor(-a->dragy / l.sv + 0.5);
		a->itempos[a->cat] -= a->dragy / l.sv;
		a->isel[a->cat] += n;
		clamp_sel(a);
	}
	a->dragx = a->dragy = 0;
}

static void on_event(App *a, const SDL_Event *e)
{
	switch (e->type) {
	case SDL_EVENT_QUIT:
		if (a->f.b.pid || a->f.r.pid)
			open_dialog(a, DL_QUIT);
		else
			a->quit = 1;
		break;
	case SDL_EVENT_KEY_DOWN:
		switch (e->key.key) {
		case SDLK_LEFT: nav(a, K_LEFT); break;
		case SDLK_RIGHT: nav(a, K_RIGHT); break;
		case SDLK_UP: nav(a, K_UP); break;
		case SDLK_DOWN: nav(a, K_DOWN); break;
		case SDLK_PAGEUP: nav(a, K_PGUP); break;
		case SDLK_PAGEDOWN: nav(a, K_PGDN); break;
		case SDLK_RETURN:
		case SDLK_KP_ENTER:
		case SDLK_SPACE: nav(a, K_OK); break;
		case SDLK_ESCAPE:
		case SDLK_BACKSPACE:
		case SDLK_AC_BACK: nav(a, K_BACK); break;
		case SDLK_TAB: nav(a, (e->key.mod & SDL_KMOD_SHIFT) ? K_LEFT : K_RIGHT); break;
		}
		break;
	case SDL_EVENT_MOUSE_BUTTON_DOWN:
		if (e->button.button == SDL_BUTTON_LEFT)
			a->down = 1, a->dragging = 0, a->downx = (int)e->button.x, a->downy = (int)e->button.y;
		break;
	case SDL_EVENT_MOUSE_MOTION:
		a->mx = (int)e->motion.x, a->my = (int)e->motion.y;
		if (a->down && !a->dlg) {
			int dx = a->mx - a->downx, dy = a->my - a->downy;
			if (!a->dragging && dx * dx + dy * dy > S(a, 10) * S(a, 10))
				a->dragging = 1;
			if (a->dragging) {
				int horiz = abs(dx) > abs(dy) && !a->panel;
				a->dragx = horiz ? dx : 0, a->dragy = horiz ? 0 : dy;
			}
		}
		break;
	case SDL_EVENT_MOUSE_BUTTON_UP:
		if (e->button.button != SDL_BUTTON_LEFT || !a->down)
			break;
		a->down = 0;
		if (a->dragging)
			drag_end(a);
		else
			press_at(a, (int)e->button.x, (int)e->button.y);
		a->dragging = 0;
		break;
	case SDL_EVENT_MOUSE_WHEEL: {
		double wy = e->wheel.y, wx = e->wheel.x;
		if (fabs(wx) > fabs(wy) && !a->panel && !a->dlg)
			nav(a, wx > 0 ? K_RIGHT : K_LEFT);
		else if (a->panel == PN_LOG)
			a->logback += (int)(wy * 3);
		else if (a->panel && wy)
			row_step(a, wy > 0 ? -1 : 1);
		else if (wy)
			nav(a, wy > 0 ? K_UP : K_DOWN);
		break;
	}
	case SDL_EVENT_GAMEPAD_ADDED:
		if (!a->pad)
			a->pad = SDL_OpenGamepad(e->gdevice.which);
		break;
	case SDL_EVENT_GAMEPAD_REMOVED:
		if (a->pad && SDL_GetGamepadID(a->pad) == e->gdevice.which) {
			SDL_CloseGamepad(a->pad);
			a->pad = NULL;
		}
		break;
	case SDL_EVENT_GAMEPAD_BUTTON_DOWN:
		switch (e->gbutton.button) {
		case SDL_GAMEPAD_BUTTON_DPAD_LEFT: nav(a, K_LEFT); break;
		case SDL_GAMEPAD_BUTTON_DPAD_RIGHT: nav(a, K_RIGHT); break;
		case SDL_GAMEPAD_BUTTON_DPAD_UP: nav(a, K_UP); break;
		case SDL_GAMEPAD_BUTTON_DPAD_DOWN: nav(a, K_DOWN); break;
		case SDL_GAMEPAD_BUTTON_LEFT_SHOULDER: nav(a, K_PGUP); break;
		case SDL_GAMEPAD_BUTTON_RIGHT_SHOULDER: nav(a, K_PGDN); break;
		case SDL_GAMEPAD_BUTTON_SOUTH:
		case SDL_GAMEPAD_BUTTON_START: nav(a, K_OK); break;
		case SDL_GAMEPAD_BUTTON_EAST:
		case SDL_GAMEPAD_BUTTON_BACK: nav(a, K_BACK); break;
		}
		break;
	case SDL_EVENT_GAMEPAD_AXIS_MOTION: {
		/* the left stick: one step each time it leaves the middle */
		int v = e->gaxis.value, dir = v > 20000 ? 1 : v < -20000 ? -1 : 0;
		if (e->gaxis.axis == SDL_GAMEPAD_AXIS_LEFTX) {
			if (dir && dir != a->padx)
				nav(a, dir > 0 ? K_RIGHT : K_LEFT);
			a->padx = dir;
		} else if (e->gaxis.axis == SDL_GAMEPAD_AXIS_LEFTY) {
			if (dir && dir != a->pady)
				nav(a, dir > 0 ? K_DOWN : K_UP);
			a->pady = dir;
		}
		break;
	}
	default:
		if (e->type == sv_pick_event())
			sv_pick_take(&a->f);
		break;
	}
}

/* what the shell asks (front.h): its dialog */
static void take_ask(App *a)
{
	if (!a->f.ask)
		return;
	open_dialog(a, a->f.ask == FE_ASK_NEED ? DL_NEED : DL_MSG);
	a->f.ask = FE_ASK_NONE;
}

static void say(void *ui, const char *s, int kind)
{
	App *a = ui;
	(void)kind;
	snprintf(a->toast, sizeof a->toast, "%s", s);
	a->toast_t = a->t;
}

/* the window's loop; SHOT: the presses in turn, each when the screen is still, then WAIT ms, then the picture */
static int run(App *a, const char *shot, int wait_ms)
{
	int nc = 0, frames = 0, dirty = 1;
	double end = -1;
	a->last = now_s();
	while (!a->quit) {
		SDL_Event e;
		while (SDL_PollEvent(&e))
			on_event(a, &e), dirty = 1;
		if (fe_read_children(&a->f))
			dirty = 1;
		take_ask(a);
		double n = now_s(), dt = shot ? 1 / 60.0 : fmin(0.1, n - a->last);
		a->last = n;
		a->t += dt;
		int moving = step(a);
		/* the specks move always: 30 pictures a second when nothing else moves, 60 when something does */
		SDL_Surface *s;
		if (sv_begin(&a->v, &s))
			dirty = 1;
		frame(a);
		sv_present(&a->v, s);
		frames++;
		(void)dirty;
		dirty = 0;
		if (shot) {
			int still = !moving && !a->down;
			if (nc < a->nclick && frames > 2 && still) {
				sv_click(a->click_xy[2 * nc], a->click_xy[2 * nc + 1]);
				nc++;
				continue;
			}
			/* the wait is in real time: a child (the options) has its time */
			if (nc == a->nclick && end < 0 && still)
				end = now_s() + wait_ms / 1000.0;
			if (end >= 0 && now_s() >= end) {
				if (sv_begin(&a->v, &s))
					frame(a);
				frame(a);
				int rc = cv_write_ppm(&a->v.cv, shot) ? 1 : 0;
				if (rc)
					fprintf(stderr, "xmb: cannot write %s\n", shot);
				return rc;
			}
			SDL_Delay(4);
			continue;
		}
		int busy = moving || a->down || a->f.b.pid || a->f.r.pid || a->f.o.pid;
		if (SDL_WaitEventTimeout(&e, busy ? 16 : 33))
			on_event(a, &e);
	}
	fe_quit(&a->f);
	return 0;
}

int main(int argc, char **argv)
{
	App *a = calloc(1, sizeof *a);
	SvArgs o = {0};
	o.w = 1280, o.h = 720;
	/* --bench N: N pictures drawn, and their mean time printed (README.md, "The cross-bar GUI") */
	int bench = 0;
	for (int i = 1; i + 1 < argc; i++)
		if (!strcmp(argv[i], "--bench")) {
			bench = atoi(argv[i + 1]);
			memmove(argv + i, argv + i + 2, (size_t)(argc - i - 1) * sizeof *argv);
			argc -= 2;
			break;
		}
	int rc = sv_args(argc, argv, "xmb", "games|consoles|console|build|log|settings", "play|quit", &o);
	if (rc >= 0)
		return rc;
	a->items = calloc(MAXITEM, sizeof *a->items);
	a->nclick = o.nclick;
	memcpy(a->click_xy, o.click_xy, sizeof a->click_xy);
	char err[2048];
	if (ft_init(o.font, err, sizeof err)) {
		fprintf(stderr, "xmb: %s\n", err);
		return 1;
	}
	/* no _NET_WM_BYPASS_COMPOSITOR on X11: KWin suspends compositing while such a window is open and flashes black on close */
	SDL_SetHint(SDL_HINT_VIDEO_X11_NET_WM_BYPASS_COMPOSITOR, "0");
	if (o.shot && !getenv("SDL_VIDEODRIVER"))
		SDL_SetHint(SDL_HINT_VIDEO_DRIVER, "offscreen");
	if (!SDL_Init(SDL_INIT_VIDEO)) {
		fprintf(stderr, "xmb: SDL could not open the screen: %s\n", SDL_GetError());
		return 1;
	}
	/* a gamepad is a choice: without SDL's gamepads, the keys, the mouse and touch still work */
	if (!o.shot && !SDL_InitSubSystem(SDL_INIT_GAMEPAD))
		fprintf(stderr, "xmb: no gamepads: %s\n", SDL_GetError());
	sv_pick_init();
	a->v.win = SDL_CreateWindow("xspe", o.w, o.h, SDL_WINDOW_RESIZABLE);
	if (!a->v.win) {
		fprintf(stderr, "xmb: SDL could not open a window: %s\n", SDL_GetError());
		SDL_Quit();
		return 1;
	}
	sv_set_icon(a->v.win);
	a->scale = o.scale > 0 ? o.scale : SDL_GetWindowDisplayScale(a->v.win);
	if (a->scale <= 0)
		a->scale = 1;
	a->shot = o.shot != NULL;
	a->f.say = say, a->f.ui = a;
	fe_init(&a->f, "xmb", o.self, o.srcbuf, o.conf, !o.shot || o.conf, !o.shot, o.games);
	take_ask(a);
	fe_choose_name(&a->f, o.machine, o.mode);
	a->all = o.more;
	a->cat = C_GAMES;
	if (o.screen) {
		static const char *const names[] = {"games", "consoles", "console", "build", "log", "settings"};
		static const int cats[] = {C_GAMES, C_CONSOLES, C_CONSOLES, C_MAKE, C_MESSAGES, C_SETTINGS};
		for (int i = 0; i < 6; i++)
			if (!strcmp(o.screen, names[i]))
				a->cat = cats[i];
		if (!strcmp(o.screen, "console")) {
			if (a->f.cur < 0)
				for (int i = 0; i < a->f.nmach && a->f.cur < 0; i++)
					if (!a->f.machs[i].refused[0])
						fe_choose(&a->f, i);
			if (a->f.cur >= 0) {
				make_items(a, C_CONSOLES);
				for (int i = 0; i < a->nitems; i++)
					if (a->items[i].act == A_CONSOLE && a->items[i].arg == a->f.cur)
						a->isel[C_CONSOLES] = i;
				open_panel(a, PN_CONSOLE, a->f.cur);
			}
		}
		if (!strcmp(o.screen, "log"))
			open_panel(a, PN_LOG, 0);
	}
	if (o.logp && fe_load_log(&a->f, o.logp))
		fprintf(stderr, "xmb: %s: %s\n", o.logp, strerror(errno));
	if (o.dialog) {
		if (!strcmp(o.dialog, "quit"))
			open_dialog(a, DL_QUIT);
		else if (!strcmp(o.dialog, "play") && o.game >= 0 && o.game < a->f.ng) {
			a->cat = C_GAMES;
			make_items(a, C_GAMES);
			for (int i = 0; i < a->nitems; i++)
				if (a->items[i].act == A_GAME && a->items[i].arg == o.game)
					a->isel[C_GAMES] = i;
			a->f.gsel = o.game;
			open_panel(a, PN_PLAY, o.game);
		}
	}
	/* the first picture: the bar in place already, the column too; only the fade in moves */
	a->catpos = a->cat;
	clamp_sel(a);
	for (int i = 0; i < NCAT; i++)
		a->itempos[i] = a->isel[i];
	if (a->panel)
		a->panelv = 1;
	if (a->dlg)
		a->dlgv = 1;
	a->ppos = a->psel < 0 ? 0 : a->psel;
#ifdef SIGPIPE /* Windows has none */
	signal(SIGPIPE, SIG_IGN);
#endif
	if (bench > 0) {
		SDL_Surface *sf;
		sv_begin(&a->v, &sf);
		Uint64 t0 = SDL_GetPerformanceCounter();
		for (int i = 0; i < bench; i++) {
			a->t += 1 / 60.0;
			step(a);
			sv_begin(&a->v, &sf);
			frame(a);
		}
		double ms = (double)(SDL_GetPerformanceCounter() - t0) * 1000.0 / (double)SDL_GetPerformanceFrequency() / bench;
		printf("xmb: %d pictures of %dx%d, %.3f ms each\n", bench, a->v.cv.w, a->v.cv.h, ms);
		fe_quit(&a->f);
		rc = 0;
	} else
		rc = run(a, o.shot, o.wait_ms);
	if (a->pad)
		SDL_CloseGamepad(a->pad);
	SDL_DestroyWindow(a->v.win);
	SDL_Quit();
	ft_done();
	return rc;
}
