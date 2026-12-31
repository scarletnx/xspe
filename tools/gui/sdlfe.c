/* SPDX-License-Identifier: GPL-3.0-or-later
   sdlfe.c: xmb's back end on SDL 3 (xplat.h): the window, its canvas, the keys, the mouse, the gamepads, the
   file dialogs and the time. The letters are ftext.c's (FreeType). */
#include "port.h"
#include "xplat.h"
#include "ftext.h"

#include <SDL3/SDL.h>

#include "../ctil/resolute/sdl3/padsdl.h"
#include "../ctil/resolute/window/winfit.h"

#include <errno.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#ifdef __linux__
#include <sys/socket.h>
#endif

#if defined(SDL_PLATFORM_ANDROID)
#include <jni.h>
#endif

#ifdef GUI_HAVE_ICON
#include "xspe_icon.h"
#endif

/* the window and its canvas. The canvas is the window's own surface when that is of the canvas's format
   (XRGB8888: X11, Windows, the offscreen driver), and xp_present updates the rows that changed. Elsewhere (Android,
   Wayland, macOS) SDL makes the window's surface a texture of another format (GLES2's ARGB8888 first) and would
   convert each whole picture to it: there the canvas is OWN, its changed rows go to TEX, a streaming texture of
   the canvas's own format, and REN draws TEX on the window. RS: the canvas's share of the window's dots in each
   direction (xp_render_scale); below 1 the canvas is always REN's, and the GPU scales TEX up with a linear filter
   (the renderer's logical size is the canvas's, so the pointer comes in the canvas's dots). BLIT: neither (no
   renderer): OWN is converted to the window's surface each picture, as the line on stderr says. PAD: the gamepad,
   PADX and PADY: its left stick's direction now. PLAY: the game whose picture has the window (xp_play) */
struct XpView {
	SDL_Window *win;
	Canvas cv;
	uint32_t *own;
	SDL_Surface *surf;
	SDL_Renderer *ren;
	SDL_Texture *tex;
	double rs;
	uint32_t *mark; /* xp_mark's dots, MW x MH */
	int mw, mh;
	int blit;
	int vsync;
	SDL_Gamepad *pad;
	int padx, pady;
	struct {
		GScreen *g;		/* the game's, between the first xp_play and xp_play_end */
		int front;		/* its picture is on the window, not the menu */
		SDL_Texture *tex;	/* its newest picture, W x H */
		int w, h;
		SDL_Thread *reader;	/* blocked in the kit's socket: an SDL event at each picture */
		SDL_AtomicInt posted;	/* that event is on its way: one at a time */
		SDL_Gamepad *pads[CTIL_HID_SLOTS];
		SDL_FingerID finger[10];
		int down[10];
		uint32_t mouse;		/* its buttons held (menuscr.h's) */
		SDL_AudioStream *snd;	/* its sound, on the default device */
	} play;
};

const char xp_name[] = "SDL 3";

double xp_now(void) { return (double)SDL_GetTicksNS() / 1e9; }
void xp_delay(int ms) { SDL_Delay((Uint32)ms); }
Canvas *xp_canvas(XpView *v) { return &v->cv; }
void xp_colours(XpView *v, const uint32_t *col, int n) { (void)v, (void)col, (void)n; } /* true colour */

double xp_scale(XpView *v, double override_scale)
{
	if (override_scale > 0)
		return override_scale;
	double s = v && v->win ? SDL_GetWindowDisplayScale(v->win) : 1.0;
	return s > 0 ? s : 1.0;
}

int xp_refresh_mhz(XpView *v)
{
	SDL_DisplayID id = v && v->win ? SDL_GetDisplayForWindow(v->win) : 0;
	const SDL_DisplayMode *m = id ? SDL_GetCurrentDisplayMode(id) : NULL;
	return m && m->refresh_rate > 0 ? (int)(m->refresh_rate * 1000.0f + 0.5f) : 0;
}

int xp_vsync(XpView *v) { return v && v->ren && v->vsync; }

int xp_window_state(XpView *v)
{
	if (!v || !v->win)
		return 0;
	SDL_WindowFlags f = SDL_GetWindowFlags(v->win);
	if (f & (SDL_WINDOW_MINIMIZED | SDL_WINDOW_HIDDEN | SDL_WINDOW_OCCLUDED))
		return 2;
	if (!(f & SDL_WINDOW_INPUT_FOCUS))
		return 1;
	return 0;
}

Rect xp_safe_area(XpView *v)
{
	Rect r = {0, 0, v->cv.w, v->cv.h};
	SDL_Rect s;
	if (v->win && SDL_GetWindowSafeArea(v->win, &s) && s.w > 0 && s.h > 0) {
		/* the safe area is in the window's coordinates; the renderer's canvas is in its pixels */
		int ww = 0, wh = 0;
		if (v->ren && SDL_GetWindowSize(v->win, &ww, &wh) && ww > 0 && wh > 0 &&
		    (ww != v->cv.w || wh != v->cv.h)) {
			int x1 = (int)((long long)(s.x + s.w) * v->cv.w / ww), y1 = (int)((long long)(s.y + s.h) * v->cv.h / wh);
			s.x = (int)((long long)s.x * v->cv.w / ww), s.y = (int)((long long)s.y * v->cv.h / wh);
			s.w = x1 - s.x, s.h = y1 - s.y;
		}
		int x0 = s.x < 0 ? 0 : s.x, y0 = s.y < 0 ? 0 : s.y;
		int x1 = s.x + s.w > v->cv.w ? v->cv.w : s.x + s.w;
		int y1 = s.y + s.h > v->cv.h ? v->cv.h : s.y + s.h;
		if (x1 > x0 && y1 > y0)
			r = (Rect){x0, y0, x1 - x0, y1 - y0};
	}
	return r;
}

static void set_icon(SDL_Window *win)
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

static void pick_init(void);
static void pick_done(void);

const uint32_t *xp_mark(XpView *v, int *w, int *h)
{
#ifdef GUI_HAVE_ICON
	if (!v->mark) {
		SDL_IOStream *io = SDL_IOFromConstMem(xspe_icon_png, sizeof xspe_icon_png);
		SDL_Surface *s = io ? SDL_LoadPNG_IO(io, true) : NULL;
		SDL_Surface *t = s ? SDL_ConvertSurface(s, SDL_PIXELFORMAT_ARGB8888) : NULL;
		if (t && SDL_LockSurface(t)) {
			v->mark = xmalloc((size_t)t->w * (size_t)t->h * 4);
			for (int y = 0; y < t->h; y++)
				memcpy(v->mark + (size_t)y * t->w, (const char *)t->pixels + (size_t)y * t->pitch, (size_t)t->w * 4);
			v->mw = t->w, v->mh = t->h;
			SDL_UnlockSurface(t);
		}
		SDL_DestroySurface(t);
		SDL_DestroySurface(s);
	}
#endif
	*w = v->mw, *h = v->mh;
	return v->mark;
}

/* the canvas to a texture that REN draws, in place of the window's surface (WAS: what the surface was, for the
   line on stderr when there is no renderer: then the surface, converted to each picture) -> 1, or 0 */
static int use_renderer(XpView *v, const char *was)
{
	SDL_DestroyWindowSurface(v->win);
	v->surf = NULL;
	v->ren = SDL_CreateRenderer(v->win, NULL);
	if (!v->ren) {
		fprintf(stderr, "xmb: no renderer for the window (%s): each picture is converted to its surface (%s)\n",
			SDL_GetError(), was);
		v->blit = 1;
		v->vsync = 0;
		return 0;
	}
	v->vsync = SDL_SetRenderVSync(v->ren, 1) ? 1 : 0;
	const SDL_PixelFormat *f = SDL_GetPointerProperty(SDL_GetRendererProperties(v->ren),
							  SDL_PROP_RENDERER_TEXTURE_FORMATS_POINTER, NULL);
	int native = 0;
	for (int i = 0; f && f[i] != SDL_PIXELFORMAT_UNKNOWN; i++)
		native |= f[i] == SDL_PIXELFORMAT_XRGB8888;
	if (!native)
		fprintf(stderr, "xmb: the renderer %s has no XRGB8888 texture: SDL converts each update\n",
			SDL_GetRendererName(v->ren));
	v->cv.px = NULL; /* xp_begin: a canvas of the renderer's, the whole picture again */
	return 1;
}

struct XpJob {
	SDL_Thread *thr;
	SDL_AtomicInt done;
	void (*fn)(void *);
	void *arg;
};

static int SDLCALL job_run(void *p)
{
	XpJob *j = p;
	j->fn(j->arg);
	SDL_SetAtomicInt(&j->done, 1);
	return 0;
}

XpJob *xp_job(void (*fn)(void *), void *arg)
{
	XpJob *j = xmalloc(sizeof *j);
	memset(j, 0, sizeof *j);
	j->fn = fn, j->arg = arg;
	j->thr = SDL_CreateThread(job_run, "xmb job", j);
	if (!j->thr) {
		fprintf(stderr, "xmb: no thread (%s): the job runs now\n", SDL_GetError());
		free(j);
		fn(arg);
		return NULL;
	}
	return j;
}

int xp_job_done(XpJob *j)
{
	if (!j)
		return 1;
	if (!SDL_GetAtomicInt(&j->done))
		return 0;
	SDL_WaitThread(j->thr, NULL);
	free(j);
	return 1;
}

double xp_render_scale(XpView *v, double rs)
{
	rs = rs < 0.5 ? 0.5 : rs > 1 ? 1 : rs;
	if (rs < 1 && !v->ren && !v->blit && !use_renderer(v, "XRGB8888"))
		rs = 1;
	if (rs != v->rs)
		v->rs = rs, v->cv.px = NULL;
	return v->rs;
}

XpView *xp_open(const XpArgs *o, const char *prog, double *scale_out)
{
	char err[2048];
	if (ft_init(o->font, err, sizeof err)) {
		fprintf(stderr, "%s: %s\n", prog, err);
		return NULL;
	}
	XpView *v = xmalloc(sizeof *v);
	memset(v, 0, sizeof *v);
	/* no _NET_WM_BYPASS_COMPOSITOR on X11: KWin suspends compositing while such a window is open and flashes black on close */
	SDL_SetHint(SDL_HINT_VIDEO_X11_NET_WM_BYPASS_COMPOSITOR, "0");
	/* Android: Back is the menu's key (K_BACK), not the end of the app; a device of arrow keys alone (a remote, a keyboard's
	   arrows) is a keyboard, not the first gamepad */
	SDL_SetHint(SDL_HINT_ANDROID_TRAP_BACK_BUTTON, "1");
	SDL_SetHint(SDL_HINT_TV_REMOTE_AS_JOYSTICK, "0");
	/* --shot draws without the user's display: SDL's offscreen driver, unless SDL_VIDEODRIVER names one */
	if (o->shot && !getenv("SDL_VIDEODRIVER"))
		SDL_SetHint(SDL_HINT_VIDEO_DRIVER, "offscreen");
	if (!SDL_Init(SDL_INIT_VIDEO)) {
		fprintf(stderr, "%s: SDL could not open the screen: %s\n", prog, SDL_GetError());
		ft_done();
		free(v);
		return NULL;
	}
	if (!o->shot && !SDL_InitSubSystem(SDL_INIT_GAMEPAD))
		fprintf(stderr, "%s: no gamepads: %s\n", prog, SDL_GetError());
	pick_init();
	Uint32 wflags = SDL_WINDOW_RESIZABLE;
#if defined(SDL_PLATFORM_ANDROID) || defined(SDL_PLATFORM_IOS)
	wflags |= SDL_WINDOW_FULLSCREEN;
#endif
	v->win = SDL_CreateWindow("xspe", o->w, o->h, wflags);
	if (!v->win) {
		fprintf(stderr, "%s: SDL could not open a window: %s\n", prog, SDL_GetError());
		pick_done();
		SDL_Quit();
		ft_done();
		free(v);
		return NULL;
	}
	set_icon(v->win);
	v->cv.w = o->w, v->cv.h = o->h;
	v->rs = 1;
	SDL_Surface *ws = SDL_GetWindowSurface(v->win);
	if (!ws || ws->format != SDL_PIXELFORMAT_XRGB8888 || SDL_MUSTLOCK(ws))
		/* not the canvas's format: a streaming texture of the canvas's format, drawn by the GPU */
		use_renderer(v, ws ? SDL_GetPixelFormatName(ws->format) : SDL_GetError());
	if (scale_out)
		*scale_out = xp_scale(v, o->scale);
#ifdef SIGPIPE /* Windows has none: a pipe that closed is an error of the write */
	signal(SIGPIPE, SIG_IGN);
#endif
	return v;
}

void xp_close(XpView *v)
{
	if (v->pad)
		SDL_CloseGamepad(v->pad);
	free(v->own);
	free(v->mark);
	if (v->tex)
		SDL_DestroyTexture(v->tex);
	if (v->ren)
		SDL_DestroyRenderer(v->ren);
	if (v->win)
		SDL_DestroyWindow(v->win);
	pick_done();
	SDL_Quit();
	ft_done();
	free(v);
}

/* ---- the canvas on the window ---- */

/* the renderer's texture of the canvas's size: a new one (its old picture is gone) -> 0 when SDL refused it */
static int make_tex(XpView *v)
{
	if (v->tex)
		SDL_DestroyTexture(v->tex);
	v->tex = SDL_CreateTexture(v->ren, SDL_PIXELFORMAT_XRGB8888, SDL_TEXTUREACCESS_STREAMING, v->cv.w, v->cv.h);
	if (!v->tex) {
		fprintf(stderr, "xmb: no %dx%d texture: %s\n", v->cv.w, v->cv.h, SDL_GetError());
		return 0;
	}
	SDL_SetTextureBlendMode(v->tex, SDL_BLENDMODE_NONE);
	SDL_SetTextureScaleMode(v->tex, SDL_SCALEMODE_LINEAR);
	/* the renderer's coordinates are the canvas's dots: the texture fills the window, the pointer comes scaled */
	SDL_SetRenderLogicalPresentation(v->ren, v->cv.w, v->cv.h, SDL_LOGICAL_PRESENTATION_STRETCH);
	return 1;
}

int xp_begin(XpView *v)
{
	SDL_Surface *s = NULL;
	int w = v->cv.w, h = v->cv.h, resized = 0;
	if (v->ren) {
		if (SDL_GetCurrentRenderOutputSize(v->ren, &w, &h))
			w = (int)(w * v->rs + 0.5), h = (int)(h * v->rs + 0.5);
		else
			w = v->cv.w, h = v->cv.h;
	} else {
		s = SDL_GetWindowSurface(v->win);
		v->surf = s;
		if (s)
			w = s->w, h = s->h;
	}
	if (w < 1)
		w = 1;
	if (h < 1)
		h = 1;
	int direct = !v->ren && s && s->format == SDL_PIXELFORMAT_XRGB8888 && s->pitch == w * 4 && !SDL_MUSTLOCK(s);
	if (w != v->cv.w || h != v->cv.h || !v->cv.px) {
		free(v->own);
		v->own = NULL;
		resized = 1;
	}
	v->cv.w = w, v->cv.h = h;
	if (direct) {
		resized |= v->cv.px != s->pixels; /* a new surface: its dots are not the last picture's */
		v->cv.px = s->pixels;
	} else {
		if (!v->own)
			v->own = xmalloc((size_t)w * (size_t)h * 4);
		v->cv.px = v->own;
	}
	if (v->ren && (resized || !v->tex))
		resized |= make_tex(v);
	return resized;
}

void xp_present(XpView *v, Rect r)
{
	/* whole rows: their dots are one run in the canvas, as SDL_UpdateTexture takes them with no copy */
	int y0 = r.y < 0 ? 0 : r.y, y1 = r.y + r.h > v->cv.h ? v->cv.h : r.y + r.h;
	if (y1 <= y0)
		return;
	SDL_Rect rows = {0, y0, v->cv.w, y1 - y0};
	if (v->ren) {
		if (!v->tex)
			return;
		SDL_UpdateTexture(v->tex, &rows, v->cv.px + (size_t)y0 * (size_t)v->cv.w, v->cv.w * 4);
		SDL_RenderTexture(v->ren, v->tex, NULL, NULL);
		SDL_RenderPresent(v->ren);
		return;
	}
	SDL_Surface *s = v->surf;
	if (!s)
		return;
	if (v->cv.px != s->pixels) {
		SDL_Surface *f = SDL_CreateSurfaceFrom(v->cv.w, v->cv.h, SDL_PIXELFORMAT_XRGB8888, v->cv.px, v->cv.w * 4);
		if (f) {
			SDL_BlitSurface(f, &rows, s, &rows);
			SDL_DestroySurface(f);
		}
	}
	SDL_UpdateWindowSurfaceRects(v->win, &rows, 1);
}

/* ---- a game's picture (gscreen.h) ---- */

static Uint32 play_event; /* the kit has shown a picture, or has ended */

GScreen *xp_lend(XpView *v, char *msg, size_t msgsize)
{
	int w = 0, h = 0;
	if (!v->ren && !use_renderer(v, "a game's picture is drawn by a renderer")) {
		snprintf(msg, msgsize, "SDL has no renderer for the game's picture: %s", SDL_GetError());
		return NULL;
	}
	if (!SDL_GetWindowSizeInPixels(v->win, &w, &h)) {
		snprintf(msg, msgsize, "SDL gives no size of the window: %s", SDL_GetError());
		return NULL;
	}
	/* a picture larger than the renderer's textures could not be shown */
	int side = (int)SDL_GetNumberProperty(SDL_GetRendererProperties(v->ren), SDL_PROP_RENDERER_MAX_TEXTURE_SIZE_NUMBER, 0);
	if (side <= 0) {
		side = 8192;
		fprintf(stderr, "xmb: the renderer %s does not say its largest texture: %d is taken\n",
			SDL_GetRendererName(v->ren), side);
	}
	float scale = SDL_GetWindowDisplayScale(v->win);
	GScreen *g = gs_open(w, h, xp_refresh_mhz(v), scale > 0 ? (int)(scale * 160 + 0.5f) : 0, side, msg, msgsize);
	if (g && msg[0])
		fprintf(stderr, "xmb: %s\n", msg);
	return g;
}

#ifdef __linux__
static void play_post(XpView *v)
{
	SDL_Event e;
	if (!SDL_CompareAndSwapAtomicInt(&v->play.posted, 0, 1))
		return;
	SDL_zero(e);
	e.type = play_event;
	SDL_PushEvent(&e);
}

static int SDLCALL play_read(void *arg)
{
	XpView *v = arg;
	struct menuscr_msg m;
	ssize_t n;
	while ((n = recv(gs_sock(v->play.g), &m, sizeof m, 0)) > 0 || (n < 0 && errno == EINTR))
		play_post(v);
	play_post(v);
	return 0;
}

/* the app goes behind another or comes back: SDL stops this thread there until then (Android), so the kit is told from
   the event's own place. The focus is the game's only when its picture has the window (gs_front) */
static bool SDLCALL play_watch(void *arg, SDL_Event *e)
{
	XpView *v = arg;
	if (e->type == SDL_EVENT_WILL_ENTER_BACKGROUND) /* a phone's: the machine stands still until the app is back */
		gs_flags(v->play.g, MENUSCR_FOCUS, MENUSCR_BACKGROUND | MENUSCR_PAUSE);
	else if (e->type == SDL_EVENT_WINDOW_MINIMIZED)
		gs_flags(v->play.g, MENUSCR_FOCUS, MENUSCR_BACKGROUND);
	else if (e->type == SDL_EVENT_DID_ENTER_FOREGROUND)
		gs_flags(v->play.g, MENUSCR_BACKGROUND | MENUSCR_PAUSE, MENUSCR_FOCUS);
	else if (e->type == SDL_EVENT_WINDOW_RESTORED)
		gs_flags(v->play.g, MENUSCR_BACKGROUND, MENUSCR_FOCUS);
	return true;
}

/* SDL's audio thread asks for AMOUNT bytes more */
static void SDLCALL play_more(void *arg, SDL_AudioStream *snd, int amount, int total)
{
	GScreen *g = arg;
	const uint8_t *p;
	unsigned want = amount > 0 ? ((unsigned)amount + 3) & ~3u : 0, n; /* whole frames of either size */
	(void)total;
	while (want && (n = gs_sound_get(g, &p, want)) > 0) {
		SDL_PutAudioStreamData(snd, p, (int)n);
		gs_sound_taken(g, n, 0);
		want -= n;
	}
	if (want)
		gs_sound_taken(g, 0, 1);
}

/* SDL's audio thread is out of play_more once this returns, and calls it no more */
static void play_silence(void *arg)
{
	XpView *v = arg;
	if (v->play.snd)
		SDL_DestroyAudioStream(v->play.snd); /* its device with it */
	v->play.snd = NULL;
}

/* the kit's sound, when it opened its ring or ended it */
static void play_sound(XpView *v)
{
	static const SDL_AudioFormat formats[4] = {SDL_AUDIO_S16LE, SDL_AUDIO_S16BE, SDL_AUDIO_S8, SDL_AUDIO_U8};
	int rate, format, frames = 0;
	SDL_AudioSpec spec, dev;
	if (!gs_sound(v->play.g, &rate, &format, play_silence, v) || !rate)
		return;
	spec.freq = rate, spec.format = formats[format], spec.channels = 2;
	if (!SDL_InitSubSystem(SDL_INIT_AUDIO) ||
	    !(v->play.snd = SDL_OpenAudioDeviceStream(SDL_AUDIO_DEVICE_DEFAULT_PLAYBACK, &spec, play_more, v->play.g))) {
		gs_sound_device(v->play.g, 0, SDL_GetError());
		return;
	}
	if (!SDL_GetAudioDeviceFormat(SDL_GetAudioStreamDevice(v->play.snd), &dev, &frames) || dev.freq <= 0)
		frames = 0;
	gs_sound_device(v->play.g, frames ? (int)((int64_t)frames * 1000000 / dev.freq) : 0, NULL);
	SDL_ResumeAudioStreamDevice(v->play.snd);
}

static int play_pad_slot(XpView *v, SDL_JoystickID id)
{
	for (int i = 0; i < CTIL_HID_SLOTS; i++)
		if (v->play.pads[i] && SDL_GetGamepadID(v->play.pads[i]) == id)
			return i;
	return -1;
}

static void play_pad(XpView *v, int i)
{
	int16_t axis[MENUSCR_AXES] = {0};
	uint32_t d = v->play.pads[i] ? ctil_sdl_pad(v->play.pads[i], axis) : 0;
	gs_pad(v->play.g, i, v->play.pads[i] != NULL, d, axis);
}

static void play_pad_open(XpView *v, SDL_JoystickID id)
{
	if (play_pad_slot(v, id) >= 0)
		return;
	for (int i = 0; i < CTIL_HID_SLOTS; i++)
		if (!v->play.pads[i]) {
			v->play.pads[i] = SDL_OpenGamepad(id);
			play_pad(v, i);
			return;
		}
}

/* the game's picture takes the window */
static void play_front(XpView *v)
{
	int n = 0;
	v->play.front = 1;
	SDL_DisableScreenSaver();
	SDL_HideCursor();
	SDL_SetRenderLogicalPresentation(v->ren, 0, 0, SDL_LOGICAL_PRESENTATION_DISABLED);
	SDL_JoystickID *ids = SDL_GetGamepads(&n);
	for (int i = 0; ids && i < n; i++)
		play_pad_open(v, ids[i]);
	SDL_free(ids);
	for (int i = 0; i < CTIL_HID_SLOTS; i++)
		if (v->play.pads[i])
			play_pad(v, i);
	gs_front(v->play.g, 1);
}

/* the menu has the window again; the game keeps its screen, and nothing is pressed in it */
static void play_behind(XpView *v)
{
	if (!v->play.front)
		return;
	v->play.front = 0;
	gs_front(v->play.g, 0);
	gs_release(v->play.g);
	memset(v->play.down, 0, sizeof v->play.down);
	v->play.mouse = 0;
	SDL_EnableScreenSaver();
	SDL_ShowCursor();
	/* xp_begin makes the canvas's texture again, with its own coordinates: the whole menu is drawn */
	if (v->tex)
		SDL_DestroyTexture(v->tex), v->tex = NULL;
}

static void play_draw(XpView *v)
{
	int w = 0, h = 0;
	uint32_t r[4], aw, ah;
	SDL_SetRenderDrawColor(v->ren, 0, 0, 0, 255);
	SDL_RenderClear(v->ren);
	if (v->play.tex && SDL_GetCurrentRenderOutputSize(v->ren, &w, &h)) {
		gs_shape(v->play.g, v->play.w, v->play.h, &aw, &ah);
		win_fit_rect((uint32_t)w, (uint32_t)h, aw, ah, r);
		SDL_FRect to = {(float)r[0], (float)r[1], (float)r[2], (float)r[3]};
		SDL_RenderTexture(v->ren, v->play.tex, NULL, &to);
	}
	SDL_RenderPresent(v->ren);
}

static int play_picture(XpView *v, const uint32_t *px, int w, int h, char *msg, size_t msgsize)
{
	if (!v->play.tex || w != v->play.w || h != v->play.h) {
		if (v->play.tex)
			SDL_DestroyTexture(v->play.tex);
		v->play.tex = SDL_CreateTexture(v->ren, SDL_PIXELFORMAT_RGBX32, SDL_TEXTUREACCESS_STREAMING, w, h);
		if (!v->play.tex) {
			snprintf(msg, msgsize, "no texture for the game's picture of %dx%d: %s", w, h, SDL_GetError());
			return 0;
		}
		SDL_SetTextureBlendMode(v->play.tex, SDL_BLENDMODE_NONE);
		SDL_SetTextureScaleMode(v->play.tex, SDL_SCALEMODE_LINEAR);
		v->play.w = w, v->play.h = h;
	}
	if (!SDL_UpdateTexture(v->play.tex, NULL, px, w * 4)) {
		snprintf(msg, msgsize, "the game's picture of %dx%d is not taken: %s", w, h, SDL_GetError());
		return 0;
	}
	return 1;
}

/* an event while the game has the window -> an XP_PLAY_ value; *REDRAW: its picture must be drawn again */
static int play_take(XpView *v, SDL_Event *e, int *redraw)
{
	GScreen *g = v->play.g;
	int w = 0, h = 0, k;
	/* the window's coordinates (a finger's: shares of it) to its pixels */
	SDL_ConvertEventToRenderCoordinates(v->ren, e);
	switch (e->type) {
	case SDL_EVENT_QUIT:
	case SDL_EVENT_WINDOW_CLOSE_REQUESTED: return XP_PLAY_QUIT;
	case SDL_EVENT_KEY_DOWN:
	case SDL_EVENT_KEY_UP:
		if (e->key.key == SDLK_AC_BACK)
			return e->key.down ? XP_PLAY_BACK : XP_PLAY_ON;
		if (!e->key.repeat && e->key.scancode != SDL_SCANCODE_UNKNOWN && (unsigned)e->key.scancode <= 0xE7)
			gs_event(g, MENUSCR_EV_KEY, (uint32_t)e->key.scancode | (e->key.down ? 1u << 16 : 0) |
				 ctil_sdl_mods(e->key.mod) << 24, 0, 0);
		return XP_PLAY_ON;
	case SDL_EVENT_FINGER_DOWN:
	case SDL_EVENT_FINGER_MOTION:
	case SDL_EVENT_FINGER_UP:
	case SDL_EVENT_FINGER_CANCELED:
		if (e->tfinger.touchID == SDL_MOUSE_TOUCHID)
			return XP_PLAY_ON;
		for (k = 0; k < 10 && !(v->play.down[k] && v->play.finger[k] == e->tfinger.fingerID); k++)
			;
		if (e->type == SDL_EVENT_FINGER_DOWN && k == 10) {
			for (k = 0; k < 10 && v->play.down[k]; k++)
				;
			if (k < 10)
				v->play.down[k] = 1, v->play.finger[k] = e->tfinger.fingerID;
		}
		if (k == 10)
			return XP_PLAY_ON; /* an eleventh finger, or one that was down before the game had the window */
		if (e->type == SDL_EVENT_FINGER_UP || e->type == SDL_EVENT_FINGER_CANCELED)
			v->play.down[k] = 0;
		gs_event(g, e->type == SDL_EVENT_FINGER_DOWN     ? MENUSCR_EV_TOUCH_DOWN
			    : e->type == SDL_EVENT_FINGER_MOTION ? MENUSCR_EV_TOUCH_MOVE
								 : MENUSCR_EV_TOUCH_UP,
			 (uint32_t)k, (int)e->tfinger.x, (int)e->tfinger.y);
		return XP_PLAY_ON;
	case SDL_EVENT_MOUSE_BUTTON_DOWN:
	case SDL_EVENT_MOUSE_BUTTON_UP: {
		uint32_t bit = e->button.button == SDL_BUTTON_LEFT ? 1 : e->button.button == SDL_BUTTON_MIDDLE ? 2
			       : e->button.button == SDL_BUTTON_RIGHT ? 4 : 0;
		if (e->button.which == SDL_TOUCH_MOUSEID)
			return XP_PLAY_ON;
		v->play.mouse = e->button.down ? v->play.mouse | bit : v->play.mouse & ~bit;
		gs_event(g, MENUSCR_EV_MOUSE, v->play.mouse, (int)e->button.x, (int)e->button.y);
		return XP_PLAY_ON;
	}
	case SDL_EVENT_MOUSE_MOTION:
		if (e->motion.which != SDL_TOUCH_MOUSEID)
			gs_event(g, MENUSCR_EV_MOUSE, v->play.mouse, (int)e->motion.x, (int)e->motion.y);
		return XP_PLAY_ON;
	case SDL_EVENT_GAMEPAD_ADDED: play_pad_open(v, e->gdevice.which); return XP_PLAY_ON;
	case SDL_EVENT_GAMEPAD_REMOVED:
		k = play_pad_slot(v, e->gdevice.which);
		if (k >= 0) {
			SDL_CloseGamepad(v->play.pads[k]);
			v->play.pads[k] = NULL;
			play_pad(v, k);
		}
		if (v->pad && SDL_GetGamepadID(v->pad) == e->gdevice.which)
			SDL_CloseGamepad(v->pad), v->pad = NULL;
		return XP_PLAY_ON;
	case SDL_EVENT_GAMEPAD_BUTTON_DOWN:
	case SDL_EVENT_GAMEPAD_BUTTON_UP:
	case SDL_EVENT_GAMEPAD_AXIS_MOTION:
		k = play_pad_slot(v, e->type == SDL_EVENT_GAMEPAD_AXIS_MOTION ? e->gaxis.which : e->gbutton.which);
		if (k >= 0)
			play_pad(v, k);
		return XP_PLAY_ON;
	case SDL_EVENT_WINDOW_FOCUS_LOST:
		gs_flags(g, MENUSCR_FOCUS, 0);
		gs_release(g);
		memset(v->play.down, 0, sizeof v->play.down);
		v->play.mouse = 0;
		return XP_PLAY_ON;
	case SDL_EVENT_WINDOW_FOCUS_GAINED: gs_flags(g, 0, MENUSCR_FOCUS); return XP_PLAY_ON;
	case SDL_EVENT_RENDER_DEVICE_RESET: /* its textures are gone: the kit's next picture makes one */
		if (v->play.tex)
			SDL_DestroyTexture(v->play.tex), v->play.tex = NULL;
		*redraw = 1;
		return XP_PLAY_ON;
	case SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED:
	case SDL_EVENT_WINDOW_DISPLAY_CHANGED:
	case SDL_EVENT_WINDOW_DISPLAY_SCALE_CHANGED:
		if (SDL_GetWindowSizeInPixels(v->win, &w, &h))
			gs_display(g, w, h, xp_refresh_mhz(v));
		*redraw = 1;
		return XP_PLAY_ON;
	case SDL_EVENT_WINDOW_EXPOSED:
	case SDL_EVENT_WINDOW_SHOWN:
	case SDL_EVENT_WINDOW_RESTORED:
	case SDL_EVENT_DID_ENTER_FOREGROUND:
	case SDL_EVENT_RENDER_TARGETS_RESET: *redraw = 1; return XP_PLAY_ON;
	}
	return XP_PLAY_ON;
}

int xp_play(XpView *v, GScreen *g, int ms, char *msg, size_t msgsize)
{
	SDL_Event e;
	int redraw = 0, w, h, r = XP_PLAY_ON, n;
	const uint32_t *px;
	if (!v->play.g) {
		if (!play_event)
			play_event = SDL_RegisterEvents(1);
		v->play.g = g;
		SDL_SetAtomicInt(&v->play.posted, 0);
		v->play.reader = SDL_CreateThread(play_read, "xspe-screen", v);
		if (!v->play.reader) {
			snprintf(msg, msgsize, "no thread for the game's pictures: %s", SDL_GetError());
			v->play.g = NULL;
			return XP_PLAY_BAD;
		}
		SDL_AddEventWatch(play_watch, v);
	}
	if (!v->play.front) {
		play_front(v);
		redraw = 1;
		ms = 0;
	}
	for (n = SDL_WaitEventTimeout(&e, ms); n && r == XP_PLAY_ON; n = r == XP_PLAY_ON && SDL_PollEvent(&e))
		r = play_take(v, &e, &redraw);
	/* a picture that comes after this one is taken posts again */
	SDL_SetAtomicInt(&v->play.posted, 0);
	play_sound(v);
	n = gs_take(g, &px, &w, &h, msg, msgsize);
	if (n > 0 && !play_picture(v, px, w, h, msg, msgsize))
		n = -1;
	if (n < 0)
		r = XP_PLAY_BAD;
	else if (n > 0 || redraw)
		play_draw(v);
	if (r != XP_PLAY_ON)
		play_behind(v);
	return r;
}

void xp_play_end(XpView *v, GScreen *g)
{
	if (v->play.g != g || !g)
		return;
	play_behind(v);
	SDL_RemoveEventWatch(play_watch, v);
	shutdown(gs_sock(g), SHUT_RDWR); /* the reader's wait ends */
	SDL_WaitThread(v->play.reader, NULL);
	if (v->play.snd)
		SDL_DestroyAudioStream(v->play.snd);
	for (int i = 0; i < CTIL_HID_SLOTS; i++)
		if (v->play.pads[i])
			SDL_CloseGamepad(v->play.pads[i]);
	if (v->play.tex)
		SDL_DestroyTexture(v->play.tex);
	memset(&v->play, 0, sizeof v->play);
}
#else
int xp_play(XpView *v, GScreen *g, int ms, char *msg, size_t msgsize)
{
	(void)v, (void)g, (void)ms;
	snprintf(msg, msgsize, "no game's picture comes to this window on this system");
	return XP_PLAY_BAD;
}
void xp_play_end(XpView *v, GScreen *g) { (void)v, (void)g; }
#endif

/* ---- the file dialogs ---- */

static SDL_Mutex *pick_lock;
static char pick_path[PATH_MAX];
static int pick_state; /* 1: a path, 2: cancelled, 3: an error */
static Uint32 pick_event;

static void pick_init(void)
{
	if (!pick_lock)
		pick_lock = SDL_CreateMutex();
	pick_event = SDL_RegisterEvents(1);
}

static void pick_done(void)
{
	if (pick_lock) {
		SDL_DestroyMutex(pick_lock);
		pick_lock = NULL;
	}
	pick_state = 0;
}

static void SDLCALL picked(void *user, const char *const *files, int filter)
{
	(void)user, (void)filter;
	if (!pick_lock)
		return;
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

void xp_pick(Fe *a, XpView *v, int folder)
{
	const char *start = a->pick_key[0] ? NULL : a->games[0] ? a->games : getenv("HOME");
	if (folder)
		SDL_ShowOpenFolderDialog(picked, NULL, v->win, start, false);
	else
		SDL_ShowOpenFileDialog(picked, NULL, v->win, NULL, 0, start, false);
}

int xp_pick_take(Fe *a)
{
	if (!pick_lock)
		return FE_PICK_NONE;
	char path[PATH_MAX];
	SDL_LockMutex(pick_lock);
	int st = pick_state;
	pick_state = 0;
	snprintf(path, sizeof path, "%s", pick_path);
	SDL_UnlockMutex(pick_lock);
	return fe_picked(a, st, path);
}

int xp_has_native_pick(void)
{
#if defined(SDL_PLATFORM_ANDROID) || defined(SDL_PLATFORM_IOS)
	/* Android has no folder dialog in SDL 3 and its file dialog returns content:// URIs rather than POSIX paths */
	return 0;
#else
	return 1;
#endif
}

#if defined(SDL_PLATFORM_ANDROID)
static int is_dir_path(const char *p)
{
	struct stat st;
	return p && p[0] && stat(p, &st) == 0 && S_ISDIR(st.st_mode);
}
#endif

void xp_browse_home(char *out, size_t size)
{
#if defined(SDL_PLATFORM_ANDROID)
	const char *ext = SDL_GetAndroidExternalStoragePath();
	if (is_dir_path("/storage/emulated/0")) {
		snprintf(out, size, "/storage/emulated/0");
		return;
	}
	if (is_dir_path("/sdcard")) {
		snprintf(out, size, "/sdcard");
		return;
	}
	if (ext && ext[0]) {
		snprintf(out, size, "%s", ext);
		return;
	}
	snprintf(out, size, "/");
#elif defined(_WIN32)
	const char *h = getenv("USERPROFILE");
	if (h && h[0]) {
		snprintf(out, size, "%s", h);
		for (char *c = out; *c; c++)
			if (*c == '\\')
				*c = '/';
		return;
	}
	snprintf(out, size, "C:/");
#else
	const char *h = getenv("HOME");
	snprintf(out, size, "%s", h && h[0] ? h : "/");
#endif
}

int xp_browse_places(char paths[][PATH_MAX], const char **labels, int max)
{
	int n = 0;
#if defined(SDL_PLATFORM_ANDROID)
	if (n < max) {
		if (is_dir_path("/storage/emulated/0")) {
			snprintf(paths[n], PATH_MAX, "/storage/emulated/0");
			labels[n++] = "Shared storage";
		} else if (is_dir_path("/sdcard")) {
			snprintf(paths[n], PATH_MAX, "/sdcard");
			labels[n++] = "Shared storage";
		}
	}
	const char *ext = SDL_GetAndroidExternalStoragePath();
	if (n < max && ext && ext[0]) {
		char gdir[PATH_MAX];
		snprintf(gdir, sizeof gdir, "%s/games", ext);
		if (is_dir_path(gdir)) {
			snprintf(paths[n], PATH_MAX, "%s", gdir);
			labels[n++] = "App games folder";
		} else if (is_dir_path(ext)) {
			snprintf(paths[n], PATH_MAX, "%s", ext);
			labels[n++] = "App folder";
		}
	}
#else
	(void)paths, (void)labels, (void)max;
#endif
	return n;
}

#if defined(SDL_PLATFORM_ANDROID)
static int under_dir(const char *path, const char *base)
{
	if (!path || !base || !base[0])
		return 0;
	size_t n = strlen(base);
	while (n > 1 && base[n - 1] == '/')
		n--;
	return strncmp(path, base, n) == 0 && (path[n] == 0 || path[n] == '/');
}

static int android_storage_granted(void)
{
	int sdk = SDL_GetAndroidSDKVersion();
	if (sdk < 23)
		return 1;
	JNIEnv *env = (JNIEnv *)SDL_GetAndroidJNIEnv();
	if (!env)
		return 1;
	int ok = 1;
	if (sdk >= 30) {
		jclass cls = (*env)->FindClass(env, "android/os/Environment");
		if (cls) {
			jmethodID mid = (*env)->GetStaticMethodID(env, cls, "isExternalStorageManager", "()Z");
			if (mid)
				ok = (*env)->CallStaticBooleanMethod(env, cls, mid) != JNI_FALSE;
			(*env)->DeleteLocalRef(env, cls);
		}
		if ((*env)->ExceptionCheck(env))
			(*env)->ExceptionClear(env);
		return ok;
	}
	jobject act = (jobject)SDL_GetAndroidActivity();
	if (!act)
		return 1;
	if ((*env)->PushLocalFrame(env, 8) == 0) {
		jclass cls = (*env)->GetObjectClass(env, act);
		jmethodID mid = cls ? (*env)->GetMethodID(env, cls, "checkSelfPermission", "(Ljava/lang/String;)I") : NULL;
		if (mid) {
			jstring perm = (*env)->NewStringUTF(env, "android.permission.READ_EXTERNAL_STORAGE");
			if (perm)
				ok = (*env)->CallIntMethod(env, act, mid, perm) == 0;
		}
		if ((*env)->ExceptionCheck(env))
			(*env)->ExceptionClear(env);
		(*env)->PopLocalFrame(env, NULL);
	}
	(*env)->DeleteLocalRef(env, act);
	return ok;
}

static void SDLCALL android_perm_cb(void *userdata, const char *permission, bool granted)
{
	(void)userdata, (void)permission;
	if (granted) {
		SDL_Event e;
		SDL_zero(e);
		e.type = SDL_EVENT_DID_ENTER_FOREGROUND;
		SDL_PushEvent(&e);
	}
}
#endif

int xp_storage_perm_needed(const char *path)
{
#if defined(SDL_PLATFORM_ANDROID)
	if (!path || !path[0])
		return 0;
	if (under_dir(path, SDL_GetAndroidInternalStoragePath()) ||
	    under_dir(path, SDL_GetAndroidExternalStoragePath()))
		return 0;
	return !android_storage_granted();
#else
	(void)path;
	return 0;
#endif
}

int xp_storage_perm_open(void)
{
#if defined(SDL_PLATFORM_ANDROID)
	if (SDL_GetAndroidSDKVersion() < 30)
		return SDL_RequestAndroidPermission("android.permission.READ_EXTERNAL_STORAGE", android_perm_cb, NULL) ? 1 : 0;
	JNIEnv *env = (JNIEnv *)SDL_GetAndroidJNIEnv();
	jobject act = (jobject)SDL_GetAndroidActivity();
	if (!env || !act)
		return 0;
	int ok = 0;
	if ((*env)->PushLocalFrame(env, 16) == 0) {
		jclass act_cls = (*env)->GetObjectClass(env, act);
		jmethodID get_pkg = act_cls ? (*env)->GetMethodID(env, act_cls, "getPackageName", "()Ljava/lang/String;") : NULL;
		jmethodID start_act = act_cls ? (*env)->GetMethodID(env, act_cls, "startActivity", "(Landroid/content/Intent;)V") : NULL;
		jclass uri_cls = (*env)->FindClass(env, "android/net/Uri");
		jmethodID uri_parse = uri_cls ? (*env)->GetStaticMethodID(env, uri_cls, "parse", "(Ljava/lang/String;)Landroid/net/Uri;") : NULL;
		jclass int_cls = (*env)->FindClass(env, "android/content/Intent");
		jmethodID int_ctor_uri = int_cls ? (*env)->GetMethodID(env, int_cls, "<init>", "(Ljava/lang/String;Landroid/net/Uri;)V") : NULL;
		jmethodID int_ctor = int_cls ? (*env)->GetMethodID(env, int_cls, "<init>", "(Ljava/lang/String;)V") : NULL;
		if (get_pkg && start_act && uri_parse && int_ctor_uri && int_ctor) {
			jstring jpkg = (jstring)(*env)->CallObjectMethod(env, act, get_pkg);
			const char *pkg = jpkg ? (*env)->GetStringUTFChars(env, jpkg, NULL) : NULL;
			if (pkg) {
				char uri_buf[300];
				snprintf(uri_buf, sizeof uri_buf, "package:%s", pkg);
				(*env)->ReleaseStringUTFChars(env, jpkg, pkg);
				jstring jact = (*env)->NewStringUTF(env, "android.settings.MANAGE_APP_ALL_FILES_ACCESS_PERMISSION");
				jstring juri_s = (*env)->NewStringUTF(env, uri_buf);
				jobject juri = (*env)->CallStaticObjectMethod(env, uri_cls, uri_parse, juri_s);
				jobject intent = (*env)->NewObject(env, int_cls, int_ctor_uri, jact, juri);
				(*env)->CallVoidMethod(env, act, start_act, intent);
				if ((*env)->ExceptionCheck(env)) {
					(*env)->ExceptionClear(env);
					jstring jact2 = (*env)->NewStringUTF(env, "android.settings.MANAGE_ALL_FILES_ACCESS_PERMISSION");
					jobject intent2 = (*env)->NewObject(env, int_cls, int_ctor, jact2);
					(*env)->CallVoidMethod(env, act, start_act, intent2);
					if ((*env)->ExceptionCheck(env))
						(*env)->ExceptionClear(env);
					else
						ok = 1;
				} else {
					ok = 1;
				}
			}
		}
		if ((*env)->ExceptionCheck(env))
			(*env)->ExceptionClear(env);
		(*env)->PopLocalFrame(env, NULL);
	}
	(*env)->DeleteLocalRef(env, act);
	return ok;
#else
	return 0;
#endif
}

void xp_click(XpView *v, int x, int y)
{
	(void)v;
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

/* ---- the events, as xplat.h's ---- */

static int key_of(SDL_Keycode k, SDL_Keymod mod)
{
	switch (k) {
	case SDLK_LEFT: return K_LEFT;
	case SDLK_RIGHT: return K_RIGHT;
	case SDLK_UP: return K_UP;
	case SDLK_DOWN: return K_DOWN;
	case SDLK_PAGEUP: return K_PGUP;
	case SDLK_PAGEDOWN: return K_PGDN;
	case SDLK_HOME: return K_HOME;
	case SDLK_END: return K_END;
	case SDLK_RETURN:
	case SDLK_KP_ENTER:
	case SDLK_SPACE: return K_OK;
	case SDLK_ESCAPE:
	case SDLK_BACKSPACE:
	case SDLK_AC_BACK: return K_BACK;
	case SDLK_TAB: return (mod & SDL_KMOD_SHIFT) ? K_LEFT : K_RIGHT;
	}
	return -1;
}

static int button_of(int b)
{
	switch (b) {
	case SDL_GAMEPAD_BUTTON_DPAD_LEFT: return K_LEFT;
	case SDL_GAMEPAD_BUTTON_DPAD_RIGHT: return K_RIGHT;
	case SDL_GAMEPAD_BUTTON_DPAD_UP: return K_UP;
	case SDL_GAMEPAD_BUTTON_DPAD_DOWN: return K_DOWN;
	case SDL_GAMEPAD_BUTTON_LEFT_SHOULDER: return K_PGUP;
	case SDL_GAMEPAD_BUTTON_RIGHT_SHOULDER: return K_PGDN;
	case SDL_GAMEPAD_BUTTON_SOUTH:
	case SDL_GAMEPAD_BUTTON_START: return K_OK;
	case SDL_GAMEPAD_BUTTON_EAST:
	case SDL_GAMEPAD_BUTTON_BACK: return K_BACK;
	}
	return -1;
}

/* SDL's event E as *X -> 1, or 0 when xmb does not take it */
static int take(XpView *v, const SDL_Event *ev, XpEv *x)
{
	memset(x, 0, sizeof *x);
	SDL_Event conv = *ev;
	const SDL_Event *e = &conv;
	if (v->ren) /* the pointer in the canvas's dots: the window's coordinates to the renderer's pixels */
		SDL_ConvertEventToRenderCoordinates(v->ren, &conv);
	switch (e->type) {
	case SDL_EVENT_RENDER_DEVICE_RESET:
		if (v->ren)
			make_tex(v);
		x->type = XE_REDRAW;
		return 1;
	case SDL_EVENT_WINDOW_EXPOSED:
	case SDL_EVENT_WINDOW_SHOWN:
	case SDL_EVENT_WINDOW_RESTORED:
	case SDL_EVENT_WINDOW_RESIZED:
	case SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED:
	case SDL_EVENT_DID_ENTER_FOREGROUND:
	case SDL_EVENT_RENDER_TARGETS_RESET:
		x->type = XE_REDRAW;
		return 1;
	case SDL_EVENT_WINDOW_FOCUS_GAINED:
	case SDL_EVENT_WINDOW_FOCUS_LOST:
	case SDL_EVENT_WINDOW_MINIMIZED:
	case SDL_EVENT_WINDOW_HIDDEN:
	case SDL_EVENT_WINDOW_OCCLUDED:
	case SDL_EVENT_WINDOW_DISPLAY_CHANGED:
		x->type = XE_STATE;
		return 1;
	case SDL_EVENT_QUIT:
	case SDL_EVENT_WINDOW_CLOSE_REQUESTED: x->type = XE_QUIT; return 1;
	case SDL_EVENT_WINDOW_DISPLAY_SCALE_CHANGED: x->type = XE_SCALE; return 1;
	case SDL_EVENT_WINDOW_MOUSE_LEAVE: x->type = XE_LEAVE; return 1;
	case SDL_EVENT_KEY_DOWN:
		x->type = XE_KEY, x->key = key_of(e->key.key, e->key.mod);
		return x->key >= 0;
	case SDL_EVENT_MOUSE_BUTTON_DOWN:
		if (e->button.button == SDL_BUTTON_X1) {
			x->type = XE_KEY, x->key = K_BACK;
			return 1;
		}
		x->type = XE_DOWN, x->x = (int)e->button.x, x->y = (int)e->button.y;
		return e->button.button == SDL_BUTTON_LEFT;
	case SDL_EVENT_MOUSE_MOTION:
		x->type = XE_MOVE, x->x = (int)e->motion.x, x->y = (int)e->motion.y;
		return 1;
	case SDL_EVENT_MOUSE_BUTTON_UP:
		x->type = XE_UP, x->x = (int)e->button.x, x->y = (int)e->button.y;
		x->touch = e->button.which == SDL_TOUCH_MOUSEID;
		return e->button.button == SDL_BUTTON_LEFT;
	case SDL_EVENT_MOUSE_WHEEL:
		x->type = XE_WHEEL, x->wx = e->wheel.x, x->wy = e->wheel.y;
		return 1;
	case SDL_EVENT_GAMEPAD_ADDED:
		if (!v->pad)
			v->pad = SDL_OpenGamepad(e->gdevice.which);
		return 0;
	case SDL_EVENT_GAMEPAD_REMOVED:
		if (v->pad && SDL_GetGamepadID(v->pad) == e->gdevice.which) {
			SDL_CloseGamepad(v->pad);
			v->pad = NULL;
		}
		return 0;
	case SDL_EVENT_GAMEPAD_BUTTON_DOWN:
		x->type = XE_KEY, x->key = button_of(e->gbutton.button);
		return x->key >= 0;
	case SDL_EVENT_GAMEPAD_AXIS_MOTION: {
		/* the left stick as the arrows: one key each time it leaves the middle */
		int val = e->gaxis.value, dir = val > 20000 ? 1 : val < -20000 ? -1 : 0, key = -1;
		if (e->gaxis.axis == SDL_GAMEPAD_AXIS_LEFTX) {
			if (dir && dir != v->padx)
				key = dir > 0 ? K_RIGHT : K_LEFT;
			v->padx = dir;
		} else if (e->gaxis.axis == SDL_GAMEPAD_AXIS_LEFTY) {
			if (dir && dir != v->pady)
				key = dir > 0 ? K_DOWN : K_UP;
			v->pady = dir;
		}
		x->type = XE_KEY, x->key = key;
		return key >= 0;
	}
	default:
		if (pick_event && e->type == pick_event) {
			x->type = XE_PICKED;
			return 1;
		}
		return 0;
	}
}

int xp_poll(XpView *v, XpEv *x)
{
	SDL_Event e;
	while (SDL_PollEvent(&e))
		if (take(v, &e, x))
			return 1;
	return 0;
}

int xp_wait(XpView *v, XpEv *x, int ms)
{
	SDL_Event e;
	if (!SDL_WaitEventTimeout(&e, ms))
		return 0;
	return take(v, &e, x) || xp_poll(v, x);
}
