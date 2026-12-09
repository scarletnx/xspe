/* winkms.c - the window back ends of a rooted Android device, the display itself (XSPE_WINDOW_HOST=android_kms,
 * android_fbdev; docs/window.md, docs/android.md "Window"): no SurfaceFlinger (stop it first: adb shell stop), the
 * kernel's display device as window 0, full screen.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * android_kms (API 21 and later, a kernel with atomic KMS): /dev/dri/card0 (KIT_DRM_DEV) through the DRM ioctls,
 * no libdrm [LINUX-KMS]. The first connected connector, its preferred mode, its CRTC and that CRTC's primary plane.
 * Three dumb buffers in XB24 (R G B X bytes, the pictures' order: window.h's CTIL_WIN_PIC) are the pictures and the
 * scanout buffers both: win_scanout_get exports buffer I as a dma-buf (PRIME), which a raw GPU host imports; a show
 * is one atomic commit of the plane's FB_ID, DRM_MODE_ATOMIC_NONBLOCK | DRM_MODE_PAGE_FLIP_EVENT, with the GPU's
 * acquire fence as the plane's IN_FENCE_FD and the CRTC's OUT_FENCE_PTR as the release fence of the buffer it
 * replaces.
 *
 * The command ISA (docs/hostisa.md): issue = the atomic commit (no wait), poll = the flip event read from the DRM
 * fd in the pump (its time the vsync stamp), wait = none here: a commit while one is pending is refused by the
 * kernel (EBUSY), and the show then waits for the flip event (poll on the fd, a frame at most), its one blocking
 * point.
 *
 * android_fbdev (every level): /dev/graphics/fb0 (KIT_FB_DEV, else /dev/fb0) mapped; its virtual height twice the
 * visible one where the driver gives it, the pictures then the two halves, shown by FBIOPAN_DISPLAY (which waits
 * for the vsync on most drivers: the blocking point); else one buffer written in place. No scanout buffers.
 *
 * Built only with XSPE_WINDOW_HOST=android_kms or android_fbdev (CTIL_WINDOW_ANDROID, and CTIL_WINDOW_ANDROID_KMS
 * or CTIL_WINDOW_ANDROID_FBDEV).
 */
#define _GNU_SOURCE
#include "window.h"

#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <time.h>
#include <unistd.h>

#ifdef CTIL_WINDOW_ANDROID_KMS
#include <drm/drm.h>
#include <drm/drm_mode.h>
#else
#include <linux/fb.h>
#endif

#ifndef CTIL_WINDOW_NO_VULKAN
#include <vulkan/vulkan.h>
#endif

enum { WK_BUFS = 3 };

static struct {
	int fd, opened;
	uint32_t width, height, refresh_mhz;
	uint8_t *map[WK_BUFS];
	size_t size[WK_BUFS];
	uint32_t pitch, next;
#ifdef CTIL_WINDOW_ANDROID_KMS
	uint32_t conn, crtc, plane, mode_blob, handle[WK_BUFS], fb[WK_BUFS];
	int prime[WK_BUFS];
	uint32_t p_fb, p_crtc_id, p_in_fence, p_src[4], p_dst[4], c_mode, c_active, c_out_fence, k_crtc_id;
	int pending, modeset;
	struct drm_mode_modeinfo mode;
#else
	struct fb_var_screeninfo var;
	int pages;
#endif
} wk = { .fd = -1 };

uint64_t CTIL_N(win_now_ns)(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000000u + (uint64_t)ts.tv_nsec;
}

static const char *wk_dev(void)
{
	const char *d = getenv(CTIL_ENV(
#ifdef CTIL_WINDOW_ANDROID_KMS
		"DRM_DEV"
#else
		"FB_DEV"
#endif
		));
	if (d && *d)
		return d;
#ifdef CTIL_WINDOW_ANDROID_KMS
	return "/dev/dri/card0";
#else
	return access("/dev/graphics/fb0", F_OK) == 0 ? "/dev/graphics/fb0" : "/dev/fb0";
#endif
}

int CTIL_N(win_available)(void)
{
	return access(wk_dev(), R_OK | W_OK) == 0;
}

#ifdef CTIL_WINDOW_ANDROID_KMS
/* ---- KMS: the ioctls, by name; properties found by name ---- */
static int wk_io(unsigned long req, void *arg)
{
	int r;
	do
		r = ioctl(wk.fd, req, arg);
	while (r < 0 && (errno == EINTR || errno == EAGAIN));
	return r;
}

static uint32_t wk_prop(uint32_t obj, uint32_t type, const char *name, uint64_t *value)
{
	struct drm_mode_obj_get_properties gp;
	uint32_t ids[64], k;
	uint64_t vals[64];
	memset(&gp, 0, sizeof gp);
	gp.obj_id = obj;
	gp.obj_type = type;
	gp.props_ptr = (uint64_t)(uintptr_t)ids;
	gp.prop_values_ptr = (uint64_t)(uintptr_t)vals;
	gp.count_props = 64;
	if (wk_io(DRM_IOCTL_MODE_OBJ_GETPROPERTIES, &gp) != 0)
		return 0;
	for (k = 0; k < gp.count_props && k < 64; k++) {
		struct drm_mode_get_property p;
		memset(&p, 0, sizeof p);
		p.prop_id = ids[k];
		if (wk_io(DRM_IOCTL_MODE_GETPROPERTY, &p) == 0 && !strcmp(p.name, name)) {
			if (value)
				*value = vals[k];
			return ids[k];
		}
	}
	return 0;
}

static int wk_fail(const char *what)
{
	fprintf(stderr, "window: android_kms: %s: %s\n", what, strerror(errno));
	return -1;
}

/* the connector, its mode, its CRTC, the CRTC's primary plane, their properties */
static int wk_find(void)
{
	struct drm_mode_card_res res;
	uint32_t conns[32], crtcs[32], encs[32], planes[32], k, c;
	struct drm_mode_get_plane_res pr;
	struct drm_set_client_cap cap = { DRM_CLIENT_CAP_UNIVERSAL_PLANES, 1 };
	int crtc_index = -1;
	if (wk_io(DRM_IOCTL_SET_CLIENT_CAP, &cap) != 0)
		return wk_fail("universal planes");
	cap.capability = DRM_CLIENT_CAP_ATOMIC;
	if (wk_io(DRM_IOCTL_SET_CLIENT_CAP, &cap) != 0)
		return wk_fail("atomic KMS (the kernel has it from 4.2)");
	memset(&res, 0, sizeof res);
	res.connector_id_ptr = (uint64_t)(uintptr_t)conns;
	res.crtc_id_ptr = (uint64_t)(uintptr_t)crtcs;
	res.encoder_id_ptr = (uint64_t)(uintptr_t)encs;
	res.count_connectors = res.count_crtcs = res.count_encoders = 32;
	if (wk_io(DRM_IOCTL_MODE_GETRESOURCES, &res) != 0)
		return wk_fail("GETRESOURCES");
	for (k = 0; k < res.count_connectors && k < 32 && !wk.conn; k++) {
		struct drm_mode_get_connector gc;
		struct drm_mode_modeinfo modes[32];
		uint32_t cenc[8];
		memset(&gc, 0, sizeof gc);
		gc.connector_id = conns[k];
		gc.modes_ptr = (uint64_t)(uintptr_t)modes;
		gc.count_modes = 32;
		gc.encoders_ptr = (uint64_t)(uintptr_t)cenc;
		gc.count_encoders = 8;
		if (wk_io(DRM_IOCTL_MODE_GETCONNECTOR, &gc) != 0 || gc.connection != 1 || !gc.count_modes)
			continue;
		wk.mode = modes[0];
		for (c = 0; c < gc.count_modes && c < 32; c++)
			if (modes[c].type & DRM_MODE_TYPE_PREFERRED) {
				wk.mode = modes[c];
				break;
			}
		/* a CRTC the connector's encoders can drive */
		for (c = 0; c < gc.count_encoders && c < 8 && crtc_index < 0; c++) {
			struct drm_mode_get_encoder ge;
			uint32_t j;
			memset(&ge, 0, sizeof ge);
			ge.encoder_id = cenc[c];
			if (wk_io(DRM_IOCTL_MODE_GETENCODER, &ge) != 0)
				continue;
			for (j = 0; j < res.count_crtcs && j < 32; j++)
				if (ge.possible_crtcs & 1u << j) {
					crtc_index = (int)j;
					break;
				}
		}
		if (crtc_index >= 0)
			wk.conn = conns[k];
	}
	if (!wk.conn) {
		fprintf(stderr, "window: android_kms: no connected connector with a CRTC\n");
		return -1;
	}
	wk.crtc = crtcs[crtc_index];
	memset(&pr, 0, sizeof pr);
	pr.plane_id_ptr = (uint64_t)(uintptr_t)planes;
	pr.count_planes = 32;
	if (wk_io(DRM_IOCTL_MODE_GETPLANERESOURCES, &pr) != 0)
		return wk_fail("GETPLANERESOURCES");
	for (k = 0; k < pr.count_planes && k < 32 && !wk.plane; k++) {
		struct drm_mode_get_plane gp;
		uint64_t type = 0;
		memset(&gp, 0, sizeof gp);
		gp.plane_id = planes[k];
		if (wk_io(DRM_IOCTL_MODE_GETPLANE, &gp) == 0 && (gp.possible_crtcs & 1u << crtc_index) &&
		    wk_prop(planes[k], DRM_MODE_OBJECT_PLANE, "type", &type) && type == 1 /* primary */)
			wk.plane = planes[k];
	}
	if (!wk.plane) {
		fprintf(stderr, "window: android_kms: the CRTC has no primary plane\n");
		return -1;
	}
	wk.p_fb = wk_prop(wk.plane, DRM_MODE_OBJECT_PLANE, "FB_ID", NULL);
	wk.p_crtc_id = wk_prop(wk.plane, DRM_MODE_OBJECT_PLANE, "CRTC_ID", NULL);
	wk.p_in_fence = wk_prop(wk.plane, DRM_MODE_OBJECT_PLANE, "IN_FENCE_FD", NULL);
	wk.p_src[0] = wk_prop(wk.plane, DRM_MODE_OBJECT_PLANE, "SRC_X", NULL);
	wk.p_src[1] = wk_prop(wk.plane, DRM_MODE_OBJECT_PLANE, "SRC_Y", NULL);
	wk.p_src[2] = wk_prop(wk.plane, DRM_MODE_OBJECT_PLANE, "SRC_W", NULL);
	wk.p_src[3] = wk_prop(wk.plane, DRM_MODE_OBJECT_PLANE, "SRC_H", NULL);
	wk.p_dst[0] = wk_prop(wk.plane, DRM_MODE_OBJECT_PLANE, "CRTC_X", NULL);
	wk.p_dst[1] = wk_prop(wk.plane, DRM_MODE_OBJECT_PLANE, "CRTC_Y", NULL);
	wk.p_dst[2] = wk_prop(wk.plane, DRM_MODE_OBJECT_PLANE, "CRTC_W", NULL);
	wk.p_dst[3] = wk_prop(wk.plane, DRM_MODE_OBJECT_PLANE, "CRTC_H", NULL);
	wk.c_mode = wk_prop(wk.crtc, DRM_MODE_OBJECT_CRTC, "MODE_ID", NULL);
	wk.c_active = wk_prop(wk.crtc, DRM_MODE_OBJECT_CRTC, "ACTIVE", NULL);
	wk.c_out_fence = wk_prop(wk.crtc, DRM_MODE_OBJECT_CRTC, "OUT_FENCE_PTR", NULL);
	wk.k_crtc_id = wk_prop(wk.conn, DRM_MODE_OBJECT_CONNECTOR, "CRTC_ID", NULL);
	{
		struct drm_mode_create_blob b = { (uint64_t)(uintptr_t)&wk.mode, sizeof wk.mode, 0 };
		if (wk_io(DRM_IOCTL_MODE_CREATEPROPBLOB, &b) != 0)
			return wk_fail("the mode's blob");
		wk.mode_blob = b.blob_id;
	}
	wk.width = wk.mode.hdisplay;
	wk.height = wk.mode.vdisplay;
	wk.refresh_mhz = wk.mode.htotal && wk.mode.vtotal ?
		(uint32_t)((uint64_t)wk.mode.clock * 1000000u / ((uint64_t)wk.mode.htotal * wk.mode.vtotal)) : 60000;
	wk.modeset = 1;
	return 0;
}

static int wk_buffers(void)
{
	uint32_t k;
	for (k = 0; k < WK_BUFS; k++) {
		struct drm_mode_create_dumb cd = { wk.height, wk.width, 32, 0, 0, 0, 0 };
		struct drm_mode_fb_cmd2 fc;
		struct drm_mode_map_dumb md;
		if (wk_io(DRM_IOCTL_MODE_CREATE_DUMB, &cd) != 0)
			return wk_fail("CREATE_DUMB");
		wk.handle[k] = cd.handle;
		wk.pitch = cd.pitch;
		wk.size[k] = (size_t)cd.size;
		memset(&fc, 0, sizeof fc);
		fc.width = wk.width;
		fc.height = wk.height;
		fc.pixel_format = 0x34324258;   /* XB24: R G B X bytes */
		fc.handles[0] = cd.handle;
		fc.pitches[0] = cd.pitch;
		if (wk_io(DRM_IOCTL_MODE_ADDFB2, &fc) != 0)
			return wk_fail("ADDFB2 in XB24");
		wk.fb[k] = fc.fb_id;
		memset(&md, 0, sizeof md);
		md.handle = cd.handle;
		if (wk_io(DRM_IOCTL_MODE_MAP_DUMB, &md) != 0)
			return wk_fail("MAP_DUMB");
		wk.map[k] = mmap(NULL, wk.size[k], PROT_READ | PROT_WRITE, MAP_SHARED, wk.fd, (off_t)md.offset);
		if (wk.map[k] == MAP_FAILED) {
			wk.map[k] = NULL;
			return wk_fail("the dumb buffer's map");
		}
		wk.prime[k] = -1;
	}
	return 0;
}

/* the flip events read, without a wait unless WAIT (a frame at most) -> the events read */
static int wk_events(int wait)
{
	char buf[1024];
	struct pollfd p = { wk.fd, POLLIN, 0 };
	ssize_t n, at;
	int got = 0;
	if (poll(&p, 1, wait ? 50 : 0) <= 0)
		return 0;
	n = read(wk.fd, buf, sizeof buf);
	for (at = 0; n > 0 && at + (ssize_t)sizeof(struct drm_event) <= n;) {
		struct drm_event *e = (struct drm_event *)(buf + at);
		if (e->type == DRM_EVENT_FLIP_COMPLETE) {
			wk.pending = 0;
			got++;
		}
		at += e->length;
	}
	return got;
}

/* one atomic commit showing buffer K, the acquire fence IN (-1 none) -> 0 with *OUT the release fence (or -1) */
static int wk_commit(uint32_t k, int in, int *out)
{
	uint32_t objs[3], counts[3], props[20], n = 0, no = 0;
	uint64_t vals[20];
	int64_t fence = -1;
	struct drm_mode_atomic a;
#define WK_SET(p, v) do { if (p) { props[n] = (p); vals[n] = (uint64_t)(v); n++; counts[no - 1]++; } } while (0)
	objs[no] = wk.plane, counts[no++] = 0;
	WK_SET(wk.p_fb, wk.fb[k]);
	WK_SET(wk.p_crtc_id, wk.crtc);
	if (in >= 0)
		WK_SET(wk.p_in_fence, in);
	WK_SET(wk.p_src[0], 0);
	WK_SET(wk.p_src[1], 0);
	WK_SET(wk.p_src[2], (uint64_t)wk.width << 16);
	WK_SET(wk.p_src[3], (uint64_t)wk.height << 16);
	WK_SET(wk.p_dst[0], 0);
	WK_SET(wk.p_dst[1], 0);
	WK_SET(wk.p_dst[2], wk.width);
	WK_SET(wk.p_dst[3], wk.height);
	objs[no] = wk.crtc, counts[no++] = 0;
	if (wk.modeset) {
		WK_SET(wk.c_mode, wk.mode_blob);
		WK_SET(wk.c_active, 1);
	}
	if (out)
		WK_SET(wk.c_out_fence, (uintptr_t)&fence);
	if (wk.modeset) {
		objs[no] = wk.conn, counts[no++] = 0;
		WK_SET(wk.k_crtc_id, wk.crtc);
	}
#undef WK_SET
	memset(&a, 0, sizeof a);
	a.flags = DRM_MODE_PAGE_FLIP_EVENT | DRM_MODE_ATOMIC_NONBLOCK | (wk.modeset ? DRM_MODE_ATOMIC_ALLOW_MODESET : 0);
	a.count_objs = no;
	a.objs_ptr = (uint64_t)(uintptr_t)objs;
	a.count_props_ptr = (uint64_t)(uintptr_t)counts;
	a.props_ptr = (uint64_t)(uintptr_t)props;
	a.prop_values_ptr = (uint64_t)(uintptr_t)vals;
	/* a flip still pending: its event waited for (the one blocking point), then the commit again */
	while (ioctl(wk.fd, DRM_IOCTL_MODE_ATOMIC, &a) != 0) {
		if (errno != EBUSY || !wk.pending || !wk_events(1)) {
			if (in >= 0)
				close(in);
			return wk_fail("the atomic commit");
		}
	}
	if (in >= 0)
		close(in);
	wk.pending = 1;
	wk.modeset = 0;
	if (out)
		*out = (int)fence;
	return 0;
}
#endif

int CTIL_N(win_open)(uint32_t w, uint32_t width, uint32_t height, uint32_t flags)
{
	uint64_t ns = CTIL_N(win_now_ns)();
	(void)width, (void)height, (void)flags;
	if (CTIL_WIN_I(w) != 0) {
		fprintf(stderr, "window: the display is one window\n");
		return -1;
	}
	if (wk.opened)
		return 0;
	if ((wk.fd = open(wk_dev(), O_RDWR | O_CLOEXEC)) < 0) {
		fprintf(stderr, "window: %s: %s (root, and SurfaceFlinger stopped: adb shell stop)\n", wk_dev(),
			strerror(errno));
		return -1;
	}
#ifdef CTIL_WINDOW_ANDROID_KMS
	if (wk_find() != 0 || wk_buffers() != 0) {
		close(wk.fd);
		wk.fd = -1;
		return -1;
	}
#else
	{
		struct fb_fix_screeninfo fix;
		if (ioctl(wk.fd, FBIOGET_VSCREENINFO, &wk.var) != 0 || ioctl(wk.fd, FBIOGET_FSCREENINFO, &fix) != 0) {
			fprintf(stderr, "window: %s: not a framebuffer\n", wk_dev());
			close(wk.fd);
			wk.fd = -1;
			return -1;
		}
		/* 32 bits, R G B in the low three bytes (the pictures' order), asked for; two pages where it takes them */
		wk.var.bits_per_pixel = 32;
		wk.var.red.offset = 0;
		wk.var.green.offset = 8;
		wk.var.blue.offset = 16;
		wk.var.red.length = wk.var.green.length = wk.var.blue.length = 8;
		wk.var.yres_virtual = wk.var.yres * 2;
		wk.var.activate = FB_ACTIVATE_NOW;
		if (ioctl(wk.fd, FBIOPUT_VSCREENINFO, &wk.var) != 0) {
			wk.var.yres_virtual = wk.var.yres;
			ioctl(wk.fd, FBIOPUT_VSCREENINFO, &wk.var);
		}
		ioctl(wk.fd, FBIOGET_VSCREENINFO, &wk.var);
		ioctl(wk.fd, FBIOGET_FSCREENINFO, &fix);
		wk.width = wk.var.xres;
		wk.height = wk.var.yres;
		wk.pitch = fix.line_length;
		wk.pages = wk.var.yres_virtual >= 2 * wk.var.yres ? 2 : 1;
		wk.size[0] = (size_t)fix.line_length * wk.var.yres_virtual;
		wk.map[0] = mmap(NULL, wk.size[0], PROT_READ | PROT_WRITE, MAP_SHARED, wk.fd, 0);
		if (wk.map[0] == MAP_FAILED || wk.var.bits_per_pixel != 32 || wk.var.red.offset != 0 ||
		    wk.var.blue.offset != 16) {
			fprintf(stderr, "window: %s: no 32-bit R G B X mode (%u bits, red at %u)\n", wk_dev(),
				wk.var.bits_per_pixel, wk.var.red.offset);
			if (wk.map[0] != MAP_FAILED)
				munmap(wk.map[0], wk.size[0]);
			wk.map[0] = NULL;
			close(wk.fd);
			wk.fd = -1;
			return -1;
		}
		{
			uint64_t pix = (uint64_t)(wk.var.left_margin + wk.var.right_margin + wk.var.hsync_len + wk.var.xres) *
				       (wk.var.upper_margin + wk.var.lower_margin + wk.var.vsync_len + wk.var.yres) *
				       wk.var.pixclock;
			wk.refresh_mhz = pix ? (uint32_t)(1000000000000000000ull / pix) : 60000;
		}
	}
#endif
	CTIL_N(win_reset)(0);
	CTIL_N(win_note)(0, CTIL_WIN_EV_RESIZE, (wk.width & 0xFFFF) | wk.height << 16, ns);
	CTIL_N(win_note)(0, CTIL_WIN_EV_REFRESH, wk.refresh_mhz, ns);
	CTIL_N(win_note)(0, CTIL_WIN_EV_MODE, CTIL_WIN_FULLSCREEN, ns);
	CTIL_N(win_note)(0, CTIL_WIN_EV_FOCUS, 1, ns);
	CTIL_N(win_store32)(&CTIL_N(win).flags[0], CTIL_N(win).flags[0] | CTIL_WIN_OPEN);
	wk.opened = 1;
	return 0;
}

void CTIL_N(win_close)(uint32_t w)
{
	uint32_t k;
	(void)w;
	if (!wk.opened)
		return;
	for (k = 0; k < WK_BUFS; k++)
		if (wk.map[k])
			munmap(wk.map[k], wk.size[k]);
#ifdef CTIL_WINDOW_ANDROID_KMS
	for (k = 0; k < WK_BUFS; k++) {
		struct drm_mode_destroy_dumb dd = { wk.handle[k] };
		if (wk.prime[k] >= 0)
			close(wk.prime[k]);
		if (wk.fb[k])
			ioctl(wk.fd, DRM_IOCTL_MODE_RMFB, &wk.fb[k]);
		if (wk.handle[k])
			ioctl(wk.fd, DRM_IOCTL_MODE_DESTROY_DUMB, &dd);
	}
#endif
	close(wk.fd);
	memset(&wk, 0, sizeof wk);
	wk.fd = -1;
}

uint32_t CTIL_N(win_pump)(void)
{
	struct ctil_window_state *s = &CTIL_N(win);
	uint32_t head = s->head;
	CTIL_N(win_note_injected)();
#ifdef CTIL_WINDOW_ANDROID_KMS
	if (wk.opened)
		wk_events(0);   /* poll: the flip events, never waited for here */
#endif
	return s->head - head;
}

uint32_t *CTIL_N(win_pic_begin)(uint32_t w, uint32_t width, uint32_t height)
{
	(void)w;
	/* the pictures are the display's size: the screen resolute scales into them */
	if (!wk.opened || width != wk.width || height != wk.height || wk.pitch != width * 4)
		return NULL;
#ifdef CTIL_WINDOW_ANDROID_KMS
	return (uint32_t *)wk.map[wk.next];
#else
	return (uint32_t *)(wk.map[0] + (size_t)wk.pitch * wk.height * (wk.pages == 2 ? wk.next : 0));
#endif
}

int CTIL_N(win_pic_show)(uint32_t w, uint32_t width, uint32_t height)
{
	uint32_t k = wk.next;
	(void)w, (void)width, (void)height;
	if (!wk.opened)
		return -1;
#ifdef CTIL_WINDOW_ANDROID_KMS
	if (wk_commit(k, -1, NULL) != 0)
		return -1;
	wk.next = (k + 1) % WK_BUFS;
	return 0;
#else
	if (wk.pages == 2) {
		wk.var.yoffset = k * wk.height;
		wk.var.activate = FB_ACTIVATE_VBL;
		if (ioctl(wk.fd, FBIOPAN_DISPLAY, &wk.var) != 0)
			return -1;
		wk.next = k ^ 1;
	}
	return 0;
#endif
}

void *CTIL_N(win_native)(uint32_t w, uint32_t what)
{
	(void)w, (void)what;
	return NULL;
}

#ifndef CTIL_WINDOW_NO_VULKAN
const char *const *CTIL_N(win_vk_extensions)(uint32_t *count)
{
	*count = 0;
	return NULL;
}

int CTIL_N(win_vk_surface)(uint32_t w, VkInstance instance, VkSurfaceKHR *surface)
{
	(void)w, (void)instance, (void)surface;
	fprintf(stderr, "window: the display's own back ends have no Vulkan surface (a raw GPU, or the picture)\n");
	return -1;
}
#endif

int CTIL_N(win_dxgi_hwnd)(uint32_t w, void **out)
{
	(void)w, (void)out;
	return -1;
}

int CTIL_N(win_metal_layer)(uint32_t w, void **out)
{
	(void)w, (void)out;
	return -1;
}

int CTIL_N(win_dmabuf_present)(uint32_t w, int fd, uint32_t width, uint32_t height, uint32_t stride, uint32_t fourcc)
{
	(void)w, (void)fd, (void)width, (void)height, (void)stride, (void)fourcc;
	fprintf(stderr, "window: the display's buffers are the scanout buffers (win_scanout_get)\n");
	return -1;
}

int CTIL_N(win_scanout_get)(uint32_t w, uint32_t i, uint32_t width, uint32_t height, uint32_t fourcc, int *fd,
			    uint32_t *stride, uint32_t *offset, uint64_t *modifier, uint64_t *size)
{
	(void)w;
#ifdef CTIL_WINDOW_ANDROID_KMS
	if (!wk.opened || i >= WK_BUFS || width != wk.width || height != wk.height || fourcc != 0x34324258) {
		fprintf(stderr, "window: android_kms: buffer %u is the display's size (%ux%u) in XB24 only\n", i, wk.width,
			wk.height);
		return -1;
	}
	if (wk.prime[i] < 0) {
		struct drm_prime_handle ph = { wk.handle[i], DRM_CLOEXEC | DRM_RDWR, -1 };
		if (wk_io(DRM_IOCTL_PRIME_HANDLE_TO_FD, &ph) != 0)
			return wk_fail("PRIME_HANDLE_TO_FD");
		wk.prime[i] = ph.fd;
	}
	if (*modifier != 0)
		fprintf(stderr, "window: android_kms: buffer %u asked in layout %016llx, a dumb buffer is linear (0)\n",
			i, (unsigned long long)*modifier);
	*fd = wk.prime[i];
	*stride = wk.pitch;
	*offset = 0;
	*modifier = 0;
	*size = wk.size[i];
	return 0;
#else
	(void)i, (void)width, (void)height, (void)fourcc, (void)fd, (void)stride, (void)offset;
	(void)modifier, (void)size;
	fprintf(stderr, "window: android_fbdev has no scanout buffers (android_kms has)\n");
	return -1;
#endif
}

int CTIL_N(win_scanout_show)(uint32_t w, uint32_t i, int acquire_fence_fd)
{
	(void)w;
#ifdef CTIL_WINDOW_ANDROID_KMS
	{
		int release = -1;
		if (!wk.opened || i >= WK_BUFS || wk_commit(i, acquire_fence_fd, wk.c_out_fence ? &release : NULL) != 0)
			return -1;
		return release;
	}
#else
	(void)i;
	if (acquire_fence_fd >= 0)
		close(acquire_fence_fd);
	return -1;
#endif
}

/* a GPU host's own dma-bufs shown with no WSI are x11_raw's (DRI3 + Present): the display's buffers are the scanout buffers (win_scanout_get) */
int CTIL_N(win_dmabuf_import)(uint32_t w, uint32_t i, int fd, uint32_t width, uint32_t height, uint32_t stride,
			      uint32_t offset, uint32_t fourcc, uint64_t modifier)
{
	(void)w, (void)i, (void)fd, (void)width, (void)height, (void)stride, (void)offset, (void)fourcc, (void)modifier;
	fprintf(stderr, "window: the display's buffers are the scanout buffers (win_scanout_get)\n");
	return -1;
}

int CTIL_N(win_dmabuf_show)(uint32_t w, uint32_t i, int acquire_fence_fd)
{
	(void)w, (void)i;
	if (acquire_fence_fd >= 0)
		close(acquire_fence_fd);  /* the back end's to close, refused or not (window.h) */
	return -1;
}

int CTIL_N(win_dmabuf_idle)(uint32_t w, uint32_t i)
{
	(void)w, (void)i;
	return 1;
}
