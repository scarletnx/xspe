/* wlsync.h - the DRM timeline ABI of the raw Wayland host [DRMSYNCOBJ].
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Same binary records as src/isa/rdna/kmd.lisp. The fd operations here
 * always address a binary syncobj or an entire timeline (point zero).
 * sys/ioctl.h supplies the target's direction and size encoding.
 */
#ifndef CTIL_WLSYNC_H
#define CTIL_WLSYNC_H
#include <stdint.h>
#include <sys/ioctl.h>

/* A translation unit that wants <drm/drm.h> too (winlease.c, for kmsat.c) includes it first: what it declares is not
 * declared again. A record that only newer headers have is asked for by its own ioctl's macro */
#ifndef DRM_IOCTL_SYNCOBJ_CREATE
struct drm_get_cap { uint64_t capability, value; };
struct drm_syncobj_create { uint32_t handle, flags; };
struct drm_syncobj_destroy { uint32_t handle, reserved; };
struct drm_syncobj_handle {
	uint32_t handle, flags;
	int32_t fd;
	uint32_t reserved;
	uint64_t point;
};
struct drm_syncobj_timeline_array {
	uint64_t handles, points;
	uint32_t count_handles, flags;
};
struct drm_syncobj_transfer {
	uint32_t src_handle, dst_handle;
	uint64_t src_point, dst_point;
	uint32_t flags, reserved;
};

#define DRM_CAP_SYNCOBJ_TIMELINE 0x14
#define DRM_SYNCOBJ_CREATE_SIGNALED 1
#define DRM_SYNCOBJ_FD_TO_HANDLE_FLAGS_IMPORT_SYNC_FILE 1
#define DRM_IOCTL_GET_CAP _IOWR('d', 0x0c, struct drm_get_cap)
#define DRM_IOCTL_SYNCOBJ_CREATE _IOWR('d', 0xbf, struct drm_syncobj_create)
#define DRM_IOCTL_SYNCOBJ_DESTROY _IOWR('d', 0xc0, struct drm_syncobj_destroy)
#define DRM_IOCTL_SYNCOBJ_HANDLE_TO_FD _IOWR('d', 0xc1, struct drm_syncobj_handle)
#define DRM_IOCTL_SYNCOBJ_FD_TO_HANDLE _IOWR('d', 0xc2, struct drm_syncobj_handle)
#define DRM_IOCTL_SYNCOBJ_QUERY _IOWR('d', 0xcb, struct drm_syncobj_timeline_array)
#define DRM_IOCTL_SYNCOBJ_TRANSFER _IOWR('d', 0xcc, struct drm_syncobj_transfer)
#define DRM_IOCTL_SYNCOBJ_TIMELINE_SIGNAL _IOWR('d', 0xcd, struct drm_syncobj_timeline_array)
#endif
#ifndef DRM_IOCTL_SYNCOBJ_EVENTFD
struct drm_syncobj_eventfd {
	uint32_t handle, flags;
	uint64_t point;
	int32_t fd;
	uint32_t reserved;
};
#define DRM_IOCTL_SYNCOBJ_EVENTFD _IOWR('d', 0xcf, struct drm_syncobj_eventfd)
#endif
#endif
