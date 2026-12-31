/* app.h - the android resolute's app (app.c): the activity's objects as the back ends read them, in place.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * An app build (XSPE_ANDROID_ROOTED=OFF) is a NativeActivity's library [NDK-NA]: the activity's callbacks run on its
 * main (UI) thread and store here; the kit runs on a thread of its own (its main), whose pump (the window back end's,
 * the input back end's) reads here without a wait. Each store bumps SERIAL (release), so a pump that finds SERIAL as it
 * left it reads nothing else.
 *
 * The one handshake that blocks: the activity's window is destroyed (onNativeWindowDestroyed) only when the kit no
 * longer draws to it. The UI thread clears WINDOW and waits on WINDOW_DONE until the window back end's pump has let
 * the window go (android_app_window_released), a second at most (docs/android.md, "Blocking points").
 */
#ifndef XSPE_ANDROID_APP_H
#define XSPE_ANDROID_APP_H

#include <jni.h>
#include <stdatomic.h>
#include <stdint.h>

struct ANativeActivity;
struct ANativeWindow;
struct AInputQueue;

struct ctil_android_app {
	struct ANativeActivity *activity;       /* set before the kit's thread starts; never changes */
	struct ANativeWindow *_Atomic window;   /* the activity's surface, NULL while it has none */
	struct AInputQueue *_Atomic queue;      /* the activity's input queue, NULL while it has none */
	_Atomic uint32_t focused, resumed, destroyed;
	_Atomic uint32_t window_user;           /* a window back end draws to WINDOW: its release is waited for */
	_Atomic uint32_t window_done;           /* the futex word of the window's release */
	_Atomic uint32_t serial;                /* bumped after each store above */
	_Atomic uint32_t pic_rect[4];           /* the picture's x, y, width, height in the window's pixels, as the
	                                           window back end shows it (its aspect kept); width 0: the window */
	int api;                                /* the device's API level (AConfiguration's SDK version) */
};
extern struct ctil_android_app ctil_android_app;

/* the window back end's pump has stopped using the window it had: the UI thread's wait ends */
void ctil_android_app_window_released(void);

/* the activity's window's outermost view, by the ENV of the calling thread, or NULL (an exception may wait) */
jobject ctil_android_decor_view(JNIEnv *env);

#endif
