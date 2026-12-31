/* ainput.c - the ainput back end (tools/ctil/resolute/android/ainput.c) against a queue of the test's own: Back as Esc in
 * a program with menus and as the system's key in a kit, and a tap whose press and release come in one pump.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include <stdio.h>
#include <string.h>

#include <android/input.h>
#include <android/keycodes.h>
#include <android/native_activity.h>
#include "app.h"
#include "hid.h"

struct AInputEvent {
	int type, source, action, code;
	float x, y;
	int handled;
};
struct AInputQueue {
	struct AInputEvent e[8];
	int at, n;
};
static struct AInputQueue queue;
struct ctil_android_app ctil_android_app;
jobject ctil_android_decor_view(JNIEnv *env) { (void)env; return NULL; }

int32_t AInputQueue_hasEvents(AInputQueue *q) { return q->at < q->n; }
int32_t AInputQueue_getEvent(AInputQueue *q, AInputEvent **e) { *e = &q->e[q->at++]; return 0; }
int32_t AInputQueue_preDispatchEvent(AInputQueue *q, AInputEvent *e) { (void)q, (void)e; return 0; }
void AInputQueue_finishEvent(AInputQueue *q, AInputEvent *e, int handled) { (void)q; e->handled = handled; }
int32_t AInputEvent_getType(const AInputEvent *e) { return e->type; }
int32_t AInputEvent_getSource(const AInputEvent *e) { return e->source; }
int32_t AInputEvent_getDeviceId(const AInputEvent *e) { (void)e; return 1; }
int32_t AKeyEvent_getKeyCode(const AInputEvent *e) { return e->code; }
int32_t AKeyEvent_getAction(const AInputEvent *e) { return e->action; }
int32_t AKeyEvent_getRepeatCount(const AInputEvent *e) { (void)e; return 0; }
int64_t AKeyEvent_getEventTime(const AInputEvent *e) { (void)e; return 1; }
int64_t AMotionEvent_getEventTime(const AInputEvent *e) { (void)e; return 1; }
int32_t AMotionEvent_getAction(const AInputEvent *e) { return e->action; }
size_t AMotionEvent_getPointerCount(const AInputEvent *e) { (void)e; return 1; }
float AMotionEvent_getX(const AInputEvent *e, size_t i) { (void)i; return e->x; }
float AMotionEvent_getY(const AInputEvent *e, size_t i) { (void)i; return e->y; }
float AMotionEvent_getAxisValue(const AInputEvent *e, int32_t axis, size_t i) { (void)e, (void)axis, (void)i; return 0; }
int32_t ANativeWindow_getWidth(ANativeWindow *w) { (void)w; return 1000; }
int32_t ANativeWindow_getHeight(ANativeWindow *w) { (void)w; return 2000; }

static int bad;
static void is(const char *what, long got, long want)
{
	if (got != want)
		bad = 1;
	printf("%s: %ld%s\n", what, got, got == want ? "" : ", WRONG");
}
static void give(int type, int source, int action, int code, float x, float y)
{
	queue.e[queue.n++] = (struct AInputEvent){ type, source, action, code, x, y, -1 };
}
static void key(int action, int code) { give(AINPUT_EVENT_TYPE_KEY, AINPUT_SOURCE_KEYBOARD, action, code, 0, 0); }
static void touch(int action, float x, float y) { give(AINPUT_EVENT_TYPE_MOTION, AINPUT_SOURCE_TOUCHSCREEN, action, 0, x, y); }
static void pump(void) { t_hidb_pump(); queue.at = queue.n = 0; }
static long pointer(void)
{
	uint32_t x = 0, y = 0;
	return t_hidb_pointer(0, &x, &y) == 1 ? (long)(x >> 8) << 8 | y >> 8 : -1;
}

int main(void)
{
	uint32_t ev = 0;
	int esc;
	atomic_store(&ctil_android_app.queue, &queue);
	atomic_store(&ctil_android_app.window, (ANativeWindow *)&queue);
#ifdef CTIL_AINPUT_BACK_LEAVES
	esc = 0;
#else
	esc = 1;
#endif
	key(AKEY_EVENT_ACTION_DOWN, AKEYCODE_BACK), key(AKEY_EVENT_ACTION_UP, AKEYCODE_BACK);
	key(AKEY_EVENT_ACTION_DOWN, AKEYCODE_VOLUME_UP), key(AKEY_EVENT_ACTION_DOWN, AKEYCODE_ENTER);
	pump();
	is("back is taken from the system", queue.e[0].handled, esc);
	is("volume is taken from the system", queue.e[2].handled, 0);
	is("enter is taken from the system", queue.e[3].handled, 1);
	if (esc) {
		is("the first key's event is there", t_hidb_key_event(&ev), 0);
		is("back pressed, a key's usage and 1 << 16", (long)ev, 0x10029);
		is("the second key's event is there", t_hidb_key_event(&ev), 0);
		is("back released", (long)ev, 0x29);
	}
	is("the last key's event is there", t_hidb_key_event(&ev), 0);
	is("enter pressed", (long)ev, 0x10028);

	touch(AMOTION_EVENT_ACTION_DOWN, 500, 500), touch(AMOTION_EVENT_ACTION_UP, 500, 500);
	pump();
	pump();
	is("a tap within one pump is down until it was read", pointer(), 0x8040);
	pump();
	is("and up after that", pointer(), -1);
	touch(AMOTION_EVENT_ACTION_DOWN, 500, 1000);
	pump();
	is("a press", pointer(), 0x8080);
	touch(AMOTION_EVENT_ACTION_MOVE, 250, 1000);
	pump();
	is("moved", pointer(), 0x4080);
	touch(AMOTION_EVENT_ACTION_UP, 250, 1000);
	pump();
	is("a press that was read is up at its release", pointer(), -1);
	touch(AMOTION_EVENT_ACTION_DOWN, 500, 500), touch(AMOTION_EVENT_ACTION_CANCEL, 500, 500);
	pump();
	is("a press that the system took back is none", pointer(), -1);
	return bad;
}
