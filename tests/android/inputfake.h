/* inputfake.h - android/input.h as far as ainput.c uses it, for the test on the building system (ainput.cmake); the
 * values are the test's own, the functions are answered by tests/android/ainput.c.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef INPUTFAKE_H
#define INPUTFAKE_H
#include <stddef.h>
#include <stdint.h>
typedef struct AInputEvent AInputEvent;
struct AInputQueue;
enum { AINPUT_EVENT_TYPE_KEY = 1, AINPUT_EVENT_TYPE_MOTION };
enum { AINPUT_SOURCE_KEYBOARD = 0x101, AINPUT_SOURCE_DPAD = 0x201, AINPUT_SOURCE_GAMEPAD = 0x401,
       AINPUT_SOURCE_TOUCHSCREEN = 0x1002, AINPUT_SOURCE_JOYSTICK = 0x1000010 };
enum { AKEY_EVENT_ACTION_DOWN, AKEY_EVENT_ACTION_UP, AKEY_EVENT_ACTION_MULTIPLE };
enum { AMOTION_EVENT_ACTION_DOWN, AMOTION_EVENT_ACTION_UP, AMOTION_EVENT_ACTION_MOVE, AMOTION_EVENT_ACTION_CANCEL,
       AMOTION_EVENT_ACTION_POINTER_UP = 6, AMOTION_EVENT_ACTION_MASK = 0xff,
       AMOTION_EVENT_ACTION_POINTER_INDEX_MASK = 0xff00, AMOTION_EVENT_ACTION_POINTER_INDEX_SHIFT = 8 };
enum { AMOTION_EVENT_AXIS_X, AMOTION_EVENT_AXIS_Y, AMOTION_EVENT_AXIS_Z, AMOTION_EVENT_AXIS_RZ, AMOTION_EVENT_AXIS_HAT_X,
       AMOTION_EVENT_AXIS_HAT_Y, AMOTION_EVENT_AXIS_LTRIGGER, AMOTION_EVENT_AXIS_RTRIGGER, AMOTION_EVENT_AXIS_BRAKE,
       AMOTION_EVENT_AXIS_GAS };
int32_t AInputQueue_hasEvents(struct AInputQueue *);
int32_t AInputQueue_getEvent(struct AInputQueue *, AInputEvent **);
int32_t AInputQueue_preDispatchEvent(struct AInputQueue *, AInputEvent *);
void AInputQueue_finishEvent(struct AInputQueue *, AInputEvent *, int handled);
int32_t AInputEvent_getType(const AInputEvent *);
int32_t AInputEvent_getSource(const AInputEvent *);
int32_t AInputEvent_getDeviceId(const AInputEvent *);
int32_t AKeyEvent_getKeyCode(const AInputEvent *);
int32_t AKeyEvent_getAction(const AInputEvent *);
int32_t AKeyEvent_getRepeatCount(const AInputEvent *);
int64_t AKeyEvent_getEventTime(const AInputEvent *);
int64_t AMotionEvent_getEventTime(const AInputEvent *);
int32_t AMotionEvent_getAction(const AInputEvent *);
size_t AMotionEvent_getPointerCount(const AInputEvent *);
float AMotionEvent_getX(const AInputEvent *, size_t);
float AMotionEvent_getY(const AInputEvent *, size_t);
float AMotionEvent_getAxisValue(const AInputEvent *, int32_t axis, size_t);
#endif
