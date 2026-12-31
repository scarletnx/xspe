/* ndkfake.h - what app.c and winand.c (android_ndk, API 21) use of the NDK, for the test on the building system
 * (app.c here answers it; app.cmake gives it before each source, the NDK's own header names being empty files).
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef NDKFAKE_H
#define NDKFAKE_H
#include <stddef.h>
#include <stdint.h>

/* jni.h */
typedef void *jobject, *jclass, *jstring;
typedef const char *jmethodID;
typedef int32_t jint;
typedef const struct JNINativeInterface *JNIEnv;
typedef const struct JNIInvokeInterface *JavaVM;
enum { JNI_OK = 0 };
struct JNIInvokeInterface {
	jint (*AttachCurrentThread)(JavaVM *, JNIEnv **, void *);
};
struct JNINativeInterface {
	jclass (*GetObjectClass)(JNIEnv *, jobject);
	jmethodID (*GetMethodID)(JNIEnv *, jclass, const char *, const char *);
	jobject (*CallObjectMethod)(JNIEnv *, jobject, jmethodID, ...);
	void (*CallVoidMethod)(JNIEnv *, jobject, jmethodID, ...);
	jstring (*NewStringUTF)(JNIEnv *, const char *);
	unsigned char (*ExceptionCheck)(JNIEnv *);
	void (*ExceptionClear)(JNIEnv *);
	const char *(*GetStringUTFChars)(JNIEnv *, jstring, unsigned char *);
	void (*ReleaseStringUTFChars)(JNIEnv *, jstring, const char *);
};

/* android/log.h, android/configuration.h, android/looper.h */
enum { ANDROID_LOG_INFO = 4, ANDROID_LOG_ERROR = 6 };
int __android_log_print(int prio, const char *tag, const char *fmt, ...) __attribute__((format(printf, 3, 4)));
typedef struct AConfiguration AConfiguration;
typedef struct AAssetManager AAssetManager;
enum { ACONFIGURATION_UI_MODE_NIGHT_YES = 2 };
AConfiguration *AConfiguration_new(void);
void AConfiguration_delete(AConfiguration *);
void AConfiguration_fromAssetManager(AConfiguration *, AAssetManager *);
int32_t AConfiguration_getSdkVersion(AConfiguration *);
int32_t AConfiguration_getUiModeNight(AConfiguration *);
typedef struct ALooper ALooper;
enum { ALOOPER_PREPARE_ALLOW_NON_CALLBACKS = 1, ALOOPER_POLL_CALLBACK = -2, ALOOPER_POLL_TIMEOUT = -3 };
ALooper *ALooper_prepare(int opts);
int ALooper_pollOnce(int ms, int *fd, int *events, void **data);

/* android/native_window.h */
typedef struct ANativeWindow ANativeWindow;
typedef struct ARect ARect;
typedef struct ANativeWindow_Buffer {
	int32_t width, height, stride, format;
	void *bits;
	uint32_t reserved[6];
} ANativeWindow_Buffer;
enum { WINDOW_FORMAT_RGBA_8888 = 1, WINDOW_FORMAT_RGBX_8888 = 2, WINDOW_FORMAT_RGB_565 = 4 };
void ANativeWindow_acquire(ANativeWindow *);
void ANativeWindow_release(ANativeWindow *);
int32_t ANativeWindow_getWidth(ANativeWindow *);
int32_t ANativeWindow_getHeight(ANativeWindow *);
int32_t ANativeWindow_setBuffersGeometry(ANativeWindow *, int32_t w, int32_t h, int32_t format);
int32_t ANativeWindow_lock(ANativeWindow *, ANativeWindow_Buffer *, ARect *);
int32_t ANativeWindow_unlockAndPost(ANativeWindow *);

/* android/native_activity.h */
typedef struct AInputQueue AInputQueue;
typedef struct ANativeActivity ANativeActivity;
typedef struct ANativeActivityCallbacks {
	void (*onResume)(ANativeActivity *);
	void (*onPause)(ANativeActivity *);
	void (*onDestroy)(ANativeActivity *);
	void (*onWindowFocusChanged)(ANativeActivity *, int focused);
	void (*onNativeWindowCreated)(ANativeActivity *, ANativeWindow *);
	void (*onNativeWindowDestroyed)(ANativeActivity *, ANativeWindow *);
	void (*onNativeWindowResized)(ANativeActivity *, ANativeWindow *);
	void (*onInputQueueCreated)(ANativeActivity *, AInputQueue *);
	void (*onInputQueueDestroyed)(ANativeActivity *, AInputQueue *);
} ANativeActivityCallbacks;
struct ANativeActivity {
	ANativeActivityCallbacks *callbacks;
	JavaVM *vm;
	JNIEnv *env;
	jobject clazz;
	const char *internalDataPath, *externalDataPath;
	AAssetManager *assetManager;
};
void ANativeActivity_onCreate(ANativeActivity *, void *saved, size_t n);
void ANativeActivity_finish(ANativeActivity *);
#endif
