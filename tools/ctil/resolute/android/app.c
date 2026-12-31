/* app.c - the android resolute's app (XSPE_ANDROID_ROOTED=OFF): the kit as a NativeActivity's library [NDK-NA]
 * (docs/android.md, "App").
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * ANativeActivity_onCreate keeps the activity, sets its callbacks and starts the kit's main on a thread of its own,
 * with the arguments of the intent's string extra "args" (split at spaces; adb shell am start -n
 * <package>/android.app.NativeActivity --es args '--headless ...'), or none. No android_native_app_glue: its pipe and
 * looper hop are a copy and a wake-up between each callback and the kit; here a callback is a store into app.h's
 * struct, and the kit's pump loads it.
 *
 * What blocks, and on what (docs/android.md, "Blocking points"): onNativeWindowDestroyed waits for the window back
 * end to let the window go (a futex, a second at most); onDestroy waits for nothing, the kit's thread is told. The
 * process ends once both the activity and the kit's main have ended, whichever is second (app_over): the system keeps
 * an app's process for its next start, and a kit's main runs once in a process (its globals, and DESTROYED here).
 *
 * Built only in an app build (cmake/kit.cmake); links libandroid and liblog.
 */
#define _GNU_SOURCE
#include "app.h"
#include "state.h"

#include <android/configuration.h>
#include <android/log.h>
#include <android/native_activity.h>
#ifdef CTIL_ANDROID_MENU_APP
#include <android/asset_manager.h>
#include <limits.h>
#include <sys/stat.h>
#endif
#include <errno.h>
#include <jni.h>
#include <linux/futex.h>
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/syscall.h>
#include <time.h>
#include <unistd.h>

struct ctil_android_app ctil_android_app;

int main(int argc, char **argv);
void ctil_unix_set_ui_prefs(uint32_t v);

static char *app_args;
static char *app_argv[64];

static void app_bump(void)
{
	atomic_fetch_add_explicit(&ctil_android_app.serial, 1, memory_order_release);
}

void ctil_android_app_window_released(void)
{
	atomic_store_explicit(&ctil_android_app.window_done, 1, memory_order_release);
	syscall(__NR_futex, &ctil_android_app.window_done, FUTEX_WAKE_PRIVATE, 1, NULL, NULL, 0);
}

static void on_window_created(ANativeActivity *a, ANativeWindow *w)
{
	(void)a;
	atomic_store_explicit(&ctil_android_app.window, w, memory_order_release);
	app_bump();
}

static void on_window_destroyed(ANativeActivity *a, ANativeWindow *w)
{
	struct timespec limit = { 1, 0 };
	(void)a, (void)w;
	atomic_store_explicit(&ctil_android_app.window_done, 0, memory_order_relaxed);
	atomic_store_explicit(&ctil_android_app.window, NULL, memory_order_release);
	app_bump();
	/* the surface goes when this returns: the kit's last frame on it must be done (one futex wait) */
	if (atomic_load(&ctil_android_app.window_user) && !atomic_load(&ctil_android_app.window_done))
		syscall(__NR_futex, &ctil_android_app.window_done, FUTEX_WAIT_PRIVATE, 0, &limit, NULL, 0);
}

/* the phone was turned (the manifest's configChanges keep the activity), or another app took a part of the display: the
   pump reads the window's new size */
static void on_window_resized(ANativeActivity *a, ANativeWindow *w)
{
	(void)a, (void)w;
	app_bump();
}

static void on_queue_created(ANativeActivity *a, AInputQueue *q)
{
	(void)a;
	atomic_store_explicit(&ctil_android_app.queue, q, memory_order_release);
	app_bump();
}

static void on_queue_destroyed(ANativeActivity *a, AInputQueue *q)
{
	(void)a, (void)q;
	atomic_store_explicit(&ctil_android_app.queue, NULL, memory_order_release);
	app_bump();
}

jobject ctil_android_decor_view(JNIEnv *env)
{
	jobject o = ctil_android_app.activity->clazz;
	jmethodID m = (*env)->GetMethodID(env, (*env)->GetObjectClass(env, o), "getWindow", "()Landroid/view/Window;");
	o = m ? (*env)->CallObjectMethod(env, o, m) : NULL;
	m = o ? (*env)->GetMethodID(env, (*env)->GetObjectClass(env, o), "getDecorView", "()Landroid/view/View;") : NULL;
	return m ? (*env)->CallObjectMethod(env, o, m) : NULL;
}

/* the window has the whole display, so the system's bars would lie on the picture: they are hidden, and a swipe from the
   edge shows them for a moment. View.setSystemUiVisibility is the one call from API 19 to today's; the system forgets it
   when the window loses its focus. On the UI thread */
static void app_hide_bars(JNIEnv *env)
{
	enum { HIDE_NAVIGATION = 2, FULLSCREEN = 4, LAYOUT_STABLE = 0x100, LAYOUT_HIDE_NAVIGATION = 0x200,
	       LAYOUT_FULLSCREEN = 0x400, IMMERSIVE_STICKY = 0x1000 };
	jobject v = ctil_android_decor_view(env);
	jmethodID m = v ? (*env)->GetMethodID(env, (*env)->GetObjectClass(env, v), "setSystemUiVisibility", "(I)V") : NULL;
	if (m)
		(*env)->CallVoidMethod(env, v, m, (jint)(HIDE_NAVIGATION | FULLSCREEN | LAYOUT_STABLE | LAYOUT_HIDE_NAVIGATION |
							 LAYOUT_FULLSCREEN | IMMERSIVE_STICKY));
	if (!m || (*env)->ExceptionCheck(env)) {
		(*env)->ExceptionClear(env);
		__android_log_print(ANDROID_LOG_ERROR, "xspe", "the system's bars stay on the picture: no setSystemUiVisibility");
	}
}

static void on_focus(ANativeActivity *a, int focused)
{
	if (focused)
		app_hide_bars(a->env);
	atomic_store(&ctil_android_app.focused, focused != 0);
	app_bump();
}

static void on_resume(ANativeActivity *a)
{
	(void)a;
	atomic_store(&ctil_android_app.resumed, 1);
	app_bump();
}

static void on_pause(ANativeActivity *a)
{
	(void)a;
	atomic_store(&ctil_android_app.resumed, 0);
	app_bump();
}

/* the activity's end and the main's end each call it after their own store; the second one ends the process */
static atomic_int app_ended;   /* 1 + the main's status, once it returned */

static void app_over(void)
{
	int e = atomic_load(&app_ended);
	if (e && atomic_load(&ctil_android_app.destroyed))
		_exit(e - 1);
}

static void on_destroy(ANativeActivity *a)
{
	(void)a;
	atomic_store(&ctil_android_app.destroyed, 1);
	app_bump();
	app_over();
}

/* the intent's string extra "args", through JNI on the UI thread: getIntent().getStringExtra("args") */
static void app_read_args(ANativeActivity *a)
{
	JNIEnv *env = a->env;
	jclass act = (*env)->GetObjectClass(env, a->clazz);
	jmethodID get_intent = (*env)->GetMethodID(env, act, "getIntent", "()Landroid/content/Intent;");
	jobject intent = get_intent ? (*env)->CallObjectMethod(env, a->clazz, get_intent) : NULL;
	jclass ic = intent ? (*env)->GetObjectClass(env, intent) : NULL;
	jmethodID get_extra = ic ? (*env)->GetMethodID(env, ic, "getStringExtra", "(Ljava/lang/String;)Ljava/lang/String;") : NULL;
	jstring key = (*env)->NewStringUTF(env, "args");
	jstring v = get_extra ? (jstring)(*env)->CallObjectMethod(env, intent, get_extra, key) : NULL;
	if ((*env)->ExceptionCheck(env))
		(*env)->ExceptionClear(env);
	if (v) {
		const char *s = (*env)->GetStringUTFChars(env, v, NULL);
		app_args = s ? strdup(s) : NULL;
		if (s)
			(*env)->ReleaseStringUTFChars(env, v, s);
	}
}

#ifdef CTIL_ANDROID_MENU_APP
/* xcc's C library, and what xcc was made from (xcc.srcid, xcc.commit): the APK's assets/xcc/libc (apkxcc.sh, the names
   in assets/xcc/libc.txt), copied at each start (some 200 KB, so an update's files replace the last) to DATA/xcc/libc,
   which the app's builds give xcc as --xcc-libc: xcc reads the library from a folder, and an app's assets are no
   files. An APK without xcc has no libc.txt */
static const char *app_unpack_xcc_libc(AAssetManager *mgr, const char *data)
{
	static char dir[PATH_MAX];
	char path[PATH_MAX], asset[PATH_MAX], *list, *save = NULL, *name;
	AAsset *la;
	off_t ln;
	if (!mgr || !data || !data[0])
		return NULL;
	la = AAssetManager_open(mgr, "xcc/libc.txt", AASSET_MODE_BUFFER);
	if (!la)
		return NULL;
	ln = AAsset_getLength(la);
	if (ln <= 0 || ln > 1024 * 1024) {
		AAsset_close(la);
		return NULL;
	}
	list = malloc((size_t)ln + 1);
	if (!list) {
		AAsset_close(la);
		return NULL;
	}
	if (AAsset_read(la, list, (size_t)ln) != ln) {
		free(list);
		AAsset_close(la);
		return NULL;
	}
	list[ln] = 0;
	AAsset_close(la);
	if (snprintf(dir, sizeof dir, "%s/xcc", data) >= (int)sizeof dir) {
		free(list);
		return NULL;
	}
	mkdir(dir, 0700);
	if (snprintf(dir, sizeof dir, "%s/xcc/libc", data) >= (int)sizeof dir) {
		free(list);
		return NULL;
	}
	mkdir(dir, 0700);
	for (name = strtok_r(list, "\r\n", &save); name; name = strtok_r(NULL, "\r\n", &save)) {
		AAsset *fa;
		off_t fn;
		void *buf;
		FILE *f;
		if (!name[0] || strchr(name, '/') || strstr(name, ".."))
			continue;
		if (snprintf(asset, sizeof asset, "xcc/libc/%s", name) >= (int)sizeof asset)
			continue;
		fa = AAssetManager_open(mgr, asset, AASSET_MODE_BUFFER);
		if (!fa) {
			__android_log_print(ANDROID_LOG_ERROR, "xspe", "the APK's %s does not open", asset);
			continue;
		}
		fn = AAsset_getLength(fa);
		if (fn < 0 || fn > 16 * 1024 * 1024) {
			AAsset_close(fa);
			continue;
		}
		buf = fn > 0 ? malloc((size_t)fn) : NULL;
		if ((fn > 0 && !buf) || (fn > 0 && AAsset_read(fa, buf, (size_t)fn) != fn)) {
			__android_log_print(ANDROID_LOG_ERROR, "xspe", "the APK's %s does not read", asset);
			free(buf);
			AAsset_close(fa);
			continue;
		}
		AAsset_close(fa);
		if (snprintf(path, sizeof path, "%s/%s", dir, name) >= (int)sizeof path) {
			free(buf);
			continue;
		}
		f = fopen(path, "wb");
		if (!f || (fn > 0 && fwrite(buf, 1, (size_t)fn, f) != (size_t)fn))
			__android_log_print(ANDROID_LOG_ERROR, "xspe", "xcc's library file %s does not write", path);
		if (f)
			fclose(f);
		free(buf);
	}
	free(list);
	return dir;
}

/* app-scoped external storage (/sdcard/Android/data/<pkg>/files/games): needs no permission and is visible over
   USB/ADB/file managers. Create it on start and, the first time it is created, seed games.0 in xmb.cfg unless
   --games was passed or the user already configured a games folder. */
static void app_seed_games_dir(const char *ext, const char *cfg, int have_games)
{
	char gdir[PATH_MAX], xdir[PATH_MAX], cpath[PATH_MAX];
	struct stat st;
	int existed;
	FILE *rf, *wf;
	if (!ext || !ext[0] || !cfg || !cfg[0])
		return;
	if (snprintf(gdir, sizeof gdir, "%s/games", ext) >= (int)sizeof gdir)
		return;
	existed = stat(gdir, &st) == 0 && S_ISDIR(st.st_mode);
	mkdir(ext, 0755);
	mkdir(gdir, 0755);
	if (existed || have_games)
		return;
	if (snprintf(xdir, sizeof xdir, "%s/xspe", cfg) >= (int)sizeof xdir)
		return;
	mkdir(xdir, 0700);
	if (snprintf(cpath, sizeof cpath, "%s/xmb.cfg", xdir) >= (int)sizeof cpath)
		return;
	rf = fopen(cpath, "r");
	if (rf) {
		char line[1024];
		int has_games = 0;
		while (fgets(line, sizeof line, rf))
			if (!strncmp(line, "games=", 6) || !strncmp(line, "games.0=", 8)) {
				has_games = 1;
				break;
			}
		fclose(rf);
		if (has_games)
			return;
	}
	wf = fopen(cpath, "a");
	if (wf) {
		fprintf(wf, "games.0=%s\n", gdir);
		fclose(wf);
	}
}

static void app_menu_setup(ANativeActivity *a, int *argc, char **argv, int cap)
{
	static char src_dir[PATH_MAX];
	char cfg[PATH_MAX];
	const char *data = a ? a->internalDataPath : NULL;
	const char *h, *libc;
	int i, have_src = 0, have_libc = 0, have_games = 0, add = 0;
	if (!data || !data[0])
		return;
	for (i = 1; i < *argc; i++) {
		if (!strcmp(argv[i], "--src"))
			have_src = 1;
		else if (!strcmp(argv[i], "--xcc-libc"))
			have_libc = 1;
		else if (!strcmp(argv[i], "--games"))
			have_games = 1;
	}
	h = getenv("HOME");
	if (!h || !h[0] || !strcmp(h, "/"))
		setenv("HOME", data, 1);
	if (snprintf(cfg, sizeof cfg, "%s/config", data) >= (int)sizeof cfg)
		return;
	mkdir(cfg, 0700);
	if (!getenv("XDG_CONFIG_HOME"))
		setenv("XDG_CONFIG_HOME", cfg, 1);
	libc = app_unpack_xcc_libc(a->assetManager, data);
	app_seed_games_dir(a->externalDataPath, cfg, have_games);
	if (!have_src) {
		if (snprintf(src_dir, sizeof src_dir, "%s/src", data) < (int)sizeof src_dir)
			add += 2;
		else
			have_src = 1;
	}
	if (libc && !have_libc)
		add += 2;
	if (add > 0 && *argc + add < cap) {
		for (i = *argc; i >= 1; i--)
			argv[i + add] = argv[i];
		i = 1;
		if (!have_src) {
			argv[i++] = "--src";
			argv[i++] = src_dir;
		}
		if (libc && !have_libc) {
			argv[i++] = "--xcc-libc";
			argv[i++] = (char *)libc;
		}
		*argc += add;
	}
}
#endif

static void *app_main(void *u)
{
	int argc = 0;
	char *p, *save = NULL, dir[480], log[512];
	(void)u;
#ifdef CTIL_ANDROID_MENU_APP
	app_argv[argc++] = "xspe";
#else
	app_argv[argc++] = "kit";
#endif
	for (p = app_args ? strtok_r(app_args, " ", &save) : NULL; p && argc < 63; p = strtok_r(NULL, " ", &save))
		app_argv[argc++] = p;
	app_argv[argc] = NULL;
	/* the kit's stdout and stderr (an app's go nowhere): kit.log in the log's folder, the external files, which adb
	   pull reads (state.c); then the kit's relative paths and temporary files into the app's folders */
	state_set_android(ctil_android_app.activity->internalDataPath, ctil_android_app.activity->externalDataPath);
	if (state_base(ST_LOG, dir, sizeof dir) == 0) {
		snprintf(log, sizeof log, "%s/kit.log", dir);
		if (freopen(log, "w", stderr)) {
			setvbuf(stderr, NULL, _IOLBF, 0);
			dup2(fileno(stderr), 1);
			__android_log_print(ANDROID_LOG_INFO, "xspe", "the kit's log: %s", log);
		} else
			__android_log_print(ANDROID_LOG_ERROR, "xspe", "the kit's log %s cannot be written: %s", log,
				strerror(errno));
	} else
		__android_log_print(ANDROID_LOG_ERROR, "xspe", "no folder for the kit's log: %s", strerror(errno));
	if (state_enter_android() != 0)
		__android_log_print(ANDROID_LOG_ERROR, "xspe", "the app's folders are not all in use: the kit's log says which");
#ifdef CTIL_ANDROID_MENU_APP
	app_menu_setup(ctil_android_app.activity, &argc, app_argv, 64);
#endif
	__android_log_print(ANDROID_LOG_INFO, "xspe", "the kit starts with %d arguments", argc - 1);
	argc = main(argc, app_argv);
	__android_log_print(ANDROID_LOG_INFO, "xspe", "the kit ended: %d", argc);
	fflush(NULL);   /* app_over's _exit writes nothing out */
	atomic_store(&app_ended, 1 + (argc & 0xFF));
	app_over();
	ANativeActivity_finish(ctil_android_app.activity);
	return NULL;
}

__attribute__((visibility("default"))) void ANativeActivity_onCreate(ANativeActivity *a, void *saved, size_t n)
{
	pthread_t t;
	AConfiguration *c = AConfiguration_new();
	(void)saved, (void)n;
	ctil_android_app.activity = a;
	AConfiguration_fromAssetManager(c, a->assetManager);
	ctil_android_app.api = AConfiguration_getSdkVersion(c);
	ctil_unix_set_ui_prefs(AConfiguration_getUiModeNight(c) == ACONFIGURATION_UI_MODE_NIGHT_YES ? 1u : 0u);
	AConfiguration_delete(c);
	a->callbacks->onNativeWindowCreated = on_window_created;
	a->callbacks->onNativeWindowDestroyed = on_window_destroyed;
	a->callbacks->onNativeWindowResized = on_window_resized;
	a->callbacks->onInputQueueCreated = on_queue_created;
	a->callbacks->onInputQueueDestroyed = on_queue_destroyed;
	a->callbacks->onWindowFocusChanged = on_focus;
	a->callbacks->onResume = on_resume;
	a->callbacks->onPause = on_pause;
	a->callbacks->onDestroy = on_destroy;
	app_read_args(a);
	if (pthread_create(&t, NULL, app_main, NULL) == 0)
		pthread_detach(t);
	else
		__android_log_print(ANDROID_LOG_ERROR, "xspe", "the kit's thread was not made");
}
