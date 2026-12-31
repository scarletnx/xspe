# SPDX-License-Identifier: GPL-3.0-or-later
# Verifies the zero-SDL native Android Lisp menu release row (android) in tools/gui/src/release.cmake,
# tools/dist/dist.sh's Android NativeActivity APK manifest/file list, and CTIL_ANDROID_MENU_APP bootstrap in app.c:
#   1. Emits C and .rsp files via xspe_xmb_release_android
#   2. Checks menu.rsp names winand.c, app.c, state.c, ainput.c, Android defines/libs, and zero SDL3/FreeType/BACK_LEAVES
#   3. Checks commit.lisp declares android system and program-windows = 0 (shared menuscr)
#   4. Checks builder.rsp embeds the tools/gui git SHA, -ldl, and zero SDL3/FreeType
#   5. Checks tools/dist/dist.sh Android manifest and file list (NativeActivity, hasCode=false, rotation, fullscreen,
#      12 configChanges, Back key, MANAGE_EXTERNAL_STORAGE, xcc.srcid/xcc.commit, throw-away key name, zero SDL3/DEX)
#   6. On Linux hosts (LINUX=1), compiles and runs tools/ctil/resolute/android/app.c with -DCTIL_ANDROID_MENU_APP against host NDK fakes
# cmake -DSRC=... -DBIN=... -DCC=... -DOUT=... -DLINUX=0|1 -P android_release.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})

execute_process(COMMAND ${CMAKE_COMMAND} --build ${BIN} --target xspe_xmb_release_android
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xspe_xmb_release_android failed (${rc}):\n${out}${err}")
endif()

file(READ ${BIN}/xmb-android/menu.rsp menu_rsp)
foreach(need "winand\\.c" "android/app\\.c" "android/state\\.c" "android/ainput\\.c"
        "-DCTIL_ANDROID" "-DCTIL_ANDROID_MENU_APP" "-DCTIL_WINDOW_ANDROID" "-DCTIL_WINDOW_ANDROID_NDK"
        "-DCTIL_INPUT_AINPUT" "-DCTIL_INPUT_EXTERN" "-shared" "-Wl,-soname,libxspe_xmb_lisp\\.so"
        "-landroid" "-llog" "-ldl")
    if(NOT menu_rsp MATCHES "${need}")
        message(FATAL_ERROR "xmb-android/menu.rsp missing ${need}:\n${menu_rsp}")
    endif()
endforeach()
if(menu_rsp MATCHES "SDL3|freetype|CTIL_AINPUT_BACK_LEAVES")
    message(FATAL_ERROR "xmb-android/menu.rsp must not reference SDL3, FreeType, or CTIL_AINPUT_BACK_LEAVES:\n${menu_rsp}")
endif()

file(READ ${BIN}/xmb-android/commit.lisp commit_lisp)
if(NOT commit_lisp MATCHES "\\(defmacro program-system \\(\\) \"android\"\\)"
   OR NOT commit_lisp MATCHES "\\(defmacro program-windows \\(\\) 0\\)")
    message(FATAL_ERROR "xmb-android/commit.lisp missing android system or windows=0:\n${commit_lisp}")
endif()

file(READ ${BIN}/xmb-android/builder.rsp builder_rsp)
if(builder_rsp MATCHES "SDL3|freetype")
    message(FATAL_ERROR "xmb-android/builder.rsp must not reference SDL3 or FreeType:\n${builder_rsp}")
endif()
if(NOT builder_rsp MATCHES "-ldl")
    message(FATAL_ERROR "xmb-android/builder.rsp missing -ldl:\n${builder_rsp}")
endif()
find_program(GIT_BIN git)
if(GIT_BIN)
    execute_process(COMMAND ${GIT_BIN} -C ${SRC} log -1 --format=%h -- tools/gui
        OUTPUT_VARIABLE gui_sha OUTPUT_STRIP_TRAILING_WHITESPACE ERROR_QUIET RESULT_VARIABLE gui_sha_rc)
    if(gui_sha_rc EQUAL 0 AND gui_sha MATCHES "^[0-9a-f]+$")
        if(NOT builder_rsp MATCHES "-DGUI_VERSION=\\\\\"(r[0-9]+-)?${gui_sha}\\\\\"")
            message(FATAL_ERROR "xmb-android/builder.rsp did not embed tools/gui git SHA ${gui_sha}:\n${builder_rsp}")
        endif()
    endif()
endif()

# Verify tools/dist/dist.sh Android NativeActivity APK manifest and file list.
file(READ ${SRC}/tools/dist/dist.sh dist_sh)
foreach(need "XSPE_XMB_RELEASE=android" "libxspe_xmb_lisp\\.so" "libxspe_cli\\.so"
        "apkxcc\\.sh.*xcc\\.srcid.*xcc\\.commit"
        "android:hasCode=\"false\""
        "android:name=\"android\\.app\\.NativeActivity\""
        "android:name=\"android\\.app\\.lib_name\" android:value=\"xspe_xmb_lisp\""
        "android:screenOrientation=\"unspecified\""
        "android:theme=\"@android:style/Theme\\.NoTitleBar\\.Fullscreen\""
        "android:enableOnBackInvokedCallback=\"false\""
        "android:name=\"android\\.permission\\.MANAGE_EXTERNAL_STORAGE\""
        "layoutDirection\\|locale\\|orientation\\|uiMode\\|screenLayout\\|screenSize\\|smallestScreenSize\\|keyboard\\|keyboardHidden\\|navigation\\|density\\|fontScale"
        "apk_name=xspe-new-key\\.apk")
    if(NOT dist_sh MATCHES "${need}")
        message(FATAL_ERROR "tools/dist/dist.sh missing Android Lisp APK requirement: ${need}")
    endif()
endforeach()
if(dist_sh MATCHES "SDLActivity|libSDL3\\.so|classes\\.dex")
    message(FATAL_ERROR "tools/dist/dist.sh still references SDLActivity, libSDL3.so, or classes.dex")
endif()

# On Linux hosts, compile and run app.c with -DCTIL_ANDROID_MENU_APP against host NDK fakes (app.c uses <linux/futex.h>).
if(LINUX)
foreach(h asset_manager configuration log looper native_activity native_window)
    file(WRITE ${OUT}/ndk/android/${h}.h "")
endforeach()
file(WRITE ${OUT}/ndk/jni.h "")
file(WRITE ${OUT}/assetfake.h [=[
#ifndef XSPE_TEST_ASSETFAKE_H
#define XSPE_TEST_ASSETFAKE_H
#include <stddef.h>
#include <sys/types.h>
enum { AASSET_MODE_BUFFER = 3 };
typedef struct AAsset AAsset;
AAsset *AAssetManager_open(AAssetManager *mgr, const char *filename, int mode);
off_t AAsset_getLength(AAsset *asset);
int AAsset_read(AAsset *asset, void *buf, size_t count);
void AAsset_close(AAsset *asset);
#endif
]=])
file(WRITE ${OUT}/menu_boot_test.c [=[
#define _GNU_SOURCE
#include "app.h"
#include "state.h"
#include <pthread.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

static char *captured[64];
static int captured_n;
static char fake_intent_arg[] = "--touch-overlay";
static int finished_flag;

struct AAsset { const char *data; size_t len, pos; };
static const char fake_list[] = "stub.c\nxcc.srcid\n../escape\n";
static const char fake_stub[] = "/* stub */\n";
static const char fake_srcid[] = "abc123\n";

AAsset *AAssetManager_open(AAssetManager *mgr, const char *filename, int mode)
{
	struct AAsset *a;
	const char *d = NULL;
	(void)mgr, (void)mode;
	if (!strcmp(filename, "xcc/libc.txt")) d = fake_list;
	else if (!strcmp(filename, "xcc/libc/stub.c")) d = fake_stub;
	else if (!strcmp(filename, "xcc/libc/xcc.srcid")) d = fake_srcid;
	else return NULL;
	a = calloc(1, sizeof *a);
	a->data = d;
	a->len = strlen(d);
	return a;
}
off_t AAsset_getLength(AAsset *a) { return (off_t)a->len; }
int AAsset_read(AAsset *a, void *buf, size_t count)
{
	size_t rem = a->len - a->pos;
	if (count > rem) count = rem;
	memcpy(buf, a->data + a->pos, count);
	a->pos += count;
	return (int)count;
}
void AAsset_close(AAsset *a) { free(a); }

static jclass j_class(JNIEnv *e, jobject o) { (void)e; return o; }
static jmethodID j_method(JNIEnv *e, jclass c, const char *n, const char *s) { (void)e, (void)c, (void)s; return n; }
static jobject j_object(JNIEnv *e, jobject o, jmethodID m, ...)
{
	(void)e, (void)o;
	if (!strcmp(m, "getIntent")) return (jobject)1;
	if (!strcmp(m, "getStringExtra")) return fake_intent_arg;
	return NULL;
}
static void j_void(JNIEnv *e, jobject o, jmethodID m, ...) { (void)e, (void)o, (void)m; }
static void j_clear(JNIEnv *e) { (void)e; }
static jstring j_string(JNIEnv *e, const char *s) { (void)e; return (jstring)s; }
static const char *j_utf(JNIEnv *e, jstring s, unsigned char *c) { (void)e, (void)c; return (const char *)s; }
static void j_rel(JNIEnv *e, jstring s, const char *p) { (void)e, (void)s, (void)p; }
static unsigned char j_check(JNIEnv *e) { (void)e; return 0; }
static const struct JNINativeInterface jni = {
	.GetObjectClass = j_class, .GetMethodID = j_method, .CallObjectMethod = j_object, .CallVoidMethod = j_void,
	.NewStringUTF = j_string, .GetStringUTFChars = j_utf, .ReleaseStringUTFChars = j_rel,
	.ExceptionCheck = j_check, .ExceptionClear = j_clear
};

int __android_log_print(int p, const char *t, const char *fmt, ...) { (void)p, (void)t, (void)fmt; return 0; }
AConfiguration *AConfiguration_new(void) { return (AConfiguration *)1; }
void AConfiguration_fromAssetManager(AConfiguration *c, AAssetManager *m) { (void)c, (void)m; }
int32_t AConfiguration_getSdkVersion(AConfiguration *c) { (void)c; return 34; }
int32_t AConfiguration_getUiModeNight(AConfiguration *c) { (void)c; return 0; }
void AConfiguration_delete(AConfiguration *c) { (void)c; }
void ctil_unix_set_ui_prefs(uint32_t v) { (void)v; }
void ANativeActivity_finish(ANativeActivity *a) { (void)a; __atomic_store_n(&finished_flag, 1, __ATOMIC_RELEASE); }

int kit_main(int argc, char **argv)
{
	int i;
	captured_n = argc;
	for (i = 0; i < argc && i < 64; i++)
		captured[i] = strdup(argv[i]);
	return 0;
}

int main(int argc, char **argv)
{
	char idir[512], edir[512], check[1024], line[1024];
	const struct JNINativeInterface *env = &jni;
	ANativeActivityCallbacks cb = {0};
	ANativeActivity act = {0};
	struct stat st;
	FILE *f;
	int i;
	if (argc < 2) return 2;
	snprintf(idir, sizeof idir, "%s/int/files", argv[1]);
	snprintf(edir, sizeof edir, "%s/ext/files", argv[1]);
	snprintf(check, sizeof check, "%s/int", argv[1]); mkdir(check, 0700);
	snprintf(check, sizeof check, "%s/ext", argv[1]); mkdir(check, 0700);
	mkdir(idir, 0700);
	mkdir(edir, 0755);
	unsetenv("HOME");
	unsetenv("XDG_CONFIG_HOME");
	unsetenv("TMPDIR");
	act.callbacks = &cb;
	act.env = &env;
	act.clazz = &act;
	act.assetManager = (AAssetManager *)1;
	act.internalDataPath = idir;
	act.externalDataPath = edir;
	ANativeActivity_onCreate(&act, NULL, 0);
	for (i = 0; i < 5000 && !__atomic_load_n(&finished_flag, __ATOMIC_ACQUIRE); i++)
		usleep(1000);
	if (!__atomic_load_n(&finished_flag, __ATOMIC_ACQUIRE)) return 10;
	if (captured_n != 6) return 11;
	if (strcmp(captured[0], "xspe") || strcmp(captured[1], "--src") || strcmp(captured[3], "--xcc-libc")
	    || strcmp(captured[5], "--touch-overlay"))
		return 12;
	snprintf(check, sizeof check, "%s/xcc/libc/stub.c", idir);
	if (stat(check, &st) != 0) return 13;
	snprintf(check, sizeof check, "%s/xcc/libc/xcc.srcid", idir);
	if (stat(check, &st) != 0) return 14;
	snprintf(check, sizeof check, "%s/xcc/escape", idir);
	if (stat(check, &st) == 0) return 15;
	snprintf(check, sizeof check, "%s/config/xspe/xmb.cfg", idir);
	f = fopen(check, "r");
	if (!f || !fgets(line, sizeof line, f) || strncmp(line, "games.0=", 8) != 0) return 16;
	fclose(f);
	return 0;
}
]=])

set(rt ${SRC}/tools/ctil/resolute)
set(t ${SRC}/tests/android)
execute_process(COMMAND ${CC} -std=gnu11 -O1 -Wall -Wextra -Werror -pthread -D__ANDROID_API__=28
    -DCTIL_ANDROID -DCTIL_ANDROID_MENU_APP -DCTIL_PREFIX=t_ -Dmain=kit_main
    -I${OUT}/ndk -I${rt}/common -I${rt}/android -include ${t}/ndkfake.h -include ${OUT}/assetfake.h
    -c ${rt}/android/app.c -o ${OUT}/app.o
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compile app.c (CTIL_ANDROID_MENU_APP) failed (${rc}):\n${out}${err}")
endif()
execute_process(COMMAND ${CC} -std=gnu11 -O1 -Wall -Wextra -Werror -pthread
    -I${rt}/android -c ${rt}/android/state.c -o ${OUT}/state.o
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compile state.c failed (${rc}):\n${out}${err}")
endif()
execute_process(COMMAND ${CC} -std=gnu11 -O1 -Wall -Wextra -Werror -pthread
    -I${OUT}/ndk -I${rt}/common -I${rt}/android -include ${t}/ndkfake.h -include ${OUT}/assetfake.h
    ${OUT}/menu_boot_test.c ${OUT}/app.o ${OUT}/state.o -o ${OUT}/menu_boot_test
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "link menu_boot_test failed (${rc}):\n${out}${err}")
endif()
file(MAKE_DIRECTORY ${OUT}/run)
execute_process(COMMAND ${OUT}/menu_boot_test ${OUT}/run
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "menu_boot_test failed (${rc}):\n${out}${err}")
endif()
endif()
