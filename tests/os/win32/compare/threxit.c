// LIBS: -lucrtbase -lkernel32
/* what a thread that returns leaves: CreateThread, _beginthreadex, _beginthread */
#include "t.h"
#include <process.h>
static DWORD WINAPI f1(void *p) { (void)p; return 42; }
static unsigned __stdcall f2(void *p) { (void)p; return 43; }
static volatile LONG ran;
static void f3(void *p) { (void)p; InterlockedIncrement(&ran); }
static void ct(void) { DWORD c = 0; HANDLE h = CreateThread(0, 0, f1, (void *)41, 0, 0); DWORD w = WaitForSingleObject(h, 2000); GetExitCodeThread(h, &c); T("0 42", "CreateThread, returns 42, argument 41", "%u %u", w, c); }
static void bx(void) { DWORD c = 0; HANDLE h = (HANDLE)_beginthreadex(0, 0, f2, (void *)41, 0, 0); DWORD w = WaitForSingleObject(h, 2000); GetExitCodeThread(h, &c); T("0 43", "_beginthreadex, returns 43, argument 41", "%u %u", w, c); }
static void bt(void) { uintptr_t h = _beginthread(f3, 0, 0); T("nz", "_beginthread", "%p", (void *)h); Sleep(200); T("1", "it ran, the process lives", "%d", (int)ran); }
GROUPS({"CreateThread", ct}, {"_beginthreadex", bx}, {"_beginthread", bt});
