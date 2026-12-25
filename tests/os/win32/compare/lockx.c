// LIBS: -lkernel32
/* where a contended critical section goes wrong: the parts apart */
#include "t.h"
static CRITICAL_SECTION cs; static volatile LONG shared, in, worst, done; static int mode, loops = 200;
static DWORD WINAPI th(void *p) {
  for (int i = 0; i < loops; i++) {
    if (mode & 1) EnterCriticalSection(&cs);
    LONG n = InterlockedIncrement(&in); if (n > worst) worst = n; LONG v = shared;
    if (mode & 2) Sleep(0); if (mode & 4) SwitchToThread(); if (mode & 8 && i % 50 == 0) Sleep(1);
    shared = v + 1; InterlockedDecrement(&in); if (mode & 1) LeaveCriticalSection(&cs); }
  InterlockedIncrement(&done); ExitThread(5); return 0; }
static void go(int m) { HANDLE a[4]; mode = m; InitializeCriticalSection(&cs); shared = in = worst = done = 0; for (int i = 0; i < 4; i++) a[i] = CreateThread(0, 0, th, 0, 0, 0);
  T("0", "wait all", "%u", WaitForMultipleObjects(4, a, 1, 60000)); T("4", "threads done", "%d", done); T(m & 1 ? "800" : 0, "sum", "%d", shared); T(m & 1 ? "1" : 0, "most inside at once", "%d", worst); }
static void a(void) { go(1); } static void b(void) { go(3); } static void c(void) { go(5); } static void d(void) { go(9); } static void e(void) { go(2); } static void f(void) { go(8); } static void g(void) { go(4); }
GROUPS({"lock alone", a}, {"lock, Sleep(0) inside", b}, {"lock, SwitchToThread inside", c}, {"lock, Sleep(1) inside", d}, {"Sleep(0), no lock", e}, {"Sleep(1), no lock", f}, {"SwitchToThread, no lock", g});
