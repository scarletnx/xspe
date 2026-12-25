// LIBS: -lucrt -lsynchronization -lkernel32
/* imports through API set names, as a program built with the usual CRT has them */
#include "t.h"
#include <stdlib.h>
#include <string.h>
#include <math.h>
static void crt(void) { T("5", "strlen (api-ms-win-crt-string)", "%d", (int)strlen("hello")); void *p = malloc(10); T("nz", "malloc (api-ms-win-crt-heap)", "%p", p); T("42", "atoi (api-ms-win-crt-convert)", "%d", atoi("42")); T("3", "sqrt(9) (api-ms-win-crt-math)", "%d", (int)sqrt(9.0)); }
static void woa(void) { volatile LONG v = 1; LONG c = 2; T("1", "WaitOnAddress, value differs (api-ms-win-core-synch-l1-2-0)", "%d", WaitOnAddress(&v, &c, 4, 100)); }
static void dyn(const char *d, const char *f) { HMODULE m = LoadLibraryA(d); T("nz nz", d, "%p %p", m, m ? (void *)GetProcAddress(m, f) : 0); }
static void dy(void) { dyn("api-ms-win-core-synch-l1-1-0.dll", "CreateEventW"); dyn("api-ms-win-core-synch-l1-2-0.dll", "WaitOnAddress"); dyn("api-ms-win-core-synch-l1-2-0.dll", "InitOnceExecuteOnce"); dyn("api-ms-win-core-synch-l1-2-0.dll", "InitializeConditionVariable"); dyn("api-ms-win-core-synch-l1-2-1.dll", "WaitOnAddress"); dyn("kernelbase.dll", "WaitOnAddress"); dyn("api-ms-win-crt-heap-l1-1-0.dll", "malloc"); dyn("api-ms-win-core-file-l1-1-0.dll", "CreateFileW"); dyn("api-ms-win-core-fibers-l1-1-0.dll", "FlsAlloc"); }
GROUPS({"CRT", crt}, {"WaitOnAddress", woa}, {"by name", dy});
