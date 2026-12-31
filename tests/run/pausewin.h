/* pausewin.h - the test-only host function of tests/run/goeson.lisp, declared before the generated C (it is
 * force-included in every file compiled, so it includes nothing: unix.c sets its macros first) */
#define PAUSEWIN_CAT_(a, b) a##_##b
#define PAUSEWIN_CAT(a, b) PAUSEWIN_CAT_(a, b)
void PAUSEWIN_CAT(CTIL_PREFIX, host_test_pause)(unsigned on);
