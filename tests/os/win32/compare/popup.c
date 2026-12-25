// LIBS: -lkernel32 -luser32
/* which window styles can be made with no parent */
#include "t.h"
static void t(const char *exp, const char *k, DWORD st, DWORD ex) { WNDCLASSA c = {0}; c.lpfnWndProc = DefWindowProcA; c.lpszClassName = "p_cls"; c.hInstance = GetModuleHandleA(0); RegisterClassA(&c); E0; HWND h = CreateWindowExA(ex, "p_cls", "t", st, 0, 0, 100, 100, 0, 0, c.hInstance, 0); DWORD e = E; T(exp, k, "%p %u", h, h ? 0 : e); if (h) DestroyWindow(h); }
static void all(void) { t("nz 0", "WS_OVERLAPPEDWINDOW", WS_OVERLAPPEDWINDOW, 0); t("nz 0", "WS_POPUP", WS_POPUP, 0); t("nz 0", "WS_POPUP | WS_VISIBLE, topmost", WS_POPUP | WS_VISIBLE, WS_EX_TOPMOST); t("nz 0", "WS_POPUPWINDOW", WS_POPUPWINDOW, 0); t("0 1406", "WS_CHILD", WS_CHILD, 0);
  WNDCLASSA c = {0}; c.lpfnWndProc = DefWindowProcA; c.lpszClassName = "p_msg"; RegisterClassA(&c); E0; HWND h = CreateWindowExA(0, "p_msg", 0, 0, 0, 0, 0, 0, HWND_MESSAGE, 0, 0, 0); T("nz", "HWND_MESSAGE", "%p", h); if (!h) T(0, "its error", "%u", E); }
GROUPS({"windows with no parent", all});
