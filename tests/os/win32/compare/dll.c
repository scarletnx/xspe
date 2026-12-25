/* dll.c - DLLs of the program's own folder: one imported at start, one loaded at run time that needs another. */
#include "t.h"
__declspec(dllimport) int stat_value(void);
static void start_(void) { T("42", "a function of a DLL imported at start", "%d", stat_value()); T("nz", "its module", "%p", GetModuleHandleA("dll-stat.dll")); }
static void late(void) {
  E0; HMODULE h = LoadLibraryA("dll-one.dll"); T("nz", "LoadLibrary", "%p", h); if (!h) { T(0, "error", "%u", E); return; }
  int (*one)(void) = (void *)GetProcAddress(h, "one"); T("nz", "GetProcAddress", "%p", one);
  T("nz", "the DLL it needs is loaded", "%p", GetModuleHandleA("dll-two.dll")); T("nz", "GetProcAddress by ordinal 1", "%p", GetProcAddress(h, (char *)1));
  E0; T("0 127", "GetProcAddress of nothing", "%p %u", GetProcAddress(h, "none"), E); if (one) T("1021", "one() calls two(), both DllMains ran", "%d", one());
  T("1", "a second LoadLibrary gives the same", "%d", LoadLibraryA("DLL-ONE") == h); T("1", "FreeLibrary", "%d", FreeLibrary(h)); T("1", "FreeLibrary, the last", "%d", FreeLibrary(h)); T("0", "it is gone", "%p", GetModuleHandleA("dll-one.dll")); }
static void none(void) { E0; T("0 126", "LoadLibrary of nothing", "%p %u", LoadLibraryA("no_such.dll"), E); T("nz", "GetProcAddress of kernel32", "%p", GetProcAddress(GetModuleHandleA("kernel32.dll"), "GetTickCount64"));
  ULONGLONG (*g)(void) = (void *)GetProcAddress(GetModuleHandleA("kernel32"), "GetTickCount64"); if (g) T("1", "a call through it", "%d", g() + 1000 > GetTickCount64()); T("nz", "LoadLibrary of a system DLL", "%p", LoadLibraryA("version.dll")); }
GROUPS({"start", start_}, {"late", late}, {"none", none});
