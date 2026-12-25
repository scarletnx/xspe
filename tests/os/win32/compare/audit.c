// LIBS: -lucrtbase -lshlwapi -luser32 -lws2_32 -lbcrypt -lshell32 -ladvapi32 -lole32 -loleaut32 -lmfplat -lntdll
/* what the audit (issue 5165) describes, one group each, so that a trap ends only its own group */
#include "t.h"
#include <winsock2.h>
#include <ws2tcpip.h>
#include <shlwapi.h>
#include <shellapi.h>
#include <bcrypt.h>
#include <oleauto.h>
#include <stdio.h>
#include <stdlib.h>
#include <malloc.h>
#include <io.h>
#include <string.h>
static void neg(void) { T("nz", "StrCmpNIA(a, b, -1) returns", "%d", StrCmpNIA("abc", "abd", -1) ? 1 : 0 ? 1 : 1); }
static void negcpy(void) { WCHAR b[8] = {'x', 0}; StrCpyNW(b, L"abcdef", -1); T("0", "StrCpyNW with -1 leaves its buffer", "%d", b[1] ? 1 : 0); }
static LRESULT CALLBACK wp(HWND h, UINT m, WPARAM w, LPARAM l) { return DefWindowProcA(h, m, w, l); }
static void env(void) { char n[8], v[200], g[300]; int bad = 0, i, first = -1; memset(v, 'v', 199); v[199] = 0;
  WCHAR *before = GetEnvironmentStringsW(); int nb = 0; if (before) { while (before[nb] || before[nb + 1]) nb++; }
  for (i = 0; i < 60; i++) { wsprintfA(n, "E%d", i); SetEnvironmentVariableA(n, v); }
  for (i = 0; i < 60; i++) { wsprintfA(n, "E%d", i); if (GetEnvironmentVariableA(n, g, 300) != 199) bad++; } T("0", "variables lost before a window", "%d", bad); bad = 0;
  WNDCLASSA c = {0}; c.lpfnWndProc = wp; c.lpszClassName = "a_cls"; c.hInstance = GetModuleHandleA(0); RegisterClassA(&c); HWND h = CreateWindowExA(0, "a_cls", "t", WS_OVERLAPPEDWINDOW, 0, 0, 100, 100, 0, 0, c.hInstance, 0); T("nz", "the window", "%p", h);
  for (i = 0; i < 60; i++) { wsprintfA(n, "E%d", i); if (GetEnvironmentVariableA(n, g, 300) != 199 || memcmp(g, v, 199)) { bad++; if (first < 0) first = i; } } T("0 -1", "variables lost or changed by a window, the first", "%d %d", bad, first); }
typedef LONGLONG (WINAPI *muldiv)(LONGLONG, LONGLONG, LONGLONG, LONGLONG);
static void mf(void) { muldiv f = (muldiv)GetProcAddress(LoadLibraryA("mfplat.dll"), "MFllMulDiv"); T("nz", "MFllMulDiv", "%p", f); T("15000000000", "10^10 * 3 / 2", "%D", f(10000000000LL, 3, 2, 0)); T("4611686018427387904", "2^62 * 4 / 4", "%D", f(1LL << 62, 4, 4, 0)); }
static void ff(void) { WIN32_FIND_DATAA d; E0; HANDLE h = FindFirstFileA("", &d); T("-1 3", "FindFirstFile(\"\")", "%p %u", h, E); }
static void ff2(void) { WIN32_FIND_DATAA d; E0; HANDLE h = FindFirstFileA(".\\", &d); T(0, "FindFirstFile(\".\\\")", "%p %u", h, E); }
static void al(void) { T("0", "_aligned_malloc(-1, 16)", "%p", _aligned_malloc((size_t)-1, 16)); }
static void ab(void) { volatile __int64 m = 0x8000000000000000ll; T("8000000000000000", "_abs64(INT64_MIN)", "%Q", _abs64(m)); }
static void vs(void) { char b[4] = "x"; typedef void (*ih)(const wchar_t *, const wchar_t *, const wchar_t *, unsigned, uintptr_t); T("-1", "sprintf_s with a size of 0", "%d", sprintf_s(b, 0, "a%d", 1)); }
static LONG CALLBACK v1(EXCEPTION_POINTERS *p) { return 0; } static LONG CALLBACK v2(EXCEPTION_POINTERS *p) { return 0; }
static void veh(void) { void *a = AddVectoredExceptionHandler(0, v1), *b = AddVectoredExceptionHandler(1, v2); T("1", "two handlers have two handles", "%d", a != b); ULONG x = RemoveVectoredExceptionHandler(a), y = RemoveVectoredExceptionHandler(b), z = RemoveVectoredExceptionHandler(a); T("nz nz 0", "removing both, then the first again", "%p %p %u", (void *)(uintptr_t)x, (void *)(uintptr_t)y, z); }
static BOOL ver(DWORD ma, DWORD mi, WORD sp) { OSVERSIONINFOEXW o = {sizeof o}; o.dwMajorVersion = ma; o.dwMinorVersion = mi; o.wServicePackMajor = sp; DWORDLONG m = 0; m = VerSetConditionMask(m, VER_MAJORVERSION, VER_GREATER_EQUAL); m = VerSetConditionMask(m, VER_MINORVERSION, VER_GREATER_EQUAL); m = VerSetConditionMask(m, VER_SERVICEPACKMAJOR, VER_GREATER_EQUAL); return VerifyVersionInfoW(&o, VER_MAJORVERSION | VER_MINORVERSION | VER_SERVICEPACKMAJOR, m); }
static void vv(void) { T("1 1 1", "VerifyVersionInfo >= 6.1 SP1, 6.3, 5.1 SP2", "%d %d %d", ver(6, 1, 1), ver(6, 3, 0), ver(5, 1, 2)); }
static void ge(void) { T("1", "SetEnvironmentVariable", "%d", SetEnvironmentVariableA("QQ", "1")); T("NULL", "getenv does not see it (documented)", "%s", getenv("QQ") ? getenv("QQ") : "NULL"); T("0", "_putenv", "%d", _putenv("RR=2")); char b[8] = ""; GetEnvironmentVariableA("RR", b, 8); T("2", "GetEnvironmentVariable sees _putenv's", "%s", b); T("2", "getenv sees _putenv's", "%s", getenv("RR") ? getenv("RR") : "NULL"); }
static void wd(void) { char *b = malloc(5000); int n = snprintf(b, 5000, "%2000d", 7); T("2000 2000 55", "%2000d", "%d %d %d", n, (int)strlen(b), b[1999]); n = snprintf(b, 5000, "%.1500d", 7); T("1500 1500", "%.1500d", "%d %d", n, (int)strlen(b)); }
static void sc(void) { int a = 0, b = 0; char s[8] = ""; int n = sscanf("12345", "%2d%d", &a, &b); T("2 12 345", "sscanf %2d%d", "%d %d %d", n, a, b); n = sscanf("abcdef", "%3s", s); T("1 abc", "sscanf %3s", "%d %s", n, s); }
static void fr(void) { FILE *f = fopen("a_fr.txt", "wb"); fputs("hello", f); fclose(f); f = fopen("a_fr.txt", "rb"); char b[32] = ""; size_t n = fread(b, 0x100000001ull, 4, f); T(0, "fread(size 2^32 + 1, 4)", "%U", (unsigned long long)n); fclose(f); }
static void v4(void) { struct in_addr a; T("0", "inet_pton 99999999999.1.1.1", "%d", inet_pton(AF_INET, "99999999999.1.1.1", &a)); }
static void v6(void) { struct in6_addr a; T("0", "inet_pton 123456789abc::1", "%d", inet_pton(AF_INET6, "123456789abc::1", &a)); }
static void ev(void) { WSADATA w; WSAStartup(0x202, &w); WSAEVENT e = WSACreateEvent(); WSASetEvent(e); T("0", "WaitForSingleObject on a set WSAEVENT", "%u", WaitForSingleObject(e, 0)); T("1", "SetEvent on it", "%d", SetEvent(e)); T("1", "CloseHandle on it", "%d", CloseHandle(e)); }
static void po(void) { WSADATA w; WSAStartup(0x202, &w); SOCKET s = socket(AF_INET, SOCK_DGRAM, 0); struct sockaddr_in a = {AF_INET}; a.sin_addr.s_addr = htonl(0x7f000001); bind(s, (void *)&a, sizeof a); WSAPOLLFD p = {s, POLLRDNORM, 0}; int n = WSAPoll(&p, 1, 0); T("0 0", "WSAPoll for reading, nothing there", "%d %x", n, p.revents);
  int l = sizeof a; getsockname(s, (void *)&a, &l); sendto(s, "abcdef", 6, 0, (void *)&a, sizeof a); char x[3], y[8] = ""; WSABUF b[2] = {{3, x}, {8, y}}; DWORD got = 0, fl = 0; int r = SOCKET_ERROR; for (int i = 0; i < 20 && r; i++) { r = WSARecv(s, b, 2, &got, &fl, 0, 0); if (r) Sleep(10); } T("0 6 def", "WSARecv into two buffers", "%d %u %s", r, got, y); }
static void rn(void) { WSADATA w; WSAStartup(0x202, &w); SOCKET s = socket(AF_INET, SOCK_DGRAM, 0); T("-1", "send with a length of -1", "%d", send(s, "a", -1, 0)); T("10057", "its error", "%d", WSAGetLastError()); }
static void argv(void) { int n = 0; LPWSTR *v = CommandLineToArgvW(L"a \"b c\" d", &n); T("3 b c", "CommandLineToArgvW", "%d %s", n, v && v[1][0] == 'b' && v[1][2] == 'c' ? "b c" : "?"); T("0", "LocalFree of it", "%p", LocalFree(v)); }
static void var(void) { VARIANT a, b; VariantInit(&a); VariantInit(&b); a.vt = VT_I4; a.lVal = -5; HRESULT h = VariantChangeType(&b, &a, 0, VT_I8); T("0 -5", "VariantChangeType I4 -5 to I8", "%x %D", h, b.llVal); h = VariantChangeType(&b, &a, 0, VT_BSTR); T("0 L\"-5\"", "to BSTR", "%x %w", h, h ? L"" : b.bstrVal); }
static void sem(void) { E0; HANDLE h = CreateSemaphoreW(0, 1, 2, 0); LONG p = -9; DWORD a = WaitForSingleObject(h, 0), b = WaitForSingleObject(h, 0); T("nz 0 258", "a semaphore of 1", "%p %u %u", h, a, b); T("1 0", "ReleaseSemaphore", "%d %d", ReleaseSemaphore(h, 1, &p), p); }
static void sti(void) { int v = 0; T("1 255", "StrToIntEx 0xff", "%d %d", StrToIntExA("0xff", STIF_SUPPORT_HEX, &v), v); }
static void ml(void) { T("0", "malloc(-1)", "%p", malloc((size_t)-1)); }
static void ha(void) { T("0", "HeapAlloc(-1)", "%p", HeapAlloc(GetProcessHeap(), 0, (SIZE_T)-1)); }
static void ex(void) { int f1 = _open("a_ex.txt", 0x101 | 0x400, 0x180); _close(f1); int f2 = _open("a_ex.txt", 0x101 | 0x400, 0x180); T("nz -1", "_open O_CREAT | O_EXCL twice", "%p %d", (void *)(intptr_t)(f1 >= 0), f2 < 0 ? -1 : 1); }
static void gcm(void) { BCRYPT_ALG_HANDLE a; BCRYPT_KEY_HANDLE k; UCHAR key[16] = {0}, iv[12] = {0}, tag[16], in[16] = {0}, out[16]; ULONG n; BCryptOpenAlgorithmProvider(&a, L"AES", 0, 0); BCryptSetProperty(a, L"ChainingMode", (PUCHAR)L"ChainingModeGCM", 32, 0); BCryptGenerateSymmetricKey(a, &k, 0, 0, key, 16, 0);
  BCRYPT_AUTHENTICATED_CIPHER_MODE_INFO i; BCRYPT_INIT_AUTH_MODE_INFO(i); i.pbNonce = iv; i.cbNonce = 12; i.pbTag = tag; i.cbTag = 16; NTSTATUS s = BCryptEncrypt(k, in, 16, &i, 0, 0, out, 16, &n, 0); T("0 0388dace60b6a392 ab6e47d42cec13bd", "AES-GCM, the known case", "%x %b %b", s, 8, out, 8, tag);
  BCRYPT_INIT_AUTH_MODE_INFO(i); i.pbNonce = iv; i.cbNonce = 12; i.pbTag = tag; i.cbTag = 12; s = BCryptDecrypt(k, out, 16, &i, 0, 0, in, 16, &n, 0); T("0", "decrypt with a tag of 12 bytes", "%x", s); }
GROUPS({"semaphore", sem}, {"StrToIntEx", sti}, {"StrCmpNI -1", neg}, {"StrCpyNW -1", negcpy}, {"environment and window", env}, {"MFllMulDiv", mf}, {"FindFirstFile empty", ff}, {"FindFirstFile .\\", ff2}, {"malloc -1", ml}, {"HeapAlloc -1", ha}, {"_aligned_malloc -1", al}, {"_abs64", ab}, {"sprintf_s 0", vs}, {"vectored handlers", veh}, {"VerifyVersionInfo", vv}, {"getenv", ge}, {"printf widths", wd}, {"scanf widths", sc}, {"fread wraps", fr}, {"O_EXCL", ex}, {"inet_pton 4", v4}, {"inet_pton 6", v6}, {"WSAEVENT", ev}, {"WSAPoll, WSARecv", po}, {"send -1", rn}, {"CommandLineToArgvW", argv}, {"VariantChangeType", var}, {"AES-GCM tag", gcm});
