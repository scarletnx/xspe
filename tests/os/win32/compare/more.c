// LIBS: -lwinmm -lws2_32
/* more.c - what the reading of winmm and ws2_32 asked: wave callbacks, memory files, sockets that wait. */
#include "t.h"
#include <winsock2.h>
#include <mmsystem.h>
#include <stddef.h>
static volatile LONG opens, dones, closes; static HANDLE dn;
static void CALLBACK wcb(HWAVEOUT h, UINT m, DWORD_PTR i, DWORD_PTR a, DWORD_PTR b) {
  if (m == WOM_OPEN) InterlockedIncrement(&opens); if (m == WOM_CLOSE) InterlockedIncrement(&closes);
  if (m == WOM_DONE) { InterlockedIncrement(&dones); SetEvent(dn); } }
static short pcm[4410];
static void wave(void) {
  WAVEFORMATEX f = { WAVE_FORMAT_PCM, 1, 44100, 88200, 2, 16, 0 }; HWAVEOUT h = 0; WAVEHDR w = { 0 }; dn = CreateEventA(0, 0, 0, 0);
  T(0, "waveOutGetNumDevs", "%u", waveOutGetNumDevs());
  MMRESULT r = waveOutOpen(&h, WAVE_MAPPER, &f, (DWORD_PTR)wcb, 7, CALLBACK_FUNCTION); T(0, "waveOutOpen", "%u", r); if (r) return;
  T("1", "WOM_OPEN came", "%d", opens);
  w.lpData = (char *)pcm; w.dwBufferLength = sizeof pcm;
  T("33", "waveOutWrite of a header that is not prepared", "%u", waveOutWrite(h, &w, sizeof w) == WAVERR_UNPREPARED ? 33 : 0);
  T("0", "waveOutPrepareHeader", "%u", waveOutPrepareHeader(h, &w, sizeof w));
  waveOutPause(h); T("0", "waveOutWrite, paused", "%u", waveOutWrite(h, &w, sizeof w));
  T("1 0", "INQUEUE DONE while paused", "%d %d", !!(w.dwFlags & WHDR_INQUEUE), !!(w.dwFlags & WHDR_DONE));
  T("33", "waveOutUnprepareHeader while it plays", "%u", waveOutUnprepareHeader(h, &w, sizeof w) == WAVERR_STILLPLAYING ? 33 : 0);
  waveOutRestart(h); DWORD t = GetTickCount(); T("0", "WOM_DONE comes", "%u", WaitForSingleObject(dn, 3000)); t = GetTickCount() - t;
  T("1", "50 ms of sound took 30 ms at least", "%d", t >= 30);
  T("1", "DONE", "%d", !!(w.dwFlags & WHDR_DONE)); T("0", "waveOutUnprepareHeader", "%u", waveOutUnprepareHeader(h, &w, sizeof w));
  T("0", "waveOutClose", "%u", waveOutClose(h)); T("1 1", "WOM_DONE WOM_CLOSE", "%d %d", dones, closes); }
static void mem(void) {
  static char b[64]; MMIOINFO i = { 0 }; char o[16] = { 0 };
  T("100 28 32", "MMIOINFO: size, cchBuffer, pchBuffer", "%d %d %d", (int)sizeof i, (int)offsetof(MMIOINFO, cchBuffer), (int)offsetof(MMIOINFO, pchBuffer));
  for (int k = 0; k < 64; k++) b[k] = (char)('A' + k % 26);
  i.pchBuffer = b; i.cchBuffer = 64; i.fccIOProc = FOURCC_MEM; HMMIO h = mmioOpenA(0, &i, MMIO_READ); T("nz", "mmioOpen of memory", "%p", h);
  T("8 \"ABCDEFGH\"", "mmioRead 8", "%d %a", mmioRead(h, o, 8), o); T("60", "mmioSeek", "%d", mmioSeek(h, 60, SEEK_SET));
  T("4", "mmioRead over the end", "%d", mmioRead(h, o, 8)); T("0", "mmioClose", "%u", mmioClose(h, 0)); }
static DWORD WINAPI late(void *p) { Sleep(200); send(*(SOCKET *)p, "late", 4, 0); return 0; }
static void block(void) {
  WSADATA wd; WSAStartup(0x202, &wd); SOCKET l = socket(AF_INET, SOCK_STREAM, 0), c = socket(AF_INET, SOCK_STREAM, 0), s; struct sockaddr_in a = { AF_INET }; int n = sizeof a;
  a.sin_addr.s_addr = htonl(INADDR_LOOPBACK); bind(l, (void *)&a, n); listen(l, 1); getsockname(l, (void *)&a, &n);
  T("0", "connect", "%d", connect(c, (void *)&a, sizeof a)); s = accept(l, 0, 0); T("1", "accept", "%d", s != INVALID_SOCKET);
  struct timeval tv = { 0, 200000 }; fd_set fs; FD_ZERO(&fs); FD_SET(s, &fs); DWORD t = GetTickCount(); T("0", "select 200 ms, nothing", "%d", select(0, &fs, 0, 0, &tv)); t = GetTickCount() - t;
  T("1", "it waited", "%d", t >= 150); T("-1 10022", "select of nothing", "%d %d", select(0, 0, 0, 0, &tv), WSAGetLastError());
  int ms = 200; setsockopt(s, SOL_SOCKET, SO_RCVTIMEO, (char *)&ms, 4); char b[8]; t = GetTickCount(); n = recv(s, b, 8, 0); ms = WSAGetLastError(); t = GetTickCount() - t;
  T("-1 10060 1", "recv with a time limit of 200 ms", "%d %d %d", n, ms, t >= 150); ms = 0; setsockopt(s, SOL_SOCKET, SO_RCVTIMEO, (char *)&ms, 4);
  HANDLE h = CreateThread(0, 0, late, &c, 0, 0); n = recv(s, b, 8, 0); T("4 0", "recv waits for another thread's send", "%d %d", n, n < 0 ? WSAGetLastError() : 0); WaitForSingleObject(h, 3000); }
GROUPS({"wave", wave}, {"mem", mem}, {"block", block});
