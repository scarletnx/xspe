/* t.h - the frame of r5122's comparison programs: groups run one at a time (argument N), results as text lines
 * written by our own formatter through WriteFile, so that what is tested is not what prints.
 *   prog.exe        -> the number of groups and their names
 *   prog.exe N      -> group N
 * T(EXP, KEY, FMT, ...): prints "KEY = value"; when EXP is not 0 and differs, a line "  !doc EXP" follows: what the
 * documentation (or C) says. Pointers and handles are printed as 0/nz/-1, never as numbers. */
#ifndef T_H
#define T_H
#define WIN32_LEAN_AND_MEAN
#ifndef _WIN32_WINNT
#define _WIN32_WINNT 0x0A00
#endif
#include <windows.h>
#include <stdarg.h>
#include <stdint.h>
typedef struct { const char *name; void (*f)(void); } group;
extern const group groups[]; extern const int ngroups;
static HANDLE t_out;
static void t_raw(const char *s, unsigned n) { DWORD w; WriteFile(t_out, s, n, &w, 0); }
static char *t_num(char *o, char *e, unsigned long long v, int base, int width, int neg) {
  char b[72]; int n = 0; do { int d = (int)(v % base); b[n++] = (char)(d < 10 ? '0' + d : 'a' + d - 10); v /= base; } while (v);
  while (n < width && n < 64) b[n++] = '0';
  if (neg) b[n++] = '-';
  while (n > 0 && o < e) *o++ = b[--n];
  return o; }
static char *t_esc(char *o, char *e, unsigned c) {
  if (c >= 32 && c < 127 && c != '\\') { if (o < e) *o++ = (char)c; return o; }
  const char *h = "0123456789abcdef"; char b[8]; int n = 0; b[n++] = '\\';
  if (c == '\n') b[n++] = 'n'; else if (c == '\r') b[n++] = 'r'; else if (c == '\t') b[n++] = 't'; else if (c == '\\') b[n++] = '\\';
  else if (c < 256) { b[n++] = 'x'; b[n++] = h[c >> 4]; b[n++] = h[c & 15]; }
  else { b[n++] = 'u'; b[n++] = h[c >> 12 & 15]; b[n++] = h[c >> 8 & 15]; b[n++] = h[c >> 4 & 15]; b[n++] = h[c & 15]; }
  for (int i = 0; i < n && o < e; i++) *o++ = b[i];
  return o; }
/* %d int, %u unsigned, %x, %X 8 digits, %D %U %Q(16 hex) 64-bit, %s raw, %a "escaped" char*, %w "escaped" wchar_t*,
 * %A n,p / %W n,p the same with a count, %b n,p bytes in hex, %p pointer as 0/nz/-1, %B a double's bits, %c */
static int t_vfmt(char *o0, int cap, const char *f, va_list ap) {
  char *o = o0, *e = o0 + cap - 1;
  for (; *f && o < e; f++) {
    if (*f != '%') { *o++ = *f; continue; }
    switch (*++f) {
    case 'd': { int v = va_arg(ap, int); o = t_num(o, e, v < 0 ? 0ull - v : v, 10, 0, v < 0); break; }
    case 'u': o = t_num(o, e, va_arg(ap, unsigned), 10, 0, 0); break;
    case 'x': o = t_num(o, e, va_arg(ap, unsigned), 16, 0, 0); break;
    case 'X': o = t_num(o, e, va_arg(ap, unsigned), 16, 8, 0); break;
    case 'D': { long long v = va_arg(ap, long long); o = t_num(o, e, v < 0 ? 0ull - v : v, 10, 0, v < 0); break; }
    case 'U': o = t_num(o, e, va_arg(ap, unsigned long long), 10, 0, 0); break;
    case 'Q': o = t_num(o, e, va_arg(ap, unsigned long long), 16, 16, 0); break;
    case 'B': { union { double d; unsigned long long u; } v; v.d = va_arg(ap, double); o = t_num(o, e, v.u, 16, 16, 0); break; }
    case 'c': o = t_esc(o, e, (unsigned char)va_arg(ap, int)); break;
    case 's': { const char *s = va_arg(ap, const char *); if (!s) s = "NULL"; while (*s && o < e) *o++ = *s++; break; }
    case 'a': case 'A': { int n = *f == 'A' ? va_arg(ap, int) : -1; const char *s = va_arg(ap, const char *);
      if (!s) { if (o < e) *o++ = '0'; break; } if (o < e) *o++ = '"';
      for (int i = 0; n < 0 ? s[i] : i < n; i++) o = t_esc(o, e, (unsigned char)s[i]); if (o < e) *o++ = '"'; break; }
    case 'w': case 'W': { int n = *f == 'W' ? va_arg(ap, int) : -1; const wchar_t *s = va_arg(ap, const wchar_t *);
      if (!s) { if (o < e) *o++ = '0'; break; } if (o < e) *o++ = 'L'; if (o < e) *o++ = '"';
      for (int i = 0; n < 0 ? s[i] : i < n; i++) o = t_esc(o, e, s[i]); if (o < e) *o++ = '"'; break; }
    case 'b': { int n = va_arg(ap, int); const unsigned char *s = va_arg(ap, const unsigned char *);
      for (int i = 0; i < n; i++) o = t_num(o, e, s[i], 16, 2, 0); break; }
    case 'p': { intptr_t v = va_arg(ap, intptr_t); const char *s = v == 0 ? "0" : v == -1 ? "-1" : "nz"; while (*s && o < e) *o++ = *s++; break; }
    default: *o++ = *f; } }
  *o = 0; return (int)(o - o0); }
static int t_eq(const char *a, const char *b) { while (*a && *a == *b) a++, b++; return *a == *b; }
/* an expected text without quotes is compared with what stands between the quotes of a %a or %w value */
static int t_same(const char *exp, const char *v) {
  if (t_eq(exp, v)) return 1;
  if (*v == 'L') v++; if (*v != '"' || *exp == '"' || *exp == 'L') return 0;
  v++; while (*exp && *exp == *v) exp++, v++; return !*exp && *v == '"' && !v[1]; }
static __attribute__((noinline)) void T(const char *exp, const char *key, const char *f, ...) {
  char v[3000], l[3400]; va_list ap; int n = 0; va_start(ap, f); t_vfmt(v, sizeof v, f, ap); va_end(ap);
  for (const char *s = key; *s && n < 300; s++) l[n++] = *s;
  l[n++] = ' '; l[n++] = '='; l[n++] = ' '; for (char *s = v; *s && n < 3300; s++) l[n++] = *s; l[n++] = '\r'; l[n++] = '\n'; t_raw(l, n);
  if (exp && !t_same(exp, v)) { n = 0; for (const char *s = "  !doc "; *s; s++) l[n++] = *s; for (const char *s = exp; *s && n < 3300; s++) l[n++] = *s; l[n++] = '\r'; l[n++] = '\n'; t_raw(l, n); } }
#define E0 SetLastError(0xdead)
#define E ((unsigned)GetLastError())
static int t_slen(const char *s) { int n = 0; while (s[n]) n++; return n; }
static void t_fill(void *p, int c, unsigned n) { volatile unsigned char *b = p; while (n--) *b++ = (unsigned char)c; }
void start(void) {
  t_out = GetStdHandle(STD_OUTPUT_HANDLE);
  const char *c = GetCommandLineA(); int q = 0, n = -1;
  for (; *c; c++) { if (*c == '"') q = !q; else if (*c == ' ' && !q) { while (*c == ' ') c++; if (*c >= '0' && *c <= '9') { n = 0; while (*c >= '0' && *c <= '9') n = n * 10 + *c++ - '0'; } break; } }
  char l[200]; int k = 0;
  if (n < 0) { for (int i = 0; i < ngroups; i++) { k = 0; char b[8]; char *o = t_num(b, b + 8, i, 10, 0, 0); for (char *s = b; s < o; s++) l[k++] = *s; l[k++] = ' '; for (const char *s = groups[i].name; *s; s++) l[k++] = *s; l[k++] = '\r'; l[k++] = '\n'; t_raw(l, k); } ExitProcess(0); }
  if (n >= ngroups) ExitProcess(99);
  t_raw("## ", 3); t_raw(groups[n].name, t_slen(groups[n].name)); t_raw("\r\n", 2);
  groups[n].f(); t_raw("## end\r\n", 8); ExitProcess(0); }
#define GROUPS(...) const group groups[] = { __VA_ARGS__ }; const int ngroups = sizeof groups / sizeof *groups
#endif
