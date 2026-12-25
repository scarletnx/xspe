// LIBS: -lucrtbase
/* ucrtbase's printf and scanf families, strtod and the integer conversions */
#include "t.h"
int __stdio_common_vsprintf(unsigned long long o, char *b, size_t n, const char *f, void *l, va_list a);
int __stdio_common_vswprintf(unsigned long long o, wchar_t *b, size_t n, const wchar_t *f, void *l, va_list a);
int __stdio_common_vsprintf_s(unsigned long long o, char *b, size_t n, const char *f, void *l, va_list a);
int __stdio_common_vsnprintf_s(unsigned long long o, char *b, size_t n, size_t c, const char *f, void *l, va_list a);
int __stdio_common_vsscanf(unsigned long long o, const char *b, size_t n, const char *f, void *l, va_list a);
int __stdio_common_vswscanf(unsigned long long o, const wchar_t *b, size_t n, const wchar_t *f, void *l, va_list a);
typedef void (*iph)(const wchar_t *, const wchar_t *, const wchar_t *, unsigned, uintptr_t);
iph _set_invalid_parameter_handler(iph); int *_errno(void);
static int ivp; static void onivp(const wchar_t *a, const wchar_t *b, const wchar_t *c, unsigned d, uintptr_t e) { ivp++; }
static int pf(unsigned long long o, char *b, size_t n, const char *f, ...) { va_list a; va_start(a, f); int r = __stdio_common_vsprintf(o, b, n, f, 0, a); va_end(a); return r; }
static int wpf(unsigned long long o, wchar_t *b, size_t n, const wchar_t *f, ...) { va_list a; va_start(a, f); int r = __stdio_common_vswprintf(o, b, n, f, 0, a); va_end(a); return r; }
static int pfs(char *b, size_t n, const char *f, ...) { va_list a; va_start(a, f); int r = __stdio_common_vsprintf_s(0, b, n, f, 0, a); va_end(a); return r; }
static int pfns(char *b, size_t n, size_t c, const char *f, ...) { va_list a; va_start(a, f); int r = __stdio_common_vsnprintf_s(0, b, n, c, f, 0, a); va_end(a); return r; }
static int sf(const char *b, const char *f, ...) { va_list a; va_start(a, f); int r = __stdio_common_vsscanf(0, b, (size_t)-1, f, 0, a); va_end(a); return r; }
static int sfs(const char *b, size_t n, const char *f, ...) { va_list a; va_start(a, f); int r = __stdio_common_vsscanf(1, b, n, f, 0, a); va_end(a); return r; }
static int wsf(const wchar_t *b, const wchar_t *f, ...) { va_list a; va_start(a, f); int r = __stdio_common_vswscanf(0, b, (size_t)-1, f, 0, a); va_end(a); return r; }
#define STD 0x24 /* what <stdio.h> of a program passes by default: 0 | the caller's; snprintf adds 2 */
static char b[2048];
#define F(EXP, KEY, ...) do { t_fill(b, '#', 40); int r_ = pf(0, b, sizeof b, __VA_ARGS__); T(EXP, "printf " KEY, "%a", b); if (r_ != t_slen(b)) T("", "  returned", "%d of %d", r_, t_slen(b)); } while (0)
static void ints(void) {
  F("42|-42|42", "%d %i %u", "%d|%i|%u", 42, -42, 42u);
  F("+42| 42|00042|42   |   42", "flags", "%+d|% d|%05d|%-5d|%5d", 42, 42, 42, 42, 42);
  F("00042|  +42|-0042|+00042", "flags2", "%.5d|%+5d|%05d|%+06d", 42, 42, -42, 42);
  F("0x2a|0X2A|052|0|0", "alt", "%#x|%#X|%#o|%#x|%#o", 42, 42, 42, 0, 0);
  F("|0|   ", "zero precision", "%.0d|%d|%3.0d", 0, 0, 0);
  F("  042|042  |  042", "prec+width", "%5.3d|%-5.3d|%05.3d", 42, 42, 42);
  F("   42|42   |00042", "star", "%*d|%*d|%.*d", 5, 42, -5, 42, 5, 42);
  F("-1|255|-1|65535", "hh h", "%hhd|%hhu|%hd|%hu", 0xff, 0xff, 0xffff, 0xffff);
  F("-1|4294967295|ffffffff", "l is 32-bit", "%ld|%lu|%lx", -1L, 0xffffffffUL, 0xffffffffUL);
  F("-9223372036854775808|18446744073709551615|ffffffffffffffff", "ll", "%lld|%llu|%llx", (long long)(1ull << 63), ~0ull, ~0ull);
  F("-5|5|-5|5", "I64 I32", "%I64d|%I64u|%I32d|%I32u", -5ll, 5ll, -5, 5);
  F("1234567890123|1234567890123|1234567890123|1234567890123", "z j t I", "%zd|%jd|%td|%Id", 1234567890123ll, 1234567890123ll, 1234567890123ll, 1234567890123ll);
  F("000000000000BEEF|0000000000000000", "%p", "%p|%p", (void *)0xbeef, (void *)0);
  F("%|a|b", "%% %c", "%%|%c|%lc", 'a', L'b');
  F("  x|x  ", "%c width", "%3c|%-3c", 'x', 'x');
  F("2147483647|-2147483648", "limits", "%d|%d", 0x7fffffff, 0x80000000);
  F("0000000000000000000000000000000000000042", "prec 40", "%.40d", 42);
  F("52|052|0000052", "octal", "%o|%#o|%07o", 42, 42, 42);
  F("deadbeef|DEADBEEF|0xdeadbeef|00deadbeef", "hex", "%x|%X|%#x|%010x", 0xdeadbeef, 0xdeadbeef, 0xdeadbeef, 0xdeadbeef);
  F("0x00002a|    0x2a|0x2a    ", "alt width", "%#08x|%#8x|%#-8x", 42, 42, 42);
  F(0, "unknown conversion", "[%y|%d]", 7);
  F(0, "lone percent at the end", "abc%");
  F(0, "%'d", "%'d", 1234567);
  { int n = -1; ivp = 0; _set_invalid_parameter_handler(onivp); int r = pf(0, b, sizeof b, "abc%n", &n); T("-1 n=-1 handler=1", "printf %n is off", "%d n=%d handler=%d", r, n, ivp); }
}
static void strs(void) {
  F("abc|  abc|abc  |ab|   ab", "%s", "%s|%5s|%-5s|%.2s|%5.2s", "abc", "abc", "abc", "abc", "abc");
  F("(null)|(nu|  (null)", "%s NULL", "%s|%.3s|%8s", (char *)0, (char *)0, (char *)0);
  F("wide|wid|wide", "%S %ls %ws", "%S|%.3S|%ls", L"wide", L"wide", L"wide");
  F("wide|nar", "%ws %hs", "%ws|%hs", L"wide", "nar");
  F("(null)", "%S NULL", "%S", (wchar_t *)0);
  F("", "%s empty precision", "%.0s", "abc");
  { char nt[3] = { 'x', 'y', 'z' }; F("xyz", "%.3s of a string with no NUL", "%.3s", nt); }
  F("0abc|00abc", "%0s pads with zeros", "%04s|%05s", "abc", "abc");
  F(0, "%S past Latin-1", "[%S]", L"\u3042");
  F("[\xe9]", "%S Latin-1 in the C locale", "[%S]", L"\xe9");
  { struct { USHORT l, m; char *p; } as = { 3, 4, "ansi" }; F("ans", "%Z ANSI_STRING", "%Z", &as); }
}
static void floats(void) {
  F("1.500000|2|1.5|1.500000e+00", "f .0f g e", "%f|%.0f|%g|%e", 1.5, 1.5, 1.5, 1.5);
  F("0|2|2|4", "round half to even (exact)", "%.0f|%.0f|%.0f|%.0f", 0.5, 1.5, 2.5, 3.5);
  F("0.1000000000000000055511151231257827021181583404541015625", ".55f of 0.1", "%.55f", 0.1);
  F("1.00000000000000000000000000000000000000000000000000", ".50f of 1", "%.50f", 1.0);
  F("inf|-inf|nan|INF|NAN", "inf nan", "%f|%f|%f|%F|%F", __builtin_inf(), -__builtin_inf(), __builtin_nan(""), __builtin_inf(), __builtin_nan(""));
  F("-nan(ind)", "the default NaN", "%f", -__builtin_nan(""));
  F("  inf|inf  |  inf", "inf width, 0 flag", "%5f|%-5f|%05f", __builtin_inf(), __builtin_inf(), __builtin_inf());
  F("-0.000000|-0|-0.0", "-0", "%f|%g|%.1f", -0.0, -0.0, -0.0);
  F("1e+100|1e-100|1e+06|100000|0.0001|1e-05", "%g exponents", "%g|%g|%g|%g|%g|%g", 1e100, 1e-100, 1e6, 1e5, 1e-4, 1e-5);
  F("0.1|0.10000000000000001|0.1000000000000000", "%.17g %#.16g", "%.1g|%.17g|%#.16g", 0.1, 0.1, 0.1);
  F("1.00000|1.|1.e+00", "alt", "%#g|%#.0f|%#.0e", 1.0, 1.0, 1.0);
  F("179769313486231570814527423731704356798070567525844996598917476803157260780028538760589558632766878171540458953514382464234321326889464182768467546703537516986049910576551282076245490090389328944075868508455133942304583236903222948165808559332123347747976816429447296448.000000", "DBL_MAX %f", "%f", 1.7976931348623157e308);
  F("4.940656e-324|4.94066e-324", "smallest denormal", "%e|%g", 4.9406564584124654e-324, 4.9406564584124654e-324);
  F("+1.50| 1.50|0001.50|1.50   ", "flags", "%+.2f|% .2f|%07.2f|%-7.2f", 1.5, 1.5, 1.5, 1.5);
  F("0x1.8000000000000p+0|0x1.8p+0|0X1.8P+0|0x1p+0", "%a", "%a|%.1a|%.1A|%.0a", 1.5, 1.5, 1.5, 1.0);
  F("0x0.0000000000000p+0", "%a 0", "%a", 0.0);
  F("9.995|10.00|9.99|10.0", "rounding", "%.3f|%.2f|%.2f|%.1f", 9.995, 9.996, 9.994, 9.96);
  F("1.0e+01|9.9e+00|1e+01", "%e carries", "%.1e|%.1e|%.0e", 9.96, 9.94, 9.6);
  F("1.5|1.5", "Lf", "%Lg|%lg", 1.5, 1.5);
  F("123456789.12|1.23457e+08|1.2345678912e+08", "large", "%.2f|%g|%.10e", 123456789.12, 123456789.12, 123456789.12);
  { t_fill(b, 0, 64); int r = pf(16, b, sizeof b, "%e", 1.5); T("1.500000e+000", "printf %e with LEGACY_THREE_DIGIT_EXPONENTS", "%s", b); (void)r; }
  { int r = pf(8, b, sizeof b, "%f", __builtin_inf()); T("1.#INF00", "printf %f of inf with LEGACY_MSVCRT_COMPATIBILITY", "%s", b); (void)r; }
}
static void bounds(void) { int r;
#define NP(EXP, KEY, O, B, N, ...) t_fill(b, '#', 16); r = pf(O, B, N, __VA_ARGS__); T(EXP, KEY, "%d %A", r, 10, b)
  NP("6 \"abcde\\x00####\"", "snprintf(6) of 6", 2, b, 6, "abcdef");
  NP("6 \"abcdef\\x00###\"", "snprintf(7) of 6", 2, b, 7, "abcdef");
  NP("6 \"##########\"", "snprintf(NULL, 0)", 2, 0, 0, "abcdef");
  NP("6 \"##########\"", "snprintf(buf, 0)", 2, b, 0, "abcdef");
  NP("-1 \"abcde#####\"", "_snprintf(5) of 6", 1, b, 5, "abcdef");
  NP("6 \"abcdef####\"", "_snprintf(6) of 6", 1, b, 6, "abcdef");
  NP("6 \"abcdef\\x00###\"", "_snprintf(7) of 6", 1, b, 7, "abcdef");
  NP("6 \"##########\"", "_snprintf(NULL, 0) (_vscprintf)", 1, 0, 0, "abcdef");
  NP("-1 \"abcd\\x00#####\"", "options 0, 5 of 6", 0, b, 5, "abcdef");
  _set_invalid_parameter_handler(onivp);
#define NS(EXP, KEY, CALL) ivp = 0; *_errno() = 0; t_fill(b, '#', 16); r = CALL; T(EXP, KEY, "%d %A errno=%d handler=%d", r, 10, b, *_errno(), ivp)
  NS("3 \"abc\\x00######\" errno=0 handler=0", "sprintf_s(10) of 3", pfs(b, 10, "%s", "abc"));
  NS("-1 \"\\x00bcd#", "sprintf_s(4) of 6", pfs(b, 4, "%s", "abcdef"));
  NS(0, "_snprintf_s(5, _TRUNCATE) of 6", pfns(b, 5, (size_t)-1, "%s", "abcdef"));
  NS(0, "_snprintf_s(5, 3) of 6", pfns(b, 5, 3, "%s", "abcdef"));
  NS(0, "_snprintf_s(5, 9) of 6", pfns(b, 5, 9, "%s", "abcdef"));
  NS(0, "_snprintf_s(8, 9) of 6", pfns(b, 8, 9, "%s", "abcdef"));
  NS(0, "sprintf_s(NULL)", pfs(0, 10, "%s", "abc"));
  NS(0, "sprintf_s(fmt NULL)", pfs(b, 10, 0));
}
static void wides(void) { wchar_t w[64]; int r;
#define WF(EXP, KEY, O, N, ...) t_fill(w, 0x23, 32); r = wpf(O, w, N, __VA_ARGS__); T(EXP, "swprintf " KEY, "%d %W", r, 12, w)
  WF("9 L\"abc|wid|1\\x00\\u2323\\u2323\"", "%s is wide", 2, 64, L"%s|%.3s|%d", L"abc", L"wide", 1);
  WF("7 L\"nar|wid\\x00\\u2323\\u2323\\u2323\\u2323\"", "%S is narrow, %ls", 2, 64, L"%S|%ls", "nar", L"wid");
  WF("7 L\"nar|a|b\\x00\\u2323\\u2323\\u2323\\u2323\"", "%hs %c %C", 2, 64, L"%hs|%c|%C", "nar", L'a', 'b');
  WF("5 L\"\\u3042 1.5\\x00\\u2323\\u2323\\u2323\\u2323\\u2323\\u2323\"", "non-Latin %g", 2, 64, L"\u3042 %g", 1.5);
  WF("6 L\"(null)\\x00\\u2323\\u2323\\u2323\\u2323\\u2323\"", "%s NULL", 2, 64, L"%s", (wchar_t *)0);
  WF(0, "truncated, options 2", 2, 4, L"abcdef");
  WF(0, "truncated, options 0", 0, 4, L"abcdef");
  WF(0, "truncated, options 1", 1, 4, L"abcdef");
  WF(0, "%s with LEGACY_WIDE_SPECIFIERS", 4 | 2, 64, L"%s|%S", L"abc", "nar");
}
static void scans(void) { int i = -9, j = -9, n = -9, r; char s[32] = "", c = '?'; double d = -1; float f = -1; long long q = -9; short h = -9; wchar_t w[16] = L"";
  r = sf("12 34", "%d %d", &i, &j); T("2 12 34", "sscanf %d %d", "%d %d %d", r, i, j);
  r = sf("0x1f 010 7", "%i %i %d", &i, &j, &n); T("3 31 8 7", "sscanf %i", "%d %d %d %d", r, i, j, n);
  r = sf("-5,abc;", "%d,%[a-z];%n", &i, s, &n); T("2 -5 abc 7", "sscanf %[a-z] %n", "%d %d %s %d", r, i, s, n);
  r = sf("abc def", "%3s%s", s, s + 10); T("2 abc def", "sscanf %3s", "%d %s %s", r, s, s + 10);
  r = sf("1.5e3 2.25", "%lf %f", &d, &f); T("2 4097700000000000 4002000000000000", "sscanf %lf %f", "%d %B %B", r, d, (double)f);
  r = sf("inf nan -infinity", "%lf", &d); T("1 7ff0000000000000", "sscanf inf", "%d %B", r, d);
  r = sf("", "%d", &i); T("-1", "sscanf empty", "%d", r);
  r = sf("x", "%d", &i); T("0", "sscanf no match", "%d", r);
  r = sf("  x", "%c", &c); T("1 ' '", "sscanf %c takes a space", "%d '%c'", r, c);
  r = sf("  x", " %c", &c); T("1 'x'", "sscanf ' %c'", "%d '%c'", r, c);
  r = sf("12345", "%2d%*2d%d", &i, &j); T("2 12 5", "sscanf %*", "%d %d %d", r, i, j);
  r = sf("99999999999", "%d", &i); T(0, "sscanf %d overflow", "%d %d", r, i);
  r = sf("9223372036854775807", "%lld", &q); T("1 9223372036854775807", "sscanf %lld", "%d %D", r, q);
  r = sf("-7", "%I64d", &q); T("1 -7", "sscanf %I64d", "%d %D", r, q);
  r = sf("70000", "%hd", &h); T(0, "sscanf %hd wraps", "%d %d", r, h);
  r = sf("ff FF", "%x %X", &i, &j); T("2 255 255", "sscanf %x", "%d %d %d", r, i, j);
  r = sf("0xzz", "%x", &i); T(0, "sscanf 0xzz", "%d", r);
  r = sf("a]b", "%[]a]", s); T("1 a]", "sscanf %[]a]", "%d %s", r, s);
  r = sf("abc123", "%[^0-9]%d", s, &i); T("2 abc 123", "sscanf %[^0-9]", "%d %s %d", r, s, i);
  r = sf("5%", "%d%%%n", &i, &n); T("1 5 2", "sscanf %%", "%d %d %d", r, i, n);
  r = sf("wide", "%S", w); T("1 L\"wide\"", "sscanf %S", "%d %w", r, w);
  r = sf("1e", "%lf", &d); T(0, "sscanf 1e", "%d", r);
  r = sf("1,2,3", "%d,%d,%d,%d", &i, &j, &n, &n); T("3 1 2 3", "sscanf runs out", "%d %d %d %d", r, i, j, n);
  _set_invalid_parameter_handler(onivp);
  t_fill(s, '#', 8); r = sfs("abcdef", 100, "%s", s, 4u); T(0, "sscanf_s %s too small", "%d %A", r, 6, s);
  t_fill(s, '#', 8); r = sfs("abc", 100, "%s", s, 4u); T("1 \"abc\\x00##\"", "sscanf_s %s fits", "%d %A", r, 6, s);
  r = sfs("123456", 3, "%d", &i); T(0, "sscanf, buffer count 3", "%d %d", r, i);
  r = wsf(L"12 wide", L"%d %s", &i, w); T("2 12 L\"wide\"", "swscanf %s is wide", "%d %d %w", r, i, w);
  r = wsf(L"12 nar", L"%d %S", &i, s); T("2 12 nar", "swscanf %S is narrow", "%d %d %s", r, i, s);
}
double strtod(const char *, char **); float strtof(const char *, char **); long strtol(const char *, char **, int); unsigned long strtoul(const char *, char **, int);
long long strtoll(const char *, char **, int); unsigned long long strtoull(const char *, char **, int); int atoi(const char *); double atof(const char *); long long _atoi64(const char *); long atol(const char *);
double wcstod(const wchar_t *, wchar_t **); long wcstol(const wchar_t *, wchar_t **, int); unsigned long wcstoul(const wchar_t *, wchar_t **, int); int _wtoi(const wchar_t *); double _wtof(const wchar_t *); long long _wtoi64(const wchar_t *);
unsigned long long _strtoui64(const char *, char **, int); long long _strtoi64(const char *, char **, int);
static void conv(void) { char *e; wchar_t *we;
#define SD(EXP, S) *_errno() = 0; { const char *s_ = S; double d_ = strtod(s_, &e); T(EXP, "strtod " S, "%B +%d errno=%d", d_, (int)(e - s_), *_errno()); }
  SD("3ff8000000000000 +3 errno=0", "1.5") SD("3fb999999999999a +3 errno=0", "0.1") SD("7ff0000000000000 +5 errno=34", "1e309") SD("0000000000000000 +5 errno=34", "1e-400")
  SD("7fefffffffffffff +23 errno=0", "1.7976931348623157e+308") SD("0000000000000001 +6 errno=0", "5e-324") SD("0010000000000000 +23 errno=0", "2.2250738585072014e-308")
  SD("000fffffffffffff +23 errno=0", "2.2250738585072011e-308") SD("4340000000000000 +16 errno=0", "9007199254740993") SD("44b52d02c7e14af6 +4 errno=0", "1e23")
  SD("7ff0000000000000 +3 errno=0", "inf") SD("fff0000000000000 +9 errno=0", "-INFINITY") SD("7ff8000000000000 +3 errno=0", "nan") SD("4030800000000000 +6 errno=0", "0x10.8") SD("4000000000000000 +5 errno=0", "0x1p1")
  SD("0000000000000000 +0 errno=0", "abc") SD("0000000000000000 +0 errno=0", "") SD("3ff0000000000000 +1 errno=0", "1e") SD("3ff0000000000000 +1 errno=0", "1e+") SD("bfe0000000000000 +5 errno=0", "  -.5") SD("0000000000000000 +0 errno=0", ".") SD("8000000000000000 +2 errno=0", "-0")
  SD("3ff0000000000001 +52 errno=0", "1.00000000000000011102230246251565404236316680908204") SD("3ff0000000000000 +54 errno=0", "1.0000000000000001110223024625156540423631668090820312")
  *_errno() = 0; { float f = strtof("3.4028236e38", &e); T(0, "strtof 3.4028236e38", "%B errno=%d", (double)f, *_errno()); f = strtof("1e39", &e); T("7ff0000000000000 errno=34", "strtof 1e39", "%B errno=%d", (double)f, *_errno()); f = strtof("0.1", &e); T("3fb99999a0000000", "strtof 0.1", "%B", (double)f); }
#define SL(EXP, S, BASE) *_errno() = 0; { const char *s_ = S; long d_ = strtol(s_, &e, BASE); T(EXP, "strtol " S " " #BASE, "%d +%d errno=%d", (int)d_, (int)(e - s_), *_errno()); }
  SL("123 +3 errno=0", "123", 10) SL("-123 +6 errno=0", "  -123", 10) SL("31 +4 errno=0", "0x1f", 0) SL("8 +3 errno=0", "010", 0) SL("2147483647 +11 errno=34", "99999999999", 10) SL("-2147483648 +12 errno=34", "-99999999999", 10)
  SL("35 +1 errno=0", "z", 36) SL("0 +0 errno=0", "xyz", 10) SL("0 +1 errno=0", "0x", 16) SL("31 +4 errno=0", "0x1f", 16) SL("5 +3 errno=0", "101", 2)
  _set_invalid_parameter_handler(onivp); ivp = 0; SL(0, "1", 1) SL(0, "1", 37) T(0, "strtol base 1 and 37: handler", "%d", ivp);
#define SU(EXP, S, BASE) *_errno() = 0; { const char *s_ = S; unsigned long d_ = strtoul(s_, &e, BASE); T(EXP, "strtoul " S " " #BASE, "%u +%d errno=%d", (unsigned)d_, (int)(e - s_), *_errno()); }
  SU("4294967295 +2 errno=0", "-1", 10) SU("4294967295 +10 errno=0", "4294967295", 10) SU("4294967295 +10 errno=34", "4294967296", 10)
  *_errno() = 0; T("9223372036854775807 errno=34", "strtoll 9999999999999999999", "%D errno=%d", strtoll("9999999999999999999", &e, 10), *_errno());
  *_errno() = 0; T("18446744073709551615 errno=34", "strtoull 99999999999999999999", "%U errno=%d", strtoull("99999999999999999999", &e, 10), *_errno());
  T("-7", "_strtoi64", "%D", _strtoi64("-7", 0, 10)); T("18446744073709551615", "_strtoui64 ffff...", "%U", _strtoui64("ffffffffffffffff", 0, 16));
  T("42", "atoi  42abc", "%d", atoi("  42abc")); T("2147483647", "atoi overflow", "%d", atoi("99999999999")); T("-3", "atol", "%d", (int)atol("-3")); T("1234567890123", "_atoi64", "%D", _atoi64("1234567890123")); T("4004000000000000", "atof 2.5", "%B", atof("2.5"));
  { const wchar_t *s = L"1.5x"; double d = wcstod(s, &we); T("3ff8000000000000 +3", "wcstod", "%B +%d", d, (int)(we - s)); } T("-12", "wcstol", "%d", (int)wcstol(L"-12", 0, 10)); T("4294967295", "wcstoul", "%u", (unsigned)wcstoul(L"ffffffff", 0, 16));
  T("42", "_wtoi", "%d", _wtoi(L"42")); T("4004000000000000", "_wtof", "%B", _wtof(L"2.5")); T("-5", "_wtoi64", "%D", _wtoi64(L"-5"));
}
char *_itoa(int, char *, int); char *_ultoa(unsigned long, char *, int); char *_i64toa(long long, char *, int); wchar_t *_itow(int, wchar_t *, int); int _itoa_s(int, char *, size_t, int); char *_gcvt(double, int, char *); char *_ecvt(double, int, int *, int *); char *_fcvt(double, int, int *, int *); wchar_t *_i64tow(long long, wchar_t *, int); int _gcvt_s(char *, size_t, double, int);
static void toa(void) { char s[80]; wchar_t w[80]; int d, g;
  T("-42", "_itoa", "%s", _itoa(-42, s, 10)); T("ffffffd6", "_itoa -42 base 16", "%s", _itoa(-42, s, 16)); T("101010", "_itoa base 2", "%s", _itoa(42, s, 2)); T("-2147483648", "_itoa min", "%s", _itoa(0x80000000, s, 10));
  T("4294967295", "_ultoa", "%s", _ultoa(0xffffffff, s, 10)); T("-9223372036854775808", "_i64toa", "%s", _i64toa(1ull << 63, s, 10)); T("L\"-7\"", "_itow", "%w", _itow(-7, w, 10)); T("L\"zz\"", "_i64tow 36", "%w", _i64tow(1295, w, 36));
  _set_invalid_parameter_handler(onivp); ivp = 0; T("34", "_itoa_s too small", "%d", _itoa_s(1234, s, 4, 10)); T("1", "_itoa_s handler", "%d", ivp); T("0 1234", "_itoa_s fits", "%d %s", _itoa_s(1234, s, 5, 10), s);
  T("1.5", "_gcvt", "%s", _gcvt(1.5, 6, s)); T("1.e+010", "_gcvt 1e10", "%s", _gcvt(1e10, 6, s)); T("0.001", "_gcvt .001", "%s", _gcvt(.001, 6, s));
  { char *p = _ecvt(3.14159, 4, &d, &g); T("3142 1 0", "_ecvt", "%s %d %d", p, d, g); } { char *p = _fcvt(-3.14159, 2, &d, &g); T("314 1 1", "_fcvt", "%s %d %d", p, d, g); }
}
GROUPS({"printf integers", ints}, {"printf strings", strs}, {"printf floats", floats}, {"printf bounds", bounds}, {"wprintf", wides}, {"scanf", scans}, {"strtod strtol", conv}, {"itoa family", toa});
