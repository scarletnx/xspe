// LIBS: -lucrtbase
/* rename onto a file that exists, and onto itself */
#include "t.h"
#include <stdio.h>
#include <errno.h>
static void put(const char *n, const char *s) { FILE *f = fopen(n, "wb"); fputs(s, f); fclose(f); }
static const char *get(const char *n) { static char b[64]; FILE *f = fopen(n, "rb"); if (!f) return "(none)"; size_t k = fread(b, 1, 63, f); b[k] = 0; fclose(f); return k ? b : "(empty)"; }
static void ex(void) { put("cr_a.txt", "aaa"); put("cr_b.txt", "bbb"); T("nz", "rename onto a file that exists fails", "%p", (void *)(intptr_t)(rename("cr_a.txt", "cr_b.txt") != 0)); T("bbb", "that file is unchanged", "%s", get("cr_b.txt")); T("aaa", "the source too", "%s", get("cr_a.txt")); }
static void se(void) { put("cr_c.txt", "ccc"); int r = rename("cr_c.txt", "cr_c.txt"); T(0, "rename onto itself", "%d", r); T("ccc", "it keeps its content", "%s", get("cr_c.txt")); }
static void tx(void) { FILE *f = fopen("cr_t.txt", "w"); fputs("a\nb\n", f); fclose(f); f = fopen("cr_t.txt", "rb"); char b[16] = ""; size_t n = fread(b, 1, 15, f); fclose(f); T("6 \"a\\r\\nb\\r\\n\"", "text written, read as binary", "%d %a", (int)n, b); f = fopen("cr_t2.txt", "wb"); fputs("a\r\nb\r\n", f); fclose(f); f = fopen("cr_t2.txt", "r"); memset(b, 0, 16); n = fread(b, 1, 15, f); fclose(f); T("4 \"a\\nb\\n\"", "CR LF read as text", "%d %a", (int)n, b); }
static void ap(void) { put("cr_p.txt", "abc"); FILE *f = fopen("cr_p.txt", "a"); fputs("de", f); fclose(f); T("abcde", "fopen \"a\" appends", "%s", get("cr_p.txt")); f = fopen("cr_p.txt", "r+"); fseek(f, 1, SEEK_SET); fputs("X", f); fclose(f); T("aXcde", "fopen \"r+\" writes in place", "%s", get("cr_p.txt")); }
GROUPS({"rename, exists", ex}, {"rename, itself", se}, {"text mode", tx}, {"append", ap});
