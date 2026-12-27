/* SPDX-License-Identifier: GPL-3.0-or-later
   c_messages.c: deterministic golden test for tools/gui/ftlay.c's shared UTF-8 line wrapping and FtWrapView
   (used by xmb.c on Android, iOS, macOS, MS-DOS and SDL). Covers narrow/wide widths, long paths, exact-width
   lines, empty lines, UTF-8 multi-byte boundaries, hanging indent, follow-the-end, width change while scrolled,
   and 20,000-line incremental caching + drop handling. */
#include "ftext.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static void show_wrap(const char *label, const char *s, int w, int indent, int px)
{
	int n = (int)strlen(s);
	int cnt = ft_wrap_count(s, n, w, indent, FT_MONO, px);
	printf("%s rows=%d\n", label, cnt);
	int pos = 0, ridx = 0, bad = 0;
	FtWrapRow wr;
	int next;
	while ((next = ft_wrap_next(s, n, pos, w, indent, FT_MONO, px, ridx, &wr)) >= 0) {
		if (wr.len > 0 && (((unsigned char)s[wr.off] & 0xc0) == 0x80))
			bad = 1;
		if (next < n && (((unsigned char)s[next] & 0xc0) == 0x80))
			bad = 1;
		printf("  r%d ind=%d [%.*s]\n", ridx, wr.indent, wr.len, s + wr.off);
		if (n == 0 || next >= n)
			break;
		pos = next;
		ridx++;
	}
	if (bad)
		printf("  UTF8_SPLIT_ERROR\n");
}

typedef struct {
	const char **lines;
	int n;
} LineBuf;

static const char *get_buf_line(void *ctx, int i)
{
	const LineBuf *b = ctx;
	return (i >= 0 && i < b->n) ? b->lines[i] : "";
}

static void show_view(const char *tag, FtWrapView *v, const LineBuf *b)
{
	int sub = 0;
	int li = ft_wview_find(v, b->n, v->top_vrow, &sub);
	FtWrapRow wr = {0, 0, 0, 0};
	if (li < b->n)
		ft_wrap_row_at(b->lines[li], -1, sub, v->w, v->indent, v->face, v->px, &wr);
	printf("%s n=%d total=%d top=%d follow=%d anchor=%d:%d first=[%.*s]\n", tag, b->n, v->total_rows, v->top_vrow,
	       v->follow, v->anchor_line, v->anchor_byte, wr.len, li < b->n ? b->lines[li] + wr.off : "");
}

int main(int argc, char **argv)
{
	(void)argc;
	(void)argv;
	/* bfont.c at px=12: 8 px per glyph, hanging indent = 2 * 8 = 16 px */
	int px = 12;
	int ind = 2 * ft_adv(' ', FT_MONO, px);

	/* 1. Empty line, exact width (20 chars = 160 px), exact + 1 */
	show_wrap("empty", "", 160, ind, px);
	show_wrap("exact-160", "0123456789abcdefghij", 160, ind, px);
	show_wrap("exact+1", "0123456789abcdefghijX", 160, ind, px);

	/* 2. Long compiler error path: narrow (160 px = 20 cols) vs wide (960 px = 120 cols) */
	const char *err =
		"the C compiler cannot make a program of CMakeFiles/CMakeTmp/very_long_build_dir/cctest.c: exit status 134";
	show_wrap("path-narrow", err, 160, ind, px);
	show_wrap("path-wide", err, 960, ind, px);

	/* 3. UTF-8 multi-byte sequences at wrap boundary (2-, 3-, 4-byte code points) */
	const char *utf8 = "aaa\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9"
			   "b\xe2\x80\xba\xe2\x80\xba\xe2\x80\xba\xe2\x80\xba"
			   "\xf0\x9f\x98\x80\xf0\x9f\x98\x80";
	int un = (int)strlen(utf8);
	int pos = 0, ridx = 0, total_b = 0, bad = 0, next;
	FtWrapRow wr;
	printf("utf8-narrow rows=%d", ft_wrap_count(utf8, un, 64, ind, FT_MONO, px));
	while ((next = ft_wrap_next(utf8, un, pos, 64, ind, FT_MONO, px, ridx, &wr)) >= 0) {
		if (wr.len > 0 && (((unsigned char)utf8[wr.off] & 0xc0) == 0x80))
			bad = 1;
		if (next < un && (((unsigned char)utf8[next] & 0xc0) == 0x80))
			bad = 1;
		total_b += wr.len;
		printf(" %d", wr.len);
		if (next >= un)
			break;
		pos = next;
		ridx++;
	}
	printf(" total=%d/%d bad=%d\n", total_b, un, bad);

	/* 4. Small log: scroll, follow-the-end, width change while scrolled */
	const char *small_init[12] = {
		"[1/10] Check for working C compiler",
		"",
		"the C compiler cannot make a program of /data/user/0/dev.xspe.gui/files/src/build-kit/ps3.hle/CMakeFiles/cctest.c: exit status 134",
		"[2/10] alpha beta gamma delta",
		"[3/10] epsilon zeta eta theta",
		"[4/10] iota kappa lambda mu",
		"[5/10] nu xi omicron pi",
		"[6/10] rho sigma tau upsilon",
		"[7/10] phi chi psi omega",
		"[8/10] final line",
		"[9/10] appended one",
		"[10/10] appended two",
	};
	LineBuf lb = {small_init, 10};
	FtWrapView v;
	ft_wview_init(&v);
	ft_wview_sync(&v, get_buf_line, &lb, lb.n, 0, 0, 1200, ind, FT_MONO, px, 5);
	show_view("wide-init", &v, &lb);
	/* Append 2 lines while following */
	uint64_t ops0 = v.wrap_ops;
	lb.n = 12;
	ft_wview_sync(&v, get_buf_line, &lb, lb.n, 0, 0, 1200, ind, FT_MONO, px, 5);
	printf("append-wraps=%llu\n", (unsigned long long)(v.wrap_ops - ops0));
	show_view("wide-follow", &v, &lb);
	/* Scroll to line 2 (the long error path) */
	ft_wview_home(&v, get_buf_line, &lb, lb.n);
	ft_wview_scroll(&v, get_buf_line, &lb, lb.n, 2);
	show_view("wide-scrolled", &v, &lb);
	/* Narrow width (200 px = 25 cols) while scrolled */
	ft_wview_sync(&v, get_buf_line, &lb, lb.n, 0, 0, 200, ind, FT_MONO, px, 5);
	show_view("narrow-scrolled", &v, &lb);
	/* Scroll down 2 visual rows into continuation of line 2, then widen and narrow back */
	ft_wview_scroll(&v, get_buf_line, &lb, lb.n, 2);
	show_view("narrow-cont", &v, &lb);
	ft_wview_sync(&v, get_buf_line, &lb, lb.n, 0, 0, 1200, ind, FT_MONO, px, 5);
	show_view("wide-restored", &v, &lb);
	ft_wview_sync(&v, get_buf_line, &lb, lb.n, 0, 0, 200, ind, FT_MONO, px, 5);
	show_view("narrow-restored", &v, &lb);
	ft_wview_end(&v);
	show_view("narrow-end", &v, &lb);
	ft_wview_free(&v);

	/* 5. 20,000-line log (FE_MAXLOG): verify zero re-wraps per steady frame, O(delta) on append, O(0) on drop */
	enum { BIG = 20000 };
	const char **big = malloc((size_t)(BIG + 10) * sizeof *big);
	for (int i = 0; i < BIG + 10; i++)
		big[i] = (i % 7 == 0) ? err : (i % 5 == 0) ? "" : "short build line";
	LineBuf bigb = {big, BIG};
	ft_wview_init(&v);
	ft_wview_sync(&v, get_buf_line, &bigb, bigb.n, 0, 0, 200, ind, FT_MONO, px, 24);
	uint64_t after_init = v.wrap_ops;
	/* 50 steady frames + scrolling must do 0 re-wraps */
	for (int f = 0; f < 50; f++)
		ft_wview_sync(&v, get_buf_line, &bigb, bigb.n, 0, 0, 200, ind, FT_MONO, px, 24);
	ft_wview_scroll(&v, get_buf_line, &bigb, bigb.n, -500);
	for (int f = 0; f < 10; f++)
		ft_wview_sync(&v, get_buf_line, &bigb, bigb.n, 0, 0, 200, ind, FT_MONO, px, 24);
	uint64_t steady_wraps = v.wrap_ops - after_init;
	/* Append 7 lines -> exactly 7 wraps */
	bigb.n = BIG + 7;
	ft_wview_sync(&v, get_buf_line, &bigb, bigb.n, 0, 0, 200, ind, FT_MONO, px, 24);
	uint64_t append7_wraps = v.wrap_ops - after_init;
	int anchor_before_drop = v.anchor_line;
	/* Drop oldest 5000 lines (FE_MAXLOG trim) and append 3 lines -> only 3 wraps, anchor shifts by -5000 */
	memmove(big, big + 5000, (size_t)(bigb.n - 5000) * sizeof *big);
	bigb.n = bigb.n - 5000 + 3;
	uint64_t before_drop = v.wrap_ops;
	ft_wview_sync(&v, get_buf_line, &bigb, bigb.n, 5000, 0, 200, ind, FT_MONO, px, 24);
	uint64_t drop_wraps = v.wrap_ops - before_drop;
	printf("big20k init=%llu steady=%llu append7=%llu drop_wraps=%llu anchor_shift=%d\n",
	       (unsigned long long)after_init, (unsigned long long)steady_wraps, (unsigned long long)append7_wraps,
	       (unsigned long long)drop_wraps, anchor_before_drop - v.anchor_line);
	ft_wview_free(&v);
	free(big);
	return 0;
}
