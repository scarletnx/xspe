/* SPDX-License-Identifier: GPL-3.0-or-later
   ftlay.c: the lines of xmb's text (ftext.h), the same for each source of letters (ftext.c's FreeType, bfont.c's
   8x8 font): UTF-8, the widths, a line cut with "...", and the words wrapped into lines. */
#include "port.h"
#include "ftext.h"

#include <stdlib.h>
#include <string.h>

/* the next character of S (N bytes left) as a code point, and its length */
uint32_t ft_utf8(const unsigned char *s, int n, int *len)
{
	unsigned c = s[0];
	int k = c < 0x80 ? 1 : (c & 0xe0) == 0xc0 ? 2 : (c & 0xf0) == 0xe0 ? 3 : (c & 0xf8) == 0xf0 ? 4 : 0;
	if (!k || k > n) {
		*len = 1;
		return 0xfffd;
	}
	uint32_t cp = k == 1 ? c : c & (0xff >> (k + 1));
	for (int i = 1; i < k; i++) {
		if ((s[i] & 0xc0) != 0x80) {
			*len = 1;
			return 0xfffd;
		}
		cp = cp << 6 | (s[i] & 0x3f);
	}
	*len = k;
	return cp;
}

int ft_width(const char *s, int n, int face, int px)
{
	if (n < 0)
		n = (int)strlen(s);
	int w = 0;
	for (int i = 0; i < n;) {
		int len;
		uint32_t cp = ft_utf8((const unsigned char *)s + i, n - i, &len);
		w += ft_adv(cp, face, px);
		i += len;
	}
	return w;
}

static int ft_draw_fit_n(Canvas *c, int x, int y, int w, const char *s, int n, int face, int px, uint32_t col, int a)
{
	if (w <= 0)
		return 0;
	if (ft_width(s, n, face, px) <= w)
		return ft_draw(c, x, y, s, n, face, px, col, a);
	int dots = ft_width("...", 3, face, px), k = 0, used = 0;
	if (dots > w)
		return 0;
	while (k < n) {
		int len;
		uint32_t cp = ft_utf8((const unsigned char *)s + k, n - k, &len);
		int gw = ft_adv(cp, face, px);
		if (used + gw + dots > w)
			break;
		used += gw;
		k += len;
	}
	int d = ft_draw(c, x, y, s, k, face, px, col, a);
	return d + ft_draw(c, x + d, y, "...", 3, face, px, col, a);
}

int ft_draw_fit(Canvas *c, int x, int y, int w, const char *s, int face, int px, uint32_t col, int a)
{
	return ft_draw_fit_n(c, x, y, w, s, (int)strlen(s), face, px, col, a);
}

int ft_wrap_next(const char *s, int n, int pos, int w, int indent, int face, int px, int row_idx, FtWrapRow *out)
{
	if (!s)
		s = "";
	if (n < 0)
		n = (int)strlen(s);
	if (w <= 0)
		return -1;
	if (n == 0) {
		if (row_idx == 0) {
			if (out)
				*out = (FtWrapRow){0, 0, 0, 0};
			return 0;
		}
		return -1;
	}
	if (pos < 0 || pos >= n)
		return -1;
	int eff_indent = (row_idx > 0 && indent > 0 && w > 2 * indent) ? indent : 0;
	int rw = w - eff_indent;
	int i = pos, used = 0, last_sp = -1, last_sp_w = 0, cut = pos, cut_w = 0, overflow = 0, seen_nonspace = 0;
	while (i < n) {
		int len;
		uint32_t cp = ft_utf8((const unsigned char *)s + i, n - i, &len);
		int gw = ft_adv(cp, face, px);
		if (s[i] == ' ' && seen_nonspace && used <= rw)
			last_sp = i, last_sp_w = used;
		if (used + gw > rw) {
			overflow = 1;
			break;
		}
		if (s[i] != ' ')
			seen_nonspace = 1;
		used += gw;
		i += len;
		cut = i;
		cut_w = used;
	}
	int end, row_w, next;
	if (!overflow) {
		end = n;
		row_w = used;
		next = n;
	} else if (last_sp > pos) {
		end = last_sp;
		row_w = last_sp_w;
		next = last_sp;
		while (next < n && s[next] == ' ')
			next++;
	} else if (cut > pos) {
		end = cut;
		row_w = cut_w;
		next = cut;
	} else {
		/* even one glyph is wider than RW: advance by one UTF-8 code point so wrapping terminates cleanly */
		int len;
		uint32_t cp = ft_utf8((const unsigned char *)s + pos, n - pos, &len);
		end = pos + len;
		row_w = ft_adv(cp, face, px);
		next = end;
	}
	if (out) {
		out->off = pos;
		out->len = end - pos;
		out->indent = eff_indent;
		out->w = row_w;
	}
	return next;
}

int ft_wrap_count(const char *s, int n, int w, int indent, int face, int px)
{
	if (!s)
		s = "";
	if (n < 0)
		n = (int)strlen(s);
	if (w <= 0 || n == 0)
		return 1;
	int pos = 0, rows = 0;
	for (;;) {
		int next = ft_wrap_next(s, n, pos, w, indent, face, px, rows, NULL);
		if (next < 0)
			break;
		rows++;
		if (next >= n)
			break;
		pos = next;
	}
	return rows > 0 ? rows : 1;
}

int ft_wrap_byte_row(const char *s, int n, int byte_off, int w, int indent, int face, int px)
{
	if (byte_off <= 0 || w <= 0)
		return 0;
	if (!s)
		s = "";
	if (n < 0)
		n = (int)strlen(s);
	if (n == 0)
		return 0;
	int pos = 0, ridx = 0;
	for (;;) {
		int next = ft_wrap_next(s, n, pos, w, indent, face, px, ridx, NULL);
		if (next < 0)
			return ridx > 0 ? ridx - 1 : 0;
		if (byte_off < next || next >= n)
			return ridx;
		pos = next;
		ridx++;
	}
}

int ft_wrap_row_at(const char *s, int n, int target_sub, int w, int indent, int face, int px, FtWrapRow *out)
{
	if (target_sub < 0 || w <= 0)
		return 0;
	if (!s)
		s = "";
	if (n < 0)
		n = (int)strlen(s);
	int pos = 0, ridx = 0;
	for (;;) {
		FtWrapRow wr;
		int next = ft_wrap_next(s, n, pos, w, indent, face, px, ridx, &wr);
		if (next < 0)
			return 0;
		if (ridx == target_sub) {
			if (out)
				*out = wr;
			return 1;
		}
		if (n == 0 || next >= n)
			return 0;
		pos = next;
		ridx++;
	}
}

static int draw_wrap_impl(Canvas *c, int x, int y, int w, const char *s, int face, int px, uint32_t col, int a,
			  int maxlines, int centre)
{
	int lh = ft_line(face, px), y0 = y, lines = 0;
	if (w <= 0)
		return 0;
	while (*s) {
		const char *nl = strchr(s, '\n');
		int n = nl ? (int)(nl - s) : (int)strlen(s);
		int pos = 0, ridx = 0;
		FtWrapRow wr;
		int next;
		while ((next = ft_wrap_next(s, n, pos, w, 0, face, px, ridx, &wr)) >= 0) {
			lines++;
			if (maxlines && lines == maxlines && next < n) {
				int dx = centre ? x + (w - ft_draw_fit_n(NULL, 0, 0, w, s + wr.off, n - wr.off, face,
									 px, col, a)) / 2
						: x;
				ft_draw_fit_n(c, dx, y, w, s + wr.off, n - wr.off, face, px, col, a);
				return y + lh - y0;
			}
			int dx = centre ? x + (w - wr.w) / 2 : x;
			if (wr.len > 0)
				ft_draw(c, dx, y, s + wr.off, wr.len, face, px, col, a);
			y += lh;
			if (n == 0 || next >= n)
				break;
			pos = next;
			ridx++;
		}
		s += n;
		if (*s == '\n')
			s++;
	}
	return y - y0;
}

int ft_draw_wrap(Canvas *c, int x, int y, int w, const char *s, int face, int px, uint32_t col, int a,
		 int maxlines)
{
	return draw_wrap_impl(c, x, y, w, s, face, px, col, a, maxlines, 0);
}

int ft_draw_wrap_centre(Canvas *c, int x, int y, int w, const char *s, int face, int px, uint32_t col, int a,
			int maxlines)
{
	return draw_wrap_impl(c, x, y, w, s, face, px, col, a, maxlines, 1);
}

/* ---- shared scrollable wrapped-lines viewport ---- */

static int wview_ensure(FtWrapView *v, int need)
{
	if (need <= v->cap)
		return 1;
	int cap = v->cap ? v->cap : 64;
	while (cap < need)
		cap *= 2;
	int *p = realloc(v->prefix, (size_t)cap * sizeof *p);
	if (!p)
		return 0;
	v->prefix = p;
	v->cap = cap;
	return 1;
}

void ft_wview_init(FtWrapView *v)
{
	memset(v, 0, sizeof *v);
	v->follow = 1;
	v->view_rows = 1;
}

void ft_wview_free(FtWrapView *v)
{
	free(v->prefix);
	memset(v, 0, sizeof *v);
	v->follow = 1;
	v->view_rows = 1;
}

void ft_wview_reset(FtWrapView *v)
{
	v->follow = 1;
	v->top_vrow = 0;
	v->anchor_line = 0;
	v->anchor_byte = 0;
}

int ft_wview_find(const FtWrapView *v, int n, int vrow, int *out_sub)
{
	if (n <= 0 || !v->prefix || vrow <= 0) {
		if (out_sub)
			*out_sub = 0;
		return 0;
	}
	if (n > v->cached_n)
		n = v->cached_n;
	if (n <= 0) {
		if (out_sub)
			*out_sub = 0;
		return 0;
	}
	if (vrow >= v->prefix[n]) {
		int last = n - 1;
		int sub = v->prefix[n] - v->prefix[last] - 1;
		if (out_sub)
			*out_sub = sub > 0 ? sub : 0;
		return last;
	}
	int lo = 0, hi = n - 1;
	while (lo < hi) {
		int mid = lo + (hi - lo) / 2;
		if (v->prefix[mid + 1] <= vrow)
			lo = mid + 1;
		else
			hi = mid;
	}
	if (out_sub)
		*out_sub = vrow - v->prefix[lo];
	return lo;
}

int ft_wview_at_end(const FtWrapView *v)
{
	int max_top = v->total_rows > v->view_rows ? v->total_rows - v->view_rows : 0;
	return v->follow || v->top_vrow >= max_top;
}

void ft_wview_sync(FtWrapView *v, FtLineFn get_line, void *ctx, int n, uint64_t dropped, uint64_t clear_gen,
		   int w, int indent, int face, int px, int view_rows)
{
	if (n < 0)
		n = 0;
	if (v->clear_gen != clear_gen) {
		v->cached_n = 0;
		v->dropped = dropped;
		v->clear_gen = clear_gen;
		v->follow = 1;
		v->top_vrow = 0;
		v->anchor_line = 0;
		v->anchor_byte = 0;
	} else if (dropped > v->dropped) {
		uint64_t diff = dropped - v->dropped;
		if (diff >= (uint64_t)v->cached_n) {
			v->cached_n = 0;
			if (!v->follow)
				v->anchor_line = 0, v->anchor_byte = 0;
		} else {
			int d = (int)diff;
			int remain = v->cached_n - d;
			int base = v->prefix[d];
			for (int i = 0; i <= remain; i++)
				v->prefix[i] = v->prefix[i + d] - base;
			v->cached_n = remain;
			if (!v->follow) {
				if (v->anchor_line >= d)
					v->anchor_line -= d;
				else
					v->anchor_line = 0, v->anchor_byte = 0;
			}
		}
		v->dropped = dropped;
	}
	if (v->w != w || v->indent != indent || v->face != face || v->px != px) {
		v->w = w;
		v->indent = indent;
		v->face = face;
		v->px = px;
		v->cached_n = 0;
	}
	if (!wview_ensure(v, n + 1)) {
		v->total_rows = 0;
		v->top_vrow = 0;
		return;
	}
	if (v->cached_n > n)
		v->cached_n = n;
	v->prefix[0] = 0;
	for (int i = v->cached_n; i < n; i++) {
		const char *line = get_line ? get_line(ctx, i) : "";
		int cnt = ft_wrap_count(line ? line : "", -1, w, indent, face, px);
		v->prefix[i + 1] = v->prefix[i] + cnt;
		v->wrap_ops++;
	}
	v->cached_n = n;
	v->total_rows = n > 0 ? v->prefix[n] : 0;
	v->view_rows = view_rows > 0 ? view_rows : 1;
	int max_top = v->total_rows > v->view_rows ? v->total_rows - v->view_rows : 0;
	if (v->follow || n == 0) {
		v->top_vrow = max_top;
	} else {
		if (v->anchor_line < 0)
			v->anchor_line = 0, v->anchor_byte = 0;
		else if (v->anchor_line >= n)
			v->anchor_line = n - 1, v->anchor_byte = 0;
		const char *aline = get_line ? get_line(ctx, v->anchor_line) : "";
		int sub = ft_wrap_byte_row(aline ? aline : "", -1, v->anchor_byte, w, indent, face, px);
		int target = v->prefix[v->anchor_line] + sub;
		if (target > max_top)
			target = max_top;
		if (target < 0)
			target = 0;
		v->top_vrow = target;
	}
}

void ft_wview_scroll(FtWrapView *v, FtLineFn get_line, void *ctx, int n, int delta)
{
	int max_top = v->total_rows > v->view_rows ? v->total_rows - v->view_rows : 0;
	int nt = v->top_vrow + delta;
	if (nt < 0)
		nt = 0;
	if (nt > max_top)
		nt = max_top;
	v->top_vrow = nt;
	if (nt >= max_top) {
		v->follow = 1;
		return;
	}
	v->follow = 0;
	int sub = 0;
	int li = ft_wview_find(v, n, nt, &sub);
	v->anchor_line = li;
	FtWrapRow wr;
	const char *line = (get_line && li >= 0 && li < n) ? get_line(ctx, li) : "";
	v->anchor_byte = ft_wrap_row_at(line ? line : "", -1, sub, v->w, v->indent, v->face, v->px, &wr) ? wr.off : 0;
}

void ft_wview_home(FtWrapView *v, FtLineFn get_line, void *ctx, int n)
{
	(void)get_line;
	(void)ctx;
	(void)n;
	int max_top = v->total_rows > v->view_rows ? v->total_rows - v->view_rows : 0;
	v->top_vrow = 0;
	v->anchor_line = 0;
	v->anchor_byte = 0;
	v->follow = (max_top == 0);
}

void ft_wview_end(FtWrapView *v)
{
	int max_top = v->total_rows > v->view_rows ? v->total_rows - v->view_rows : 0;
	v->top_vrow = max_top;
	v->follow = 1;
}
