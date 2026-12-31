/* cbcrt.c - what cbcaot_mop's translation does not do itself: floating point, atomics, system calls.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Compiled by xcc into the image of an executable for a machine of tools/cbcaot/machs.lisp. mopaot.lisp calls
 * __cbcrt_op with the program's registers, the bitcode instruction to do and the stack pointer at the entry; it runs
 * on registers of its own, and may use no instruction that comes back here: no floating point, no atomics, no
 * __xcc_sys, and no division by 0. The semantics are src/isa/cbc's (float.lisp, atomic.lisp, sys.lisp).
 *
 * One thread: an atomic access is a plain one. */

typedef unsigned long long u64;
typedef long long s64;
typedef unsigned char u8;
typedef unsigned long uptr;

/* written by the tool (write-file): the system (0 none, 1 Linux), how an error shows (0 -errno, 1 a flag),
 * the machine's word in bits, the first free address, where argc is from the entry's register, Linux's open flags on the
 * machine, the numbers in the order of N_... */
u64 __cbcrt_os[33] = {1};
enum { OS, ERR, WORD, FREE, ARGC, CREAT, EXCL, TRUNC, APPEND, NUM };
enum { N_EXIT, N_READ, N_WRITE, N_OPEN, N_OPENAT, N_CLOSE, N_LSEEK, N_UNLINK, N_UNLINKAT, N_BRK, N_GETPID, N_CLOCK, N_LLSEEK, N_CLOCK64 };

/* a machine with no system: the output and the status stay in memory, under these names */
char __cbcrt_console[4096] = {0};
u64 __cbcrt_console_n = 0;
u64 __cbcrt_status = ~0ull;

static u64 brk_now;

/* its body is the translator's (raw-call): args[0] the number, args[1..6]; the result to args[0], the flag to args[1] */
__attribute__((noinline)) void __cbcrt_raw(u64 *args) { args[0] = args[1]; }

static s64 __cbcrt_call5(int n, u64 a, u64 b, u64 c, u64 d, u64 e)
{
	u64 v[7];
	s64 r;
	if (__cbcrt_os[NUM + n] == ~0ull)
		return -38;
	v[0] = __cbcrt_os[NUM + n]; v[1] = a; v[2] = b; v[3] = c; v[4] = d; v[5] = e; v[6] = 0;
	__cbcrt_raw(v);
	r = (s64)v[0];
	if (__cbcrt_os[WORD] == 32) {
		r = (s64)(int)(unsigned)v[0];
		v[1] = (unsigned)v[1];
	}
	if (__cbcrt_os[ERR] == 1 && v[1] != 0 && r > 0)
		r = -r;
	return r;
}

static s64 __cbcrt_call(int n, u64 a, u64 b, u64 c, u64 d) { return __cbcrt_call5(n, a, b, c, d, 0); }

static void __cbcrt_exit(int status)
{
	__cbcrt_status = (u64)(unsigned)status;
	if (__cbcrt_os[OS] == 1)
		__cbcrt_call(N_EXIT, (u64)status, 0, 0, 0);
	for (;;)
		;
}

/* ---- memory of W bits at an address -------------------------------------------------------------- */

static u64 __cbcrt_get(u64 a, int w)
{
	void *p = (void *)(uptr)a;
	switch (w) {
	case 8: return *(u8 *)p;
	case 16: return *(unsigned short *)p;
	case 32: return *(unsigned *)p;
	default: return *(u64 *)p;
	}
}

static void __cbcrt_put(u64 a, int w, u64 v)
{
	void *p = (void *)(uptr)a;
	switch (w) {
	case 8: *(u8 *)p = (u8)v; break;
	case 16: *(unsigned short *)p = (unsigned short)v; break;
	case 32: *(unsigned *)p = (unsigned)v; break;
	default: *(u64 *)p = v;
	}
}

/* ---- floating point: IEEE 754 binary32 and binary64, to nearest, ties to even --------------------- */

/* a number is m / 2^63 * 2^e with bit 63 of m set, or 0 with m 0; its class apart */
struct num { u64 m; int e, neg, inf, nan; };

static int __cbcrt_mb(int w) { return w == 32 ? 23 : 52; }
static int __cbcrt_bias(int w) { return w == 32 ? 127 : 1023; }

static u64 __cbcrt_shr(u64 m, int n) /* what goes out stays as the lowest bit */
{
	if (n <= 0) return m;
	if (n > 63) return m != 0;
	return (m >> n) | ((m << (64 - n)) != 0);
}

static void __cbcrt_norm(struct num *x)
{
	if (x->m == 0) return;
	while (!(x->m >> 63)) { x->m <<= 1; x->e--; }
}

static void __cbcrt_open(struct num *x, u64 v, int w)
{
	int mb = __cbcrt_mb(w), be = (int)(v >> mb) & (w == 32 ? 255 : 2047);
	u64 f = v & ((1ull << mb) - 1);
	x->neg = (int)(v >> (w - 1)) & 1;
	x->inf = x->nan = 0;
	if (be == (w == 32 ? 255 : 2047)) {
		if (f) x->nan = 1; else x->inf = 1;
		x->m = 0; x->e = 0;
		return;
	}
	if (be) f |= 1ull << mb; else be = 1;
	x->m = f << (63 - mb);
	x->e = be - __cbcrt_bias(w);
	__cbcrt_norm(x);
}

static u64 __cbcrt_inf(int neg, int w)
{
	return ((u64)neg << (w - 1)) | ((u64)(w == 32 ? 255 : 2047) << __cbcrt_mb(w));
}

static u64 __cbcrt_close(struct num *x, int w)
{
	int mb = __cbcrt_mb(w), be = x->e + __cbcrt_bias(w);
	u64 m = x->m, keep, rest, v = 0;
	if (x->inf) return __cbcrt_inf(x->neg, w);
	if (m) {
		if (be >= (w == 32 ? 255 : 2047)) return __cbcrt_inf(x->neg, w);
		if (be <= 0) { m = __cbcrt_shr(m, 1 - be); be = 1; }
		keep = m >> (63 - mb);
		rest = m << (mb + 1);
		if (rest > 1ull << 63 || (rest == 1ull << 63 && (keep & 1))) keep++;
		/* the leading 1 adds one to the exponent, and so does a carry out of the fraction */
		v = ((u64)(be - 1) << mb) + keep;
	}
	return ((u64)x->neg << (w - 1)) | v;
}

static u64 __cbcrt_bad(int w) { return w == 32 ? 0xFFC00000ull : 0xFFF8000000000000ull; }
static u64 __cbcrt_quiet(u64 v, int w) { return v | (1ull << (__cbcrt_mb(w) - 1)); }

static u64 __cbcrt_add(u64 a, u64 b, int w, int sub)
{
	struct num x, y, t;
	__cbcrt_open(&x, a, w); __cbcrt_open(&y, b, w);
	if (x.nan) return __cbcrt_quiet(a, w);
	if (y.nan) return __cbcrt_quiet(b, w);
	y.neg ^= sub;
	if (x.inf) return y.inf && x.neg != y.neg ? __cbcrt_bad(w) : __cbcrt_close(&x, w);
	if (y.inf) return __cbcrt_close(&y, w);
	if (x.m == 0 && y.m == 0) { x.neg &= y.neg; return __cbcrt_close(&x, w); }
	if (x.m == 0) return __cbcrt_close(&y, w);
	if (y.m == 0) return __cbcrt_close(&x, w);
	if (x.e < y.e || (x.e == y.e && x.m < y.m)) { t = x; x = y; y = t; }
	x.m >>= 1; /* 11 bits and more are free below: nothing is lost */
	y.m = __cbcrt_shr(y.m >> 1, x.e - y.e);
	x.e++;
	if (x.neg == y.neg) x.m += y.m; else x.m -= y.m;
	if (x.m == 0) { x.neg = 0; return __cbcrt_close(&x, w); }
	__cbcrt_norm(&x);
	return __cbcrt_close(&x, w);
}

static u64 __cbcrt_mul(u64 a, u64 b, int w)
{
	struct num x, y;
	u64 h, l, p, q, mid;
	__cbcrt_open(&x, a, w); __cbcrt_open(&y, b, w);
	if (x.nan) return __cbcrt_quiet(a, w);
	if (y.nan) return __cbcrt_quiet(b, w);
	x.neg ^= y.neg;
	if (x.inf || y.inf) {
		if ((!x.inf && x.m == 0) || (!y.inf && y.m == 0)) return __cbcrt_bad(w);
		return __cbcrt_inf(x.neg, w);
	}
	if (x.m == 0 || y.m == 0) { x.m = 0; return __cbcrt_close(&x, w); }
	p = (x.m >> 32) * (y.m & 0xFFFFFFFFull);
	q = (x.m & 0xFFFFFFFFull) * (y.m >> 32);
	l = (x.m & 0xFFFFFFFFull) * (y.m & 0xFFFFFFFFull);
	mid = (l >> 32) + (p & 0xFFFFFFFFull) + (q & 0xFFFFFFFFull);
	h = (x.m >> 32) * (y.m >> 32) + (p >> 32) + (q >> 32) + (mid >> 32);
	x.m = h | (((mid << 32) | (l & 0xFFFFFFFFull)) != 0);
	x.e += y.e + 1;
	__cbcrt_norm(&x);
	return __cbcrt_close(&x, w);
}

static u64 __cbcrt_div(u64 a, u64 b, int w)
{
	struct num x, y;
	u64 r, q = 0;
	int i;
	__cbcrt_open(&x, a, w); __cbcrt_open(&y, b, w);
	if (x.nan) return __cbcrt_quiet(a, w);
	if (y.nan) return __cbcrt_quiet(b, w);
	x.neg ^= y.neg;
	if (x.inf) return y.inf ? __cbcrt_bad(w) : __cbcrt_inf(x.neg, w);
	if (y.inf) { x.m = 0; return __cbcrt_close(&x, w); }
	if (y.m == 0) return x.m == 0 ? __cbcrt_bad(w) : __cbcrt_inf(x.neg, w);
	if (x.m == 0) return __cbcrt_close(&x, w);
	/* 62 bits of the quotient, and whether there is more; the low bits of both are 0 */
	r = x.m >> 1; y.m >>= 1;
	for (i = 0; i < 62; i++) {
		q <<= 1;
		if (r >= y.m) { r -= y.m; q |= 1; }
		r <<= 1;
	}
	x.m = (q << 2) | (r != 0);
	x.e -= y.e;
	__cbcrt_norm(&x);
	return __cbcrt_close(&x, w);
}

static u64 __cbcrt_sqrt(u64 a, int w)
{
	struct num x;
	u64 m, s = 0, q = 0, r, t;
	__cbcrt_open(&x, a, w);
	if (x.nan) return __cbcrt_quiet(a, w);
	if (x.m == 0 && !x.inf) return a;
	if (x.neg) return __cbcrt_bad(w);
	if (x.inf) return a;
	/* a digit at a time: m in [1, 4) with 52 bits after the point, q its root with 53 */
	m = x.m >> 11;
	if (x.e & 1) { m <<= 1; x.e--; }
	m <<= 1;
	for (r = 1ull << 53; r; r >>= 1) {
		t = s + r;
		if (t <= m) { s = t + r; m -= t; q += r; }
		m <<= 1;
	}
	x.m = (q << 10) | (m != 0);
	x.e >>= 1;
	__cbcrt_norm(&x);
	return __cbcrt_close(&x, w);
}

/* bit 0 equal, bit 1 less; 0 where either is a NaN */
static int __cbcrt_cmp(u64 a, u64 b, int w)
{
	u64 top = 1ull << (w - 1), inf = __cbcrt_inf(0, w), x = a & (top - 1), y = b & (top - 1);
	if (x > inf || y > inf) return 0;
	if ((x | y) == 0 || a == b) return 1;
	if ((a ^ b) & top) return a & top ? 2 : 0;
	return (a & top ? x > y : x < y) ? 2 : 0;
}

static u64 __cbcrt_from_int(u64 v, int is_signed, int w)
{
	struct num x;
	x.neg = is_signed && (v >> 63);
	x.inf = x.nan = 0;
	x.m = x.neg ? 0 - v : v;
	x.e = 63;
	__cbcrt_norm(&x);
	return __cbcrt_close(&x, w);
}

static u64 __cbcrt_to_int(u64 v, int is_signed, int w)
{
	struct num x;
	u64 r;
	__cbcrt_open(&x, v, w);
	if (x.nan) return 0;
	if (x.neg && !is_signed) return 0;
	if (x.inf || x.e >= (is_signed ? 63 : 64))
		return is_signed ? (x.neg ? 1ull << 63 : ~0ull >> 1) : ~0ull;
	if (x.m == 0 || x.e < 0) return 0;
	r = x.m >> (63 - x.e);
	return x.neg ? 0 - r : r;
}

static u64 __cbcrt_convert(u64 v, int w) /* to W bits from the other format */
{
	struct num x;
	int from = 96 - w;
	__cbcrt_open(&x, v, from);
	if (x.nan) {
		u64 f = v & ((1ull << __cbcrt_mb(from)) - 1);
		f = w == 64 ? f << 29 : f >> 29;
		return __cbcrt_quiet(__cbcrt_inf(x.neg, w) | f, w);
	}
	return __cbcrt_close(&x, w);
}

/* ---- system calls -------------------------------------------------------------------------------- */

static s64 __cbcrt_text(const char *s, u64 buf, u64 max) /* the length of S; S at BUF when it fits */
{
	u64 n = 0, i;
	while (s[n]) n++;
	if (n + 1 <= max)
		for (i = 0; i <= n; i++) ((char *)(uptr)buf)[i] = s[i];
	return (s64)n;
}

static s64 __cbcrt_map(u64 n)
{
	u64 at, end;
	if (brk_now == 0) {
		brk_now = __cbcrt_os[FREE];
		if (__cbcrt_os[OS] == 1) {
			at = (u64)__cbcrt_call(N_BRK, 0, 0, 0, 0);
			if (__cbcrt_os[WORD] == 32) at = (unsigned)at;
			brk_now = (at + 0xFFFF) & ~0xFFFFull;
		}
	}
	end = (brk_now + n + 0xFFFF) & ~0xFFFFull;
	if (end < brk_now || end >= 0x7FFF0000ull) return -12;
	if (__cbcrt_os[OS] == 1) {
		at = (u64)__cbcrt_call(N_BRK, end, 0, 0, 0);
		if (__cbcrt_os[WORD] == 32) at = (unsigned)at;
		if (at < end) return -12;
	}
	at = brk_now;
	brk_now = end;
	return (s64)at; /* new pages are zeros, and none is given twice */
}

/* the bitcode's open flags (src/isa/cbc/sys.lisp: the access mode and Linux's asm-generic ones) as the machine's */
static u64 __cbcrt_open_flags(u64 f)
{
	u64 o = f & 3;
	int i;
	static const unsigned generic[4] = { 0100, 0200, 01000, 02000 };
	for (i = 0; i < 4; i++)
		if (f & generic[i]) o |= __cbcrt_os[CREAT + i];
	return o;
}

static s64 __cbcrt_sys(u64 k, u64 *r, u64 sp)
{
	int bare = __cbcrt_os[OS] == 0, wb = (int)__cbcrt_os[WORD] / 8;
	u64 i, j, argc, p;
	s64 v;
	sp += __cbcrt_os[ARGC];
	switch (k) {
	case 0:
		__cbcrt_exit((int)r[0]);
	case 1:
		return bare ? 0 : __cbcrt_call(N_READ, r[0], r[1], r[2], 0);
	case 2:
		if (!bare) return __cbcrt_call(N_WRITE, r[0], r[1], r[2], 0);
		for (i = 0; i < r[2] && __cbcrt_console_n < sizeof __cbcrt_console; i++)
			__cbcrt_console[__cbcrt_console_n++] = ((char *)(uptr)r[1])[i];
		return (s64)r[2];
	case 3:
		if (bare) return -38;
		if (r[1] & ~03303ull) return -22;
		if (__cbcrt_os[NUM + N_OPEN] == ~0ull) return __cbcrt_call(N_OPENAT, (u64)-100ll, r[0], __cbcrt_open_flags(r[1]), r[2]);
		return __cbcrt_call(N_OPEN, r[0], __cbcrt_open_flags(r[1]), r[2], 0);
	case 4:
		return bare ? -9 : __cbcrt_call(N_CLOSE, r[0], 0, 0, 0);
	case 5:
		if (bare) return -9;
		if (r[2] > 2) return -22;
		if (__cbcrt_os[NUM + N_LLSEEK] != ~0ull) { /* the offset in halves, the result in memory */
			v = __cbcrt_call5(N_LLSEEK, r[0], r[1] >> 32, (unsigned)r[1], (u64)(uptr)&p, r[2]);
			return v < 0 ? v : (s64)p;
		}
		/* a 32-bit system's lseek takes a 32-bit offset */
		if (wb == 4 && (s64)r[1] != (s64)(int)r[1]) return -22;
		return __cbcrt_call(N_LSEEK, r[0], r[1], r[2], 0);
	case 6:
		if (bare) return -38;
		if (__cbcrt_os[NUM + N_UNLINK] == ~0ull) return __cbcrt_call(N_UNLINKAT, (u64)-100ll, r[0], 0, 0);
		return __cbcrt_call(N_UNLINK, r[0], 0, 0, 0);
	case 8: {
		union { u64 d[2]; unsigned s[2]; } t;
		if (bare || r[0] > 2) return -22;
		if (__cbcrt_os[NUM + N_CLOCK64] != ~0ull) { /* a 64-bit time on a 32-bit machine */
			v = __cbcrt_call(N_CLOCK64, r[0], (u64)(uptr)&t, 0, 0);
			if (v == 0) { __cbcrt_put(r[1], 64, t.d[0]); __cbcrt_put(r[1] + 8, 64, t.d[1]); }
			return v;
		}
		v = __cbcrt_call(N_CLOCK, r[0], (u64)(uptr)&t, 0, 0);
		if (v == 0) {
			u64 a = wb == 8 ? t.d[0] : t.s[0], b = wb == 8 ? t.d[1] : t.s[1];
			__cbcrt_put(r[1], 64, a); __cbcrt_put(r[1] + 8, 64, b);
		}
		return v;
	}
	case 9:
		return bare ? 1 : __cbcrt_call(N_GETPID, 0, 0, 0, 0);
	case 10:
		return __cbcrt_map(r[0]);
	case 11:
		return 0;
	case 12:
	case 13:
		if (bare || sp == 0) return -2;
		if (wb == 4) sp = (unsigned)sp;
		argc = __cbcrt_get(sp, wb * 8);
		if (k == 12) {
			if (r[0] >= argc) return -2;
			return __cbcrt_text((const char *)(uptr)__cbcrt_get(sp + (r[0] + 1) * wb, wb * 8), r[1], r[2]);
		}
		for (i = argc + 2; (p = __cbcrt_get(sp + i * wb, wb * 8)) != 0; i++) {
			const char *e = (const char *)(uptr)p, *n = (const char *)(uptr)r[0];
			for (j = 0; n[j] && n[j] == e[j]; j++)
				;
			if (n[j] == 0 && e[j] == '=') return __cbcrt_text(e + j + 1, r[1], r[2]);
		}
		return -2;
	case 25:
	case 60:
		return 1;
	case 56:
		return 4096;
	case 63:
		return r[0] == 6 ? 4096 : 0;
	default:
		return -38;
	}
}

/* ---- the instruction ----------------------------------------------------------------------------- */

__attribute__((used)) void __cbcrt_op(u64 *r, u64 *insn, u64 *sp)
{
	u64 i = *insn, a, b, old, mask, v;
	int op = (int)(i >> 56), w = 8 << ((int)(i >> 52) & 3);
	int rd = (int)(i >> 32) & 255, ra = (int)(i >> 16) & 255, rb = (int)i & 255;
	a = r[ra]; b = r[rb];
	mask = w == 64 ? ~0ull : (1ull << w) - 1;
	switch (op) {
	case 0x04: case 0x05: case 0x06: case 0x07: /* a division by 0: the program ends */
		__cbcrt_exit(3);
	case 0x22: r[rd] = __cbcrt_get(a, w); return;
	case 0x23: __cbcrt_put(a, w, b); return;
	case 0x24:
		old = __cbcrt_get(a, w);
		if (old == (r[rd] & mask)) __cbcrt_put(a, w, b);
		r[rd] = old;
		return;
	case 0x25: case 0x26: case 0x27: case 0x28: case 0x29:
		old = __cbcrt_get(a, w);
		v = op == 0x25 ? old + b : op == 0x26 ? old & b : op == 0x27 ? old | b : op == 0x28 ? old ^ b : b;
		__cbcrt_put(a, w, v);
		r[rd] = old;
		return;
	case 0x2A: return;
	case 0x36: r[0] = (u64)__cbcrt_sys(i & 0xFFFFFFFFull, r, *sp); return;
	case 0x3F: __cbcrt_exit((int)r[0]);
	case 0x40: r[rd] = __cbcrt_add(a & mask, b & mask, w, 0); return;
	case 0x41: r[rd] = __cbcrt_add(a & mask, b & mask, w, 1); return;
	case 0x42: r[rd] = __cbcrt_mul(a & mask, b & mask, w); return;
	case 0x43: r[rd] = __cbcrt_div(a & mask, b & mask, w); return;
	case 0x44: r[rd] = __cbcrt_sqrt(a & mask, w); return;
	case 0x48: r[rd] = __cbcrt_cmp(a & mask, b & mask, w) & 1; return;
	case 0x49: r[rd] = !(__cbcrt_cmp(a & mask, b & mask, w) & 1); return;
	case 0x4A: r[rd] = __cbcrt_cmp(a & mask, b & mask, w) >> 1; return;
	case 0x4B: r[rd] = __cbcrt_cmp(a & mask, b & mask, w) != 0; return;
	case 0x4C: r[rd] = __cbcrt_convert(w == 64 ? a & 0xFFFFFFFFull : a, w); return;
	case 0x4D: r[rd] = __cbcrt_from_int(a, 1, w); return;
	case 0x4E: r[rd] = __cbcrt_from_int(a, 0, w); return;
	case 0x4F: r[rd] = __cbcrt_to_int(a & mask, 1, w); return;
	case 0x50: r[rd] = __cbcrt_to_int(a & mask, 0, w); return;
	default: __cbcrt_exit(4);
	}
}
