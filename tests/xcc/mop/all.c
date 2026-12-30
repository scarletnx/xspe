/* all.c - a program for every machine of tools/cbcaot/machs.lisp: the exit status is 42, or the number of the first
 * check that failed; "ok" on the output. SPDX-License-Identifier: GPL-3.0-or-later */
#include <xcc/sys.h>
typedef unsigned long long u64;
typedef long long s64;
static volatile u64 va = 0x123456789ABCDEF0ull, vb = 0xFEDCBA987ull, vz;
static volatile s64 vn = -1234567890123ll;
static volatile int vi = -7, vj = 3, vs = 37;
static volatile unsigned vu = 0x80000001u;
static volatile short vh = -3;
static volatile unsigned char vc = 200;
static volatile double vd = 1.5, ve = -0.1, vt = 3.0;
static volatile float vf = 2.25f;
static int data[5] = {5, 4, 3, 2, 1};
static int bss[64];
static int twice(int x) { return 2 * x; }
static int neg(int x) { return -x; }
static int (*const fns[2])(int) = {twice, neg};
static int fib(int n) { return n < 2 ? n : fib(n - 1) + fib(n - 2); }
struct s { char c; int i; u64 q; };
static struct s make(int i) { struct s r = {(char)i, i * 3, (u64)i << 40}; return r; }
static void end(int n) { __xcc_sys(XCC_SYS_EXIT, n, 0, 0, 0, 0, 0); }
#define T(n, c) do { if (!(c)) end(n); } while (0)
static int pick(int x)
{
	switch (x) { case 0: return 7; case 1: return 11; case 2: return 13; case 3: return 17; case 4: return 19; default: return 1; }
}
void __xcc_start(void)
{
	int i, k = 0;
	unsigned char b[16];
	struct s r;
	T(1, va + vb == 0x1234568888888877ull && va - vb == 0x12345668ACF13569ull);
	T(2, va * vb == 0x70A3D5F941160090ull);
	T(3, va / vb == 0x1249249ull && va % vb == 0x246FE8971ull);
	T(4, vn / 1000 == -1234567890ll && vn % 1000 == -123);
	T(5, vi / vj == -2 && vi % vj == -1 && vu / 3u == 0x2AAAAAABu);
	T(6, va << vs == 0x579BDE0000000000ull);
	T(7, va >> vs == 0x91A2B3ull && vn >> vs == -9ll && vi >> 1 == -4 && vu >> 31 == 1);
	T(8, vi < vj && (unsigned)vi > (unsigned)vj && vn < 0 && (u64)vn > va && va > vb && !(va < vb));
	T(9, vh == -3 && vc == 200 && (signed char)vc == -56 && (u64)vh == ~0ull - 2);
	T(10, fib(15) == 610);
	T(11, fns[vj & 1](21) == -21 && fns[vj & 2 ? 0 : 1](21) == 42);
	for (i = 0; i < 5; i++) { bss[i * 9] += data[i]; k += pick(i) * bss[i * 9]; }
	T(12, k == 5 * 7 + 4 * 11 + 3 * 13 + 2 * 17 + 19 && bss[1] == 0);
	r = make(9);
	T(13, r.c == 9 && r.i == 27 && r.q == 9ull << 40);
	for (i = 0; i < 16; i++) b[i] = (unsigned char)(i * 17);
	T(14, b[3] == 51 && b[15] == 255);
	T(15, vd + vt == 4.5 && vd - vt == -1.5 && vd * vt == 4.5 && vt / vd == 2.0);
	T(16, ve * 10.0 == -1.0 && 1.0 / vt > 0.333 && 1.0 / vt < 0.334 && vz == 0);
	T(17, (int)(vf * 4.0f) == 9 && (double)vf == 2.25 && (float)ve == -0.1f && (float)ve != ve);
	T(18, (s64)(ve * 100.0) == -10 && (double)vn == -1234567890123.0 && (u64)(vt * 1e18) == 3000000000000000000ull);
	T(19, ve < vd && !(ve > vd) && ve != vd && vd <= vd);
	T(20, __atomic_fetch_add(&bss[9], 5, __ATOMIC_SEQ_CST) == 4 && bss[9] == 9);
	i = 9;
	T(21, __atomic_compare_exchange_n(&bss[9], &i, 77, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST) && bss[9] == 77);
	T(22, __xcc_sys(XCC_SYS_WRITE, 1, (long long)(unsigned long)"ok\n", 3, 0, 0, 0) == 3);
	end(42);
}
