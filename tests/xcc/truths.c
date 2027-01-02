/* SPDX-License-Identifier: GPL-3.0-or-later */
/* A truth as a value: c ? 1 : 0 and c ? 0 : 1, a flag that is made on one way and tested where the ways meet, a mask of
 * 32 bits in a type of 64, an extension of a value that the code has already bounded, and a load whose value nobody
 * reads (tools/xcc/src/lexpr.lisp and opt.lisp). Each answer is the C compiler's; truths.cmake counts the words. */
#include <stdint.h>

#define FN __attribute__((noinline))

FN int is(int a) { return a ? 1 : 0; }
FN int isnt(int a) { return a ? 0 : 1; }
FN int isntnt(int a) { return !a ? 0 : 1; }
FN int is_less(int a, int b) { return a < b ? 1 : 0; }
FN int isnt_less(int a, int b) { return a < b ? 0 : 1; }
FN int is_long(uint64_t a) { return a ? 1 : 0; }
FN int is_bit(uint64_t a) { return (a & 0x100000000u) ? 1 : 0; }
FN int is_float(double a) { return a ? 1 : 0; }
FN int isnt_float(double a) { return a ? 0 : 1; }
FN int is_less_float(double a, double b) { return a < b ? 1 : 0; }
FN int isnt_less_float(double a, double b) { return a < b ? 0 : 1; }
FN int is_ptr(const int *a) { return a ? 1 : 0; }
FN int64_t is_wide(int a) { return a ? 1LL : 0LL; }
FN int both(int a, int b) { return (a && b) ? 1 : 0; }
FN int neither(int a, int b) { return (a || b) ? 0 : 1; }
/* a comparison kept in a _Bool is the 1 or 0 that it is: no test against 0 */
FN int same(int a, int b) { _Bool r = a == b; return r; }
FN int both_or_same(int a, int b) { _Bool r = a && b; if (!r) { r = a == b; } return r ? 7 : 9; }
/* arms that are no truth stay a choice */
FN int is_two(int a) { return a ? 2 : 0; }
FN double is_one(int a) { return a ? 1.0 : 0.0; }

FN uint64_t mask_even(uint64_t a) { return a & 0xFFFFFFFEu; }
FN uint64_t mask_top(uint64_t a) { return a & 0x80000000u; }
FN uint64_t mask_signed(int a) { return (uint64_t)a & 0xFFFF0000u; }
FN int64_t mask_low(int64_t a) { return a & 0x7FFFFFFE; }

static int g_on = 3, g_a = 1, g_b = 2;

/* r is P < 9 on the one way, where it is 1, and g_on == 0 on the other: the first way needs no test of R */
FN int
meet(unsigned p)
{
	int r;

	if (p < 9u)
		r = p < 9u;
	else
		r = g_on == 0;
	if (r)
		return g_a;
	return g_b;
}

/* r is A on the one way, where A is not zero, and B on the other */
FN int
either(int a, int b)
{
	int r;

	if (a)
		r = a;
	else
		r = b;
	if (r)
		return g_a;
	return g_b;
}

/* the same with R changed between: what is known of A says nothing of R */
FN int
either_less(int a, int b)
{
	int r;

	if (a)
		r = a - 5;
	else
		r = b;
	if (r)
		return g_a;
	return g_b;
}

static const unsigned char tab[72] = { 7, 1, 2, 3, 4, 5, 6, 8, 9, 10 };

FN int bounded(unsigned a) { int k = a & 63; return tab[k]; }
FN int64_t bounded_if(int a) { if (a < 0 || a > 71) return -1; return tab[a]; }
FN int64_t unbounded(int a) { return (int64_t)a * 3; }

FN int
unread(const int *p)
{
	int v = *p, w = p[1];

	(void)v;
	return w;
}

FN int
unread_volatile(const volatile int *p)
{
	int v = *p, w = p[1];

	(void)v;
	return w;
}

static const int g_i[] = { 0, 1, -1, 2, 5, 8, 9, 71, 72, 0x7FFFFFFF, (int)0x80000000, 0x10000, -65536 };
static const uint64_t g_u[] = { 0, 1, 0x80000000u, 0xFFFFFFFFu, 0x100000000u, 0xFFFFFFFF00000000u, 0xFFFFFFFFFFFFFFFFu,
	0x123456789ABCDEF1u };
static double g_d[] = { 0.0, -0.0, 1.0, -2.5, 0.0 };
#define N(a) (int)(sizeof (a) / sizeof (a)[0])

const int ncheck = 6;

uint64_t
check(int k)
{
	uint64_t acc = 0;
	int i, j;

	g_d[4] = g_d[0] / g_d[1];
	switch (k) {
	case 0:
		for (i = 0; i < N(g_i); i++)
			acc = acc * 131u + (uint64_t)(is(g_i[i]) | isnt(g_i[i]) << 1 | isntnt(g_i[i]) << 2 | is_two(g_i[i]) << 3 |
			    (int)is_wide(g_i[i]) << 5 | (int)is_one(g_i[i]) << 6) + 1u;
		return acc;
	case 1:
		for (i = 0; i < N(g_i); i++)
			for (j = 0; j < N(g_i); j++)
				acc = acc * 131u + (uint64_t)(is_less(g_i[i], g_i[j]) | isnt_less(g_i[i], g_i[j]) << 1 |
				    both(g_i[i], g_i[j]) << 2 | neither(g_i[i], g_i[j]) << 3 | same(g_i[i], g_i[j]) << 4 |
				    both_or_same(g_i[i], g_i[j]) << 5) + 1u;
		return acc;
	case 2:
		for (i = 0; i < N(g_d); i++) {
			acc = acc * 131u + (uint64_t)(is_float(g_d[i]) | isnt_float(g_d[i]) << 1) + 1u;
			for (j = 0; j < N(g_d); j++)
				acc = acc * 131u + (uint64_t)(is_less_float(g_d[i], g_d[j]) | isnt_less_float(g_d[i], g_d[j]) << 1) + 1u;
		}
		return acc + (uint64_t)(is_ptr(g_i) | is_ptr(0) << 1);
	case 3:
		for (i = 0; i < N(g_u); i++)
			acc = acc * 131u + mask_even(g_u[i]) + mask_top(g_u[i]) * 3u + (uint64_t)mask_low((int64_t)g_u[i]) * 5u +
			    (uint64_t)(is_long(g_u[i]) | is_bit(g_u[i]) << 1) + 1u;
		for (i = 0; i < N(g_i); i++)
			acc = acc * 131u + mask_signed(g_i[i]);
		return acc;
	case 4:
		for (i = 0; i < N(g_i); i++)
			for (j = 0; j < N(g_i); j++)
				acc = acc * 131u + (uint64_t)(meet((unsigned)g_i[i]) | either(g_i[i], g_i[j]) << 2 |
				    either_less(g_i[i], g_i[j]) << 4) + 1u;
		g_on = 0;
		acc = acc * 131u + (uint64_t)meet(9u);
		g_on = 3;
		return acc;
	case 5:
		for (i = 0; i < N(g_i); i++)
			acc = acc * 131u + (uint64_t)bounded((unsigned)g_i[i]) + (uint64_t)bounded_if(g_i[i]) + (uint64_t)unbounded(g_i[i]);
		return acc * 131u + (uint64_t)(unread(g_i) + unread_volatile(g_i + 3));
	}
	return 0;
}
