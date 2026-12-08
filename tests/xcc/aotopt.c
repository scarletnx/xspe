/* SPDX-License-Identifier: GPL-3.0-or-later */
/* What cbcaot's aotopt (src/rec/aot.lisp) changes in a block must not change a program's answers: a value
 * copied and read through the copy, the same address or sum worked out twice, a load repeated with a store
 * between (to the same object and to another), a register written twice before it is read, 64-bit constants
 * (li and lih), a write a following store needs, a loop's values across its blocks. check(k) is one answer
 * each (driver.c); the AOT run must give the C compiler's. */
#include <stdint.h>

static int64_t g[8] = {3, 1, 4, 1, 5, 9, 2, 6};

static int64_t
twice_sum(int64_t a, int64_t b)
{
	int64_t x = a + b, y = a + b;	/* the same sum twice */

	return x * y + (a + b);
}

static int64_t
load_store(int64_t *p, int64_t *q)
{
	int64_t a = *p, b = *p;		/* the same load twice */

	*q = a + 1;			/* q may be p: the load after must see it */
	return a + b + *p;
}

static uint64_t
wide(uint64_t x)
{
	uint64_t k = 0x123456789ABCDEF0ull, j = 0x123456789ABCDEF0ull;

	return (x ^ k) + (x ^ j) + 0xFFFFFFFF00000001ull;
}

static int64_t
loop_sum(const int64_t *v, int n)
{
	int64_t s = 0, t = 0;
	int i;

	for (i = 0; i < n; i++) {
		s += v[i];
		t = s;			/* a copy kept past the loop */
	}
	return s * 100 + t;
}

static int32_t
narrow(int64_t v)
{
	int32_t a = (int32_t)v, b = (int32_t)v;

	return a - b + (int32_t)(v >> 1);
}

const int ncheck = 8;

uint64_t
check(int k)
{
	int64_t x = 7, y = 9;

	switch (k) {
	case 0: return (uint64_t)twice_sum(3, 4);
	case 1: return (uint64_t)load_store(&x, &y) * 1000 + (uint64_t)y;
	case 2: return (uint64_t)load_store(&x, &x) * 1000 + (uint64_t)x;
	case 3: return wide(5);
	case 4: return (uint64_t)loop_sum(g, 8);
	case 5: return (uint64_t)(int64_t)narrow(-12345678901ll);
	case 6: g[2] = g[1] + g[1]; return (uint64_t)(g[2] + g[1] * g[2]);
	case 7: {
		int64_t a = g[0], b = a, c = b, d = c + a;	/* a chain of copies */

		return (uint64_t)(d * c);
	}
	}
	return 0;
}
