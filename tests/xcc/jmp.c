/* SPDX-License-Identifier: GPL-3.0-or-later */
/* tools/xcc's setjmp and longjmp, lowered in place: the first return gives 0,
 * a longjmp gives its value (1 for 0), from any depth of calls and of the
 * expression, and volatile objects keep what they held (tests/xcc/runfile.lisp,
 * driver.c). */
#include <setjmp.h>
#include <stdint.h>

static jmp_buf g_env;
static int g_depth;

static void
dive(int n, int v)
{
	g_depth++;
	if (n == 0)
		longjmp(g_env, v);
	dive(n - 1, v);
	g_depth += 1000;	/* never reached */
}

static int
catch_value(int depth, int v)
{
	int r;

	g_depth = 0;
	r = setjmp(g_env);
	if (r == 0) {
		dive(depth, v);
		return -1;
	}
	return r * 1000 + g_depth;
}

/* a value worked out before the setjmp (r's address), then a call from depth 2 that longjmps: that call keeps
 * its values in the frame, and the setjmp's must still be there when it comes back */
static __attribute__((noinline)) int
jump_with(int v)
{
	longjmp(g_env, v);
}

static int
deep_after_setjmp(int v)
{
	int r, x;

	r = setjmp(g_env);
	if (r == 0) {
		x = 5 + jump_with(v);
		return x;
	}
	return r;
}

const int ncheck = 6;

uint64_t
check(int k)
{
	volatile int count = 0;
	jmp_buf here;

	switch (k) {
	case 0: return (uint64_t)catch_value(0, 7);
	case 1: return (uint64_t)catch_value(50, 3);
	case 2: return (uint64_t)catch_value(5, 0);
	case 3:
		/* a loop made of longjmp: the volatile count survives each */
		if (setjmp(here) < 5) {
			count++;
			if (count < 5)
				longjmp(here, count);
		}
		return (uint64_t)count;
	case 4: return (uint64_t)(setjmp(here) == 0) * 10 + (uint64_t)catch_value(1, 2);
	case 5: return (uint64_t)deep_after_setjmp(9);
	}
	return 0;
}
