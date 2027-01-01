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

/* a function with longjmp and a local that lreg places in a callee-saved register, though no call lies on
 * its path: opt-trim-callee-saves must not rewrite longjmp's callee-saved restore into a caller-saved slot */
static volatile uint64_t g_cs_sink;

static __attribute__((noinline)) uint64_t
cs_touch(uint64_t v)
{
	g_cs_sink = v;
	return v + 1;
}

static __attribute__((noinline)) uint64_t
cs_trim_longjmp(int flag, uint64_t x)
{
	uint64_t t = x + 0x1111;
	int i, j;

	if (flag == 2) {
		for (j = 0; j < 4; j++)
			g_cs_sink = cs_touch(x + (uint64_t)j);
		return 0;
	}
	for (i = 0; i < 4; i++)
		t = (t * 3) ^ (uint64_t)i;
	g_cs_sink = t;
	longjmp(g_env, (int)x);
}

static __attribute__((noinline)) uint64_t
cs_clobber_and_jump(int flag, uint64_t x)
{
	uint64_t a = cs_touch(0xAA000000ULL + x);
	uint64_t b = cs_touch(0xBB000000ULL + x);
	uint64_t s = 0;
	int i;

	for (i = 10; i < 14; i++) {
		s += cs_touch(a + (uint64_t)i) + cs_touch(b + (uint64_t)i);
		cs_trim_longjmp(flag, x);
	}
	return s;
}

static __attribute__((noinline)) uint64_t
cs_catch(int flag, uint64_t x)
{
	if (setjmp(g_env) != 0)
		return 42;
	return cs_clobber_and_jump(flag, x);
}

static __attribute__((noinline)) uint64_t
cs_outer_keep(void)
{
	uint64_t k0 = cs_touch(100);
	uint64_t k1 = cs_touch(200), k2 = cs_touch(300), k3 = cs_touch(400);
	uint64_t s = cs_touch(50);
	int i;

	for (i = 0; i < 3; i++) {
		uint64_t r = cs_catch(1, 7);
		s = s + r + cs_touch(k0 + (uint64_t)i) + cs_touch(k1 + (uint64_t)i) +
		    cs_touch(k2 + (uint64_t)i) + cs_touch(k3 + (uint64_t)i);
	}
	return s;
}

const int ncheck = 7;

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
	case 6: return cs_outer_keep();
	}
	return 0;
}
