/* SPDX-License-Identifier: GPL-3.0-or-later */
/* tools/xcc's inlining in its listing (inline.cmake): caller holds no call of twice, always_inline, and the
 * call of never, noinline, stays; fact calls itself through always_inline, cut at its depth with a note;
 * plain_caller holds no call of plus1, static and small, nor shared_caller of counter, whose body has a
 * static object, nor label_caller of pick, whose body has labels and gotos. */
#define ALWAYS static inline __attribute__((always_inline))

ALWAYS int twice(int v) { return v * 2; }

static __attribute__((noinline)) int never(int v) { return v + 1; }

ALWAYS int fact(int n) { return n <= 1 ? 1 : n * fact(n - 1); }

int caller(int v) { return twice(v) + never(v); }

int recursive(int v) { return fact(v); }

static int plus1(int v) { return v + 1; }

int plain_caller(int v) { return plus1(v) * 2; }

static inline int *
counter(void)
{
	static int n;

	return &n;
}

int shared_caller(void) { return ++*counter(); }

/* generated C's shape: a label no goto names, and gotos out and back */
static int
pick(int v)
{
	int r;

	if (v < 0)
		goto B2;
	r = v;
B3:;
	return r;
B2:;
	r = -v;
	goto B3;
}

int
label_caller(int v)
{
	int x = pick(v);

B2:;
	return x + pick(v + 1);
}
