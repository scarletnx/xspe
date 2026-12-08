/* SPDX-License-Identifier: GPL-3.0-or-later */
/* tools/xcc's inlining in its listing (inline.cmake): caller holds no call of twice, always_inline, and the
 * call of never, noinline, stays; fact calls itself through always_inline, cut at its depth with a note. */
#define ALWAYS static inline __attribute__((always_inline))

ALWAYS int twice(int v) { return v * 2; }

static __attribute__((noinline)) int never(int v) { return v + 1; }

ALWAYS int fact(int n) { return n <= 1 ? 1 : n * fact(n - 1); }

int caller(int v) { return twice(v) + never(v); }

int recursive(int v) { return fact(v); }
