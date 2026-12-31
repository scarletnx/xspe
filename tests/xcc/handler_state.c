/* handler_state.c - the image's side of xcc_handler_state.
 * SPDX-License-Identifier: GPL-3.0-or-later */

#define STEP 512 /* 4 KiB of long: each step is a page of its own */

static __thread long tag;
long handled, handler_wrong;

__attribute__((noinline)) static long mix(long a, long b, long c, long d, long e, long f)
{
	return a * 3 + b * 5 + c * 7 + d * 11 + e * 13 + f * 17;
}

/* values that stay live in registers and in the frame across the stores that fault */
long walk(long *mem, long pages)
{
	volatile long frame[16];
	long a = 1, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7, h = 8, i, k;

	tag = 0x5a5a;
	for (k = 0; k < 16; k++)
		frame[k] = k * 0x0101;
	for (i = 0; i < pages; i++) {
		long *p = mem + i * STEP, *q = &a;

		*p = mix(a, b, c, d, e, f);
		a += *p & 0xff;
		b ^= a + i;
		c += b * g;
		d ^= c + h;
		e += d >> 3;
		f ^= e << 1;
		g += *q & 7;
		h += frame[i & 15];
	}
	for (k = 0; k < 16; k++)
		if (frame[k] != k * 0x0101)
			return -1;
	return mix(a, b, c, d, e, f) ^ g ^ h;
}

__attribute__((noinline)) static long deep(long n)
{
	volatile char buf[2048];

	buf[0] = buf[2047] = (char)n;
	return n == 0 ? 0 : deep(n - 1) + buf[0] + buf[2047] - (char)n;
}

/* the handler: frames and registers of its own, the thread's TLS; for the first page a fault inside it too */
long on_fault(long *nested)
{
	long r = deep(8);

	if (tag != 0x5a5a)
		handler_wrong++;
	if (nested)
		*nested = 9;
	if (nested && *nested != 9)
		handler_wrong++;
	handled++;
	return r + handled;
}

long handled_count(void) { return handled; }
long handled_wrong_count(void) { return handler_wrong; }
