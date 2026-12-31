/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Regression tests for #6582:
 *  1. Indirect call through a variadic (and unprototyped) function pointer to a dynamically linked host function
 *     (integers, strings, doubles, >6 args spilling to stack, plus CBC variadic callee via the same pointer type).
 *  2. Static initialisers (file-scope, array, function-local static, visible to __attribute__((constructor))) taking
 *     the address of dynamically linked host functions.
 *  3. __builtin_X following an __asm("label") declaration of X (at both -O0 and -O2, constant and variable sizes).
 */
#include <stdarg.h>
#include <stddef.h>
#include <stdio.h>
#include <string.h>

extern void *memcpy(void *, const void *, size_t) __asm__("my_memcpy");
extern char *strstr(const char *, const char *) __asm__("my_strstr");

static int my_memcpy_calls;
static int my_strstr_calls;

__attribute__((used)) void *
my_memcpy(void *d, const void *s, size_t n)
{
	char *a = (char *)d;
	const char *b = (const char *)s;
	my_memcpy_calls++;
	while (n--)
		*a++ = *b++;
	return d;
}

__attribute__((used)) char *
my_strstr(const char *h, const char *n)
{
	my_strstr_calls++;
	if (!*n)
		return (char *)h;
	for (; *h; h++) {
		const char *a = h, *b = n;
		while (*a && *b && *a == *b) {
			a++;
			b++;
		}
		if (!*b)
			return (char *)h;
	}
	return NULL;
}

/* Item 2: static initialisers taking addresses of dynamically linked host functions. */
unsigned long (*volatile g_strlen)(const char *) = strlen;
static int (*const g_vfns[2])(char *, const char *, ...) = { sprintf, sprintf };

static unsigned long ctor_len;
__attribute__((constructor)) static void
init_check(void)
{
	ctor_len = g_strlen("abcd");
}

/* CBC-defined variadic callee to verify in-image indirect variadic calls still work. */
static int
cbc_fmt(char *buf, const char *tag, ...)
{
	va_list ap;
	int a;
	const char *s;
	va_start(ap, tag);
	a = va_arg(ap, int);
	s = va_arg(ap, const char *);
	va_end(ap);
	return sprintf(buf, "%s:%d:%s", tag, a, s);
}

static char src_buf[64] = "foobar_baz_qux";
static char dst_buf[64];
static volatile size_t dyn_n = 15;

int
main(void)
{
	char b[64];

	/* Item 1a: indirect variadic call to host sprintf (930513-1 pattern). */
	int (*volatile fp)(char *, const char *, ...) = &sprintf;
	fp(b, "%d %s", 5, "x");
	if (strcmp(b, "5 x") != 0)
		return 1;

	/* Item 1b: indirect variadic call with floating-point argument (double in XMM + AL count). */
	int (*volatile snp)(char *, size_t, const char *, ...) = &snprintf;
	snp(b, sizeof b, "%d %.1f %s", 7, 2.5, "ok");
	if (strcmp(b, "7 2.5 ok") != 0)
		return 2;

	/* Item 1c: indirect variadic call spilling past 6 integer registers onto host stack. */
	fp(b, "%d %d %d %d %d %d %d", 1, 2, 3, 4, 5, 6, 7);
	if (strcmp(b, "1 2 3 4 5 6 7") != 0)
		return 3;

	/* Item 1d: indirect call through same variadic pointer type to a CBC-defined variadic function. */
	fp = &cbc_fmt;
	fp(b, "cbc", 9, "z");
	if (strcmp(b, "cbc:9:z") != 0)
		return 4;

	/* Item 1e: unprototyped K&R pointer to host variadic function. */
	int (*volatile kp)() = (int (*)())&sprintf;
	kp(b, "%d", 42);
	if (strcmp(b, "42") != 0)
		return 5;

	/* Item 2: static initialisers (file-scope, constructor-time, array, function-local static). */
	if (g_strlen("abc") != 3)
		return 6;
	if (ctor_len != 4)
		return 7;
	g_vfns[1](b, "%d", 99);
	if (strcmp(b, "99") != 0)
		return 8;
	static unsigned long (*volatile local_strlen)(const char *) = strlen;
	if (local_strlen("hello") != 5)
		return 9;

	/* Item 3: __builtin_X follows X's __asm__ label (variable and constant sizes). */
	__builtin_memcpy(dst_buf, src_buf, dyn_n);
	if (my_memcpy_calls != 1 || strcmp(dst_buf, "foobar_baz_qux") != 0)
		return 10;
	__builtin_memcpy(dst_buf, "short", 6);
	if (my_memcpy_calls != 2 || strcmp(dst_buf, "short") != 0)
		return 11;
	char *hit = __builtin_strstr("hello world", "world");
	if (my_strstr_calls != 1 || !hit || strcmp(hit, "world") != 0)
		return 12;

	return 0;
}
