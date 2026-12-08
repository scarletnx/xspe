/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * scanf.c: sscanf and vsscanf (<stdio.h>, [C23] 7.23.6), xcc's C library,
 * apart from stdio.c so that a program that scans nothing takes no strtod.
 */
#include <stdarg.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* [C23] 7.23.6.2: a directive at a time. White space in the format matches any amount of white space in the
 * input, none included; any other character but '%' matches itself; a conversion skips leading white space
 * (but for %c, %[ and %n), reads at most its width, converts and assigns unless '*' says not to. The integers
 * are strtoll's and strtoull's numbering for their base (%i takes C's prefixes), the floating ones strtod's
 * and strtof's, read from a copy of the field cut at the width. The result is the number of assignments, or
 * EOF when the input ends before the first conversion. */

static int
sc_space(int c)
{
	return c == ' ' || c == '\t' || c == '\n' || c == '\v' || c == '\f' || c == '\r';
}

static int
sc_xdigit(int c)
{
	return (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F');
}

/* the length of the longest prefix of S (at most W bytes) that the integer of BASE (0: C's prefixes) takes */
static size_t
sc_int_len(const char *s, size_t w, int base)
{
	size_t i = 0;
	int any = 0;
	if (i < w && (s[i] == '+' || s[i] == '-'))
		i++;
	if (base == 0 || base == 16) {
		if (i + 2 < w && s[i] == '0' && (s[i + 1] == 'x' || s[i + 1] == 'X') &&
		    sc_xdigit((unsigned char)s[i + 2])) {
			i += 2;
			base = 16;
		} else if (base == 0) {
			base = i < w && s[i] == '0' ? 8 : 10;
		}
	}
	for (; i < w; i++) {
		int c = (unsigned char)s[i], d;
		if (c >= '0' && c <= '9')
			d = c - '0';
		else if (c >= 'a' && c <= 'z')
			d = c - 'a' + 10;
		else if (c >= 'A' && c <= 'Z')
			d = c - 'A' + 10;
		else
			break;
		if (d >= base)
			break;
		any = 1;
	}
	return any ? i : 0;
}

/* the length of the longest prefix of S (at most W bytes) that strtod takes */
static size_t
sc_float_len(const char *s, size_t w)
{
	char buf[512];
	char *end;
	size_t n = w < sizeof buf - 1 ? w : sizeof buf - 1;
	memcpy(buf, s, n);
	buf[n] = 0;
	(void)strtod(buf, &end);
	return (size_t)(end - buf);
}

int
vsscanf(const char *restrict s, const char *restrict f, va_list a)
{
	const char *in = s;
	int assigned = 0, any = 0;

	while (*f) {
		int suppress = 0, len = 0, conv;
		size_t width = (size_t)-1, n;
		char field[512];

		if (sc_space((unsigned char)*f)) {
			while (sc_space((unsigned char)*f))
				f++;
			while (sc_space((unsigned char)*in))
				in++;
			continue;
		}
		if (*f != '%' || f[1] == '%') {
			if (*f == '%')
				f++;
			if (*f == '%')
				while (sc_space((unsigned char)*in))
					in++;
			if (*in != *f)
				return *in == 0 && !any ? EOF : assigned;
			in++;
			f++;
			continue;
		}
		f++;
		if (*f == '*') {
			suppress = 1;
			f++;
		}
		if (*f >= '0' && *f <= '9') {
			width = 0;
			while (*f >= '0' && *f <= '9')
				width = width * 10 + (size_t)(*f++ - '0');
		}
		/* the length: hh h l ll j z t L, as 2 1 3 4 5 6 7 8 */
		if (f[0] == 'h' && f[1] == 'h') {
			len = 2;
			f += 2;
		} else if (f[0] == 'l' && f[1] == 'l') {
			len = 4;
			f += 2;
		} else if (*f == 'h' || *f == 'l' || *f == 'j' || *f == 'z' || *f == 't' || *f == 'L') {
			len = *f == 'h' ? 1 : *f == 'l' ? 3 : *f == 'j' ? 5 : *f == 'z' ? 6 : *f == 't' ? 7 : 8;
			f++;
		}
		conv = (unsigned char)*f++;
		if (conv == 0)
			return assigned;
		if (conv == 'n') {
			if (!suppress) {
				long long v = in - s;
				void *p = va_arg(a, void *);
				switch (len) {
				case 2: *(signed char *)p = (signed char)v; break;
				case 1: *(short *)p = (short)v; break;
				case 3: *(long *)p = (long)v; break;
				case 4: *(long long *)p = v; break;
				case 5: *(intmax_t *)p = (intmax_t)v; break;
				case 6: *(size_t *)p = (size_t)v; break;
				case 7: *(ptrdiff_t *)p = (ptrdiff_t)v; break;
				default: *(int *)p = (int)v; break;
				}
			}
			continue;
		}
		if (conv != 'c' && conv != '[')
			while (sc_space((unsigned char)*in))
				in++;
		if (*in == 0)
			return any ? assigned : EOF;
		any = 1;
		if (conv == 'c') {
			if (width == (size_t)-1)
				width = 1;
			for (n = 0; n < width && in[n]; n++)
				;
			if (n < width)
				return assigned;
			if (!suppress) {
				memcpy(va_arg(a, char *), in, n);
				assigned++;
			}
			in += n;
			continue;
		}
		if (conv == 's' || conv == '[') {
			unsigned char set[256];
			int neg = 0;
			memset(set, 0, sizeof set);
			if (conv == '[') {
				if (*f == '^') {
					neg = 1;
					f++;
				}
				if (*f == ']')
					set[(unsigned char)*f++] = 1;
				while (*f && *f != ']') {
					if (f[1] == '-' && f[2] && f[2] != ']') {
						int c;
						for (c = (unsigned char)f[0]; c <= (unsigned char)f[2]; c++)
							set[c] = 1;
						f += 3;
					} else {
						set[(unsigned char)*f++] = 1;
					}
				}
				if (*f != ']')
					return assigned;
				f++;
			}
			for (n = 0; n < width && in[n]; n++) {
				unsigned char c = (unsigned char)in[n];
				if (conv == 's' ? sc_space(c) : (set[c] != 0) == neg)
					break;
			}
			if (n == 0)
				return assigned;
			if (!suppress) {
				char *d = va_arg(a, char *);
				memcpy(d, in, n);
				d[n] = 0;
				assigned++;
			}
			in += n;
			continue;
		}
		if (conv == 'd' || conv == 'i' || conv == 'u' || conv == 'o' || conv == 'x' || conv == 'X' || conv == 'p') {
			int base = conv == 'd' || conv == 'u' ? 10 : conv == 'i' ? 0 : conv == 'o' ? 8 : 16;
			n = sc_int_len(in, width, base);
			if (n == 0 || n >= sizeof field)
				return assigned;
			memcpy(field, in, n);
			field[n] = 0;
			in += n;
			if (suppress)
				continue;
			if (conv == 'p') {
				*va_arg(a, void **) = (void *)(uintptr_t)strtoull(field, NULL, 16);
			} else if (conv == 'd' || conv == 'i') {
				long long v = strtoll(field, NULL, base);
				void *p = va_arg(a, void *);
				switch (len) {
				case 2: *(signed char *)p = (signed char)v; break;
				case 1: *(short *)p = (short)v; break;
				case 3: *(long *)p = (long)v; break;
				case 4: *(long long *)p = v; break;
				case 5: *(intmax_t *)p = (intmax_t)v; break;
				case 6: *(size_t *)p = (size_t)v; break;
				case 7: *(ptrdiff_t *)p = (ptrdiff_t)v; break;
				default: *(int *)p = (int)v; break;
				}
			} else {
				unsigned long long v = strtoull(field, NULL, base);
				void *p = va_arg(a, void *);
				switch (len) {
				case 2: *(unsigned char *)p = (unsigned char)v; break;
				case 1: *(unsigned short *)p = (unsigned short)v; break;
				case 3: *(unsigned long *)p = (unsigned long)v; break;
				case 4: *(unsigned long long *)p = v; break;
				case 5: *(uintmax_t *)p = (uintmax_t)v; break;
				case 6: *(size_t *)p = (size_t)v; break;
				case 7: *(ptrdiff_t *)p = (ptrdiff_t)v; break;
				default: *(unsigned *)p = (unsigned)v; break;
				}
			}
			assigned++;
			continue;
		}
		if ((conv == 'e' || conv == 'E' || conv == 'f' || conv == 'F' || conv == 'g' || conv == 'G' ||
		    conv == 'a' || conv == 'A') && len != 8) { /* long double has no value in the bitcode */
			n = sc_float_len(in, width);
			if (n == 0 || n >= sizeof field)
				return assigned;
			memcpy(field, in, n);
			field[n] = 0;
			in += n;
			if (suppress)
				continue;
			if (len == 3)
				*va_arg(a, double *) = strtod(field, NULL);
			else
				*va_arg(a, float *) = strtof(field, NULL);
			assigned++;
			continue;
		}
		return assigned; /* a conversion C does not define: the scan stops, as at a mismatch */
	}
	return assigned;
}

int
sscanf(const char *restrict s, const char *restrict f, ...)
{
	va_list a;
	int r;
	va_start(a, f);
	r = vsscanf(s, f, a);
	va_end(a);
	return r;
}
