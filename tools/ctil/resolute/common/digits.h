/* digits.h - a number as text, for what a host itself says (a kit's numbers are written by Lisp: src/core/console.lisp).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * CTIL_UDEC(x), CTIL_DEC(x) with a sign, CTIL_HEX(x, width) in at least WIDTH upper-case digits, 23 at most: strings in the
 * host's character set, for host_write_host_string, good until the end of the block they stand in.
 */
#ifndef CTIL_DIGITS_H
#define CTIL_DIGITS_H

#include <stdint.h>

#define CTIL_DIGITS_ROOM 24 /* 20 digits of the largest number, a sign and the end */

/* X as digits of BASE, at least WIDTH of them, at the end of D, after a '-' with NEG -> their start in D */
static inline const char *ctil_digits(char *d, uint64_t x, unsigned base, unsigned width, int neg)
{
	unsigned at = CTIL_DIGITS_ROOM - 1u, first = width < at ? at - width : 0;
	d[at] = '\0';
	do {
		unsigned v = (unsigned)(x % base);
		d[--at] = (char)(v < 10 ? '0' + v : 'A' + (v - 10));
		x /= base;
	} while (x);
	while (at > first)
		d[--at] = '0';
	if (neg && at)
		d[--at] = '-';
	return d + at;
}

static inline const char *ctil_digits_signed(char *d, int64_t x)
{
	return ctil_digits(d, x < 0 ? (uint64_t)0 - (uint64_t)x : (uint64_t)x, 10, 1, x < 0);
}

#define CTIL_UDEC(x) ctil_digits((char[CTIL_DIGITS_ROOM]){0}, (x), 10, 1, 0)
#define CTIL_DEC(x) ctil_digits_signed((char[CTIL_DIGITS_ROOM]){0}, (x))
#define CTIL_HEX(x, width) ctil_digits((char[CTIL_DIGITS_ROOM]){0}, (x), 16, (width), 0)

#endif
