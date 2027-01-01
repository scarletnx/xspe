/* SPDX-License-Identifier: GPL-3.0-or-later
 * Two forms that programs use and xcc's lowering refused (decls.cmake): a header's array with no size that the
 * same unit then defines with one (C23 6.2.7's composite type), and a string literal in parentheses. */
#include <stdio.h>

extern const unsigned char table[];
const unsigned char table[3] = { 1, 2, 7 };
static char text[] = ("text");
#define SAY(format, value) (printf((format), (value)))

int main(void)
{
	SAY("%d in the table\n", table[2]);
	SAY(("%s\n"), (text));
	return (int)(sizeof(table) * 10 + sizeof(("abc")));
}
