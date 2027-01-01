/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * errname.c: the objects program_invocation_name and
 * program_invocation_short_name of GNU's <errno.h>: argument 0, and its last
 * part. They are macros on this function, so a program that does not read
 * them has neither.
 */
#include <errno.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <xcc/sys.h>

/* the place of the name, or of its last part (BASE 1) */
char **
__xcc_invocation(int base)
{
	static char *name[2], none[1];
	long long n;

	if (name[0] == NULL) {
		name[0] = name[1] = none;
		n = __xcc_sys(XCC_SYS_ARG, 0, 0, 0, 0, 0, 0);
		if (n >= 0 && (name[0] = malloc((size_t)n + 1)) != NULL) {
			(void)__xcc_sys(XCC_SYS_ARG, 0, (long long)(uintptr_t)name[0], n + 1, 0, 0, 0);
			name[1] = strrchr(name[0], '/');
			name[1] = name[1] ? name[1] + 1 : name[0];
		} else {
			name[0] = none;
		}
	}
	return &name[base];
}
