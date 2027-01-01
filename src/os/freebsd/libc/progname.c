/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * progname.c: getprogname and setprogname, the name that a BSD program goes
 * by: the last part of its argument 0, or of what setprogname was given.
 */
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <xcc/sys.h>

static const char *g_name;

static const char *
last_part(const char *p)
{
	const char *s = strrchr(p, '/');

	return s ? s + 1 : p;
}

const char *
getprogname(void)
{
	long long n;
	char *p;

	if (g_name == NULL && (n = __xcc_sys(XCC_SYS_ARG, 0, 0, 0, 0, 0, 0)) >= 0 && (p = malloc((size_t)n + 1)) != NULL) {
		(void)__xcc_sys(XCC_SYS_ARG, 0, (long long)(uintptr_t)p, n + 1, 0, 0, 0);
		g_name = last_part(p);
	}
	return g_name;
}

/* the string is the caller's, and stays in use */
void
setprogname(const char *name)
{
	g_name = last_part(name);
}
