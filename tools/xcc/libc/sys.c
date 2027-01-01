/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * sys.c: what xcc's C library asks of the system, through the bitcode's sys
 * call (src/isa/cbc/sys.lisp, <xcc/sys.h>): memory pages for malloc, the end
 * of the program and its handlers ([C23] 7.24.4), the clock and the names of
 * the environment. It takes no name that the C standard leaves to a program;
 * what the systems add is in src/os/<os>/libc.
 */
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <xcc/sys.h>

/* malloc.c's page source: n bytes of zeros aligned to 64 KiB, or NULL */
void *__xcc_pages(size_t n);
void __xcc_unpages(void *p, size_t n);

void *
__xcc_pages(size_t n)
{
	long long a = __xcc_sys(XCC_SYS_MAP, (long long)n, 0, 0, 0, 0, 0);

	return a < 0 ? NULL : (void *)(uintptr_t)a;
}

void
__xcc_unpages(void *p, size_t n)
{
	(void)__xcc_sys(XCC_SYS_UNMAP, (long long)(uintptr_t)p, (long long)n, 0, 0, 0, 0);
}

/* the program ends here, at once */
void
_Exit(int s)
{
	(void)__xcc_sys(XCC_SYS_EXIT, s, 0, 0, 0, 0, 0);
	for (;;)
		;
}

#define ATEXIT_MAX 32	/* C asks for at least 32 */

static struct {
	void (*fn[ATEXIT_MAX])(void);
	int n;
} g_exit;

int
atexit(void (*f)(void))
{
	if (g_exit.n == ATEXIT_MAX)
		return -1;
	g_exit.fn[g_exit.n++] = f;
	return 0;
}

/* <stdio.h>'s (src/lib/libc/stdio.lisp), once a stream was written: what the streams hold, written */
void (*__xcc_at_exit_flush)(void);

/* the handlers, the last registered first, the streams flushed, then the end */
void
exit(int s)
{
	while (g_exit.n > 0)
		g_exit.fn[--g_exit.n]();
	if (__xcc_at_exit_flush)
		__xcc_at_exit_flush();
	_Exit(s);
}

/* the end without the handlers: a status of 134, as a host's SIGABRT gives */
void
abort(void)
{
	fputs("abort\n", stderr);
	_Exit(134);
}

/* assert's end ([C23] 7.2.1.1): the expression and its place, then abort */
void
__assert_fail(const char *e, const char *file, unsigned line, const char *func)
{
	fprintf(stderr, "%s:%u: %s: Assertion `%s' failed.\n", file, line, func, e);
	abort();
}

/* clock C of the sys call (0 the time of day, 2 the processor's time of this program) -> 0, or less */
static int
read_clock(int c, struct timespec *t)
{
	uint64_t ts[2];

	if (__xcc_sys(XCC_SYS_CLOCK, c, (long long)(uintptr_t)ts, 0, 0, 0, 0) < 0)
		return -1;
	t->tv_sec = (time_t)ts[0];
	t->tv_nsec = (long)ts[1];
	return 0;
}

clock_t
clock(void)
{
	struct timespec ts;

	if (read_clock(2, &ts) < 0)
		return (clock_t)-1;
	return (clock_t)ts.tv_sec * CLOCKS_PER_SEC + ts.tv_nsec / 1000;
}

int
timespec_get(struct timespec *t, int base)
{
	return base == TIME_UTC && read_clock(0, t) == 0 ? base : 0;
}

time_t
time(time_t *t)
{
	struct timespec ts;

	if (read_clock(0, &ts) < 0)
		return (time_t)-1;
	if (t)
		*t = ts.tv_sec;
	return ts.tv_sec;
}

#define ENV_MAX 256

/* each name asked or set, its value kept (NULL value marks an unset name so getenv does not re-read the host):
 * setenv and unsetenv change it (src/os/unix/libc/io.c) */
struct __xcc_env {
	char *name[ENV_MAX], *value[ENV_MAX];
	int n;
} __xcc_env;

int __xcc_env_find(const char *name);

int
__xcc_env_find(const char *name)
{
	int i;

	for (i = 0; i < __xcc_env.n; i++)
		if (strcmp(__xcc_env.name[i], name) == 0)
			return i;
	return -1;
}

char *
getenv(const char *name)
{
	long long len;
	char *v;
	int i;

	if (name == NULL)
		return NULL;
	i = __xcc_env_find(name);
	if (i >= 0)
		return __xcc_env.value[i];
	len = __xcc_sys(XCC_SYS_ENV, (long long)(uintptr_t)name, 0, 0, 0, 0, 0);
	if (len < 0)
		return NULL;
	v = malloc((size_t)len + 1);
	if (v == NULL || __xcc_sys(XCC_SYS_ENV, (long long)(uintptr_t)name, (long long)(uintptr_t)v, len + 1, 0, 0, 0) != len) {
		free(v);
		return NULL;
	}
	if (__xcc_env.n < ENV_MAX) {
		__xcc_env.name[__xcc_env.n] = malloc(strlen(name) + 1);
		if (__xcc_env.name[__xcc_env.n]) {
			strcpy(__xcc_env.name[__xcc_env.n], name);
			__xcc_env.value[__xcc_env.n++] = v;
		}
	}
	return v;
}
