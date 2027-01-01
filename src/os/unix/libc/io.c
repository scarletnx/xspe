/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * io.c: the calls of POSIX ([POSIX]) that C's own library stands beside: the
 * files, the process's id, the clocks, the time of a file and of the day, and
 * the environment that getenv reads (tools/xcc/libc/sys.c), through the
 * bitcode's sys call (src/isa/cbc/sys.lisp, <xcc/sys.h>).
 */
#include <errno.h>
#include <fcntl.h>
#include <stdarg.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/time.h>
#include <time.h>
#include <unistd.h>
#include <utime.h>
#include <xcc/sys.h>

/* a sys call's answer as POSIX gives it: -1 with errno set for a negative one */
static long long
sys_ret(long long r)
{
	if (r < 0) {
		errno = (int)-r;
		return -1;
	}
	return r;
}

pid_t
getpid(void)
{
	return (pid_t)__xcc_sys(XCC_SYS_GETPID, 0, 0, 0, 0, 0, 0);
}

int
clock_gettime(clockid_t c, struct timespec *t)
{
	uint64_t ts[2];
	long long id = c == CLOCK_REALTIME ? 0 : c == CLOCK_PROCESS_CPUTIME_ID ? 2 : 1;

	if (sys_ret(__xcc_sys(XCC_SYS_CLOCK, id, (long long)(uintptr_t)ts, 0, 0, 0, 0)) < 0)
		return -1;
	t->tv_sec = (time_t)ts[0];
	t->tv_nsec = (long)ts[1];
	return 0;
}

/* the time of day; the zone, which POSIX leaves unspecified and no system keeps, is not written */
int
gettimeofday(struct timeval *restrict t, void *restrict zone)
{
	struct timespec ts;

	(void)zone;
	if (clock_gettime(CLOCK_REALTIME, &ts) < 0)
		return -1;
	t->tv_sec = ts.tv_sec;
	t->tv_usec = (suseconds_t)(ts.tv_nsec / 1000);
	return 0;
}

/* a file's times in whole seconds, or now for a null T */
int
utime(const char *p, const struct utimbuf *t)
{
	struct timespec ts[2];

	if (t == NULL)
		return utimensat(AT_FDCWD, p, NULL, 0);
	ts[0].tv_sec = t->actime;
	ts[1].tv_sec = t->modtime;
	ts[0].tv_nsec = ts[1].tv_nsec = 0;
	return utimensat(AT_FDCWD, p, ts, 0);
}

/* The sys call opens with the access mode, O_CREAT, O_EXCL, O_TRUNC and O_APPEND, close-on-exec where the host
 * has an exec; any other flag (O_NONBLOCK...) is refused with EINVAL rather than dropped. */
int
open(const char *p, int f, ...)
{
	int mode = 0;

	if (f & O_CREAT) {
		va_list a;

		va_start(a, f);
		mode = va_arg(a, int);
		va_end(a);
	}
	if ((f & O_ACCMODE) == O_ACCMODE || (f & ~(O_ACCMODE | O_CREAT | O_EXCL | O_TRUNC | O_APPEND | O_CLOEXEC))) {
		errno = EINVAL;
		return -1;
	}
	return (int)sys_ret(__xcc_sys(XCC_SYS_OPEN, (long long)(uintptr_t)p, f & ~O_CLOEXEC, mode, 0, 0, 0));
}

ssize_t
read(int fd, void *b, size_t n)
{
	return (ssize_t)sys_ret(__xcc_sys(XCC_SYS_READ, fd, (long long)(uintptr_t)b, (long long)n, 0, 0, 0));
}

ssize_t
write(int fd, const void *b, size_t n)
{
	return (ssize_t)sys_ret(__xcc_sys(XCC_SYS_WRITE, fd, (long long)(uintptr_t)b, (long long)n, 0, 0, 0));
}

int
close(int fd)
{
	return (int)sys_ret(__xcc_sys(XCC_SYS_CLOSE, fd, 0, 0, 0, 0, 0));
}

off_t
lseek(int fd, off_t o, int w)
{
	return (off_t)sys_ret(__xcc_sys(XCC_SYS_SEEK, fd, (long long)o, w, 0, 0, 0));
}

int
unlink(const char *p)
{
	return (int)sys_ret(__xcc_sys(XCC_SYS_UNLINK, (long long)(uintptr_t)p, 0, 0, 0, 0, 0));
}

#define ENV_MAX 256

/* getenv's names and values (tools/xcc/libc/sys.c) */
extern struct __xcc_env {
	char *name[ENV_MAX], *value[ENV_MAX];
	int n;
} __xcc_env;

int __xcc_env_find(const char *name);

int
setenv(const char *name, const char *v, int over)
{
	char *nv, *nn;
	int i;

	if (name == NULL || *name == 0 || strchr(name, '=') != NULL || v == NULL) {
		errno = EINVAL;
		return -1;
	}
	i = __xcc_env_find(name);
	if (i < 0 && !over) {
		if (getenv(name) != NULL)
			return 0;
		i = __xcc_env_find(name);
	}
	if (i >= 0) {
		if (!over && __xcc_env.value[i] != NULL)
			return 0;
		nv = malloc(strlen(v) + 1);
		if (nv == NULL) {
			errno = ENOMEM;
			return -1;
		}
		strcpy(nv, v);
		free(__xcc_env.value[i]);
		__xcc_env.value[i] = nv;
		return 0;
	}
	if (__xcc_env.n == ENV_MAX) {
		errno = ENOMEM;
		return -1;
	}
	nn = malloc(strlen(name) + 1);
	nv = malloc(strlen(v) + 1);
	if (nn == NULL || nv == NULL) {
		free(nn);
		free(nv);
		errno = ENOMEM;
		return -1;
	}
	strcpy(nn, name);
	strcpy(nv, v);
	__xcc_env.name[__xcc_env.n] = nn;
	__xcc_env.value[__xcc_env.n++] = nv;
	return 0;
}

int
unsetenv(const char *name)
{
	char *nn;
	int i;

	if (name == NULL || *name == 0 || strchr(name, '=') != NULL) {
		errno = EINVAL;
		return -1;
	}
	i = __xcc_env_find(name);
	if (i >= 0) {
		free(__xcc_env.value[i]);
		__xcc_env.value[i] = NULL;
		return 0;
	}
	if (__xcc_env.n == ENV_MAX) {
		errno = ENOMEM;
		return -1;
	}
	nn = malloc(strlen(name) + 1);
	if (nn == NULL) {
		errno = ENOMEM;
		return -1;
	}
	strcpy(nn, name);
	__xcc_env.name[__xcc_env.n] = nn;
	__xcc_env.value[__xcc_env.n++] = NULL;
	return 0;
}
