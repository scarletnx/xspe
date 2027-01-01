/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * event.c: <sys/epoll.h> and <sys/eventfd.h>. Each function is one call of
 * the kernel's, which syscall() carries by its x86-64 number.
 */
#include <errno.h>
#include <stddef.h>
#include <sys/epoll.h>
#include <sys/eventfd.h>
#include <sys/syscall.h>
#include <unistd.h>

int
epoll_create1(int flags)
{
	return (int)syscall(SYS_epoll_create1, (long)flags);
}

int
epoll_create(int size)
{
	if (size <= 0) {
		errno = EINVAL;
		return -1;
	}
	return epoll_create1(0);
}

int
epoll_ctl(int ep, int op, int fd, struct epoll_event *ev)
{
	return (int)syscall(SYS_epoll_ctl, (long)ep, (long)op, (long)fd, ev);
}

int
epoll_pwait(int ep, struct epoll_event *ev, int max, int ms, const sigset_t *mask)
{
	return (int)syscall(SYS_epoll_pwait, (long)ep, ev, (long)max, (long)ms, mask);
}

int
epoll_wait(int ep, struct epoll_event *ev, int max, int ms)
{
	return epoll_pwait(ep, ev, max, ms, NULL);
}

int
epoll_pwait2(int ep, struct epoll_event *ev, int max, const struct timespec *t, const sigset_t *mask)
{
	return (int)syscall(SYS_epoll_pwait2, (long)ep, ev, (long)max, t, mask);
}

int
eventfd(unsigned n, int flags)
{
	return (int)syscall(SYS_eventfd2, (long)n, (long)flags);
}

int
eventfd_read(int fd, eventfd_t *v)
{
	return read(fd, v, sizeof *v) == (ssize_t)sizeof *v ? 0 : -1;
}

int
eventfd_write(int fd, eventfd_t v)
{
	return write(fd, &v, sizeof v) == (ssize_t)sizeof v ? 0 : -1;
}
