/* SPDX-License-Identifier: GPL-3.0-or-later */
/* uapi.c - the kernel's interfaces of src/os/linux/uapi.lisp, by xcc's Linux layer and by the system's headers.
 * uapi.cmake writes uapi_values.h, a line for each number and for each field's place, from what the layer declares; then
 * epoll, eventfd and io_uring are used. The two programs must say the same. */
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <sys/epoll.h>
#include <sys/eventfd.h>
#include <sys/syscall.h>
#include <time.h>
#include <unistd.h>
#include "uapi_headers.h"
#include "uring.h"

#define NUMBER(n) printf(#n " %llx\n", (unsigned long long)(uint32_t)(n));
#define RECORD(r) printf(#r " %u\n", (unsigned)sizeof(struct r));
#define FIELD(r, f) printf(#r "." #f " %u %u\n", (unsigned)offsetof(struct r, f), (unsigned)sizeof((struct r *)0)->f);

static void epoll(void)
{
	struct epoll_event ev = { .events = EPOLLIN }, got[2];
	struct timespec ts = { 0, 2000000 };
	eventfd_t v = 0;
	int ep = epoll_create1(EPOLL_CLOEXEC), fd = eventfd(0, EFD_CLOEXEC | EFD_NONBLOCK), n;

	ev.data.u64 = 0x123456789abcdefull;
	printf("epoll %d %d %d", ep >= 0, fd >= 0, epoll_ctl(ep, EPOLL_CTL_ADD, fd, &ev));
	printf(" %d", epoll_ctl(ep, EPOLL_CTL_ADD, fd, &ev) < 0 ? errno : 0);
	printf(" idle %d %d", epoll_wait(ep, got, 2, 1), epoll_pwait2(ep, got, 2, &ts, NULL));
	printf(" write %d", eventfd_write(fd, 41) + eventfd_write(fd, 1));
	memset(got, 0, sizeof got);
	n = epoll_pwait2(ep, got, 2, NULL, NULL);
	printf(" ready %d %x %llx", n, (unsigned)got[0].events, (unsigned long long)got[0].data.u64);
	n = eventfd_read(fd, &v);
	printf(" read %d %llu", n, (unsigned long long)v);
	n = eventfd_read(fd, &v);
	printf(" %d %d\n", n, errno);
	close(fd);
	close(ep);
}

/* the ring of the hosts themselves (uring.h): a poll that an eventfd ends, and a time that runs out */
static void ring(void)
{
	static struct uring r;
	static struct __kernel_timespec ts;
	struct io_uring_sqe *e;
	int fd = eventfd(0, EFD_CLOEXEC), rc = uring_open(&r, 8), seen = 0, i;
	long long poll_res = 0, time_res = 0;

	printf("ring %d", rc);
	if (rc == 0) {
		e = uring_sqe(&r);
		e->opcode = IORING_OP_POLL_ADD;
		e->fd = fd;
		e->poll_events = 1;
		e->user_data = 1;
		e = uring_sqe(&r);
		ts.tv_nsec = 2000000;
		e->opcode = IORING_OP_TIMEOUT;
		e->addr = (uint64_t)(uintptr_t)&ts;
		e->len = 1;
		e->user_data = 2;
		for (i = 0; i < 2; i++) {
			if (uring_submit(&r, 1) < 0)
				break;
			URING_EACH_CQE(&r, tag, res, {
				seen++;
				if (tag == 1)
					poll_res = res;
				else
					time_res = res;
			});
			if (seen == 1)
				eventfd_write(fd, 1);
		}
		printf(" seen %d poll %lld time %lld", seen, poll_res, time_res);
		uring_close(&r);
	}
	printf("\n");
	close(fd);
}

int main(void)
{
#include "uapi_values.h"
	epoll();
	ring();
	return 0;
}
