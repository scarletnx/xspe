/* SPDX-License-Identifier: GPL-3.0-or-later */
/* POSIX's file calls, time and strerror: xcc's C library (tools/xcc/libc/sys.c over the bitcode's sys call,
 * string.c) against the host's, one golden for both. The file is the test's own, in the folder it runs in,
 * named by the process's id so that the runs of one build can go at once. Each check gives back what it saw
 * as one number; what it prints comes first. */
/* O_CLOEXEC, for the host's headers in the build's C standard */
#define _POSIX_C_SOURCE 200809L
#include <errno.h>
#include <fcntl.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

const int ncheck = 7;

static char name[64];

static uint64_t
run(int k)
{
	char buf[64] = "";
	int fd, e;
	ssize_t n;
	time_t t = 0, now;
	uint64_t r = 0;

	if (name[0] == 0)
		snprintf(name, sizeof name, "xcc_unistd_%ld.tmp", (long)getpid());
	switch (k) {
	case 0:
		/* made, written, closed */
		fd = open(name, O_WRONLY | O_CREAT | O_TRUNC | O_CLOEXEC, 0644);
		n = write(fd, "hello, file\n", 12);
		return (uint64_t)(fd > 2) + (uint64_t)n * 10 + (uint64_t)(close(fd) == 0) * 1000;
	case 1:
		/* read whole, then from a seek */
		fd = open(name, O_RDONLY);
		n = read(fd, buf, sizeof buf);
		r = (uint64_t)n + (uint64_t)(memcmp(buf, "hello, file\n", 12) == 0) * 100;
		r += (uint64_t)lseek(fd, 7, SEEK_SET) * 1000;
		n = read(fd, buf, sizeof buf);
		r += (uint64_t)n * 100000 + (uint64_t)(memcmp(buf, "file\n", 5) == 0) * 10000000;
		r += (uint64_t)lseek(fd, -3, SEEK_END) * 100000000 + (uint64_t)lseek(fd, 1, SEEK_CUR) * 10000000000;
		close(fd);
		return r;
	case 2:
		/* O_APPEND writes at the end, past a seek to the start */
		fd = open(name, O_WRONLY | O_APPEND);
		lseek(fd, 0, SEEK_SET);
		n = write(fd, "more\n", 5);
		close(fd);
		fd = open(name, O_RDONLY);
		r = (uint64_t)n + (uint64_t)read(fd, buf, sizeof buf) * 10;
		close(fd);
		printf("[%.17s]\n", buf);
		return r;
	case 3:
		/* the errors, with their numbers and texts */
		errno = 0;
		fd = open("xcc-unistd-no-such-folder/file", O_RDONLY);
		e = errno;
		printf("open: %d %d %s\n", fd, e, strerror(e));
		errno = 0;
		n = read(-1, buf, 1);
		e = errno;
		printf("read: %ld %d %s\n", (long)n, e, strerror(e));
		errno = 0;
		n = write(-1, buf, 1);
		e = errno;
		printf("write: %ld %d %s\n", (long)n, e, strerror(e));
		errno = 0;
		r = (uint64_t)(close(-1) == -1) + (uint64_t)(errno == EBADF) * 10;
		return r;
	case 4:
		/* unlinked once; the second time and an open after it fail */
		r = (uint64_t)(unlink(name) == 0);
		errno = 0;
		r += (uint64_t)(unlink(name) == -1) * 10 + (uint64_t)(errno == ENOENT) * 100;
		r += (uint64_t)(open(name, O_RDONLY) == -1) * 1000;
		return r;
	case 5:
		now = time(&t);
		return (uint64_t)(now == t) + (uint64_t)(now > 1700000000) * 10;
	case 6:
		/* every text strerror has, and an unknown number on each side */
		for (e = -1; e <= 41; e++)
			printf("%d %s\n", e, strerror(e));
		printf("75 %s\n", strerror(75));
		return 0;
	}
	return 0;
}

/* what a check printed goes out before its line: lowered, the line is the host's and the library's stdout a
 * buffer */
uint64_t
check(int k)
{
	uint64_t r = run(k);

	fflush(stdout);
	return r;
}
