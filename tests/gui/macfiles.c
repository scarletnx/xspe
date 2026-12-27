/* SPDX-License-Identifier: GPL-3.0-or-later */
/* What the menu's tests need of a file system and macOS has not, put in front of the test's program by
 * DYLD_INSERT_LIBRARIES (tests.cmake). The menu itself has none of it.
 *
 * - /dev/full, the full disk of runs.lisp: a link to it opens, and each write to it ends with ENOSPC.
 * - a name longer than PATH_MAX, which is 1024 bytes there and 4096 on Linux: panels.lisp makes files whose whole path
 *   the menu does not take (1039 bytes). Their folder is opened first, and the rest of the name is relative to it. */
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <stdarg.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

#define INTERPOSE(mine, theirs) \
	__attribute__((used, section("__DATA,__interpose"))) static const struct { \
		const void *with, *what; \
	} interpose_##theirs = { (const void *)(mine), (const void *)(theirs) }

static unsigned char full[1024]; /* 1: this descriptor is /dev/full */

/* the folder of a PATH that is too long, open, with the REST of the path behind it; -1 for any other path */
static int long_folder(const char *path, const char **rest)
{
	char head[PATH_MAX];
	size_t n = PATH_MAX - 1;
	if (strlen(path) < PATH_MAX)
		return -1;
	while (n > 0 && path[n] != '/')
		n--;
	if (n == 0)
		return -1;
	memcpy(head, path, n);
	head[n] = 0;
	*rest = path + n + 1;
	return open(head, O_RDONLY | O_DIRECTORY);
}

static int is_full(const char *path)
{
	char to[16];
	ssize_t n = readlink(path, to, sizeof to);
	return n == 9 && memcmp(to, "/dev/full", 9) == 0;
}

static int my_open(const char *path, int flags, ...)
{
	const char *rest;
	int fd, dir, mode = 0, sink = is_full(path);
	if (flags & O_CREAT) {
		va_list ap;
		va_start(ap, flags);
		mode = va_arg(ap, int);
		va_end(ap);
	}
	if (sink)
		fd = open("/dev/null", flags & ~(O_CREAT | O_TRUNC | O_EXCL));
	else if ((dir = long_folder(path, &rest)) >= 0) {
		fd = openat(dir, rest, flags, mode);
		close(dir);
	} else
		fd = open(path, flags, mode);
	if (fd >= 0 && fd < (int)sizeof full)
		full[fd] = (unsigned char)sink;
	return fd;
}
INTERPOSE(my_open, open);

static int my_mkdir(const char *path, mode_t mode)
{
	const char *rest;
	int r, dir = long_folder(path, &rest);
	if (dir < 0)
		return mkdir(path, mode);
	r = mkdirat(dir, rest, mode);
	close(dir);
	return r;
}
INTERPOSE(my_mkdir, mkdir);

static int no_room(int fd)
{
	if (fd < 0 || fd >= (int)sizeof full || !full[fd])
		return 0;
	errno = ENOSPC;
	return 1;
}

static ssize_t my_write(int fd, const void *buf, size_t n)
{
	return no_room(fd) ? -1 : write(fd, buf, n);
}
INTERPOSE(my_write, write);

static ssize_t my_pwrite(int fd, const void *buf, size_t n, off_t at)
{
	return no_room(fd) ? -1 : pwrite(fd, buf, n, at);
}
INTERPOSE(my_pwrite, pwrite);

static int my_close(int fd)
{
	if (fd >= 0 && fd < (int)sizeof full)
		full[fd] = 0;
	return close(fd);
}
INTERPOSE(my_close, close);
