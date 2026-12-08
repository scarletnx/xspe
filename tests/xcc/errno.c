/* SPDX-License-Identifier: GPL-3.0-or-later */
/* errno across a call of the host by name (tools/xcc/README.md, "Calls of the host"): the host's dup sets it and
 * the program reads it; the library's read, over the sys call, sets the same one. Ahead of time with --native,
 * and built by the build's C compiler with the host's library: one golden. */
#define _POSIX_C_SOURCE 200809L
#include <errno.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <unistd.h>

const int ncheck = 3;

uint64_t
check(int k)
{
	char c;
	int r;

	errno = 0;
	switch (k) {
	case 0:
		r = dup(-1);
		return (uint64_t)(r == -1) + (uint64_t)errno * 10;
	case 1:
		r = (int)read(-1, &c, 1);
		return (uint64_t)(r == -1) + (uint64_t)errno * 10;
	case 2:
		r = dup(-1);
		printf("dup(-1) = %d: %s\n", r, strerror(errno));
		return (uint64_t)errno;
	}
	return 0;
}
