/* SPDX-License-Identifier: GPL-3.0-or-later */
/* fork's child and its parent each have their own objects (tools/cbcaot/runtime.c, fork_child): the child sees
 * what the parent had at the fork, and what it writes after stays its own, an initialised object, a zeroed one
 * and a page of zeros no one wrote before the fork (which the child's copy leaves out) alike; and what the parent
 * writes the moment fork returns, at the end of 64 MiB it wrote before, the child never sees (check 3). Ahead of
 * time with --native, and built by the build's C compiler with the host's library: one golden. */
#include <string.h>
#define _POSIX_C_SOURCE 200809L
#include <stdint.h>
#include <stdio.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

const int ncheck = 4;

static int g = 1;
static int z[4];
static unsigned char big[1 << 20];
static unsigned char wide[64u << 20];

/* the child's exit status (what it saw), and the parent's objects after it ended */
uint64_t
check(int k)
{
	pid_t pid;
	int st = -1;

	g = 10 + k;
	z[2] = 20 + k;
	if (k == 3)
		memset(wide, 1, sizeof wide);
	fflush(stdout);
	pid = fork();
	if (k == 3 && pid > 0)
		wide[sizeof wide - 1] = 7;
	if (pid == 0) {
		int seen = k == 3 ? wide[sizeof wide - 1] : k == 2 ? big[3 << 18] + 1 : (g * 100 + z[2]) % 256;

		g = 99;
		z[2] = 98;
		big[3 << 18] = 97;
		_exit(seen);
	}
	if (pid < 0 || waitpid(pid, &st, 0) != pid || !WIFEXITED(st))
		return 0;
	return (uint64_t)WEXITSTATUS(st) * 1000000 + (uint64_t)big[3 << 18] * 10000 + (uint64_t)g * 100 + (uint64_t)z[2];
}
