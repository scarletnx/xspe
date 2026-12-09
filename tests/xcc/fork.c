/* SPDX-License-Identifier: GPL-3.0-or-later */
/* fork's child and its parent each have their own objects (tools/cbcaot/runtime.c, fork_child): the child sees
 * what the parent had at the fork, and what it writes after stays its own, an initialised object and a zeroed
 * one alike. Ahead of time with --native, and built by the build's C compiler with the host's library: one
 * golden. */
#define _POSIX_C_SOURCE 200809L
#include <stdint.h>
#include <stdio.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

const int ncheck = 2;

static int g = 1;
static int z[4];

/* the child's exit status (what it saw), and the parent's objects after it ended */
uint64_t
check(int k)
{
	pid_t pid;
	int st = -1;

	g = 10 + k;
	z[2] = 20 + k;
	fflush(stdout);
	pid = fork();
	if (pid == 0) {
		int seen = g * 100 + z[2];

		g = 99;
		z[2] = 98;
		_exit(seen % 256);
	}
	if (pid < 0 || waitpid(pid, &st, 0) != pid || !WIFEXITED(st))
		return 0;
	return (uint64_t)WEXITSTATUS(st) * 10000 + (uint64_t)g * 100 + (uint64_t)z[2];
}
