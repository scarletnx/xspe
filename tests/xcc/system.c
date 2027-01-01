/* SPDX-License-Identifier: GPL-3.0-or-later */
/* End-to-end xcc -o test for POSIX system(const char *cmd) in src/os/unix/libc/system.c:
 *   1. system(NULL) reports shell availability (non-zero) without clobbering errno.
 *   2. system("true") and system("exit N") return wait-encoded exit status (WIFEXITED / WEXITSTATUS).
 *   3. Shell redirection / side effects write the expected file in the temp work directory.
 *   4. Missing command reports shell exit status 127.
 *   5. SIGINT disposition and SIGCHLD mask are restored after system() returns. */
#include <errno.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/wait.h>
#include <unistd.h>

static volatile sig_atomic_t saw_int;

static void
on_int(int s)
{
	saw_int = s;
}

static int
fail(int code, const char *msg)
{
	fprintf(stderr, "system fail %d: %s (errno=%d %s)\n", code, msg, errno, strerror(errno));
	return code;
}

int
main(int argc, char **argv)
{
	char cmd[1024], path[512], buf[64];
	struct sigaction sa, cur;
	sigset_t mask;
	FILE *f;
	size_t n;
	int st;

	if (argc != 2)
		return fail(1, "need work dir arg");

	/* 1. NULL probes shell availability without disturbing errno */
	errno = EEXIST;
	if (system(NULL) == 0)
		return fail(2, "system(NULL) == 0");
	if (errno != EEXIST)
		return fail(3, "system(NULL) changed errno");

	/* 2. Zero and non-zero exit codes */
	st = system("true");
	if (st < 0 || !WIFEXITED(st) || WEXITSTATUS(st) != 0)
		return fail(4, "system(\"true\")");

	st = system("exit 7");
	if (st < 0 || !WIFEXITED(st) || WEXITSTATUS(st) != 7)
		return fail(5, "system(\"exit 7\")");

	st = system("exit 42");
	if (st < 0 || !WIFEXITED(st) || WEXITSTATUS(st) != 42)
		return fail(6, "system(\"exit 42\")");

	/* 3. Shell side effect (redirection and quoting) */
	snprintf(path, sizeof path, "%s/out.txt", argv[1]);
	snprintf(cmd, sizeof cmd, "printf 'hello-system-42' > '%s'", path);
	st = system(cmd);
	if (st < 0 || !WIFEXITED(st) || WEXITSTATUS(st) != 0)
		return fail(7, "system(printf > file)");
	f = fopen(path, "rb");
	if (f == NULL)
		return fail(8, "fopen side-effect file");
	memset(buf, 0, sizeof buf);
	n = fread(buf, 1, sizeof buf - 1, f);
	fclose(f);
	if (n != 15 || strcmp(buf, "hello-system-42") != 0)
		return fail(9, "side-effect file contents mismatch");

	/* 4. Missing command reports 127 */
	st = system("nonexistent_xcc_system_cmd_99999 2>/dev/null");
	if (st < 0 || !WIFEXITED(st) || WEXITSTATUS(st) != 127)
		return fail(10, "missing command status != 127");

	/* 5. SIGINT handler and SIGCHLD mask preserved across system() */
	memset(&sa, 0, sizeof sa);
	sa.sa_handler = on_int;
	sigemptyset(&sa.sa_mask);
	if (sigaction(SIGINT, &sa, NULL) != 0)
		return fail(11, "sigaction install SIGINT");
	st = system("exit 0");
	if (st < 0 || !WIFEXITED(st) || WEXITSTATUS(st) != 0)
		return fail(12, "system(\"exit 0\") with SIGINT handler");
	memset(&cur, 0, sizeof cur);
	if (sigaction(SIGINT, NULL, &cur) != 0 || cur.sa_handler != on_int)
		return fail(13, "SIGINT handler not restored");
	sigemptyset(&mask);
	if (sigprocmask(SIG_SETMASK, NULL, &mask) != 0 || sigismember(&mask, SIGCHLD) != 0)
		return fail(14, "SIGCHLD left blocked");

	puts("system ok");
	return 0;
}
