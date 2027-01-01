/* SPDX-License-Identifier: GPL-3.0-or-later */
/*
 * system.c: what C's own <signal.h> and system ask of a Unix: signal, raise,
 * and a shell run as a child ([C23] 7.14, 7.24.4.8, [POSIX]). Every program
 * has this file, with the systems' functions or without, so it takes and
 * defines no name of POSIX's that a C program may have for itself. The other
 * files of this folder share its state by the names that begin with __xcc_.
 */
#include <errno.h>
#include <signal.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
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

/* The handlers this program set: the sys call gives back the one before,
 * and sigaction (proc.c) asks without a change too. The sys call takes a
 * handler's address (a function of the image), 0 for SIG_DFL and 1 for
 * SIG_IGN. A handler runs on a state of its own, one at a time
 * (tools/cbcaot/runtime.c) */
sighandler_t __xcc_sig[32];
int __xcc_sig_flags[32];
sigset_t __xcc_sig_mask[32];

sighandler_t
signal(int s, sighandler_t h)
{
	long long r;

	if (s <= 0 || s >= 32) {
		errno = EINVAL;
		return SIG_ERR;
	}
	r = sys_ret(__xcc_sys(XCC_SYS_SIGNAL, s, (long long)(uintptr_t)h, 0, 0, 0, 0));
	if (r < 0)
		return SIG_ERR;
	__xcc_sig[s] = h;
	__xcc_sig_flags[s] = SA_RESTART;
	memset(&__xcc_sig_mask[s], 0, sizeof __xcc_sig_mask[s]);
	return (sighandler_t)(uintptr_t)r;
}

int
raise(int s)
{
	long long me = __xcc_sys(XCC_SYS_GETPID, 0, 0, 0, 0, 0, 0);

	return (int)sys_ret(__xcc_sys(XCC_SYS_KILL, me, s, 0, 0, 0, 0));
}

/* ---- fork, with pthread_atfork's handlers (pthread.c) ---- */

#define ATFORK_MAX 16
static struct {
	void (*prepare[ATFORK_MAX])(void), (*parent[ATFORK_MAX])(void), (*child[ATFORK_MAX])(void);
	int n;
} g_atfork;

int __xcc_atfork(void (*prepare)(void), void (*parent)(void), void (*child)(void));
long long __xcc_fork(void);

/* the handlers of pthread_atfork: prepare in the reverse order, parent and
 * child in the order given ([POSIX] pthread_atfork) -> 0, or ENOMEM past
 * ATFORK_MAX */
int
__xcc_atfork(void (*prepare)(void), void (*parent)(void), void (*child)(void))
{
	if (g_atfork.n == ATFORK_MAX)
		return ENOMEM;
	g_atfork.prepare[g_atfork.n] = prepare;
	g_atfork.parent[g_atfork.n] = parent;
	g_atfork.child[g_atfork.n] = child;
	g_atfork.n++;
	return 0;
}

/* the sys call's answer, 0 in the child and minus an errno for none. The
 * streams are flushed first, so that the child does not write again what the
 * parent's buffers held */
long long
__xcc_fork(void)
{
	long long r;
	int i;

	for (i = g_atfork.n - 1; i >= 0; i--)
		if (g_atfork.prepare[i])
			g_atfork.prepare[i]();
	fflush(NULL);
	r = __xcc_sys(XCC_SYS_FORK, 0, 0, 0, 0, 0, 0);
	for (i = 0; i < g_atfork.n; i++) {
		void (*f)(void) = r == 0 ? g_atfork.child[i] : g_atfork.parent[i];

		if (f)
			f();
	}
	return r;
}

/* ---- system ---- */

/* the action of signal S to H, as signal keeps it -> less than 0 for a refusal */
static long long
act(int s, sighandler_t h, int flags, uint64_t mask)
{
	return __xcc_sys(XCC_SYS_SIGACTION_EX, s, (long long)(uintptr_t)h, flags, (long long)mask, 0, 0);
}

static long long
mask(int how, uint64_t *set, uint64_t *old)
{
	return __xcc_sys(XCC_SYS_SIGPROCMASK, how, (long long)(uintptr_t)set, (long long)(uintptr_t)old, 0, 0, 0);
}

/* run CMD with /bin/sh -c ([POSIX] system): NULL checks whether a shell is
 * available; otherwise ignore SIGINT/SIGQUIT and block SIGCHLD in the parent
 * while waiting on the child (again after an EINTR), restoring them before
 * returning, and exit the child with 127 if exec fails */
int
system(const char *cmd)
{
	static const int quiet[2] = {SIGINT, SIGQUIT};
	uint64_t chld = (uint64_t)1 << (SIGCHLD - 1), old = 0;
	int have[2], have_mask, status = -1, i;
	long long pid, r;

	if (cmd == NULL)
		return __xcc_sys(XCC_SYS_ACCESS, (long long)(uintptr_t)"/bin/sh", 1, 0, 0, 0, 0) == 0;
	for (i = 0; i < 2; i++)
		have[i] = act(quiet[i], SIG_IGN, 0, 0) >= 0;
	have_mask = mask(SIG_BLOCK, &chld, &old) >= 0;
	pid = r = __xcc_fork();
	while (pid > 0 && (r = __xcc_sys(XCC_SYS_WAIT, pid, (long long)(uintptr_t)&status, 0, 0, 0, 0)) == -EINTR)
		;
	/* in the parent and in the child: the signals as they were */
	for (i = 0; i < 2; i++)
		if (have[i])
			(void)act(quiet[i], __xcc_sig[quiet[i]], __xcc_sig_flags[quiet[i]],
			    __xcc_sig_mask[quiet[i]].__val[0]);
	if (have_mask)
		(void)mask(SIG_SETMASK, &old, NULL);
	if (pid == 0) {
		const char *argv[4] = {"sh", "-c", cmd, NULL};

		(void)__xcc_sys(XCC_SYS_EXEC, (long long)(uintptr_t)"/bin/sh", (long long)(uintptr_t)argv, 0, 0, 0, 0);
		_Exit(127);
	}
	return r < 0 ? (int)sys_ret(r) : status;
}
