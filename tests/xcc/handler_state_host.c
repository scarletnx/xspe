/* handler_state_host.c - the host's side of xcc_handler_state: a handler of the image's called where a fault
 * interrupted the image's code, as Windows calls a vectored exception handler. Lazy pages give the faults.
 * With the argument "plain" the handler is called as an ordinary callback, which clobbers the interrupted code.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>

#define PAGES 64

extern long walk(long *mem, long pages);
extern long on_fault(long *nested);
extern long handled_count(void);
extern long handled_wrong_count(void);
extern int64_t cbc_aot_on_handler(int64_t (*fn)(void *), void *arg);

static char *lazy, *inner;
static size_t page, span;
static int plain, first = 1;

static void fault(int sig, siginfo_t *si, void *uc)
{
	char *at = (char *)((uintptr_t)si->si_addr & ~(uintptr_t)(page - 1));
	long *nested = NULL;

	(void)sig;
	(void)uc;
	if (!((at >= lazy && at < lazy + span) || (at >= inner && at < inner + span)) ||
	    mprotect(at, page, PROT_READ | PROT_WRITE) != 0)
		_exit(9);
	if (first) {
		first = 0;
		nested = (long *)inner;
	}
	if (plain)
		(void)on_fault(nested);
	else
		(void)cbc_aot_on_handler((int64_t(*)(void *))on_fault, nested);
}

int main(int argc, char **argv)
{
	struct sigaction sa;
	long lazily, eagerly;
	char *eager;

	plain = argc > 1 && strcmp(argv[1], "plain") == 0;
	page = (size_t)sysconf(_SC_PAGESIZE);
	span = PAGES * (page > 4096 ? page : 4096);
	lazy = mmap(NULL, span, PROT_NONE, MAP_PRIVATE | MAP_ANON, -1, 0);
	inner = mmap(NULL, span, PROT_NONE, MAP_PRIVATE | MAP_ANON, -1, 0);
	eager = mmap(NULL, span, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
	if (lazy == MAP_FAILED || inner == MAP_FAILED || eager == MAP_FAILED)
		return 2;
	eagerly = walk((long *)eager, PAGES);
	memset(&sa, 0, sizeof sa);
	sa.sa_sigaction = fault;
	sa.sa_flags = SA_SIGINFO | SA_NODEFER;
	sigaction(SIGSEGV, &sa, NULL);
	sigaction(SIGBUS, &sa, NULL);
	lazily = walk((long *)lazy, PAGES);
	if (eagerly == -1 || lazily != eagerly || handled_count() < 2 || handled_wrong_count() != 0) {
		printf("FAIL: lazy %ld, eager %ld, handled %ld, wrong %ld\n", lazily, eagerly, handled_count(),
		       handled_wrong_count());
		return 1;
	}
	printf("ok\n");
	return 0;
}
