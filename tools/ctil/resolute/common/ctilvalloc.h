/* ctilvalloc.h - demand-committed virtual-memory reservation for ctil-lowered programs.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Implements CTIL_N(valloc)(size_t bytes) for large zero-initialised tables declared with
 * core:define-valloc (same model as tools/btil/src/obj.c's ctil_valloc / CTIL_VALLOC_OBJS):
 *   - Windows: VirtualAlloc(MEM_RESERVE) + lock-free VEH committing 64 KiB chunks on first
 *     read/write touch (zero upfront commit charge on CreateProcess, zero PE SizeOfImage bloat).
 *     Note: uncommitted pages fault only on user-mode memory accesses; do not pass uncommitted
 *     valloc buffers directly to kernel-mode Win32 I/O syscalls (ReadFile/WriteFile).
 *   - POSIX (Linux, Android, macOS, BSD, and xcc --own-libc): anonymous private mmap with
 *     MAP_NORESERVE where available (zero static .bss, kernel demand-zero paging).
 *   - Fallback (DJGPP / hosted non-POSIX): 4096-byte aligned calloc(1, ...).
 *
 * Include once per resolute, after platform headers and ctilrt.h.
 */
#ifndef CTIL_VALLOC_H
#define CTIL_VALLOC_H

#include <stddef.h>
#include <stdint.h>

#if defined(_WIN32)

#define CTIL_WIN_VALLOC_COMMIT_CHUNK ((uintptr_t)64u * 1024u)
#define CTIL_WIN_VALLOC_MAX_ARENAS 64

struct ctil_win_valloc_arena {
	uintptr_t lo;
	uintptr_t hi;
};

static struct ctil_win_valloc_arena ctil_win_valloc_arenas[CTIL_WIN_VALLOC_MAX_ARENAS];
static volatile LONG ctil_win_valloc_narenas;
static volatile LONG ctil_win_valloc_lock;
static PVOID ctil_win_valloc_veh_handle;

static size_t ctil_valloc_buf_str(char *buf, size_t cap, size_t at, const char *s)
{
	while (*s && at + 1 < cap)
		buf[at++] = *s++;
	buf[at] = '\0';
	return at;
}

static size_t ctil_valloc_buf_u64(char *buf, size_t cap, size_t at, uint64_t v)
{
	char tmp[24];
	size_t n = 0;
	do {
		tmp[n++] = (char)('0' + (unsigned)(v % 10u));
		v /= 10u;
	} while (v != 0);
	while (n > 0 && at + 1 < cap)
		buf[at++] = tmp[--n];
	buf[at] = '\0';
	return at;
}

#if defined(__GNUC__) || defined(__clang__)
__attribute__((noreturn))
#elif defined(_MSC_VER)
__declspec(noreturn)
#endif
static void ctil_win_valloc_fatal(const char *op, size_t bytes, unsigned long err, int in_veh)
{
	char msg[256];
	size_t n = 0;
	HANDLE herr;
	n = ctil_valloc_buf_str(msg, sizeof msg, n, CTIL_NAME ": VirtualAlloc ");
	n = ctil_valloc_buf_str(msg, sizeof msg, n, op);
	n = ctil_valloc_buf_str(msg, sizeof msg, n, " failed (");
	n = ctil_valloc_buf_u64(msg, sizeof msg, n, (uint64_t)bytes);
	n = ctil_valloc_buf_str(msg, sizeof msg, n, " bytes, GetLastError=");
	n = ctil_valloc_buf_u64(msg, sizeof msg, n, (uint64_t)err);
	n = ctil_valloc_buf_str(msg, sizeof msg, n, ")\n");
	herr = GetStdHandle(STD_ERROR_HANDLE);
	if (herr && herr != INVALID_HANDLE_VALUE) {
		DWORD wrote = 0;
		(void)WriteFile(herr, msg, (DWORD)n, &wrote, NULL);
	}
	if (in_veh)
		TerminateProcess(GetCurrentProcess(), 2);
	ExitProcess(2);
}

static LONG CALLBACK ctil_win_valloc_veh(PEXCEPTION_POINTERS ep)
{
	EXCEPTION_RECORD *er = ep->ExceptionRecord;
	uintptr_t addr;
	LONG i, n;
	if (er->ExceptionCode != EXCEPTION_ACCESS_VIOLATION || er->NumberParameters < 2 ||
	    (er->ExceptionInformation[0] != 0 && er->ExceptionInformation[0] != 1))
		return EXCEPTION_CONTINUE_SEARCH;
	addr = (uintptr_t)er->ExceptionInformation[1];
	n = InterlockedCompareExchange(&ctil_win_valloc_narenas, 0, 0);
	for (i = 0; i < n; i++) {
		uintptr_t lo = ctil_win_valloc_arenas[i].lo;
		uintptr_t hi = ctil_win_valloc_arenas[i].hi;
		if (addr >= lo && addr < hi) {
			uintptr_t clo = lo + ((addr - lo) & ~(CTIL_WIN_VALLOC_COMMIT_CHUNK - 1u));
			uintptr_t chi = clo + CTIL_WIN_VALLOC_COMMIT_CHUNK;
			size_t bytes;
			DWORD saved_err;
			if (chi > hi)
				chi = hi;
			bytes = (size_t)(chi - clo);
			saved_err = GetLastError();
			if (!VirtualAlloc((void *)clo, bytes, MEM_COMMIT, PAGE_READWRITE))
				ctil_win_valloc_fatal("commit", bytes, GetLastError(), 1);
			SetLastError(saved_err);
			return EXCEPTION_CONTINUE_EXECUTION;
		}
	}
	return EXCEPTION_CONTINUE_SEARCH;
}

void *CTIL_N(valloc)(size_t bytes)
{
	size_t span;
	void *p;
	LONG idx;
	if (bytes == 0)
		bytes = 1;
	span = (bytes + 4095u) & ~(size_t)4095u;
	if (span < bytes)
		span = bytes;
	while (InterlockedCompareExchange(&ctil_win_valloc_lock, 1, 0) != 0)
		SwitchToThread();
	if (ctil_win_valloc_narenas >= CTIL_WIN_VALLOC_MAX_ARENAS) {
		InterlockedExchange(&ctil_win_valloc_lock, 0);
		p = VirtualAlloc(NULL, span, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE);
		if (!p)
			ctil_win_valloc_fatal("reserve+commit", span, GetLastError(), 0);
		return p;
	}
	if (!ctil_win_valloc_veh_handle) {
		ctil_win_valloc_veh_handle = AddVectoredExceptionHandler(1, ctil_win_valloc_veh);
		if (!ctil_win_valloc_veh_handle) {
			InterlockedExchange(&ctil_win_valloc_lock, 0);
			p = VirtualAlloc(NULL, span, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE);
			if (!p)
				ctil_win_valloc_fatal("reserve+commit", span, GetLastError(), 0);
			return p;
		}
	}
	p = VirtualAlloc(NULL, span, MEM_RESERVE, PAGE_READWRITE);
	if (!p) {
		unsigned long err = GetLastError();
		InterlockedExchange(&ctil_win_valloc_lock, 0);
		ctil_win_valloc_fatal("reserve", span, err, 0);
	}
	idx = ctil_win_valloc_narenas;
	ctil_win_valloc_arenas[idx].lo = (uintptr_t)p;
	ctil_win_valloc_arenas[idx].hi = (uintptr_t)p + span;
	InterlockedIncrement(&ctil_win_valloc_narenas);
	InterlockedExchange(&ctil_win_valloc_lock, 0);
	return p;
}

#elif (defined(__unix__) || defined(__APPLE__) || defined(__ANDROID__)) && !defined(__DJGPP__) && !defined(__MSDOS__)

#if defined(MAP_ANON)
#define CTIL_VALLOC_MAP_ANON MAP_ANON
#else
#define CTIL_VALLOC_MAP_ANON MAP_ANONYMOUS
#endif
#if defined(MAP_NORESERVE)
#define CTIL_VALLOC_MAP_NORESERVE MAP_NORESERVE
#else
#define CTIL_VALLOC_MAP_NORESERVE 0
#endif

void *CTIL_N(valloc)(size_t bytes)
{
	void *p;
	if (bytes == 0)
		bytes = 1;
	p = mmap(NULL, bytes, PROT_READ | PROT_WRITE,
		 MAP_PRIVATE | CTIL_VALLOC_MAP_ANON | CTIL_VALLOC_MAP_NORESERVE, -1, 0);
	if (p == MAP_FAILED) {
		fprintf(stderr, CTIL_NAME ": out of memory mapping %zu bytes (%s)\n", bytes, strerror(errno));
		exit(2);
	}
	return p;
}

#else

void *CTIL_N(valloc)(size_t bytes)
{
	void *raw;
	uintptr_t aligned;
	if (bytes == 0)
		bytes = 1;
	if (bytes > SIZE_MAX - 4095u) {
		fprintf(stderr, CTIL_NAME ": out of memory allocating %zu bytes\n", bytes);
		exit(2);
	}
	raw = calloc(1, bytes + 4095u);
	if (!raw) {
		fprintf(stderr, CTIL_NAME ": out of memory allocating %zu bytes\n", bytes);
		exit(2);
	}
	aligned = ((uintptr_t)raw + 4095u) & ~(uintptr_t)4095u;
	return (void *)aligned;
}

#endif

#endif
