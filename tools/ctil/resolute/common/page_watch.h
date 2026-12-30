/* page_watch.h - which pages of a mapping were written since somebody last asked.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * One question: page_watch_ask gives a range's GENERATION, a number that is larger than at the last question when a
 * page of the range was written since. Whoever copies the range keeps the number that he was given BEFORE he read it;
 * the copy is good for as long as the question gives that number again. A question clears the host's own note of the
 * writes, so there is one table of generations for all who ask, and none of them takes another's answer.
 *
 * The host's part is Linux's, in two forms with the same answers:
 *
 *   PAGE_WATCH_ASKS (6.7 on)    userfaultfd's asynchronous write protection, where the kernel itself lifts a page's
 *                               protection at the first write, and the PAGEMAP_SCAN ioctl, which gives the pages written and
 *                               protects them again in one step, so that no write falls between the two. A question is a
 *                               system call; a write costs next to nothing, and a system call that writes works
 *   PAGE_WATCH_FAULTS (6.4 on)  userfaultfd's write protection with a signal: the first write to a page faults, and the
 *                               handler (page_watch_fault, from the caller's SIGBUS handler) gives the page its new
 *                               generation, then lifts the protection. A question about pages that were not written reads
 *                               memory and no more; a write to a page that was asked about costs a fault. A system call
 *                               that writes into such a page fails with EFAULT: whoever makes one says so before it
 *                               (page_watch_let) and after it (page_watch_done). Its pages stay open between the two, and a
 *                               question about them is answered as if they were written just now
 *
 * Which one costs less depends on how often is asked and how much is written, so the watch counts both and changes over
 * when the other form would have saved more than the change costs (page_watch_weigh); what a question, a fault and a
 * protection cost is measured when the watch is opened, on memory of its own.
 *
 * Not seen: a write through a second mapping of the same memory (page_watch_twice marks such pages: they are taken as
 * written at each question) and a write that goes round the page tables: a card's into memory that it was given, a disk's
 * into a page (O_DIRECT). Whoever starts one tells it when it is done (page_watch_note). Whoever maps memory anew inside
 * the mapping tells that too: the asking form sees it by itself, the faulting one does not.
 * A processor with no atomic access to 8 bytes has the asking form alone.
 *
 * The caller holds a lock around each call but page_watch_fault, page_watch_let, page_watch_done and page_watch_look, which
 * any thread makes at any time. Included by unix.c and by tests/hostisa/page_watch.c.
 */
#ifndef XSPE_RESOLUTE_COMMON_PAGE_WATCH_H
#define XSPE_RESOLUTE_COMMON_PAGE_WATCH_H

#include <errno.h>
#include <sched.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

/* the generation of what cannot be told: larger than any other, and never good to keep */
#define PAGE_WATCH_UNKNOWN UINT64_MAX

enum { PAGE_WATCH_NONE, PAGE_WATCH_ASKS, PAGE_WATCH_FAULTS };

/* 8 bytes that are accessed atomically. IA-32's ABI aligns a uint64_t of a structure to 4 only, where clang makes an
 * atomic access of it a call into libatomic: a kit that is not linked with it does not link */
typedef uint64_t __attribute__((aligned(8))) page_watch_u64;

struct page_watch {
	uint8_t *base;      /* the mapping's first byte, on a page */
	uint64_t pages;     /* its length */
	uint64_t page;      /* the host's page, in bytes */
	uint64_t clock;     /* the last generation given */
	page_watch_u64 *gen; /* each page's; 0: never asked about, PAGE_WATCH_UNKNOWN: mapped twice */
	uint32_t *point;    /* each page's: the point of its last question, 0: none */
	uint8_t *shut;      /* each page's: 1 = the next store to it faults */
	uint32_t turn;      /* the lock of clock, gen and shut, which the fault's handler takes too */
	int form, wish;     /* the form in use, and the one to change to, PAGE_WATCH_NONE: stay */
	int only;           /* the form that was asked for (page_watch_only), PAGE_WATCH_NONE: the one that costs less */
	int uffd, pagemap;  /* the asking form's, -1: the host has it not */
	int trap;           /* the faulting form's userfaultfd, -1 */
	/* what they cost, in nanoseconds: a question, a look at pages that are shut, shutting a page, the fault of a store to
	 * it, reading a page again */
	uint64_t ns_ask, ns_look, ns_shut, ns_fault, ns_read;
	page_watch_u64 looks; /* since the last weighing, as lifts is */
	uint64_t lifts;
	uint64_t known;     /* pages that were asked about */
	int64_t regret;     /* nanoseconds that the other form would have saved, 0 at least */
	uint64_t changes;
};

#define PAGE_WATCH_LOAD(at)       __atomic_load_n((at), __ATOMIC_ACQUIRE)
#define PAGE_WATCH_STORE(at, v)   __atomic_store_n((at), (v), __ATOMIC_RELEASE)

/* The generations and the count of looks are 8 bytes. A processor with no atomic access to 8 (an i486, 32-bit PowerPC
 * and MIPS) reads and stores them plainly, which is right for the asking form, whose table is touched under the caller's
 * lock alone. The faulting form reads them with no lock while its handler stores one, so it is refused there. (32 bits
 * would be no way out: they wrap, and a wrapped generation says "not written") */
#if defined(__GCC_ATOMIC_LLONG_LOCK_FREE) && __GCC_ATOMIC_LLONG_LOCK_FREE != 2
#define PAGE_WATCH_PLAIN            1
#define PAGE_WATCH_NO_FAULTS        "a store's fault cannot tell on a processor with no atomic access to 8 bytes"
#define PAGE_WATCH_ALSO             "; " PAGE_WATCH_NO_FAULTS
#define PAGE_WATCH_GEN_LOAD(at)     (*(at))
#define PAGE_WATCH_GEN_STORE(at, v) ((void)(*(at) = (v)))
#define PAGE_WATCH_COUNT(at)        ((void)(*(at) += 1))
#else
#define PAGE_WATCH_ALSO             ""
#define PAGE_WATCH_GEN_LOAD(at)     PAGE_WATCH_LOAD(at)
#define PAGE_WATCH_GEN_STORE(at, v) PAGE_WATCH_STORE(at, v)
#define PAGE_WATCH_COUNT(at)        __atomic_store_n((at), __atomic_load_n((at), __ATOMIC_RELAXED) + 1, __ATOMIC_RELAXED)
#endif

static inline void page_watch_enter(struct page_watch *w)
{
	while (__atomic_exchange_n(&w->turn, 1, __ATOMIC_ACQUIRE))
		sched_yield();
}

/* a system call that writes the bytes [AT, END), in its thread's stack while it runs. All of them are in one list, whatever
 * they write and whether anything is watched yet: a watch may be opened while one runs */
struct page_watch_call {
	uintptr_t at, end;
	struct page_watch_call *next, **prev;
};
static struct page_watch_call *page_watch_calls;
static uint32_t page_watch_calls_turn;

static inline void page_watch_calls_enter(void)
{
	while (__atomic_exchange_n(&page_watch_calls_turn, 1, __ATOMIC_ACQUIRE))
		sched_yield();
}

static inline void page_watch_calls_leave(void)
{
	PAGE_WATCH_STORE(&page_watch_calls_turn, 0);
}

/* the system call C is about to write the BYTES at AT */
static inline void page_watch_begun(struct page_watch_call *c, const void *at, uint64_t bytes)
{
	c->at = (uintptr_t)at;
	c->end = c->at + (uintptr_t)bytes;
	page_watch_calls_enter();
	c->next = page_watch_calls;
	c->prev = &page_watch_calls;
	if (c->next)
		c->next->prev = &c->next;
	page_watch_calls = c;
	page_watch_calls_leave();
}

/* the system call C is over. It may have written until now, so that its pages, which are open, are told once more */
static inline void page_watch_done(struct page_watch_call *c)
{
	page_watch_calls_enter();
	*c->prev = c->next;
	if (c->next)
		c->next->prev = c->prev;
	page_watch_calls_leave();
}

static inline void page_watch_leave(struct page_watch *w)
{
	PAGE_WATCH_STORE(&w->turn, 0);
}

/* a page of [first, last] was written: a new generation for it. In turn */
static inline void page_watch_written(struct page_watch *w, uint64_t first, uint64_t last, uint64_t gen)
{
	uint64_t p;
	for (p = first; p <= last; p++)
		if (w->gen[p] != PAGE_WATCH_UNKNOWN) {
			w->known += w->gen[p] == 0;
			PAGE_WATCH_GEN_STORE(&w->gen[p], gen);
		}
}

/* the pages of the BYTES at offset AT, none when they are not all in the mapping */
static inline int page_watch_span(const struct page_watch *w, uint64_t at, uint64_t bytes, uint64_t *first, uint64_t *last)
{
	uint64_t all = w->pages * w->page;
	if (!w->gen || bytes == 0 || at >= all || bytes > all - at)
		return 0;
	*first = at / w->page;
	*last = (at + bytes - 1) / w->page;
	return 1;
}

static uint64_t page_watch_lift(struct page_watch *w, uint64_t first, uint64_t last);

/* the BYTES at AT were written by something that the host cannot see, or other memory was mapped there */
static inline void page_watch_note(struct page_watch *w, uint64_t at, uint64_t bytes)
{
	uint64_t first, last, p;
	if (!page_watch_span(w, at, bytes, &first, &last))
		return;
	page_watch_enter(w);
	page_watch_lift(w, first, last);
	++w->clock;
	for (p = first; p <= last; p++)
		if (w->gen[p] != 0)             /* (nobody holds a generation of the others) */
			page_watch_written(w, p, p, w->clock);
	page_watch_leave(w);
}

/* the BYTES at AT are mapped at a second place as well (ON), or no longer */
static inline void page_watch_twice(struct page_watch *w, uint64_t at, uint64_t bytes, int on)
{
	uint64_t first, last, p;
	if (!page_watch_span(w, at, bytes, &first, &last))
		return;
	page_watch_enter(w);
	page_watch_lift(w, first, last);
	++w->clock;
	for (p = first; p <= last; p++) {
		uint64_t g = w->gen[p];
		if (on) {
			w->known -= g != 0 && g != PAGE_WATCH_UNKNOWN;
			PAGE_WATCH_GEN_STORE(&w->gen[p], PAGE_WATCH_UNKNOWN);
		} else if (g != 0) {
			w->known += g == PAGE_WATCH_UNKNOWN;
			PAGE_WATCH_GEN_STORE(&w->gen[p], w->clock);
		}
	}
	page_watch_leave(w);
}

#if defined(__linux__) && !defined(__ANDROID__)
#include <fcntl.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <sys/syscall.h>
#include <time.h>
#include <unistd.h>
#endif

/* Android: an older system ends the program for the call, before it could be refused */
#if defined(__linux__) && !defined(__ANDROID__) && defined(SYS_userfaultfd)
/* the kernel's structures and numbers, under names of our own: <linux/fs.h> and <linux/userfaultfd.h> have them only
 * since 6.7, and a program built on older headers runs on a newer kernel */
struct page_watch_api { uint64_t api, features, ioctls; };
struct page_watch_register { uint64_t start, len, mode, ioctls; };
struct page_watch_region { uint64_t start, end, categories; };
struct page_watch_scan {
	uint64_t size, flags, start, end, walk_end, vec, vec_len, max_pages;
	uint64_t category_inverted, category_mask, category_anyof_mask, return_mask;
};
#define PAGE_WATCH_USER_MODE_ONLY 1                              /* UFFD_USER_MODE_ONLY */
#define PAGE_WATCH_API            UINT64_C(0xAA)                 /* UFFD_API */
/* UFFD_FEATURE_WP_HUGETLBFS_SHMEM, _WP_UNPOPULATED, _WP_ASYNC */
#define PAGE_WATCH_FEATURES       (UINT64_C(1) << 12 | UINT64_C(1) << 13 | UINT64_C(1) << 15)
#define PAGE_WATCH_MODE_WP        UINT64_C(2)                    /* UFFDIO_REGISTER_MODE_WP */
#define PAGE_WATCH_IOC_API        _IOWR(0xAA, 0x3F, struct page_watch_api)
#define PAGE_WATCH_IOC_REGISTER   _IOWR(0xAA, 0x00, struct page_watch_register)
#define PAGE_WATCH_IOC_SCAN       _IOWR('f', 16, struct page_watch_scan)
#define PAGE_WATCH_SCAN_PROTECT   (UINT64_C(1) | UINT64_C(2))    /* PM_SCAN_WP_MATCHING | PM_SCAN_CHECK_WPASYNC */
#define PAGE_WATCH_IS_WRITTEN     UINT64_C(2)                    /* PAGE_IS_WRITTEN */

struct page_watch_range { uint64_t start, len; };
struct page_watch_protect { uint64_t start, len, mode; };
/* UFFD_FEATURE_PAGEFAULT_FLAG_WP, _SIGBUS, _WP_HUGETLBFS_SHMEM, _WP_UNPOPULATED */
#define PAGE_WATCH_TRAPS          (UINT64_C(1) | UINT64_C(1) << 7 | UINT64_C(1) << 12 | UINT64_C(1) << 13)
#define PAGE_WATCH_IOC_UNREGISTER _IOR(0xAA, 0x01, struct page_watch_range)
#define PAGE_WATCH_IOC_PROTECT    _IOWR(0xAA, 0x06, struct page_watch_protect)

/* the pages [first, last] are watched by the userfaultfd FD */
static int page_watch_arm(struct page_watch *w, int fd, uint64_t first, uint64_t last)
{
	struct page_watch_register r;
	memset(&r, 0, sizeof r);
	r.start = (uint64_t)(uintptr_t)w->base + first * w->page;
	r.len = (last - first + 1) * w->page;
	r.mode = PAGE_WATCH_MODE_WP;
	return ioctl(fd, PAGE_WATCH_IOC_REGISTER, &r);
}

/* the next store to each of N pages from FIRST faults (ON), or none does -> 0 or -1 */
static int page_watch_shut(struct page_watch *w, uint64_t first, uint64_t n, int on)
{
	struct page_watch_protect q;
	int armed = 0, bad = 0;
	q.start = (uint64_t)(uintptr_t)w->base + first * w->page;
	q.len = n * w->page;
	q.mode = on ? 1 : 0;
	while (ioctl(w->trap, PAGE_WATCH_IOC_PROTECT, &q) != 0) {
		if (errno == EAGAIN)
			continue;
		if (errno != ENOENT)
			return -1;
		/* memory of the range was mapped after the last question: to be shut, it is watched first. To be opened, it is
		 * open, but the kernel stops at it, so the rest goes a page at a time */
		if (on) {
			if (armed || (page_watch_arm(w, w->trap, 0, w->pages - 1) != 0 && page_watch_arm(w, w->trap, first, first + n - 1) != 0))
				return -1;
			armed = 1;
		} else {
			for (; n > 1; n--)
				bad |= page_watch_shut(w, first + n - 1, 1, 0);
			if (q.len == w->page)
				return bad;
			q.len = w->page;
		}
	}
	return bad;
}

/* ask the kernel about the pages [first, last] -> 0, or -1 when it does not tell */
static int page_watch_scan(struct page_watch *w, uint64_t first, uint64_t last)
{
	struct page_watch_region v[64];
	struct page_watch_scan q;
	uint64_t base = (uint64_t)(uintptr_t)w->base, gen = 0;
	int armed = 0;
	memset(&q, 0, sizeof q);
	q.size = sizeof q;
	q.flags = PAGE_WATCH_SCAN_PROTECT;
	q.start = base + first * w->page;
	q.end = base + (last + 1) * w->page;
	q.vec = (uint64_t)(uintptr_t)v;
	q.vec_len = sizeof v / sizeof v[0];
	q.category_mask = q.return_mask = PAGE_WATCH_IS_WRITTEN;
	while (q.start < q.end) {
		long k, n = ioctl(w->pagemap, PAGE_WATCH_IOC_SCAN, &q);
		if (n < 0) {
			/* EPERM: memory of the range is not watched, for it was mapped after the last question (or this is the
			 * first). Watch it, and take all of the range as written. The whole mapping at once, for a range of its
			 * own makes the kernel cut the mapping up; a store costs nothing more before its page is asked about */
			if (errno != EPERM || armed || (page_watch_arm(w, w->uffd, 0, w->pages - 1) != 0 &&
			                                 page_watch_arm(w, w->uffd, first, last) != 0))
				return -1;
			armed = 1;
			q.start = base + first * w->page;
			page_watch_written(w, first, last, gen ? gen : (gen = ++w->clock));
			continue;
		}
		for (k = 0; k < n; k++)
			page_watch_written(w, (v[k].start - base) / w->page, (v[k].end - base) / w->page - 1,
				gen ? gen : (gen = ++w->clock));
		q.start = q.walk_end;
	}
	return 0;
}

/* the shut pages of [first, last] can be written again -> how many. Each has a new generation and counts as open before it is:
 * from then on other threads' stores land in it, and who asks without the turn must not find the page shut any more. In turn */
static uint64_t page_watch_lift(struct page_watch *w, uint64_t first, uint64_t last)
{
	uint64_t p, q, r, n = 0;
	if (w->form != PAGE_WATCH_FAULTS)
		return 0;
	for (p = first; p <= last; p = q) {
		for (q = p; q <= last && w->shut[q]; q++)
			;
		if (q > p) {
			page_watch_written(w, p, q - 1, ++w->clock);
			for (r = p; r < q; r++)
				PAGE_WATCH_STORE(&w->shut[r], 0);
			page_watch_shut(w, p, q - p, 0);
			n += q - p;
		} else {
			q++;
		}
	}
	return n;
}

/* a store to AT faulted, from the SIGBUS handler of the thread that made it -> 1 to make it again, 0: not the watch's */
static int page_watch_fault(struct page_watch *w, const void *at)
{
	static __thread const void *last_at;
	static __thread uint64_t last_clock;
	uint64_t off = (uint64_t)((uintptr_t)at - (uintptr_t)w->base), p;
	int again = 1;
	if (!PAGE_WATCH_LOAD(&w->shut) || off >= w->pages * w->page)
		return 0;
	p = off / w->page;
	page_watch_enter(w);
	if (page_watch_lift(w, p, p)) {
		w->lifts++;
	} else {
		/* open already: another thread's store came first. The same store twice, and nothing was shut or opened between:
		 * it is no store that this watch stopped */
		page_watch_shut(w, p, 1, 0);
		again = last_at != at || last_clock != w->clock;
		last_at = at;
		last_clock = w->clock;
	}
	page_watch_leave(w);
	return again;
}

/* the system call C is to write the BYTES at AT: its pages are opened, and none is shut until page_watch_done. In this order:
 * who shuts a page looks into the list first, so he finds the call there, or the call finds the page shut */
static void page_watch_let(struct page_watch *w, struct page_watch_call *c, const void *at, uint64_t bytes)
{
	uint64_t first, last;
	page_watch_begun(c, at, bytes);
	if (PAGE_WATCH_LOAD(&w->form) == PAGE_WATCH_FAULTS && (uintptr_t)at >= (uintptr_t)w->base &&
	    page_watch_span(w, (uint64_t)((uintptr_t)at - (uintptr_t)w->base), bytes, &first, &last)) {
		page_watch_enter(w);
		page_watch_lift(w, first, last);
		page_watch_leave(w);
	}
}

/* the pages from P on, up to LAST, that no system call writes now -> how many, 0 when one writes P. In turn */
static uint64_t page_watch_free(struct page_watch *w, uint64_t p, uint64_t last)
{
	const struct page_watch_call *c;
	uintptr_t at = (uintptr_t)w->base + (uintptr_t)(p * w->page), end = (uintptr_t)w->base + (uintptr_t)((last + 1) * w->page);
	page_watch_calls_enter();
	for (c = page_watch_calls; c; c = c->next)
		if (c->at < end && c->end > at)
			end = c->at > at ? c->at : at;
	page_watch_calls_leave();
	return (uint64_t)(end - at) / w->page;
}

/* The two forms weighed: SPENT nanoseconds that this one took since the last time, and what the OTHER would have. What it
 * would have saved adds up, and is forgotten as this one saves. When it is more than a change costs, which makes each known
 * page count as written once, so that it is read and shut again, the change is wished for. So no more is ever lost than
 * about twice what the better choice, known beforehand, would have cost. In turn */
static void page_watch_weigh(struct page_watch *w, uint64_t spent, uint64_t other)
{
	int to = w->form == PAGE_WATCH_FAULTS ? PAGE_WATCH_ASKS : PAGE_WATCH_FAULTS;
	if (w->only != PAGE_WATCH_NONE || (to == PAGE_WATCH_ASKS ? w->uffd : w->trap) < 0)
		return;
	w->regret += (int64_t)spent - (int64_t)other;
	if (w->regret < 0)
		w->regret = 0;
	if ((uint64_t)w->regret > w->known * (w->ns_read + w->ns_shut))
		w->wish = to;
}

/* change over to the form FORM: until all is ready each page is open and none is in a form, so a question waits its turn;
 * then each known page has a new generation, for what was written meanwhile -> NULL, or why FORM is refused, and
 * nothing changes */
static const char *page_watch_change(struct page_watch *w, int form)
{
	struct page_watch_range q;
	uint64_t p;
#if defined(PAGE_WATCH_PLAIN)
	if (form == PAGE_WATCH_FAULTS)
		return PAGE_WATCH_NO_FAULTS;
#endif
	q.start = (uint64_t)(uintptr_t)w->base;
	q.len = w->pages * w->page;
	page_watch_enter(w);
	PAGE_WATCH_STORE(&w->form, PAGE_WATCH_NONE);
	for (p = 0; p < w->pages; p++)
		PAGE_WATCH_STORE(&w->shut[p], 0);
	/* (a part that is not watched, for it was mapped later, stops neither: the first question about it arms it) */
	if (w->uffd >= 0)
		ioctl(w->uffd, PAGE_WATCH_IOC_UNREGISTER, &q);
	if (w->trap >= 0)
		ioctl(w->trap, PAGE_WATCH_IOC_UNREGISTER, &q);
	page_watch_arm(w, form == PAGE_WATCH_FAULTS ? w->trap : w->uffd, 0, w->pages - 1);
	++w->clock;
	for (p = 0; p < w->pages; p++)
		if (w->gen[p] != 0 && w->gen[p] != PAGE_WATCH_UNKNOWN)
			PAGE_WATCH_GEN_STORE(&w->gen[p], w->clock);
	w->looks = w->lifts = 0;
	w->regret = 0;
	w->wish = PAGE_WATCH_NONE;
	w->changes++;
	PAGE_WATCH_STORE(&w->form, form);
	page_watch_leave(w);
	return NULL;
}

/* the generation of the pages [first, last] in the faulting form. Any thread, at any time */
static uint64_t page_watch_look(struct page_watch *w, uint64_t first, uint64_t last)
{
	uint64_t p, q, g, gen = 0, shuts = 0;
	int open = 0;
	for (p = first; p <= last; p++) {
		if (PAGE_WATCH_GEN_LOAD(&w->gen[p]) == PAGE_WATCH_UNKNOWN)
			return PAGE_WATCH_UNKNOWN;
		open |= !PAGE_WATCH_LOAD(&w->shut[p]);
	}
	PAGE_WATCH_COUNT(&w->looks);
	if (open) {
		page_watch_enter(w);
		if (w->form != PAGE_WATCH_FAULTS) {
			page_watch_leave(w);
			return PAGE_WATCH_UNKNOWN;
		}
		for (p = first; p <= last; p = q) {
			q = p + 1;
			if (w->shut[p])
				continue;
			while (q <= last && !w->shut[q])
				q++;
			/* up to the first page that a system call writes now: that one stays open, written at this moment */
			q = p + page_watch_free(w, p, q - 1);
			if (q == p) {
				page_watch_written(w, p, p, ++w->clock);
				q++;
				continue;
			}
			if (page_watch_shut(w, p, q - p, 1) != 0) {
				page_watch_shut(w, p, q - p, 0);
				page_watch_leave(w);
				return PAGE_WATCH_UNKNOWN;
			}
			page_watch_written(w, p, q - 1, ++w->clock);
			for (; p < q; p++)
				PAGE_WATCH_STORE(&w->shut[p], 1);
			shuts++;
		}
		page_watch_weigh(w, w->looks * w->ns_look + shuts * w->ns_shut + w->lifts * w->ns_fault, w->looks * w->ns_ask);
		w->looks = w->lifts = 0;
		page_watch_leave(w);
	}
	for (p = first; p <= last; p++)
		if ((g = PAGE_WATCH_GEN_LOAD(&w->gen[p])) > gen)
			gen = g;
	return gen;
}

static void page_watch_close(struct page_watch *w)
{
	if (w->uffd >= 0)
		close(w->uffd);
	if (w->pagemap >= 0)
		close(w->pagemap);
	if (w->trap >= 0)
		close(w->trap);
	free(w->gen);
	free(w->point);
	free(w->shut);
	memset(w, 0, sizeof *w);
	w->uffd = w->pagemap = w->trap = -1;
}
#else
static int page_watch_scan(struct page_watch *w, uint64_t first, uint64_t last)
{
	(void)w, (void)first, (void)last;
	return -1;
}

static uint64_t page_watch_lift(struct page_watch *w, uint64_t first, uint64_t last)
{
	(void)w, (void)first, (void)last;
	return 0;
}

static void page_watch_let(struct page_watch *w, struct page_watch_call *c, const void *at, uint64_t bytes)
{
	(void)w;
	page_watch_begun(c, at, bytes);
}

static int page_watch_fault(struct page_watch *w, const void *at)
{
	(void)w, (void)at;
	return 0;
}

static uint64_t page_watch_look(struct page_watch *w, uint64_t first, uint64_t last)
{
	(void)w, (void)first, (void)last;
	return PAGE_WATCH_UNKNOWN;
}

static void page_watch_weigh(struct page_watch *w, uint64_t spent, uint64_t other)
{
	(void)w, (void)spent, (void)other;
}

static const char *page_watch_change(struct page_watch *w, int form)
{
	(void)w, (void)form;
	return NULL;
}

static void page_watch_close(struct page_watch *w)
{
	free(w->gen);
	free(w->point);
	free(w->shut);
	memset(w, 0, sizeof *w);
	w->uffd = w->pagemap = w->trap = -1;
}
#endif

/* The generation of the BYTES at offset AT, PAGE_WATCH_UNKNOWN when it cannot be told. POINT, unless 0, is the caller's
 * word that nothing it must see was written since its last question with the same POINT: the asking form does not ask
 * about a page again at the same point. */
static inline uint64_t page_watch_ask(struct page_watch *w, uint64_t at, uint64_t bytes, uint32_t point)
{
	uint64_t first, last, p, q, was, gen = 0;
	if (!page_watch_span(w, at, bytes, &first, &last))
		return PAGE_WATCH_UNKNOWN;
	if (w->wish != PAGE_WATCH_NONE)
		page_watch_change(w, w->wish);
	if (w->form == PAGE_WATCH_FAULTS)
		return page_watch_look(w, first, last);
	for (p = first; p <= last; p++)
		if (w->gen[p] == PAGE_WATCH_UNKNOWN)
			return PAGE_WATCH_UNKNOWN;
	p = first;
	q = last;
	if (point) {
		while (p <= last && w->point[p] == point)
			p++;
		while (q > p && w->point[q] == point)
			q--;
	}
	if (p <= q) {
		page_watch_enter(w);
		was = w->clock;
		if (page_watch_scan(w, p, q) != 0) {
			page_watch_written(w, p, q, ++w->clock);
			page_watch_leave(w);
			return PAGE_WATCH_UNKNOWN;
		}
		for (; p <= q; p++) {
			w->point[p] = point;
			gen += w->gen[p] > was;        /* (counts the pages told as written) */
		}
		page_watch_weigh(w, w->ns_ask, w->ns_look + gen * (w->ns_fault + w->ns_shut));
		page_watch_leave(w);
	} else {
		page_watch_enter(w);
		page_watch_weigh(w, 0, w->ns_look);
		page_watch_leave(w);
	}
	for (gen = 0, p = first; p <= last; p++)
		if (w->gen[p] > gen)
			gen = w->gen[p];
	return gen;
}

/* the table of the BYTES mapped at BASE, with which pages can be marked before the watch is opened -> 0 or -1 */
static int page_watch_table(struct page_watch *w, uint8_t *base, uint64_t bytes, uint64_t page)
{
	if (w->gen)
		return 0;
	memset(w, 0, sizeof *w);
	w->uffd = w->pagemap = w->trap = -1;
	w->base = base;
	w->page = page;
	w->pages = bytes / page;
	w->gen = calloc((size_t)w->pages, sizeof *w->gen);
	w->point = calloc((size_t)w->pages, sizeof *w->point);
	PAGE_WATCH_STORE(&w->shut, calloc((size_t)w->pages, sizeof *w->shut)); /* (last: the handler looks at it first) */
	if (w->gen && w->point && w->shut)
		return 0;
	page_watch_close(w);
	return -1;
}

/* the form FORM alone from now on, for a test or a measure; PAGE_WATCH_NONE: again the one that costs less -> the form in
 * use, PAGE_WATCH_NONE when the host has not the one asked for, and nothing changes */
static inline int page_watch_only(struct page_watch *w, int form)
{
	if (form != PAGE_WATCH_NONE && (form == PAGE_WATCH_ASKS ? w->uffd : w->trap) < 0)
		return PAGE_WATCH_NONE;
	w->only = form;
	w->wish = PAGE_WATCH_NONE;
	if (form != PAGE_WATCH_NONE && form != w->form)
		page_watch_change(w, form);
	return w->form;
}

#if defined(PAGE_WATCH_IOC_SCAN)
static uint64_t page_watch_now(void)
{
	struct timespec t;
	clock_gettime(CLOCK_MONOTONIC, &t);
	return (uint64_t)t.tv_sec * 1000000000u + (uint64_t)t.tv_nsec;
}

/* a userfaultfd with FEATURES, or -1 */
static int page_watch_uffd(uint64_t features)
{
	struct page_watch_api api;
	int fd = (int)syscall(SYS_userfaultfd, O_CLOEXEC | O_NONBLOCK | PAGE_WATCH_USER_MODE_ONLY);
	memset(&api, 0, sizeof api);
	api.api = PAGE_WATCH_API;
	api.features = features;
	if (fd >= 0 && ioctl(fd, PAGE_WATCH_IOC_API, &api) != 0) {
		close(fd);
		return -1;
	}
	return fd;
}

static struct page_watch *volatile page_watch_tried; /* the one that page_watch_open tries, for the caller's handler */

/* Each form that W's host has is tried on pages of our own, all in use: a store to one must be told, once, and of no other.
 * What it costs is measured on the way, the least of a few turns, so that nothing else on the machine is in it -> 1 or 0 */
static int page_watch_try(struct page_watch *w, int form)
{
	enum { TURNS = 16, OWN = 16, LOOKS = 64 };
	struct page_watch t = *w;
	page_watch_u64 gen[OWN] = { 0 };
	uint64_t was[OWN], t0, t1, k, i, sum = 0, *own;
	uint32_t point[OWN] = { 0 };
	uint8_t shut[OWN] = { 0 };
	int ok = 1;
	own = mmap(NULL, (size_t)(OWN * w->page), PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
	if (own == MAP_FAILED)
		return 0;
	memset(own, 1, (size_t)(OWN * w->page));
	t.base = (uint8_t *)own;
	t.pages = OWN;
	t.gen = gen;
	t.point = point;
	t.shut = shut;
	t.clock = t.known = 0;
	t.uffd = form == PAGE_WATCH_ASKS ? w->uffd : -1;     /* one form alone, so that none is changed over */
	t.trap = form == PAGE_WATCH_FAULTS ? w->trap : -1;
	PAGE_WATCH_STORE(&page_watch_tried, &t);
	page_watch_change(&t, form);
#define PAGE_WATCH_LEAST(ns, n) do { t1 = (page_watch_now() - t0 + (n) / 2) / (n); if (i == 0 || t1 < w->ns) w->ns = t1; } while (0)
	for (i = 0; i < TURNS && ok; i++) {
		t0 = page_watch_now();
		for (k = 0; k < OWN; k++)
			was[k] = page_watch_ask(&t, k * w->page, w->page, 0);
		if (form == PAGE_WATCH_FAULTS)
			PAGE_WATCH_LEAST(ns_shut, OWN);
		t0 = page_watch_now();
		for (k = 0; k < LOOKS; k++)
			ok &= page_watch_ask(&t, k % OWN * w->page, w->page, 0) == was[k % OWN];
		if (form == PAGE_WATCH_FAULTS)
			PAGE_WATCH_LEAST(ns_look, LOOKS);
		else
			PAGE_WATCH_LEAST(ns_ask, LOOKS);
		t0 = page_watch_now();
		for (k = i & 1; k < OWN; k += 2)
			*(volatile uint64_t *)(own + k * (w->page / 8)) = i;
		if (form == PAGE_WATCH_FAULTS)
			PAGE_WATCH_LEAST(ns_fault, OWN / 2);
		for (k = 0; k < OWN; k++)
			ok &= was[k] != PAGE_WATCH_UNKNOWN && (page_watch_ask(&t, k * w->page, w->page, 0) > was[k]) == ((k & 1) == (i & 1));
		t0 = page_watch_now();
		for (k = 0; k < OWN * w->page / 8; k++)
			sum += ((volatile uint64_t *)own)[k];
		PAGE_WATCH_LEAST(ns_read, OWN);
		for (k = 0; k < OWN; k++)
			*(volatile uint64_t *)(own + k * (w->page / 8)) = sum;     /* open again, for the next turn */
	}
#undef PAGE_WATCH_LEAST
	PAGE_WATCH_STORE(&page_watch_tried, NULL);
	munmap(own, (size_t)(OWN * w->page));
	return ok;
}
#endif

/* Open the watch on W's memory -> NULL, or why the host cannot. The first question arms what it asks about. HANDLER: the
 * program's SIGBUS handler is in place and calls page_watch_fault for W, and for page_watch_tried while that is set */
static const char *page_watch_open(struct page_watch *w, int handler)
{
#if defined(PAGE_WATCH_IOC_SCAN)
	const char *why = NULL;
	int form = PAGE_WATCH_NONE;
	w->uffd = page_watch_uffd(PAGE_WATCH_FEATURES);
	if (w->uffd < 0)
		why = "the kernel's userfaultfd has no asynchronous write protection (Linux 6.7 has), or is refused" PAGE_WATCH_ALSO;
	else if ((w->pagemap = open("/proc/self/pagemap", O_RDONLY | O_CLOEXEC)) < 0)
		why = "/proc/self/pagemap cannot be opened" PAGE_WATCH_ALSO;
	else if (!page_watch_try(w, PAGE_WATCH_ASKS))
		why = "a try of PAGEMAP_SCAN does not tell the pages that were written" PAGE_WATCH_ALSO;
	else
		form = PAGE_WATCH_ASKS;
	if (form == PAGE_WATCH_NONE && w->uffd >= 0) {
		close(w->uffd);
		w->uffd = -1;
	}
#if defined(PAGE_WATCH_PLAIN)
	(void)handler;          /* the faulting form is refused: PAGE_WATCH_NO_FAULTS */
	w->trap = -1;
#else
	w->trap = handler ? page_watch_uffd(PAGE_WATCH_TRAPS) : -1;
	if (w->trap >= 0 && !page_watch_try(w, PAGE_WATCH_FAULTS)) {
		close(w->trap);
		w->trap = -1;
	}
#endif
	if (form == PAGE_WATCH_NONE && w->trap >= 0)
		form = PAGE_WATCH_FAULTS;
	if (form == PAGE_WATCH_NONE) {
		page_watch_close(w);
		return why;
	}
	page_watch_change(w, form);
	w->changes = 0;
	return NULL;
#else
	(void)w, (void)handler;
	return "this system has no question for it that is known here";
#endif
}

#endif /* XSPE_RESOLUTE_COMMON_PAGE_WATCH_H */
