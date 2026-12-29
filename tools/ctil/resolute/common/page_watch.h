/* page_watch.h - which pages of a mapping were written since somebody last asked.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * One question: page_watch_ask gives a range's GENERATION, a number that is larger than at the last question when a
 * page of the range was written since. Whoever copies the range keeps the number that he was given BEFORE he read it;
 * the copy is good for as long as the question gives that number again. A question clears the host's own note of the
 * writes, so there is one table of generations for all who ask, and none of them takes another's answer.
 *
 * The host's part is Linux's (6.7 on): userfaultfd's asynchronous write protection, where the kernel itself lifts a
 * page's protection at the first write, and the PAGEMAP_SCAN ioctl, which gives the pages written and protects them again
 * in one step, so that no write falls between the two. No signal and no fault handler: a system call that writes into
 * the range (read, recvmsg) works, and is seen. page_watch_open tries both on memory of its own before it says yes.
 *
 * Not seen: a write through a second mapping of the same memory (page_watch_twice marks such pages: they are taken as
 * written at each question) and a write that goes round the page tables: a card's into memory that it was given, a disk's
 * into a page (O_DIRECT). Whoever starts one tells it when it is done (page_watch_note).
 *
 * The caller holds a lock around each call. Included by unix.c and by tests/hostisa/page_watch.c.
 */
#ifndef XSPE_RESOLUTE_COMMON_PAGE_WATCH_H
#define XSPE_RESOLUTE_COMMON_PAGE_WATCH_H

#include <errno.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

/* the generation of what cannot be told: larger than any other, and never good to keep */
#define PAGE_WATCH_UNKNOWN UINT64_MAX

struct page_watch {
	uint8_t *base;      /* the mapping's first byte, on a page */
	uint64_t pages;     /* its length */
	uint64_t page;      /* the host's page, in bytes */
	uint64_t clock;     /* the last generation given */
	uint64_t *gen;      /* each page's; 0: never asked about, PAGE_WATCH_UNKNOWN: mapped twice */
	uint32_t *point;    /* each page's: the point of its last question, 0: none */
	int uffd, pagemap;
};

/* a page of [first, last] was written: a new generation for it */
static inline void page_watch_written(struct page_watch *w, uint64_t first, uint64_t last, uint64_t gen)
{
	uint64_t p;
	for (p = first; p <= last; p++)
		if (w->gen[p] != PAGE_WATCH_UNKNOWN)
			w->gen[p] = gen;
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

/* the BYTES at AT were written by something that the host cannot see */
static inline void page_watch_note(struct page_watch *w, uint64_t at, uint64_t bytes)
{
	uint64_t first, last;
	if (page_watch_span(w, at, bytes, &first, &last))
		page_watch_written(w, first, last, ++w->clock);
}

/* the BYTES at AT are mapped at a second place as well (ON), or no longer */
static inline void page_watch_twice(struct page_watch *w, uint64_t at, uint64_t bytes, int on)
{
	uint64_t first, last, p;
	if (!page_watch_span(w, at, bytes, &first, &last))
		return;
	++w->clock;
	for (p = first; p <= last; p++)
		w->gen[p] = on ? PAGE_WATCH_UNKNOWN : w->clock;
}

#if defined(__linux__) && !defined(__ANDROID__)
#include <fcntl.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <sys/syscall.h>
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

static int page_watch_arm(struct page_watch *w, uint64_t first, uint64_t last)
{
	struct page_watch_register r;
	memset(&r, 0, sizeof r);
	r.start = (uint64_t)(uintptr_t)w->base + first * w->page;
	r.len = (last - first + 1) * w->page;
	r.mode = PAGE_WATCH_MODE_WP;
	return ioctl(w->uffd, PAGE_WATCH_IOC_REGISTER, &r);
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
			if (errno != EPERM || armed || (page_watch_arm(w, 0, w->pages - 1) != 0 && page_watch_arm(w, first, last) != 0))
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

static void page_watch_close(struct page_watch *w)
{
	if (w->uffd >= 0)
		close(w->uffd);
	if (w->pagemap >= 0)
		close(w->pagemap);
	free(w->gen);
	free(w->point);
	memset(w, 0, sizeof *w);
	w->uffd = w->pagemap = -1;
}
#else
static int page_watch_scan(struct page_watch *w, uint64_t first, uint64_t last)
{
	(void)w, (void)first, (void)last;
	return -1;
}

static void page_watch_close(struct page_watch *w)
{
	free(w->gen);
	free(w->point);
	memset(w, 0, sizeof *w);
	w->uffd = w->pagemap = -1;
}
#endif

/* The generation of the BYTES at offset AT, PAGE_WATCH_UNKNOWN when it cannot be told. POINT, unless 0, is the caller's
 * word that nothing it must see was written since its last question with the same POINT: pages asked about at it are not
 * asked about again. */
static inline uint64_t page_watch_ask(struct page_watch *w, uint64_t at, uint64_t bytes, uint32_t point)
{
	uint64_t first, last, p, q, gen = 0;
	if (!page_watch_span(w, at, bytes, &first, &last))
		return PAGE_WATCH_UNKNOWN;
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
	if (p <= q && page_watch_scan(w, p, q) != 0) {
		page_watch_written(w, p, q, ++w->clock);
		return PAGE_WATCH_UNKNOWN;
	}
	for (; p <= q; p++)
		w->point[p] = point;
	for (p = first; p <= last; p++)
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
	w->uffd = w->pagemap = -1;
	w->base = base;
	w->page = page;
	w->pages = bytes / page;
	w->gen = calloc((size_t)w->pages, sizeof *w->gen);
	w->point = calloc((size_t)w->pages, sizeof *w->point);
	if (w->gen && w->point)
		return 0;
	page_watch_close(w);
	return -1;
}

/* open the watch on W's memory -> NULL, or why the host cannot. The first question arms what it asks about */
static const char *page_watch_open(struct page_watch *w)
{
#if defined(PAGE_WATCH_IOC_SCAN)
	{
		struct page_watch_api api;
		struct page_watch t;
		uint64_t gen[2] = { 0, 0 }, g;
		uint32_t point[2] = { 0, 0 };
		volatile uint8_t *own;
		const char *why = NULL;
		w->uffd = (int)syscall(SYS_userfaultfd, O_CLOEXEC | O_NONBLOCK | PAGE_WATCH_USER_MODE_ONLY);
		if (w->uffd < 0)
			return "the system gives no userfaultfd";
		memset(&api, 0, sizeof api);
		api.api = PAGE_WATCH_API;
		api.features = PAGE_WATCH_FEATURES;
		if (ioctl(w->uffd, PAGE_WATCH_IOC_API, &api) != 0) {
			page_watch_close(w);
			return "the kernel's userfaultfd has no asynchronous write protection (Linux 6.7 has)";
		}
		w->pagemap = open("/proc/self/pagemap", O_RDONLY | O_CLOEXEC);
		if (w->pagemap < 0) {
			page_watch_close(w);
			return "/proc/self/pagemap cannot be opened";
		}
		/* two pages of our own, both in use: a store to the second must be told, once, and only of the second */
		own = mmap(NULL, (size_t)(2 * w->page), PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
		if (own == MAP_FAILED) {
			page_watch_close(w);
			return "no memory to try it on";
		}
		own[0] = own[w->page] = 1;
		t = *w;
		t.base = (uint8_t *)(uintptr_t)own;
		t.pages = 2;
		t.clock = 0;
		t.gen = gen;
		t.point = point;
		g = page_watch_ask(&t, 0, 2 * w->page, 0);
		own[w->page] = 2;
		if (g == PAGE_WATCH_UNKNOWN || page_watch_ask(&t, 0, w->page, 0) != g ||
		    page_watch_ask(&t, w->page, w->page, 0) != g + 1 || page_watch_ask(&t, w->page, w->page, 0) != g + 1)
			why = "a try of PAGEMAP_SCAN on two pages does not tell the one that was written";
		munmap((void *)(uintptr_t)own, (size_t)(2 * w->page));
		if (why) {
			page_watch_close(w);
			return why;
		}
	}
	return NULL;
#else
	(void)w;
	return "this system has no question for it that is known here";
#endif
}

#endif /* XSPE_RESOLUTE_COMMON_PAGE_WATCH_H */
