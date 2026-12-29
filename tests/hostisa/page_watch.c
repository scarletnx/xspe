/* page_watch.c - tools/ctil/resolute/common/page_watch.h: which pages of a mapping were written since the last question.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Every kind of write that reaches guest memory is told, once, of its page and of no other: a store of this thread and of
 * another, a read() and a pread() into the page, memory mapped anew or given back. Then three threads write while this one asks: no
 * write is lost. The control asks and protects in two steps, the obvious way, and must lose one: the test can see a loss.
 */
#if defined(__FreeBSD__)
#define __BSD_VISIBLE 1 /* _XOPEN_SOURCE alone hides MAP_ANON and madvise */
#endif
#define _DEFAULT_SOURCE
#define _XOPEN_SOURCE 700
#include <pthread.h>
#include <stdio.h>
#include <sys/mman.h>
#include <unistd.h>
#include "page_watch.h"

enum { PAGES = 64, CELLS = 8 };
static int bad;
static uint64_t page;

static void want(int ok, const char *what)
{
	if (!ok) {
		printf("WRONG: %s\n", what);
		bad++;
	}
}

/* the pages of W whose generation is another than in GEN, which takes the new ones, as "3 7 " */
static const char *told(struct page_watch *w, uint64_t *gen)
{
	static char s[8 * PAGES];
	size_t n = 0;
	int k;
	s[0] = 0;
	for (k = 0; k < PAGES; k++) {
		uint64_t g = page_watch_ask(w, (uint64_t)k * page, page, 0);
		if (g != gen[k])
			n += (size_t)snprintf(s + n, sizeof s - n, "%d ", k);
		gen[k] = g;
	}
	return s;
}

static void see(struct page_watch *w, uint64_t *gen, const char *what, const char *pages)
{
	const char *s = told(w, gen);
	if (strcmp(s, pages) != 0) {
		printf("WRONG: %s: told [%s], wanted [%s]\n", what, s, pages);
		bad++;
	}
}

static void *store(void *at)
{
	*(volatile uint8_t *)at = 7;
	return NULL;
}

static void kinds(const char *name, uint8_t *m)
{
	struct page_watch w = { 0 };
	uint64_t gen[PAGES] = { 0 }, g, all;
	uint8_t b[5000];
	char file[] = "/tmp/page_watchXXXXXX";
	int fd = mkstemp(file), p[2], before = bad;
	pthread_t t;
	volatile uint8_t sink;
	memset(b, 5, sizeof b);
	if (fd < 0 || unlink(file) != 0 || write(fd, b, sizeof b) != (ssize_t)sizeof b || pipe(p) != 0) {
		printf("WRONG: no file or pipe to read from\n");
		bad++;
		return;
	}
	memset(m, 1, PAGES * page);
	if (page_watch_table(&w, m, PAGES * page, page) != 0 || page_watch_open(&w) != NULL) {
		printf("WRONG: %s cannot be watched\n", name);
		bad++;
		return;
	}
	told(&w, gen);
	see(&w, gen, "nothing written", "");
	sink = m[2 * page];
	(void)sink;
	see(&w, gen, "a page that is only read", "");
	m[3 * page] = 9;
	pthread_create(&t, NULL, store, m + 7 * page + 9);
	pthread_join(t, NULL);
	see(&w, gen, "a store, and another thread's", "3 7 ");
	see(&w, gen, "asked again", "");
	m[3 * page] = 8;
	see(&w, gen, "a page written a second time", "3 ");
	want(pread(fd, m + 11 * page + 100, 200, 0) == 200 && m[11 * page + 100] == 5, "pread() into a watched page");
	see(&w, gen, "a pread() into the page", "11 ");
	want(write(p[1], b, 5000) == 5000 && read(p[0], m + 13 * page - 1000, 1500) == 1500, "read() into watched pages");
	see(&w, gen, "a read() across two pages", "12 13 ");
	page_watch_note(&w, 17 * page + 5, page);
	see(&w, gen, "a device's write, noted", "17 18 ");
	want(mmap(m + 25 * page, page, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_FIXED, -1, 0) != MAP_FAILED, "mmap");
	see(&w, gen, "a page mapped anew", "25 ");
	m[25 * page] = 1;
	see(&w, gen, "a store to it", "25 ");
	/* memory given back to the system: private memory reads as zeros after it, shared memory keeps its bytes */
	madvise(m + 28 * page, page, MADV_DONTNEED);
	see(&w, gen, "a page given back", m[28 * page] == 0 ? "28 " : "");
	/* a range's generation is its newest page's, and one question about a range answers for each of its pages */
	m[31 * page] = 1;
	g = page_watch_ask(&w, 30 * page, 3 * page, 0);
	want(g > gen[30] && g > gen[31], "a range with a written page has a new generation");
	see(&w, gen, "the pages of a range asked about", "31 ");
	/* a point: not asked again at it, asked again at the next */
	g = page_watch_ask(&w, 40 * page, page, 5);
	m[40 * page] = 2;
	want(page_watch_ask(&w, 40 * page, page, 5) == g, "a second question at one point is not asked");
	want(page_watch_ask(&w, 40 * page, page, 6) > g, "the next point's is");
	told(&w, gen);
	/* memory mapped twice cannot be told; when it ends, it counts as written */
	page_watch_twice(&w, 50 * page, 2 * page, 1);
	all = page_watch_ask(&w, 49 * page, 2 * page, 0);
	want(all == PAGE_WATCH_UNKNOWN && page_watch_ask(&w, 49 * page, page, 0) == gen[49], "a page mapped twice");
	page_watch_twice(&w, 50 * page, 2 * page, 0);
	see(&w, gen, "no longer mapped twice", "50 51 ");
	want(page_watch_ask(&w, PAGES * page, 1, 0) == PAGE_WATCH_UNKNOWN && page_watch_ask(&w, (PAGES - 1) * page, page + 1, 0) ==
		PAGE_WATCH_UNKNOWN && page_watch_ask(&w, 0, 0, 0) == PAGE_WATCH_UNKNOWN, "a range that is not all in the mapping");
	page_watch_close(&w);
	want(page_watch_ask(&w, 0, 1, 0) == PAGE_WATCH_UNKNOWN, "a watch that is closed");
	close(fd);
	close(p[0]);
	close(p[1]);
	printf("%s: %s\n", name, bad == before ? "ok" : "NOT ok");
}

static uint64_t *cell;
static int stop;

static void *writer(void *unused)
{
	uint64_t i;
	(void)unused;
	for (i = 1; !__atomic_load_n(&stop, __ATOMIC_RELAXED); i++)
		__atomic_store_n(cell + (i % CELLS) * (page / 8), i, __ATOMIC_RELEASE);
	return NULL;
}

/* the control's question: what is written, then the protection, each in a call of its own */
static void two_steps(struct page_watch *w)
{
#if defined(PAGE_WATCH_IOC_SCAN)
	struct page_watch_region v[CELLS];
	struct page_watch_scan q = { 0 };
	struct protect { uint64_t start, len, mode; } p = { 0, 0, 1 };    /* UFFDIO_WRITEPROTECT_MODE_WP */
	long k, n;
	q.size = sizeof q;
	q.start = (uint64_t)(uintptr_t)w->base;
	q.end = q.start + CELLS * page;
	q.vec = (uint64_t)(uintptr_t)v;
	q.vec_len = CELLS;
	q.category_mask = q.return_mask = PAGE_WATCH_IS_WRITTEN;
	n = ioctl(w->pagemap, PAGE_WATCH_IOC_SCAN, &q);
	p.start = q.start;
	p.len = CELLS * page;
	ioctl(w->uffd, _IOWR(0xAA, 0x06, struct protect), &p); /* UFFDIO_WRITEPROTECT */
	for (k = 0; k < n; k++)
		page_watch_written(w, (v[k].start - q.start) / page, (v[k].end - q.start) / page - 1, ++w->clock);
#else
	(void)w;
#endif
}

/* three threads write CELLS pages, this one keeps a copy of each and takes it again when it is told to -> the writes that
 * it was not told of in QUESTIONS, or at the first when CONTROL */
static uint64_t race(uint64_t questions, int control)
{
	struct page_watch w = { 0 };
	uint64_t gen[CELLS], copy[CELLS], seen[CELLS], lost = 0, clean = 0, i;
	pthread_t t[3];
	int k;
	uint8_t *m = mmap(NULL, CELLS * page, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
	memset(m, 0, CELLS * page);
	cell = (uint64_t *)(void *)m;
	if (page_watch_table(&w, m, CELLS * page, page) != 0 || page_watch_open(&w) != NULL)
		return 0;
	__atomic_store_n(&stop, 0, __ATOMIC_RELAXED);
	for (k = 0; k < CELLS; k++) {
		gen[k] = page_watch_ask(&w, (uint64_t)k * page, page, 0);
		copy[k] = 0;
	}
	for (k = 0; k < 3; k++)
		pthread_create(&t[k], NULL, writer, NULL);
	for (i = 1; i <= questions && !(control && lost); i++) {
		for (k = 0; k < CELLS; k++)
			seen[k] = __atomic_load_n(cell + (uint64_t)k * (page / 8), __ATOMIC_ACQUIRE);
		if (control)
			two_steps(&w);
		else
			page_watch_ask(&w, 0, CELLS * page, (uint32_t)i);
		for (k = 0; k < CELLS; k++) {
			uint64_t g = control ? w.gen[k] : page_watch_ask(&w, (uint64_t)k * page, page, (uint32_t)i);
			if (g != gen[k]) {
				gen[k] = g;
				copy[k] = __atomic_load_n(cell + (uint64_t)k * (page / 8), __ATOMIC_ACQUIRE);
			} else {
				clean++;
				lost += seen[k] != copy[k];   /* written before the question, and the answer is "not written" */
			}
		}
	}
	__atomic_store_n(&stop, 1, __ATOMIC_RELAXED);
	for (k = 0; k < 3; k++)
		pthread_join(t[k], NULL);
	page_watch_close(&w);
	munmap(m, CELLS * page);
	if (!control)
		printf("race: %llu questions, %llu pages told as not written, writes lost %llu\n", (unsigned long long)questions,
			(unsigned long long)clean, (unsigned long long)lost);
	return lost;
}

int main(void)
{
	struct page_watch w = { 0 };
	uint8_t *m;
	const char *why;
	page = (uint64_t)sysconf(_SC_PAGESIZE);
	m = mmap(NULL, PAGES * page, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
	if (m == MAP_FAILED || page_watch_table(&w, m, PAGES * page, page) != 0) {
		printf("no memory\n");
		return 1;
	}
	why = page_watch_open(&w);
	if (why) {
		want(page_watch_ask(&w, 0, page, 0) == PAGE_WATCH_UNKNOWN, "a host that cannot tell says so");
		printf("SKIP: %s\n", why);
		return bad != 0;
	}
	page_watch_close(&w);
	kinds("private memory", m);
	/* as an alias's memory, or a display buffer's that is shared with the window */
	m = mmap(NULL, PAGES * page, PROT_READ | PROT_WRITE, MAP_SHARED | MAP_ANON, -1, 0);
	if (m == MAP_FAILED)
		want(0, "shared memory");
	else
		kinds("shared memory", m);
	want(race(100000, 0) == 0, "a write was lost");
	want(race(UINT64_C(4000000), 1) != 0, "the control lost no write: this test cannot see a loss");
	printf("page_watch: %s\n", bad ? "FAILED" : "ok");
	return bad != 0;
}
