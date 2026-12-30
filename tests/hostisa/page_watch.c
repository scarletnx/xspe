/* page_watch.c - tools/ctil/resolute/common/page_watch.h: which pages of a mapping were written since the last question.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Both forms, the kernel asked and the fault: every kind of write that reaches guest memory is told, once, of its page and
 * of no other: a store of this thread and of another, a read() and a pread() into the page, memory mapped anew or given
 * back. A system call that writes is never refused for a question or a store of another thread. Then three threads write
 * while this one asks: no write is lost. Each form's control does it in the obvious way (asks and protects in two steps;
 * opens the page first and gives the generation after), and must lose one: the test can see a loss. Last, which form is
 * taken: the one that costs less for what is asked and written, by prices that the test sets.
 */
#if defined(__FreeBSD__)
#define __BSD_VISIBLE 1 /* _XOPEN_SOURCE alone hides MAP_ANON and madvise */
#endif
#define _DEFAULT_SOURCE
#define _XOPEN_SOURCE 700
#include <fcntl.h>
#include <pthread.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <unistd.h>

/* the watch's calls of the kernel go through here: at each, what the table says of OPENED's page then. After the call that
 * opens a page other threads' stores land in it, and somebody who asks may see just this */
typedef uint64_t __attribute__((aligned(8))) opened_u64; /* the watch's page_watch_u64, which is declared below */
static const opened_u64 *volatile opened;
static const uint8_t *volatile opened_shut;
static volatile uint64_t opened_gen;
static volatile int opened_was_shut;
#if defined(__linux__) /* no other host has the calls */
static int seen_ioctl(int fd, unsigned long req, void *arg)
{
	if (opened) {
#if __GCC_ATOMIC_LLONG_LOCK_FREE == 2
		opened_gen = __atomic_load_n(opened, __ATOMIC_ACQUIRE);
#else
		opened_gen = *opened;   /* the faulting form, which alone sets OPENED, is refused here */
#endif
		opened_was_shut = __atomic_load_n(opened_shut, __ATOMIC_ACQUIRE);
	}
	return ioctl(fd, req, arg);
}
#define ioctl seen_ioctl
#endif
#include "page_watch.h"

enum { PAGES = 64, CELLS = 8 };
static int bad;
static uint64_t page;

static struct page_watch *volatile watch; /* the one that the handler serves */
static volatile sig_atomic_t obvious; /* the faulting form's control: open the page, then give the generation */

static void on_bus(int sig, siginfo_t *si, void *uc)
{
	struct page_watch *w = PAGE_WATCH_LOAD(&watch);
	(void)uc;
#if defined(PAGE_WATCH_IOC_SCAN)
	{
		struct page_watch *tried = PAGE_WATCH_LOAD(&page_watch_tried);
		if (tried && page_watch_fault(tried, si->si_addr))
			return;
	}
	if (w && obvious) {
		uint64_t p = (uint64_t)((uint8_t *)si->si_addr - w->base) / page;
		page_watch_shut(w, p, 1, 0);
		sched_yield();
		page_watch_enter(w);
		page_watch_written(w, p, p, ++w->clock);
		PAGE_WATCH_STORE(&w->shut[p], 0);
		page_watch_leave(w);
		return;
	}
#endif
	if (!w || !page_watch_fault(w, si->si_addr))
		signal(sig, SIG_DFL);
}

/* W is open on the BYTES at M, in the form FORM, and stays in it -> 0, or -1: the host has it not */
static int open_as(struct page_watch *w, uint8_t *m, uint64_t bytes, int form)
{
	PAGE_WATCH_STORE(&watch, NULL);
	if (page_watch_table(w, m, bytes, page) != 0 || page_watch_open(w, 1) != NULL)
		return -1;
	if (page_watch_only(w, form) != form) {
		page_watch_close(w);
		return -1;
	}
	PAGE_WATCH_STORE(&watch, w);
	return 0;
}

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

/* N bytes of FD into watched pages, as the host library reads; with ASKED another question comes before the call runs */
static int take(struct page_watch *w, int fd, uint8_t *at, size_t n, int asked)
{
	struct page_watch_call c;
	uint64_t off = (uint64_t)(at - w->base), g = 0, h = 0;
	ssize_t k;
	page_watch_let(w, &c, at, n);
	if (asked) {
		g = page_watch_ask(w, off, n, 0);
		h = page_watch_ask(w, off, n, 0);
	}
	k = read(fd, at, n);
	page_watch_done(&c);
	want(!asked || w->form != PAGE_WATCH_FAULTS || (h > g && h != PAGE_WATCH_UNKNOWN), "while a call writes, each question is told of it");
	return k == (ssize_t)n;
}

static void kinds(const char *name, uint8_t *m, int form)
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
	if (open_as(&w, m, PAGES * page, form) != 0) {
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
	if (form == PAGE_WATCH_FAULTS) {
		opened_shut = &w.shut[5];
		opened = &w.gen[5];
		store(m + 5 * page);
		opened = NULL;
		want(opened_gen > gen[5], "a page has its new generation before it is opened");
		want(!opened_was_shut, "and is no longer told as shut");
		see(&w, gen, "that store", "5 ");
	}
	want(lseek(fd, 0, SEEK_SET) == 0 && (read(fd, m + 11 * page + 100, 200) == 200) == (form == PAGE_WATCH_ASKS),
		"a system call without a word is refused in the faulting form, and only there");
	see(&w, gen, "it wrote nothing then", form == PAGE_WATCH_ASKS ? "11 " : "");
	want(lseek(fd, 0, SEEK_SET) == 0 && take(&w, fd, m + 11 * page + 100, 200, 0) && m[11 * page + 100] == 5, "a file into a watched page");
	see(&w, gen, "a file read into the page", "11 ");
	m[12 * page + 1] = 3;                   /* open, the next one shut */
	want(write(p[1], b, 5000) == 5000 && take(&w, p[0], m + 13 * page - 1000, 1500, 0) && m[13 * page + 499] == 5, "read() into watched pages");
	see(&w, gen, "a read() across two pages", "12 13 ");
	want(lseek(fd, 0, SEEK_SET) == 0 && take(&w, fd, m + 21 * page + 100, 200, 1) && m[21 * page + 100] == 5, "a page asked about before the call runs");
	see(&w, gen, "it is told once more after the call", "21 ");
	want(take(&w, p[0], m + 23 * page - 1000, 1500, 1) && m[23 * page + 499] == 5, "and two pages");
	see(&w, gen, "both", "22 23 ");
	see(&w, gen, "and then no more", "");
	page_watch_note(&w, 17 * page + 5, page);
	see(&w, gen, "a device's write, noted", "17 18 ");
	want(mmap(m + 25 * page, page, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_FIXED, -1, 0) != MAP_FAILED, "mmap");
	if (form == PAGE_WATCH_FAULTS)
		page_watch_note(&w, 25 * page, page);
	see(&w, gen, "a page mapped anew", "25 ");
	m[25 * page] = 1;
	see(&w, gen, "a store to it", "25 ");
	/* memory given back to the system: private memory reads as zeros after it, shared memory keeps its bytes */
	madvise(m + 28 * page, page, MADV_DONTNEED);
	if (form == PAGE_WATCH_FAULTS)
		page_watch_note(&w, 28 * page, page);
	see(&w, gen, "a page given back", m[28 * page] == 0 || form == PAGE_WATCH_FAULTS ? "28 " : "");
	/* a range's generation is its newest page's, and one question about a range answers for each of its pages */
	m[31 * page] = 1;
	g = page_watch_ask(&w, 30 * page, 3 * page, 0);
	want(g > gen[30] && g > gen[31], "a range with a written page has a new generation");
	see(&w, gen, "the pages of a range asked about", "31 ");
	/* a point: not asked again at it, asked again at the next */
	g = page_watch_ask(&w, 40 * page, page, 5);
	m[40 * page] = 2;
	want(form == PAGE_WATCH_FAULTS || page_watch_ask(&w, 40 * page, page, 5) == g, "a second question at one point is not asked");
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
	PAGE_WATCH_STORE(&watch, NULL);
	page_watch_close(&w);
	want(page_watch_ask(&w, 0, 1, 0) == PAGE_WATCH_UNKNOWN, "a watch that is closed");
	close(fd);
	close(p[0]);
	close(p[1]);
	printf("%s, %s: %s\n", name, form == PAGE_WATCH_FAULTS ? "a fault tells" : "the kernel is asked", bad == before ? "ok" : "NOT ok");
}

static uintptr_t *cell;   /* what the machine stores at once */
static int stop;

static void *writer(void *unused)
{
	uintptr_t i;
	(void)unused;
	for (i = 1; !__atomic_load_n(&stop, __ATOMIC_RELAXED); i++)
		__atomic_store_n(cell + (i % CELLS) * (page / sizeof *cell), i, __ATOMIC_RELEASE);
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
static uint64_t race(uint64_t questions, int control, int form)
{
	struct page_watch w = { 0 };
	uint64_t gen[CELLS], copy[CELLS], seen[CELLS], lost = 0, clean = 0, i;
	pthread_t t[3];
	int k;
	uint8_t *m = mmap(NULL, CELLS * page, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
	memset(m, 0, CELLS * page);
	cell = (uintptr_t *)(void *)m;
	if (open_as(&w, m, CELLS * page, form) != 0)
		return 0;
	obvious = control && form == PAGE_WATCH_FAULTS;
	__atomic_store_n(&stop, 0, __ATOMIC_RELAXED);
	for (k = 0; k < CELLS; k++) {
		gen[k] = page_watch_ask(&w, (uint64_t)k * page, page, 0);
		copy[k] = 0;
	}
	for (k = 0; k < 3; k++)
		pthread_create(&t[k], NULL, writer, NULL);
	for (i = 1; i <= questions && !(control && lost); i++) {
		for (k = 0; k < CELLS; k++)
			seen[k] = __atomic_load_n(cell + (uint64_t)k * (page / sizeof *cell), __ATOMIC_ACQUIRE);
		if (control && !obvious)
			two_steps(&w);
		else
			page_watch_ask(&w, 0, CELLS * page, (uint32_t)i);
		for (k = 0; k < CELLS; k++) {
			uint64_t g = control && !obvious ? w.gen[k] : page_watch_ask(&w, (uint64_t)k * page, page, (uint32_t)i);
			if (g != gen[k]) {
				gen[k] = g;
				copy[k] = __atomic_load_n(cell + (uint64_t)k * (page / sizeof *cell), __ATOMIC_ACQUIRE);
			} else {
				clean++;
				lost += seen[k] != copy[k];   /* written before the question, and the answer is "not written" */
			}
		}
	}
	__atomic_store_n(&stop, 1, __ATOMIC_RELAXED);
	for (k = 0; k < 3; k++)
		pthread_join(t[k], NULL);
	obvious = 0;
	PAGE_WATCH_STORE(&watch, NULL);
	page_watch_close(&w);
	munmap(m, CELLS * page);
	if (!control)
		printf("race, %s: %llu questions, %llu pages told as not written, writes lost %llu\n",
			form == PAGE_WATCH_FAULTS ? "a fault tells" : "the kernel is asked", (unsigned long long)questions,
			(unsigned long long)clean, (unsigned long long)lost);
	return lost;
}

static struct page_watch *asked;

static void *asker(void *unused)
{
	(void)unused;
	while (!__atomic_load_n(&stop, __ATOMIC_RELAXED))
		page_watch_ask(asked, 0, page, 0);
	return NULL;
}

static void *hammer(void *at)
{
	while (!__atomic_load_n(&stop, __ATOMIC_RELAXED))
		*(volatile uint8_t *)at = 1;
	return NULL;
}

/* one thread asks about a page, one stores to it, and this one has the system write there: no call is refused or cut short */
static void calls(int form)
{
	struct page_watch w = { 0 };
	pthread_t t[2];
	int fd = open("/dev/zero", O_RDONLY), k, wrong = 0;
	uint8_t *m = mmap(NULL, CELLS * page, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
	memset(m, 1, CELLS * page);
	if (fd < 0 || open_as(&w, m, CELLS * page, form) != 0) {
		want(0, "no file or no watch for the calls");
		return;
	}
	asked = &w;
	__atomic_store_n(&stop, 0, __ATOMIC_RELAXED);
	pthread_create(&t[0], NULL, asker, NULL);
	pthread_create(&t[1], NULL, hammer, m);
	for (k = 0; k < 50000; k++) {
		struct page_watch_call c;
		page_watch_let(&w, &c, m + 64, page - 64);
		wrong += read(fd, m + 64, page - 64) != (ssize_t)(page - 64);
		page_watch_done(&c);
	}
	__atomic_store_n(&stop, 1, __ATOMIC_RELAXED);
	pthread_join(t[0], NULL);
	pthread_join(t[1], NULL);
	want(page_watch_calls == NULL, "no call is left in the list");
	PAGE_WATCH_STORE(&watch, NULL);
	page_watch_close(&w);
	munmap(m, CELLS * page);
	close(fd);
	printf("calls, %s: 50000 reads into a page that is asked about and stored to, refused or short %d\n",
		form == PAGE_WATCH_FAULTS ? "a fault tells" : "the kernel is asked", wrong);
	bad += wrong != 0;
}

/* the form follows what is asked and written: PER questions about a page that nobody writes, or one after each store */
static void choice(uint8_t *m)
{
	struct page_watch w = { 0 };
	uint64_t i, k, first;
	if (open_as(&w, m, PAGES * page, PAGE_WATCH_ASKS) != 0 || w.trap < 0) {
		printf("choice: SKIP, one form alone\n");
		return;
	}
	page_watch_only(&w, PAGE_WATCH_NONE);
	w.changes = 0;
	w.ns_ask = 1000, w.ns_look = 2, w.ns_shut = 1000, w.ns_fault = 3000, w.ns_read = 300;
	for (k = 0; k < PAGES; k++)
		page_watch_ask(&w, k * page, page, 0);
	for (first = 0; first < 1000 && w.form == PAGE_WATCH_ASKS; first++)
		page_watch_ask(&w, first % PAGES * page, page, 0);
	/* 64 pages known: a change costs 83,200 ns, a question 998 more than a look */
	want(w.form == PAGE_WATCH_FAULTS && first > 83 && first < 250, "questions alone bring the fault, after what a change costs");
	for (i = 0; i < 1000; i++)
		page_watch_ask(&w, i % PAGES * page, page, 0);
	want(w.changes == 1, "and it stays");
	for (i = 0; i < 1000 && w.form == PAGE_WATCH_FAULTS; i++) {
		m[i % PAGES * page] = 1;
		page_watch_ask(&w, i % PAGES * page, page, 0);
	}
	want(w.form == PAGE_WATCH_ASKS && i > 20 && i < 60, "a store before each question brings the kernel's answer back");
	for (i = 0; i < 1000; i++) {
		m[i % PAGES * page] = 1;
		page_watch_ask(&w, i % PAGES * page, page, 0);
	}
	want(w.changes == 2, "and it stays too");
	PAGE_WATCH_STORE(&watch, NULL);
	page_watch_close(&w);
	printf("choice: %s\n", bad ? "NOT ok" : "ok");
}

int main(void)
{
	static const int form[2] = { PAGE_WATCH_ASKS, PAGE_WATCH_FAULTS };
	struct page_watch w = { 0 };
	struct sigaction sa;
	uint8_t *m, *both;
	const char *why;
	int have[2], k;
	memset(&sa, 0, sizeof sa);
	sa.sa_sigaction = on_bus;
	sa.sa_flags = SA_SIGINFO | SA_NODEFER;
	sigaction(SIGBUS, &sa, NULL);
	page = (uint64_t)sysconf(_SC_PAGESIZE);
	m = mmap(NULL, PAGES * page, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
	/* as an alias's memory, or a display buffer's that is shared with the window */
	both = mmap(NULL, PAGES * page, PROT_READ | PROT_WRITE, MAP_SHARED | MAP_ANON, -1, 0);
	if (m == MAP_FAILED || both == MAP_FAILED || page_watch_table(&w, m, PAGES * page, page) != 0) {
		printf("no memory\n");
		return 1;
	}
	memset(m, 1, PAGES * page);
	why = page_watch_open(&w, 1);
	if (why) {
		want(page_watch_ask(&w, 0, page, 0) == PAGE_WATCH_UNKNOWN, "a host that cannot tell says so");
		printf("SKIP: %s\n", why);
		return bad != 0;
	}
	have[0] = w.uffd >= 0;
	have[1] = w.trap >= 0;
#if defined(PAGE_WATCH_PLAIN)
	want(!have[1] && page_watch_change(&w, PAGE_WATCH_FAULTS) != NULL && page_watch_only(&w, PAGE_WATCH_FAULTS) == PAGE_WATCH_NONE &&
		w.form == PAGE_WATCH_ASKS, "with no atomic access to 8 bytes a store's fault is refused");
#endif
	fprintf(stderr, "ns: a question %llu, a look %llu, shutting a page %llu, a fault %llu, reading a page %llu\n", (unsigned long long)w.ns_ask,
		(unsigned long long)w.ns_look, (unsigned long long)w.ns_shut, (unsigned long long)w.ns_fault, (unsigned long long)w.ns_read);
	page_watch_close(&w);
	for (k = 0; k < 2; k++) {
		if (!have[k]) {
			printf("%s: not on this host\n", k ? "a fault tells" : "the kernel is asked");
			continue;
		}
		kinds("private memory", m, form[k]);
		kinds("shared memory", both, form[k]);
		want(race(100000, 0, form[k]) == 0, "a write was lost");
		want(race(UINT64_C(4000000), 1, form[k]) != 0, "the control lost no write: this test cannot see a loss");
		calls(form[k]);
	}
	choice(m);
	printf("page_watch: %s\n", bad ? "FAILED" : "ok");
	return bad != 0;
}
