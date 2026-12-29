/* prof.c - ctil --profile FILE: where the evaluator's time goes, by Lisp function (docs/ctil.md, "Usage").
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The evaluator keeps a stack of the named functions it applies (apply_fn: PROF_ENTER and PROF_LEAVE; a
 * non-local exit puts the depth back to its frame's, eval.c). A timer of the process's CPU time (SIGPROF, asked
 * each --profile-us microseconds, 1000 by default) takes a sample of that stack. A sample weighs the CPU time since the last one, from
 * CLOCK_PROCESS_CPUTIME_ID (async-signal-safe, POSIX.1-2008 2.4.3), not the interval asked: FreeBSD rounds an ITIMER_PROF
 * interval up to one tick (kern_setitimer, 10 ms at kern.hz=100) and gives one SIGPROF for a hardclock of many
 * ticks (hardclock_itimer) [FREEBSDITIMER]. The function on top gets the weight in SELF, and each function on the
 * stack in TOTAL (once in a sample, however often it recurs). An engine's entry and a native are named functions
 * too, so their C is counted as theirs.
 *
 * A worker (worker.c) samples its own items and writes its counts to FILE.<pid> as it ends; ctil adds them to
 * its own when it ends, and writes FILE: the functions by SELF, the dearest first, as milliseconds of CPU.
 * Not on Windows (no SIGPROF): --profile is refused there.
 */
/* XSI: SIGPROF is an XSI signal, which FreeBSD declares only under __XSI_VISIBLE (sys/signal.h) [FREEBSDITIMER];
   _XOPEN_SOURCE 700 gives POSIX.1-2008 with XSI, on FreeBSD and glibc */
#define _XOPEN_SOURCE 700
#include "lisp.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifndef _WIN32
#include <dirent.h>
#include <signal.h>
#include <sys/time.h>
#include <time.h>
#include <unistd.h>
#endif

#define PROF_SLOTS 65536 /* a power of two */

L prof_stack[PROF_DEPTH];
volatile int prof_n;
int prof_on;

struct prof_slot {
	L name;
	unsigned long long self, total; /* microseconds of CPU */
	unsigned stamp;
};
static struct prof_slot *slot;
static unsigned samples, deep_samples;
static unsigned long long cpu_last; /* the process's CPU time at the last sample, microseconds */
static const char *prof_file;
static long prof_us;

static unsigned slot_of(L name)
{
	unsigned h = (unsigned)((name * 2654435761u) >> 16) & (PROF_SLOTS - 1);
	while (slot[h].name && slot[h].name != name)
		h = (h + 1) & (PROF_SLOTS - 1);
	return h;
}

#ifndef _WIN32
static unsigned long long cpu_us(void)
{
	struct timespec ts;
	if (clock_gettime(CLOCK_PROCESS_CPUTIME_ID, &ts) != 0)
		return 0;
	return (unsigned long long)ts.tv_sec * 1000000u + (unsigned long long)ts.tv_nsec / 1000u;
}

static void on_sample(int sig)
{
	int n = prof_n, i;
	unsigned long long now = cpu_us(), w = now > cpu_last ? now - cpu_last : 0;
	(void)sig;
	cpu_last = now;
	samples++;
	if (n <= 0)
		return;
	if (n > PROF_DEPTH) {
		deep_samples++;
		n = PROF_DEPTH;
	}
	for (i = 0; i < n; i++) {
		unsigned h = slot_of(prof_stack[i]);
		slot[h].name = prof_stack[i];
		if (slot[h].stamp != samples) {
			slot[h].stamp = samples;
			slot[h].total += w;
		}
	}
	slot[slot_of(prof_stack[n - 1])].self += w;
}

static void start_timer(void)
{
	struct sigaction sa;
	struct itimerval it;
	memset(&sa, 0, sizeof sa);
	sa.sa_handler = on_sample;
	sa.sa_flags = SA_RESTART;
	sigemptyset(&sa.sa_mask);
	sigaction(SIGPROF, &sa, NULL);
	cpu_last = cpu_us();
	it.it_interval.tv_sec = prof_us / 1000000;
	it.it_interval.tv_usec = prof_us % 1000000;
	it.it_value = it.it_interval;
	if (setitimer(ITIMER_PROF, &it, NULL) != 0) {
		fprintf(stderr, "ctil: --profile: the system refused a timer of the CPU time (setitimer)\n");
		exit(2);
	}
}

static void stop_timer(void)
{
	struct itimerval it;
	memset(&it, 0, sizeof it);
	setitimer(ITIMER_PROF, &it, NULL);
}
#endif

/* --profile FILE taken (main.c): sample from now on */
void prof_start(const char *file, long us)
{
#ifdef _WIN32
	(void)file, (void)us;
	fprintf(stderr, "ctil: --profile needs SIGPROF, which Windows has not\n");
	exit(2);
#else
	if (!slot) {
		slot = calloc(PROF_SLOTS, sizeof *slot);
		if (!slot) {
			fputs("ctil: out of memory\n", stderr);
			exit(2);
		}
	}
	prof_file = file;
	prof_us = us;
	prof_on = 1;
	start_timer();
#endif
}

/* in a worker just made (fork keeps the counts of ctil but not its timer): its own counts, from zero */
void prof_child(void)
{
#ifndef _WIN32
	if (!prof_on)
		return;
	memset(slot, 0, PROF_SLOTS * sizeof *slot);
	samples = deep_samples = 0;
	start_timer();
#endif
}

#ifndef _WIN32
/* "SELF TOTAL NAME" lines, NAME with its package whatever the package of ctil or of a worker is (as the
 * keyword package prints it, as worker.lisp's WORKER-PRINT does) */
static void write_counts(FILE *f)
{
	unsigned h;
	L pk = intern("*PACKAGE*"), was = SYM_VALUE(pk);
	SYM_VALUE(pk) = pkg_kw->obj;
	fprintf(f, "#samples %u\n", samples);
	for (h = 0; h < PROF_SLOTS; h++)
		if (slot[h].name && slot[h].total)
			fprintf(f, "%llu %llu %s\n", slot[h].self, slot[h].total, print_to_string(slot[h].name, 1));
	SYM_VALUE(pk) = was;
}
#endif

/* a worker that ends: its counts to FILE.<pid>, for ctil to add */
void prof_child_end(void)
{
#ifndef _WIN32
	char path[4096];
	FILE *f;
	if (!prof_on)
		return;
	stop_timer();
	snprintf(path, sizeof path, "%s.%ld", prof_file, (long)getpid());
	f = fopen(path, "w");
	if (!f)
		return;
	write_counts(f);
	fclose(f);
#endif
}

#ifndef _WIN32
struct row {
	char *name;
	unsigned long long self, total; /* microseconds */
};

static int by_self(const void *a, const void *b)
{
	const struct row *x = a, *y = b;
	return x->self < y->self ? 1 : x->self > y->self ? -1 : strcmp(x->name, y->name);
}

static struct row *rows;
static size_t nrows, cap;

static size_t *row_at; /* a name's hash -> its row + 1 */

static void add_row(const char *name, unsigned long long self, unsigned long long total)
{
	unsigned h = 2166136261u;
	const char *c;
	if (!row_at) {
		row_at = calloc(PROF_SLOTS, sizeof *row_at);
		if (!row_at)
			abort();
	}
	for (c = name; *c; c++)
		h = (h ^ (unsigned char)*c) * 16777619u;
	for (h &= PROF_SLOTS - 1; row_at[h]; h = (h + 1) & (PROF_SLOTS - 1))
		if (!strcmp(rows[row_at[h] - 1].name, name)) {
			rows[row_at[h] - 1].self += self;
			rows[row_at[h] - 1].total += total;
			return;
		}
	if (nrows == PROF_SLOTS - 1)
		return;
	row_at[h] = nrows + 1;
	if (nrows == cap) {
		cap = cap ? cap * 2 : 1024;
		rows = realloc(rows, cap * sizeof *rows);
		if (!rows)
			abort();
	}
	rows[nrows].name = strdup(name);
	rows[nrows].self = self;
	rows[nrows].total = total;
	nrows++;
}

/* add the counts of a file of WRITE_COUNTS, and remove it */
static unsigned long add_file(const char *path)
{
	FILE *f = fopen(path, "r");
	char line[8192];
	unsigned long n = 0;
	if (!f)
		return 0;
	while (fgets(line, sizeof line, f)) {
		unsigned long long s, t;
		char *name;
		line[strcspn(line, "\n")] = 0;
		if (sscanf(line, "#samples %llu", &s) == 1) {
			n += s;
			continue;
		}
		if (sscanf(line, "%llu %llu", &s, &t) != 2 || !(name = strchr(strchr(line, ' ') + 1, ' ')))
			continue;
		add_row(name + 1, s, t);
	}
	fclose(f);
	remove(path);
	return n;
}
#endif

/* ctil ends: FILE, its counts and those of its workers */
void prof_report(void)
{
#ifndef _WIN32
	char path[4096], dir[4096];
	const char *base;
	unsigned long n;
	unsigned long long cpu = 0;
	size_t i, blen;
	FILE *f;
	DIR *d;
	struct dirent *e;
	if (!prof_on)
		return;
	stop_timer();
	snprintf(path, sizeof path, "%s.%ld", prof_file, (long)getpid());
	f = fopen(path, "w");
	if (!f) {
		fprintf(stderr, "ctil: cannot write %s\n", path);
		return;
	}
	write_counts(f);
	fclose(f);
	/* the folder of FILE, and the files FILE.<pid> in it */
	base = strrchr(prof_file, '/');
	if (base) {
		snprintf(dir, sizeof dir, "%.*s", (int)(base - prof_file), prof_file);
		base++;
	} else {
		strcpy(dir, ".");
		base = prof_file;
	}
	blen = strlen(base);
	n = 0;
	d = opendir(dir);
	while (d && (e = readdir(d))) {
		const char *p;
		if (strncmp(e->d_name, base, blen) || e->d_name[blen] != '.')
			continue;
		for (p = e->d_name + blen + 1; *p >= '0' && *p <= '9'; p++)
			;
		if (*p || p == e->d_name + blen + 1)
			continue;
		snprintf(path, sizeof path, "%s/%s", dir, e->d_name);
		n += add_file(path);
	}
	if (d)
		closedir(d);
	qsort(rows, nrows, sizeof *rows, by_self);
	for (i = 0; i < nrows; i++)
		cpu += rows[i].self;
	f = fopen(prof_file, "w");
	if (!f) {
		fprintf(stderr, "ctil: cannot write %s\n", prof_file);
		return;
	}
	fprintf(f, "# ctil --profile: %lu samples, %llu ms of CPU under the functions, in ctil and its workers\n", n,
		cpu / 1000);
	fprintf(f, "# self ms  total ms  function (self: on top of the stack; total: anywhere in it)\n");
	for (i = 0; i < nrows; i++)
		fprintf(f, "%9llu %9llu  %s\n", rows[i].self / 1000, rows[i].total / 1000, rows[i].name);
	fclose(f);
	fprintf(stderr, "ctil: profile in %s (%lu samples, %llu ms)\n", prof_file, n, cpu / 1000);
#endif
}
