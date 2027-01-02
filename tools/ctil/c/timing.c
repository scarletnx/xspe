/* ctil --time.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#if !defined(__FreeBSD__)
#define _POSIX_C_SOURCE 200809L
#endif
#include "lisp.h"

#include <stdlib.h>
#include <string.h>
#if defined(__linux__)
#include <fcntl.h>
#endif
#if defined(__unix__) || defined(__APPLE__)
#ifndef __xspe_cc__
#include <sys/resource.h>
#if defined(__FreeBSD__)
#include <sys/types.h>
#include <sys/sysctl.h>
#include <sys/user.h>
#endif
#endif
#include <unistd.h>
#elif defined(_WIN32) && !defined(__xspe_cc__)
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <psapi.h>
#endif

/* ---- ctil --time (lisp.h): the steps' times, kept in one array and sorted once at the end ---- */
int ctil_time_on;

#define CTIL_TIME_MAX 4096
static struct ctil_time {
	const char *step;
	char what[96];
	uint64_t us;
} ctil_times[CTIL_TIME_MAX];
static int ctil_ntimes;
static uint64_t ctil_time_lost; /* the time of the steps past CTIL_TIME_MAX: counted, not named */

void ctil_time_note(const char *step, const char *what, uint64_t us)
{
	size_t n = strlen(what);
	struct ctil_time *t;
	if (ctil_ntimes == CTIL_TIME_MAX) {
		ctil_time_lost += us;
		return;
	}
	t = &ctil_times[ctil_ntimes++];
	t->step = step;
	/* the end of a long path: its file name stays */
	strcpy(t->what, n < sizeof t->what ? what : what + n - (sizeof t->what - 1));
	t->us = us;
}

static int ctil_time_cmp(const void *a, const void *b)
{
	uint64_t x = ((const struct ctil_time *)a)->us, y = ((const struct ctil_time *)b)->us;
	return x < y ? 1 : x > y ? -1 : 0;
}

void ctil_time_report(void)
{
	uint64_t sum = ctil_time_lost;
	int k;
	if (!ctil_time_on)
		return;
	for (k = 0; k < ctil_ntimes; k++)
		sum += ctil_times[k].us;
	qsort(ctil_times, (size_t)ctil_ntimes, sizeof ctil_times[0], ctil_time_cmp);
	fprintf(stderr, "ctil-time: %d steps, %.3f s in all\n", ctil_ntimes, (double)sum / 1e6);
	for (k = 0; k < ctil_ntimes && k < 40; k++)
		fprintf(stderr, "ctil-time: %9.3f s %5.1f%% %-6s %s\n", (double)ctil_times[k].us / 1e6,
			sum ? 100.0 * (double)ctil_times[k].us / (double)sum : 0.0, ctil_times[k].step, ctil_times[k].what);
	if (ctil_time_lost)
		fprintf(stderr, "ctil-time: %9.3f s in steps past the %d kept\n", (double)ctil_time_lost / 1e6, CTIL_TIME_MAX);
}

/* ---- ctil --memory ---- */

#if defined(__unix__) || defined(__APPLE__)
/* ctil's most resident memory so far, in MiB */
static double most_resident(void)
{
#ifndef __xspe_cc__
	struct rusage u;
	double rss = 0;
	if (getrusage(RUSAGE_SELF, &u) == 0) {
#ifdef __APPLE__
		rss = (double)u.ru_maxrss / 1048576.0; /* bytes there, KiB elsewhere */
#else
		rss = (double)u.ru_maxrss / 1024.0;
#endif
	}
#if defined(__FreeBSD__)
	{
		/* FreeBSD updates ru_maxrss on statclock ticks (~127 Hz); query live vmspace pages too. */
		int mib[4] = {CTL_KERN, KERN_PROC, KERN_PROC_PID, (int)getpid()};
		struct kinfo_proc kp;
		size_t len = sizeof kp;
		if (sysctl(mib, 4, &kp, &len, NULL, 0) == 0 && len >= sizeof kp && kp.ki_rssize > 0) {
			double cur = (double)kp.ki_rssize * (double)ctil_os_page_size() / 1048576.0;
			if (cur > rss)
				rss = cur;
		}
	}
#endif
	return rss;
#else
	FILE *f = fopen("/proc/self/status", "r");
	char line[128];
	unsigned long long hwm_kb = 0;
	if (!f)
		return 0;
	while (fgets(line, sizeof line, f))
		if (!strncmp(line, "VmHWM:", 6) && sscanf(line + 6, "%llu", &hwm_kb) == 1)
			break;
	fclose(f);
	return (double)hwm_kb / 1024;
#endif
}
#elif defined(_WIN32) && !defined(__xspe_cc__)
static double most_resident(void)
{
	PROCESS_MEMORY_COUNTERS pmc;
	if (!GetProcessMemoryInfo(GetCurrentProcess(), &pmc, sizeof pmc))
		return 0;
	return (double)pmc.PeakWorkingSetSize / 1048576.0;
}
#else
static double most_resident(void) { return 0; }
#endif

#if defined(__linux__)
/* Zero-overcommit 64 KiB page-granule committed bytes: counts 65536 bytes for every 64 KiB virtual
 * block containing >= 1 present or swapped OS page across all private writable VMAs plus ctil's own
 * executable/rodata segments, matching a zero-overcommit 64 KiB-page target without virtual-address
 * overcommit. Uses stack buffers only (0 heap allocations). */
static uint64_t linux_committed_64k_bytes(void)
{
	FILE *f = fopen("/proc/self/smaps", "r");
	int pm;
	size_t psz = ctil_os_page_size();
	char line[512], exe_dev[32] = {0};
	unsigned long long exe_ino = 0;
	int have_exe = 0, track = 0;
	unsigned long long vma_lo = 0, vma_hi = 0, rss_kb = 0, swap_kb = 0;
	uint64_t total_bytes = 0;
	if (!f)
		return 0;
	pm = open("/proc/self/pagemap", O_RDONLY);
	if (pm < 0) {
		fclose(f);
		return 0;
	}
	if (psz == 0 || (psz & (psz - 1u)) != 0)
		psz = 4096u;
	for (;;) {
		int eof = (fgets(line, sizeof line, f) == NULL);
		unsigned long long lo = 0, hi = 0, off = 0, ino = 0;
		char perms[8] = {0}, dev[32] = {0};
		int is_hdr = !eof && sscanf(line, "%llx-%llx %7s %llx %31s %llu", &lo, &hi, perms, &off, dev, &ino) >= 6 &&
			     strchr(perms, '-') != NULL;
		if ((eof || is_hdr) && track && (rss_kb > 0 || swap_kb > 0) && vma_hi > vma_lo) {
			uint64_t gsz = psz >= 65536u ? (uint64_t)psz : UINT64_C(65536);
			uint64_t ppg = gsz / (uint64_t)psz;
			uint64_t g_lo = vma_lo & ~(gsz - 1u);
			uint64_t g_hi = (vma_hi + gsz - 1u) & ~(gsz - 1u);
			uint64_t pmbuf[512];
			uint64_t cur = g_lo;
			while (cur < g_hi) {
				uint64_t max_grans = (uint64_t)(sizeof pmbuf / sizeof pmbuf[0]) / ppg;
				uint64_t rem_grans = (g_hi - cur) / gsz;
				uint64_t ngrans = rem_grans < max_grans ? rem_grans : max_grans;
				uint64_t npages = ngrans * ppg;
				off_t pm_off = (off_t)((cur / (uint64_t)psz) * sizeof(uint64_t));
				ssize_t want = (ssize_t)(npages * sizeof(uint64_t));
				ssize_t got = pread(pm, pmbuf, (size_t)want, pm_off);
				uint64_t g;
				if (got <= 0) {
					/* fallback if pagemap read is restricted: charge VMA's Rss+Swap */
					total_bytes += (uint64_t)(rss_kb + swap_kb) * UINT64_C(1024);
					break;
				}
				for (g = 0; g < ngrans; g++) {
					uint64_t p, base_idx = g * ppg;
					int active = 0;
					for (p = 0; p < ppg; p++) {
						uint64_t idx = base_idx + p;
						uint64_t paddr = cur + idx * (uint64_t)psz;
						if (idx * sizeof(uint64_t) >= (uint64_t)got)
							break;
						if (paddr < vma_lo || paddr >= vma_hi)
							continue;
						if (pmbuf[idx] & (UINT64_C(3) << 62)) {
							active = 1;
							break;
						}
					}
					if (active)
						total_bytes += gsz;
				}
				cur += ngrans * gsz;
			}
		}
		if (eof)
			break;
		if (is_hdr) {
			if (!have_exe && ino != 0 && perms[0] == 'r') {
				snprintf(exe_dev, sizeof exe_dev, "%s", dev);
				exe_ino = ino;
				have_exe = 1;
			}
			vma_lo = lo;
			vma_hi = hi;
			rss_kb = 0;
			swap_kb = 0;
			track = (perms[1] == 'w' && perms[3] == 'p') ||
				(have_exe && ino == exe_ino && !strcmp(dev, exe_dev) && perms[0] == 'r');
		} else if (track) {
			unsigned long long v = 0;
			if (!strncmp(line, "Rss:", 4) && sscanf(line + 4, "%llu", &v) == 1)
				rss_kb = v;
			else if (!strncmp(line, "Swap:", 5) && sscanf(line + 5, "%llu", &v) == 1)
				swap_kb = v;
		}
	}
	close(pm);
	fclose(f);
	return total_bytes;
}
#endif

static double ctil_most_committed_mib;

static double update_committed_mib(double *now_64k_out)
{
	double rss_peak = most_resident();
	double c64 = 0;
#if defined(__linux__)
	if (ctil_opt.memory || ctil_opt.max_committed_mib > 0)
		c64 = (double)linux_committed_64k_bytes() / 1048576.0;
#endif
	if (now_64k_out)
		*now_64k_out = c64;
	if (rss_peak > ctil_most_committed_mib)
		ctil_most_committed_mib = rss_peak;
	if (c64 > ctil_most_committed_mib)
		ctil_most_committed_mib = c64;
	return ctil_most_committed_mib;
}

void ctil_committed_check(const char *step)
{
	double peak;
	if (ctil_opt.max_committed_mib <= 0)
		return;
	peak = update_committed_mib(NULL);
	if (peak > (double)ctil_opt.max_committed_mib) {
		fprintf(stderr, "ctil: committed memory %.1f MiB at \"%s\" exceeded --max-committed-mib %ld\n",
			peak, step, ctil_opt.max_committed_mib);
		exit(2);
	}
}

void ctil_memory_note(const char *step)
{
	double now_64k = 0, peak = 0;
	if (ctil_opt.memory || ctil_opt.max_committed_mib > 0)
		peak = update_committed_mib(&now_64k);
	if (ctil_opt.memory) {
		fprintf(stderr, "ctil-memory: %s:", step);
#if defined(__unix__) || defined(__APPLE__)
		{
			unsigned long total, resident;
			FILE *f = fopen("/proc/self/statm", "r"); /* in pages, where the system has it */
			if (f && fscanf(f, "%lu %lu", &total, &resident) == 2)
				fprintf(stderr, " %.0f MiB now,",
					(double)resident * (double)ctil_os_page_size() / 1048576);
			if (f)
				fclose(f);
			fprintf(stderr, " %.0f MiB at the most,", most_resident());
#if defined(__linux__)
			fprintf(stderr, " %.1f MiB 64K-committed (%.1f MiB peak),", now_64k, peak);
#endif
		}
#endif
		fprintf(stderr, " %zu objects; bytes: records %zu, names %zu, texts %zu at the most of %zu\n",
			ctil_objects(), ctil_alloc_bytes, ctil_strdup_bytes, ctil_text_most, ctil_text_bytes);
	}
	if (ctil_opt.max_committed_mib > 0 && peak > (double)ctil_opt.max_committed_mib) {
		fprintf(stderr, "ctil: committed memory %.1f MiB at \"%s\" exceeded --max-committed-mib %ld\n",
			peak, step, ctil_opt.max_committed_mib);
		exit(2);
	}
}
