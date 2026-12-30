/* ctil --time.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "lisp.h"

#include <stdlib.h>
#include <string.h>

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
