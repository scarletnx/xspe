/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Freed large blocks give their memory back in a program ahead of time (the native memory mode's sys unmap,
 * tools/ctil/resolute/unix): 32 blocks of 16 MiB, each written whole and freed in turn, leave the resident
 * memory Linux's /proc/self/status gives under 64 MiB; with the pages kept it passes 512 MiB. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* VmRSS in KiB, -1 where the file does not say it */
static long
rss_kib(void)
{
	FILE *f = fopen("/proc/self/status", "r");
	char line[256];
	long v = -1;

	if (f == NULL)
		return -1;
	while (fgets(line, sizeof line, f))
		if (strncmp(line, "VmRSS:", 6) == 0) {
			v = strtol(line + 6, NULL, 10);
			break;
		}
	fclose(f);
	return v;
}

int
main(void)
{
	long rss;
	int i;

	for (i = 0; i < 32; i++) {
		char *p = malloc(16u << 20);

		if (p == NULL) {
			printf("block %d: no memory\n", i);
			return 1;
		}
		memset(p, i + 1, 16u << 20);
		free(p);
	}
	rss = rss_kib();
	if (rss < 0)
		printf("no VmRSS in /proc/self/status\n");
	else if (rss < 64 * 1024)
		printf("32 blocks of 16 MiB written and freed: resident under 64 MiB\n");
	else
		printf("32 blocks of 16 MiB written and freed: %ld KiB resident, past 64 MiB\n", rss);
	return 0;
}
