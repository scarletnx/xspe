/* SPDX-License-Identifier: GPL-3.0-or-later */
/* Blocks of the middle sizes taken and freed by the million (tools/xcc/libc/malloc.c), in a program ahead of
 * time, whose page source never gives pages twice (the sys call map): 3,000 bytes, a size class; 20,000 and
 * 100,000 bytes, slabs of their own, kept when freed and taken again. A block from fresh pages each time would
 * need 1.1 million times 64 KiB and more of addresses, past what map has. */
#include <stdio.h>
#include <stdlib.h>

int
main(void)
{
	static const size_t size[3] = {3000, 20000, 100000};
	long i;
	int k;

	for (i = 0; i < 1100000; i++)
		for (k = 0; k < 3; k++) {
			char *p = malloc(size[k]);

			if (p == NULL) {
				printf("round %ld: no block of %zu bytes\n", i, size[k]);
				return 1;
			}
			p[0] = (char)i;
			p[size[k] - 1] = (char)k;
			free(p);
		}
	printf("1100000 rounds of 3000, 20000 and 100000 bytes taken and freed: every one given\n");
	return 0;
}
