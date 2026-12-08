/* SPDX-License-Identifier: GPL-3.0-or-later */
/* the primes below 4,000,000 by a sieve, ten times: byte loads and stores, a counted loop */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
int main(void)
{
	enum { N = 4000000 };
	unsigned char *c = malloc(N);
	long total = 0;
	int r, i, j;

	for (r = 0; r < 10; r++) {
		memset(c, 1, N);
		c[0] = c[1] = 0;
		for (i = 2; (long)i * i < N; i++)
			if (c[i])
				for (j = i * i; j < N; j += i)
					c[j] = 0;
		for (i = 0; i < N; i++)
			total += c[i];
	}
	printf("sieve %ld\n", total);
	free(c);
	return 0;
}
