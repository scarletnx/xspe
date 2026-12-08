/* SPDX-License-Identifier: GPL-3.0-or-later */
/* qsort of 1,000,000 ints by a comparison through a pointer, three times: calls, branches */
#include <stdio.h>
#include <stdlib.h>
static int cmp(const void *a, const void *b)
{
	int x = *(const int *)a, y = *(const int *)b;
	return (x > y) - (x < y);
}
int main(void)
{
	enum { N = 1000000 };
	int *v = malloc(N * sizeof *v), r, i;
	unsigned x = 12345;
	long sum = 0;

	for (r = 0; r < 3; r++) {
		for (i = 0; i < N; i++) {
			x = x * 1103515245u + 12345u;
			v[i] = (int)(x >> 1);
		}
		qsort(v, N, sizeof *v, cmp);
		for (i = 0; i < N; i += 1000)
			sum += v[i] % 1000;
	}
	printf("sort %ld\n", sum);
	free(v);
	return 0;
}
