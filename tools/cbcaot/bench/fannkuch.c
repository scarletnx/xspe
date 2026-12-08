/* SPDX-License-Identifier: GPL-3.0-or-later */
/* fannkuch-redux of 10: permutations, flips of int arrays */
#include <stdio.h>
int main(void)
{
	enum { N = 10 };
	int perm[N], perm1[N], count[N], i, r = N, flips, maxflips = 0, checksum = 0, permcount = 0;

	for (i = 0; i < N; i++)
		perm1[i] = i;
	for (;;) {
		for (; r != 1; r--)
			count[r - 1] = r;
		for (i = 0; i < N; i++)
			perm[i] = perm1[i];
		flips = 0;
		while (perm[0] != 0) {
			int k = perm[0], a, b;
			for (a = 0, b = k; a < b; a++, b--) {
				int t = perm[a];
				perm[a] = perm[b];
				perm[b] = t;
			}
			flips++;
		}
		if (flips > maxflips)
			maxflips = flips;
		checksum += permcount % 2 ? -flips : flips;
		for (;;) {
			int p0;
			if (r == N) {
				printf("fannkuch %d %d\n", checksum, maxflips);
				return 0;
			}
			p0 = perm1[0];
			for (i = 0; i < r; i++)
				perm1[i] = perm1[i + 1];
			perm1[r] = p0;
			if (--count[r] > 0)
				break;
			r++;
		}
		permcount++;
	}
}
