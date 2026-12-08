/* SPDX-License-Identifier: GPL-3.0-or-later */
/* FNV-1a and a CRC-32 by table over 32 MiB made by an xorshift: shifts, xors, table loads */
#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
int main(void)
{
	enum { N = 32 << 20 };
	unsigned char *d = malloc(N);
	uint32_t t[256], crc = 0xFFFFFFFFu, x = 2463534242u;
	uint64_t fnv = 1469598103934665603ull;
	size_t i;
	int k;

	for (i = 0; i < 256; i++) {
		uint32_t c = (uint32_t)i;
		for (k = 0; k < 8; k++)
			c = c & 1 ? 0xEDB88320u ^ (c >> 1) : c >> 1;
		t[i] = c;
	}
	for (i = 0; i < N; i++) {
		x ^= x << 13; x ^= x >> 17; x ^= x << 5;
		d[i] = (unsigned char)x;
	}
	for (i = 0; i < N; i++) {
		fnv = (fnv ^ d[i]) * 1099511628211ull;
		crc = t[(crc ^ d[i]) & 0xFF] ^ (crc >> 8);
	}
	printf("hash %llx %x\n", (unsigned long long)fnv, crc ^ 0xFFFFFFFFu);
	free(d);
	return 0;
}
