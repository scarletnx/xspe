// SPDX-License-Identifier: GPL-3.0-or-later
#include <stdint.h>

unsigned char lead[3];
unsigned char a[129] __attribute__((aligned(128)));
unsigned char b[257] __attribute__((aligned(256)));
unsigned char c[4097] __attribute__((aligned(4096)));

/* An odd-sized initialised tail and address constants exercise both layout passes. */
struct addresses {
	uint64_t marker;
	unsigned char *p[4];
	unsigned char tail;
} volatile refs = { UINT64_C(0x619347258adfbce0), { lead, a, b, c }, 7 };

int main(void)
{
	if (refs.tail != 7 || refs.p[0] != lead || refs.p[1] != a || refs.p[2] != b || refs.p[3] != c)
		return 1;
	if ((uintptr_t)refs.p[1] % 128 || (uintptr_t)refs.p[2] % 256 || (uintptr_t)refs.p[3] % 4096)
		return 2;
	if (lead[2] || a[128] || b[256] || c[4096])
		return 3;
	refs.p[3][4096] = 42;
	return c[4096] != 42;
}
