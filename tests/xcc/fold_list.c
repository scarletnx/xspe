/* SPDX-License-Identifier: GPL-3.0-or-later */
/* tools/xcc's folding in its listing (fold.cmake): back loads p[-1] at -8 from p, far loads a member 32000
 * bytes in, put stores p[-3] at -6; minus_one is one li. */
#include <stdint.h>

int64_t back(int64_t *p) { return p[-1]; }

struct big {
	char pad[32000];
	int32_t far;
};

int32_t far(struct big *b) { return b->far; }

void put(int16_t *p, int16_t v) { p[-3] = v; }

int64_t minus_one(void) { return -1; }

