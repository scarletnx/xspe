/* hostargs.c - tests/lower/hostargs.lisp: each says the arguments that it got, and answers their sum */
/* SPDX-License-Identifier: GPL-3.0-or-later */
#include <inttypes.h>
#include <stdio.h>

#include "hostargs.h"

static uint64_t said(unsigned n, const uint64_t *v)
{
	uint64_t sum = 0;
	unsigned k;
	printf("%u:", n);
	for (k = 0; k < n; k++) {
		printf(" %" PRIx64, v[k]);
		sum += v[k];
	}
	printf("\n");
	return sum;
}

#define SAID(...) \
	const uint64_t v[] = {a, b, c, (uint64_t)d, e, f, g, (uint64_t)h, __VA_ARGS__}; \
	return said(sizeof v / sizeof *v, v)
#define MORE i, j, k, (uint64_t)l

uint64_t CTIL_N(host_ha8)(HA8) { SAID(); }
uint64_t CTIL_N(host_ha9)(HA8, uint32_t i) { SAID(i); }
uint64_t CTIL_N(host_ha10)(HA8, uint32_t i, uint64_t j) { SAID(i, j); }
uint64_t CTIL_N(host_ha11)(HA8, uint32_t i, uint64_t j, uint8_t k) { SAID(i, j, k); }
uint64_t CTIL_N(host_ha12)(HA12) { SAID(MORE); }
uint64_t CTIL_N(host_ha13)(HA12, uint32_t m) { SAID(MORE, m); }
uint64_t CTIL_N(host_ha14)(HA12, uint32_t m, uint64_t n) { SAID(MORE, m, n); }
uint64_t CTIL_N(host_ha15)(HA12, uint32_t m, uint64_t n, uint8_t o) { SAID(MORE, m, n, o); }
uint64_t CTIL_N(host_ha16)(HA12, uint32_t m, uint64_t n, uint8_t o, int32_t p) { SAID(MORE, m, n, o, (uint64_t)p); }
