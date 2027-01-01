/* memory.c - guest memory on LV2: each part there, zero and its own, up to its last byte; moves, clears and hashes.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include "check.h"
#include "lv2parts.h"

static const struct {
	uint32_t at, mib;
} parts[] = { CTIL_LV2_PARTS };
#define PARTS (sizeof parts / sizeof parts[0])

static const struct {
	uint32_t at, bytes;
	uint64_t is;
} hashes[] = { { 0, 0, 0xCBF29CE484222325ull }, { 0, 7, 0x9C6063DA7C6CAE43ull }, { 0, 8, 0x95BA70F6C2A6B8E8ull },
		{ 5, 23, 0x243AACA4A43DD18Eull }, { 3, 24, 0x246D2D93D34614C1ull },
		{ 3, 65536, 0x6CEE0D887FECAAD0ull } };

void CTIL_N(main)(void)
{
	uint32_t i, k, bad = 0;
	int64_t error;
	uint8_t *own;
	for (i = 0; i < PARTS; i++) {
		uint32_t last = parts[i].at + parts[i].mib * 0x100000u - 1;
		for (k = 0; k < parts[i].mib * 0x100000u; k += 4096)
			bad += CTIL_N(host_mem_read8)(parts[i].at + k) != 0;
		CHECK(CTIL_N(host_mem_read8)(last) == 0, last);
		CTIL_N(host_mem_write8)(parts[i].at, (uint8_t)(i + 1));
		CTIL_N(host_mem_write8)(last, (uint8_t)(i + 101));
	}
	CHECK(bad == 0, bad);
	for (i = 0; i < PARTS; i++) {
		uint32_t last = parts[i].at + parts[i].mib * 0x100000u - 1;
		CHECK(CTIL_N(host_mem_read8)(parts[i].at) == i + 1, i);
		CHECK(CTIL_N(host_mem_read8)(last) == i + 101, i);
	}
	/* a move up and a move down over an overlap, at every distance around the vector unit's 16 bytes */
	for (k = 1; k < 40; k++) {
		uint32_t a = parts[0].at + 0x100, n = 300, j;
		for (j = 0; j < n + 80; j++)
			CTIL_N(host_mem_write8)(a + j, (uint8_t)(j * 7 + 1));
		CTIL_N(host_mem_move)(a + k, a, n);
		for (j = 0, bad = 0; j < n; j++)
			bad += CTIL_N(host_mem_read8)(a + k + j) != (uint8_t)(j * 7 + 1);
		CHECK(bad == 0, k);
		CTIL_N(host_mem_move)(a, a + k, n);
		for (j = 0, bad = 0; j < n; j++)
			bad += CTIL_N(host_mem_read8)(a + j) != (uint8_t)(j * 7 + 1);
		CHECK(bad == 0, k);
		CTIL_N(host_mem_zero)(a + k, n);
		for (j = 0, bad = 0; j < n; j++)
			bad += CTIL_N(host_mem_read8)(a + k + j) != 0;
		CHECK(bad == 0, k);
		CHECK(CTIL_N(host_mem_read8)(a + k + n) == (uint8_t)((k + n) * 7 + 1), k);
	}
	/* lines of the golden file of lower_memhash, the description's own answers (tests/lower/memhash.lisp) */
	for (k = 0; k < 0x10010; k++)
		CTIL_N(host_mem_write8)(parts[0].at + k, (uint8_t)(k * 7 + (k >> 8) + 3));
	for (k = 0; k < sizeof hashes / sizeof hashes[0]; k++) {
		uint64_t h = CTIL_N(host_mem_hash)(parts[0].at + hashes[k].at, hashes[k].bytes);
		CHECK(h == hashes[k].is, h);
	}
	own = lv2_alloc(100000, &error);
	CHECK(own != NULL, error);
	for (k = 0, bad = 0; own && k < 100000; k++)
		bad += own[k] != 0;
	CHECK(bad == 0, bad);
	check_end("memory");
}
