/* swapcopy.h - guest bytes to host bytes with every SWAP bytes reversed (the presenter's uploads and write-back).
 * SPDX-License-Identifier: GPL-3.0-or-later */
#ifndef CTIL_SWAPCOPY_H
#define CTIL_SWAPCOPY_H

#include <stdint.h>
#include <string.h>

/* BYTES of FROM into TO, every SWAP bytes reversed (0, 1: none); bytes past the last whole group are left as they
   were. Each size the formats use has its own loop: a byte loop over a size known only at run time stays scalar,
   and a fixed shuffle is vectorized by both compilers. TO and FROM never overlap (the upload and write-back
   buffers are their own mappings). */
static inline void swap_copy(uint8_t *restrict to, const uint8_t *restrict from, uint32_t bytes, uint32_t swap)
{
	uint32_t i, k;
	switch (swap) {
	case 0:
	case 1:
		memcpy(to, from, bytes);
		return;
	case 2:
		for (i = 0; i + 2 <= bytes; i += 2) {
			to[i] = from[i + 1];
			to[i + 1] = from[i];
		}
		return;
	case 4:
		for (i = 0; i + 4 <= bytes; i += 4) {
			to[i] = from[i + 3];
			to[i + 1] = from[i + 2];
			to[i + 2] = from[i + 1];
			to[i + 3] = from[i];
		}
		return;
	case 8:
		/* as a whole word: GCC leaves eight named bytes scalar, a word's byte reversal it vectorizes */
		for (i = 0; i + 8 <= bytes; i += 8) {
			uint64_t v;
			memcpy(&v, from + i, 8);
			v = v >> 56 | (v >> 40 & 0xFF00u) | (v >> 24 & 0xFF0000u) | (v >> 8 & 0xFF000000u)
				| (v << 8 & 0xFF00000000ull) | (v << 24 & 0xFF0000000000ull) | (v << 40 & 0xFF000000000000ull)
				| v << 56;
			memcpy(to + i, &v, 8);
		}
		return;
	default:
		for (i = 0; i + swap <= bytes; i += swap)
			for (k = 0; k < swap; k++)
				to[i + k] = from[i + swap - 1 - k];
	}
}

static inline uint32_t swap_u32(uint32_t v)
{
	return (v >> 24) | ((v >> 8) & 0xFF00u) | ((v << 8) & 0xFF0000u) | (v << 24);
}

/* the 8 bytes of V with every SWAP bytes reversed (4, 2; else none), and the 4 of a u32, the 2 of a u16 */
static inline uint64_t swap_in64(uint64_t v, uint32_t swap)
{
	if (swap == 4u)
		return (uint64_t)swap_u32((uint32_t)(v >> 32)) << 32 | swap_u32((uint32_t)v);
	if (swap == 2u)
		return (v >> 8 & 0x00FF00FF00FF00FFull) | (v & 0x00FF00FF00FF00FFull) << 8;
	return v;
}

static inline uint32_t swap_in32(uint32_t v, uint32_t swap)
{
	if (swap == 4u)
		return swap_u32(v);
	if (swap == 2u)
		return (v >> 8 & 0x00FF00FFu) | (v & 0x00FF00FFu) << 8;
	return v;
}

static inline uint16_t swap_in16(uint16_t v, uint32_t swap)
{
	return swap == 2u ? (uint16_t)(v >> 8 | v << 8) : v;
}

/* COUNT elements of BYTES each, FROM_STRIDE apart at FROM and TO_STRIDE apart at TO, each copied as swap_copy
   copies it: an array of interleaved vertices in one call rather than one call a vertex. The elements that vertex
   formats have (2 to 16 bytes of 1, 2 or 4 byte components) each have a loop whose size and swap are constants, so
   an element is a few loads and stores: with sizes known only at run time each vertex costs a call of memcpy. */
static inline void swap_copy_strided(uint8_t *restrict to, const uint8_t *restrict from, uint32_t count,
	uint32_t bytes, uint32_t from_stride, uint32_t to_stride, uint32_t swap)
{
	uint32_t k;
	if (count == 0)
		return;
	if (from_stride == bytes && to_stride == bytes &&
	    (swap <= 1u || (bytes % swap) == 0u) &&
	    (uint64_t)count * bytes <= 0xFFFFFFFFull) {
		swap_copy(to, from, count * bytes, swap);
		return;
	}
#define SWAP_ELEMENTS(BYTES, SWAP) \
	case (BYTES) << 4 | (SWAP): \
		for (k = 0; k < count; k++, to += to_stride, from += from_stride) { \
			uint32_t at = 0; \
			for (; at + 8u <= (BYTES); at += 8u) { \
				uint64_t v; \
				memcpy(&v, from + at, 8); \
				v = swap_in64(v, SWAP); \
				memcpy(to + at, &v, 8); \
			} \
			if ((BYTES) & 4u) { \
				uint32_t v; \
				memcpy(&v, from + at, 4); \
				v = swap_in32(v, SWAP); \
				memcpy(to + at, &v, 4); \
				at += 4u; \
			} \
			if ((BYTES) & 2u) { \
				uint16_t v; \
				memcpy(&v, from + at, 2); \
				v = swap_in16(v, SWAP); \
				memcpy(to + at, &v, 2); \
			} \
		} \
		return;
	if (bytes <= 16u && swap <= 4u)
		switch (bytes << 4 | (swap ? swap : 1u)) {
		SWAP_ELEMENTS(2u, 1u)
		SWAP_ELEMENTS(4u, 1u)
		SWAP_ELEMENTS(6u, 1u)
		SWAP_ELEMENTS(8u, 1u)
		SWAP_ELEMENTS(12u, 1u)
		SWAP_ELEMENTS(16u, 1u)
		SWAP_ELEMENTS(2u, 2u)
		SWAP_ELEMENTS(4u, 2u)
		SWAP_ELEMENTS(6u, 2u)
		SWAP_ELEMENTS(8u, 2u)
		SWAP_ELEMENTS(4u, 4u)
		SWAP_ELEMENTS(8u, 4u)
		SWAP_ELEMENTS(12u, 4u)
		SWAP_ELEMENTS(16u, 4u)
		default:
			break;
		}
#undef SWAP_ELEMENTS
	for (k = 0; k < count; k++)
		swap_copy(to + (size_t)k * to_stride, from + (size_t)k * from_stride, bytes, swap);
}

/* a big-endian word as it was read from memory -> its value */
static inline uint32_t from_be32(uint32_t v)
{
#if defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__
	return v;
#else
	return swap_u32(v);
#endif
}

static inline uint16_t from_be16(uint16_t v)
{
#if defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__
	return v;
#else
	return swap_in16(v, 2u);
#endif
}

/* COUNT big-endian indices of FROM, 4 bytes each when WIDE else 2, into TO as u32, RESTART_INDEX as all ones when
   RESTART -> the largest other index but all ones in the low word, the smallest in the high word (0 and 0 for none).
   An index that is all ones takes part in the largest as 0, and in the smallest as itself, so the loops have no
   branch and both compilers vectorize them. */
static inline uint64_t swap_copy_indices(uint8_t *restrict to, const uint8_t *restrict from, uint32_t count,
	uint32_t wide, uint32_t restart, uint32_t restart_index)
{
	uint32_t largest = 0, smallest = 0xFFFFFFFFu, k, none = restart ? restart_index : 0xFFFFFFFFu;
#define SWAP_INDICES(TYPE, VALUE) \
	for (k = 0; k < count; k++) { \
		TYPE v; \
		uint32_t i, known; \
		memcpy(&v, from + sizeof v * (size_t)k, sizeof v); \
		i = VALUE(v); \
		i = i == none ? 0xFFFFFFFFu : i; \
		known = i == 0xFFFFFFFFu ? 0u : i; \
		largest = known > largest ? known : largest; \
		smallest = i < smallest ? i : smallest; \
		memcpy(to + 4u * (size_t)k, &i, 4); \
	}
	if (wide)
		SWAP_INDICES(uint32_t, from_be32)
	else
		SWAP_INDICES(uint16_t, from_be16)
#undef SWAP_INDICES
	return (uint64_t)(smallest == 0xFFFFFFFFu ? 0u : smallest) << 32 | largest;
}

#endif
