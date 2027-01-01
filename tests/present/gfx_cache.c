/* gfx_cache.c - strict C99 unit tests for tools/ctil/resolute/common/gfx_cache.h.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Verifies:
 *   1. Probed physical host RAM > 0 and derived non-zero memory ceiling.
 *   2. Dynamic growth past 2048 entries with automatic HT rehash & backward-shift delete integrity.
 *   3. Frame-age LRU eviction under low memory budget: evicts oldest-frame entries first,
 *      NEVER evicts entries used in cur_frame (grows gracefully instead).
 *   4. Free-list slot reuse after host_gfxcache_free without unnecessary growth/eviction.
 *   5. Growable retired-handle queues past 4096 handles + O(1) buffer swap across frames.
 */
#if defined(__APPLE__)
#define _DARWIN_C_SOURCE
#endif
#if defined(__FreeBSD__)
#define __BSD_VISIBLE 1
#endif
#define _DEFAULT_SOURCE

#include <assert.h>
#include <stdint.h>
#include <stdio.h>

#include "gfx_cache.h"

static uint64_t alloc_slot(uint64_t r) { return r & UINT64_C(0xFFFFFFFF); }
static uint32_t alloc_evicted(uint64_t r) { return (uint32_t)((r >> 32) & UINT64_C(1)); }

static void test_host_ram_and_growth(void)
{
	uint64_t ram = host_ram_bytes();
	uint32_t tab, i;
	assert(ram > 0u);

	tab = host_gfxcache_open(3u, 1u, 2u, 64u, 4096u, 32u);
	assert(tab != 0u);
	assert(host_gfxcache_budget(tab) >= GFXC_MIN_CACHE_BUDGET);
	assert(host_gfxcache_entry_bytes(tab) > 4096u);

	/* Grow dynamically past 2048 entries with zero evictions. */
	for (i = 0u; i < 2500u; i++) {
		uint64_t res = host_gfxcache_alloc(tab, GFXC_NONE);
		uint32_t s = (uint32_t)alloc_slot(res);
		uint64_t k0 = UINT64_C(0x100000) + i;
		uint64_t k1 = UINT64_C(0x200000) + (i * 7u);
		uint64_t val = UINT64_C(0xA0000000) + i;
		assert(s != GFXC_NONE);
		assert(alloc_evicted(res) == 0u);
		host_gfxcache_set64(tab, s, 0u, k0);
		host_gfxcache_set64(tab, s, 1u, k1);
		host_gfxcache_set64(tab, s, 2u, val);
		host_gfxcache_set32(tab, s, 0u, i ^ 0x5Au);
		host_gfxcache_ht_insert(tab, 0u, s, k0);
		host_gfxcache_ht_insert(tab, 1u, s, k1);
	}
	assert(host_gfxcache_count(tab) == 2500u);
	assert(host_gfxcache_live(tab) == 2500u);
	assert(host_gfxcache_cap(tab) >= 2500u);

	/* All 2500 entries survive multiple doublings & rehashes in both HTs. */
	for (i = 0u; i < 2500u; i++) {
		uint64_t k0 = UINT64_C(0x100000) + i;
		uint64_t k1 = UINT64_C(0x200000) + (i * 7u);
		uint32_t s0 = host_gfxcache_find1(tab, 0u, k0, 0u, k0);
		uint32_t s1 = host_gfxcache_find2(tab, 1u, k1, 0u, k0, 1u, k1);
		uint32_t s2 = host_gfxcache_find3(tab, 0u, k0, 0u, k0, 1u, k1, 2u, UINT64_C(0xA0000000) + i);
		assert(s0 == i);
		assert(s1 == i);
		assert(s2 == i);
		assert(host_gfxcache_get64(tab, s0, 2u) == UINT64_C(0xA0000000) + i);
		assert(host_gfxcache_get32(tab, s0, 0u) == (i ^ 0x5Au));
	}

	/* Free every even slot -> backward-shift delete keeps every odd slot reachable. */
	for (i = 0u; i < 2500u; i += 2u)
		host_gfxcache_free(tab, i);
	assert(host_gfxcache_live(tab) == 1250u);
	for (i = 0u; i < 2500u; i++) {
		uint64_t k0 = UINT64_C(0x100000) + i;
		uint32_t s0 = host_gfxcache_find1(tab, 0u, k0, 0u, k0);
		if ((i & 1u) == 0u)
			assert(s0 == GFXC_NONE);
		else
			assert(s0 == i);
	}

	/* Next 1250 allocations reuse freed slots with zero growth and zero evictions. */
	{
		uint32_t cap_before = host_gfxcache_cap(tab);
		for (i = 0u; i < 1250u; i++) {
			uint64_t res = host_gfxcache_alloc(tab, GFXC_NONE);
			uint32_t s = (uint32_t)alloc_slot(res);
			assert(s < 2500u && (s & 1u) == 0u);
			assert(alloc_evicted(res) == 0u);
		}
		assert(host_gfxcache_count(tab) == 2500u);
		assert(host_gfxcache_live(tab) == 2500u);
		assert(host_gfxcache_cap(tab) == cap_before);
	}

	/* Reset must zero u64s and u32s so subsequent bump allocations never observe stale values. */
	host_gfxcache_reset(tab);
	assert(host_gfxcache_count(tab) == 0u && host_gfxcache_live(tab) == 0u);
	{
		uint64_t r = host_gfxcache_alloc(tab, GFXC_NONE);
		uint32_t s = (uint32_t)alloc_slot(r);
		assert(s == 0u && alloc_evicted(r) == 0u);
		assert(host_gfxcache_get64(tab, s, 0u) == 0u);
		assert(host_gfxcache_get64(tab, s, 1u) == 0u);
		assert(host_gfxcache_get64(tab, s, 2u) == 0u);
		assert(host_gfxcache_get32(tab, s, 0u) == 0u);
	}

	/* ht_insert on a freed (dead) slot must be ignored. */
	host_gfxcache_free(tab, 0u);
	host_gfxcache_ht_insert(tab, 0u, 0u, UINT64_C(0x1234));
	assert(host_gfxcache_find1(tab, 0u, UINT64_C(0x1234), 0u, 0u) == GFXC_NONE);

	host_gfxcache_close(tab);
}

static void test_frame_age_lru_and_current_frame_protection(void)
{
	uint32_t tab = host_gfxcache_open(2u, 0u, 1u, 16u, 1024u, 32u);
	uint64_t eb = host_gfxcache_entry_bytes(tab);
	uint32_t i;
	assert(tab != 0u);

	/* Cap budget to exactly 8 entries. */
	host_gfxcache_set_budget(tab, 8u * eb);

	/* Frame 1: insert keys 1..8 (slots 0..7, last_frame = 1). */
	for (i = 0u; i < 8u; i++) {
		uint64_t res = host_gfxcache_alloc(tab, GFXC_NONE);
		uint32_t s = (uint32_t)alloc_slot(res);
		assert(s == i && alloc_evicted(res) == 0u);
		host_gfxcache_set64(tab, s, 0u, (uint64_t)(i + 1u));
		host_gfxcache_set64(tab, s, 1u, UINT64_C(0x1000) + i);
		host_gfxcache_ht_insert(tab, 0u, s, (uint64_t)(i + 1u));
	}

	/* Frame 2: touch keys 5..8 (slots 4..7 -> last_frame = 2; slots 0..3 stay at 1). */
	assert(host_gfxcache_advance_frame(tab) == 2u);
	for (i = 4u; i < 8u; i++)
		assert(host_gfxcache_find1(tab, 0u, (uint64_t)(i + 1u), 0u, (uint64_t)(i + 1u)) == i);

	/* Frame 3: touch keys 7..8 (slots 6..7 -> last_frame = 3; 4..5 at 2; 0..3 at 1). */
	assert(host_gfxcache_advance_frame(tab) == 3u);
	for (i = 6u; i < 8u; i++)
		assert(host_gfxcache_find1(tab, 0u, (uint64_t)(i + 1u), 0u, (uint64_t)(i + 1u)) == i);

	/* Insert 4 new keys in Frame 3: must evict oldest-frame slots 0..3 (last_frame == 1). */
	for (i = 0u; i < 4u; i++) {
		uint64_t res = host_gfxcache_alloc(tab, GFXC_NONE);
		uint32_t s = (uint32_t)alloc_slot(res);
		assert(alloc_evicted(res) == 1u);
		assert(s == i);
		assert(host_gfxcache_get64(tab, s, 1u) == UINT64_C(0x1000) + i);
		host_gfxcache_set64(tab, s, 0u, UINT64_C(100) + i);
		host_gfxcache_set64(tab, s, 1u, UINT64_C(0x2000) + i);
		host_gfxcache_ht_insert(tab, 0u, s, UINT64_C(100) + i);
	}

	/* Insert 2 more keys in Frame 3: must evict next-oldest slots 4..5 (last_frame == 2). */
	for (i = 4u; i < 6u; i++) {
		uint64_t res = host_gfxcache_alloc(tab, GFXC_NONE);
		uint32_t s = (uint32_t)alloc_slot(res);
		assert(alloc_evicted(res) == 1u);
		assert(s == i);
		host_gfxcache_set64(tab, s, 0u, UINT64_C(100) + i);
		host_gfxcache_set64(tab, s, 1u, UINT64_C(0x2000) + i);
		host_gfxcache_ht_insert(tab, 0u, s, UINT64_C(100) + i);
	}

	/* Now ALL 8 live slots have last_frame == 3 (cur_frame).
	 * Inserting 4 more keys in Frame 3 must NEVER evict any current-frame entry -> grows to 12! */
	for (i = 0u; i < 4u; i++) {
		uint64_t res = host_gfxcache_alloc(tab, GFXC_NONE);
		uint32_t s = (uint32_t)alloc_slot(res);
		assert(alloc_evicted(res) == 0u);
		assert(s == 8u + i);
		host_gfxcache_set64(tab, s, 0u, UINT64_C(200) + i);
		host_gfxcache_set64(tab, s, 1u, UINT64_C(0x3000) + i);
		host_gfxcache_ht_insert(tab, 0u, s, UINT64_C(200) + i);
	}
	assert(host_gfxcache_live(tab) == 12u);
	assert(host_gfxcache_find1(tab, 0u, 7u, 0u, 7u) == 6u);
	assert(host_gfxcache_find1(tab, 0u, 8u, 0u, 8u) == 7u);
	for (i = 0u; i < 6u; i++)
		assert(host_gfxcache_find1(tab, 0u, UINT64_C(100) + i, 0u, UINT64_C(100) + i) == i);
	for (i = 0u; i < 4u; i++)
		assert(host_gfxcache_find1(tab, 0u, UINT64_C(200) + i, 0u, UINT64_C(200) + i) == 8u + i);

	/* skip_slot guard: Frame 4, touch all except slots 0 and 1; alloc with skip_slot=0 must pick slot 1. */
	assert(host_gfxcache_advance_frame(tab) == 4u);
	for (i = 2u; i < 12u; i++)
		host_gfxcache_touch(tab, i);
	{
		uint64_t res = host_gfxcache_alloc(tab, 0u);
		assert(alloc_evicted(res) == 1u);
		assert((uint32_t)alloc_slot(res) == 1u);
	}

	/* Lowered budget after free: free slot 11 (live=11 > budget=8), Frame 5 -> alloc must evict oldest
	 * frame-3/4 entry instead of growing live back to 12 via free-list reuse. */
	host_gfxcache_free(tab, 11u);
	assert(host_gfxcache_live(tab) == 11u);
	assert(host_gfxcache_advance_frame(tab) == 5u);
	{
		uint64_t res = host_gfxcache_alloc(tab, GFXC_NONE);
		assert(alloc_evicted(res) == 1u);
		assert((uint32_t)alloc_slot(res) == 0u);
		assert(host_gfxcache_live(tab) == 11u);
	}

	host_gfxcache_close(tab);

	/* Overflow-safe est_obj_bytes saturation: huge est_obj_bytes must saturate and never bypass budget. */
	{
		uint32_t big = host_gfxcache_open(1u, 0u, 1u, 16u, UINT64_MAX - 8u, 32u);
		uint64_t r0, r1;
		assert(big != 0u);
		assert(host_gfxcache_entry_bytes(big) == UINT64_MAX);
		host_gfxcache_set_budget(big, UINT64_C(1024));
		r0 = host_gfxcache_alloc(big, GFXC_NONE);
		assert(alloc_evicted(r0) == 0u && (uint32_t)alloc_slot(r0) == 0u);
		assert(host_gfxcache_advance_frame(big) == 2u);
		r1 = host_gfxcache_alloc(big, GFXC_NONE);
		assert(alloc_evicted(r1) == 1u && (uint32_t)alloc_slot(r1) == 0u);
		host_gfxcache_close(big);
	}
}

static void test_retire_queues(void)
{
	uint32_t q0 = host_gfxcache_open(1u, 0u, 0u, 64u, 0u, 128u);
	uint32_t q1 = host_gfxcache_open(1u, 0u, 0u, 64u, 0u, 128u);
	uint32_t i;
	assert(q0 != 0u && q1 != 0u);

	/* Push 5000 retired handles with zero overflow. */
	for (i = 0u; i < 5000u; i++) {
		uint32_t n = host_gfxcache_qpush(q0, UINT64_C(0x500000) + i);
		assert(n == i + 1u);
	}
	assert(host_gfxcache_count(q0) == 5000u);
	assert(host_gfxcache_count(q1) == 0u);

	/* O(1) swap moves all 5000 handles to q1 and leaves q0 empty. */
	host_gfxcache_qswap(q1, q0);
	assert(host_gfxcache_count(q0) == 0u);
	assert(host_gfxcache_count(q1) == 5000u);
	for (i = 0u; i < 5000u; i++)
		assert(host_gfxcache_get64(q1, i, 0u) == UINT64_C(0x500000) + i);

	host_gfxcache_reset(q1);
	assert(host_gfxcache_count(q1) == 0u);

	host_gfxcache_close(q0);
	host_gfxcache_close(q1);
}

int main(void)
{
	test_host_ram_and_growth();
	test_frame_age_lru_and_current_frame_protection();
	test_retire_queues();
	printf("gfx_cache ok\n");
	return 0;
}
