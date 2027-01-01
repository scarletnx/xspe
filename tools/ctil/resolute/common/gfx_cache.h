/* gfx_cache.h - unified growable Data-Oriented cache and retire-queue table (pure C99).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Shared across all GPU presenters (pipelines, shader programs, and deferred retired-handle
 * queues). Zero backend-API or guest-ISA dependencies; compiles cleanly under strict C99
 * (-std=c99 -Wall -Wextra -Werror) on POSIX, macOS, Android, Win32, and freestanding hosts.
 *
 * Data-Oriented conventions:
 *   - 0 = invalid/empty (table IDs 1..N; hash-table buckets store slot+1 with 0 = empty;
 *     free-list links store slot+1 with 0 = end).
 *   - uint32_t slot indices; GFXC_NONE (0xFFFFFFFF) marks miss/unallocated sentinel.
 *   - Power-of-2 open-addressed hash tables (load <= 50%) with tombstone-free backward-shift
 *     deletion and automatic rehash on doubling.
 *   - Upper memory ceiling derived from probed physical host RAM (no hardcoded entry caps;
 *     logged one-time fallback only when host RAM cannot be queried).
 *   - Frame-age LRU eviction when the memory ceiling is reached: evicts the live entry with
 *     the oldest last_frame < cur_frame, and NEVER evicts any entry used in cur_frame
 *     (grows gracefully instead to avoid intra-frame thrashing).
 */
#ifndef CTIL_COMMON_GFX_CACHE_H
#define CTIL_COMMON_GFX_CACHE_H

#include <stddef.h>
#include <stdint.h>

#ifndef CTIL_N
#define CTIL_N(x) x
#endif

#define GFXC_NONE      UINT32_C(0xFFFFFFFF)
#define GFXC_MAX_HT    2u
#define GFXC_FALLBACK_RAM_BYTES (UINT64_C(256) << 20)
#define GFXC_MIN_CACHE_BUDGET   (UINT64_C(4) << 20)
#define GFXC_MIN_QUEUE_BUDGET   (UINT64_C(1) << 20)

#if defined(CTIL_DOS_H) || defined(CTIL_LV2_H) || defined(CTIL_HORIZON_H) || defined(CTIL_NO_GFXCACHE)

uint64_t CTIL_N(host_ram_bytes)(void)
{
#if defined(CON_REFUSE)
	CON_REFUSE("host physical RAM query (host_ram_bytes): using 256 MiB fallback");
#elif defined(REFUSE)
	REFUSE("host physical RAM query (host_ram_bytes): using 256 MiB fallback");
#endif
	return GFXC_FALLBACK_RAM_BYTES;
}
uint32_t CTIL_N(host_gfxcache_open)(uint32_t u64s, uint32_t u32s, uint32_t nht, uint32_t icap, uint64_t ebytes, uint32_t rdiv)
{
	(void)u64s; (void)u32s; (void)nht; (void)icap; (void)ebytes; (void)rdiv;
#if defined(CON_REFUSE)
	CON_REFUSE("growable graphics cache tables (host_gfxcache_open): unsupported on this target");
#elif defined(REFUSE)
	REFUSE("growable graphics cache tables (host_gfxcache_open): unsupported on this target");
#endif
	return 0u;
}
void CTIL_N(host_gfxcache_close)(uint32_t tab) { (void)tab; }
void CTIL_N(host_gfxcache_reset)(uint32_t tab) { (void)tab; }
void CTIL_N(host_gfxcache_set_budget)(uint32_t tab, uint64_t budget) { (void)tab; (void)budget; }
uint64_t CTIL_N(host_gfxcache_budget)(uint32_t tab) { (void)tab; return 0u; }
uint64_t CTIL_N(host_gfxcache_entry_bytes)(uint32_t tab) { (void)tab; return 0u; }
uint64_t CTIL_N(host_gfxcache_advance_frame)(uint32_t tab) { (void)tab; return 1u; }
uint64_t CTIL_N(host_gfxcache_frame)(uint32_t tab) { (void)tab; return 1u; }
uint32_t CTIL_N(host_gfxcache_count)(uint32_t tab) { (void)tab; return 0u; }
uint32_t CTIL_N(host_gfxcache_live)(uint32_t tab) { (void)tab; return 0u; }
uint32_t CTIL_N(host_gfxcache_cap)(uint32_t tab) { (void)tab; return 0u; }
uint32_t CTIL_N(host_gfxcache_alive)(uint32_t tab, uint32_t slot) { (void)tab; (void)slot; return 0u; }
uint64_t CTIL_N(host_gfxcache_last_frame)(uint32_t tab, uint32_t slot) { (void)tab; (void)slot; return 0u; }
void CTIL_N(host_gfxcache_touch)(uint32_t tab, uint32_t slot) { (void)tab; (void)slot; }
uint64_t CTIL_N(host_gfxcache_alloc)(uint32_t tab, uint32_t skip) { (void)tab; (void)skip; return GFXC_NONE; }
void CTIL_N(host_gfxcache_free)(uint32_t tab, uint32_t slot) { (void)tab; (void)slot; }
uint64_t CTIL_N(host_gfxcache_get64)(uint32_t tab, uint32_t slot, uint32_t col) { (void)tab; (void)slot; (void)col; return 0u; }
void CTIL_N(host_gfxcache_set64)(uint32_t tab, uint32_t slot, uint32_t col, uint64_t val) { (void)tab; (void)slot; (void)col; (void)val; }
uint32_t CTIL_N(host_gfxcache_get32)(uint32_t tab, uint32_t slot, uint32_t col) { (void)tab; (void)slot; (void)col; return 0u; }
void CTIL_N(host_gfxcache_set32)(uint32_t tab, uint32_t slot, uint32_t col, uint32_t val) { (void)tab; (void)slot; (void)col; (void)val; }
void CTIL_N(host_gfxcache_ht_insert)(uint32_t tab, uint32_t h, uint32_t slot, uint64_t hash) { (void)tab; (void)h; (void)slot; (void)hash; }
void CTIL_N(host_gfxcache_ht_remove)(uint32_t tab, uint32_t h, uint32_t slot) { (void)tab; (void)h; (void)slot; }
uint32_t CTIL_N(host_gfxcache_find1)(uint32_t tab, uint32_t h, uint64_t hash, uint32_t c0, uint64_t v0)
{
	(void)tab; (void)h; (void)hash; (void)c0; (void)v0;
	return GFXC_NONE;
}
uint32_t CTIL_N(host_gfxcache_find2)(uint32_t tab, uint32_t h, uint64_t hash, uint32_t c0, uint64_t v0, uint32_t c1, uint64_t v1)
{
	(void)tab; (void)h; (void)hash; (void)c0; (void)v0; (void)c1; (void)v1;
	return GFXC_NONE;
}
uint32_t CTIL_N(host_gfxcache_find3)(uint32_t tab, uint32_t h, uint64_t hash, uint32_t c0, uint64_t v0, uint32_t c1, uint64_t v1, uint32_t c2, uint64_t v2)
{
	(void)tab; (void)h; (void)hash; (void)c0; (void)v0; (void)c1; (void)v1; (void)c2; (void)v2;
	return GFXC_NONE;
}
uint32_t CTIL_N(host_gfxcache_qpush)(uint32_t tab, uint64_t val) { (void)tab; (void)val; return 0u; }
void CTIL_N(host_gfxcache_qswap)(uint32_t a, uint32_t b) { (void)a; (void)b; }

#else /* Hosted Win32 / POSIX / macOS / Android */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#if defined(_WIN32)
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#else
#include <unistd.h>
#if defined(__APPLE__)
#include <sys/types.h>
#include <sys/sysctl.h>
#endif
#endif

struct gfxc_tab {
	uint8_t in_use;
	uint32_t u64_stride;
	uint32_t u32_stride;
	uint32_t n_ht;
	uint32_t init_cap;
	uint32_t cap;
	uint32_t count;
	uint32_t live;
	uint32_t free_head; /* 1-based free-list head, 0 = empty */
	uint64_t est_obj_bytes;
	uint64_t default_budget_bytes;
	uint64_t budget_bytes;
	uint64_t cur_frame;
	uint64_t *u64s;
	uint32_t *u32s;
	uint64_t *last_frame;
	uint8_t *alive;
	uint32_t *free_next; /* 1-based next free slot, 0 = none */
	uint32_t *ht[GFXC_MAX_HT]; /* [2 * cap] stores slot + 1, 0 = empty */
	uint64_t *ht_hash[GFXC_MAX_HT];
	uint8_t *ht_in[GFXC_MAX_HT];
};

static struct gfxc_tab *gfxc_pool = NULL;
static uint32_t gfxc_pool_cap = 0u;
static uint64_t gfxc_cached_ram_bytes = 0u;
static uint8_t gfxc_ram_fallback_logged = 0u;

uint64_t CTIL_N(host_ram_bytes)(void)
{
	uint64_t ram = 0u;
	if (gfxc_cached_ram_bytes != 0u)
		return gfxc_cached_ram_bytes;
#if defined(_WIN32)
#if !defined(CTIL_WIN32_9X) && (!defined(_WIN32_WINNT) || _WIN32_WINNT >= 0x0500)
	{
		MEMORYSTATUSEX ms;
		memset(&ms, 0, sizeof ms);
		ms.dwLength = (DWORD)sizeof ms;
		if (GlobalMemoryStatusEx(&ms) && ms.ullTotalPhys > 0u)
			ram = (uint64_t)ms.ullTotalPhys;
	}
#else
	{
		MEMORYSTATUS ms;
		memset(&ms, 0, sizeof ms);
		ms.dwLength = (DWORD)sizeof ms;
		GlobalMemoryStatus(&ms);
		if (ms.dwTotalPhys > 0u)
			ram = (uint64_t)ms.dwTotalPhys;
	}
#endif
#elif defined(__APPLE__)
	{
		uint64_t mem = 0u;
		size_t len = sizeof mem;
		if (sysctlbyname("hw.memsize", &mem, &len, NULL, 0) == 0 && mem > 0u)
			ram = mem;
	}
#endif
#if !defined(_WIN32) && defined(_SC_PHYS_PAGES) && defined(_SC_PAGESIZE)
	if (ram == 0u) {
		long pages = sysconf(_SC_PHYS_PAGES);
		long ps = sysconf(_SC_PAGESIZE);
		if (pages > 0 && ps > 0)
			ram = (uint64_t)pages * (uint64_t)ps;
	}
#endif
	if (ram == 0u) {
		ram = GFXC_FALLBACK_RAM_BYTES;
		if (!gfxc_ram_fallback_logged) {
			gfxc_ram_fallback_logged = 1u;
			fprintf(stderr, "gfxcache: host RAM unavailable, using fallback estimate %llu MiB\n",
				(unsigned long long)(ram >> 20));
		}
	}
	gfxc_cached_ram_bytes = ram;
	return ram;
}

static inline struct gfxc_tab *gfxc_get_tab(uint32_t id)
{
	if (id == 0u || id > gfxc_pool_cap)
		return NULL;
	if (!gfxc_pool[id - 1u].in_use)
		return NULL;
	return &gfxc_pool[id - 1u];
}

static inline uint32_t gfxc_bucket(uint64_t hash, uint32_t ht_mask)
{
	uint64_t h = hash;
	h ^= h >> 33;
	h *= UINT64_C(0xFF51AFD7ED558CCD);
	return (uint32_t)(h >> 32) & ht_mask;
}

static inline uint64_t gfxc_entry_bytes_of(const struct gfxc_tab *t)
{
	uint64_t row = (uint64_t)t->u64_stride * sizeof(uint64_t)
		+ (uint64_t)t->u32_stride * sizeof(uint32_t)
		+ sizeof(uint64_t) + sizeof(uint8_t) + sizeof(uint32_t)
		+ (uint64_t)t->n_ht * (sizeof(uint64_t) + sizeof(uint8_t) + 2u * sizeof(uint32_t));
	uint64_t total = (t->est_obj_bytes > UINT64_MAX - row) ? UINT64_MAX : (row + t->est_obj_bytes);
	return total > 0u ? total : 1u;
}

static inline uint32_t gfxc_pow2_at_least(uint32_t n)
{
	uint32_t p = 16u;
	while (p < n && p < (UINT32_C(1) << 29))
		p <<= 1;
	return p;
}

static void gfxc_ht_insert_raw(uint32_t *ht, uint32_t ht_cap, uint32_t slot, uint64_t hash)
{
	uint32_t mask = ht_cap - 1u;
	uint32_t b = gfxc_bucket(hash, mask);
	uint32_t target = slot + 1u;
	uint32_t step;
	for (step = 0u; step < ht_cap; step++) {
		uint32_t cur = ht[b];
		if (cur == 0u || cur == target) {
			ht[b] = target;
			return;
		}
		b = (b + 1u) & mask;
	}
}

static void gfxc_ht_remove_slot(struct gfxc_tab *t, uint32_t h, uint32_t slot)
{
	uint32_t ht_cap, mask, b, hole, target, step;
	uint32_t *ht;
	if (h >= t->n_ht || slot >= t->cap || !t->ht_in[h] || !t->ht_in[h][slot])
		return;
	ht = t->ht[h];
	ht_cap = t->cap * 2u;
	mask = ht_cap - 1u;
	b = gfxc_bucket(t->ht_hash[h][slot], mask);
	hole = ht_cap;
	target = slot + 1u;
	for (step = 0u; step < ht_cap; step++) {
		uint32_t cur = ht[b];
		if (cur == 0u)
			break;
		if (cur == target) {
			hole = b;
			break;
		}
		b = (b + 1u) & mask;
	}
	t->ht_in[h][slot] = 0u;
	if (hole < ht_cap) {
		uint32_t cur_b = (hole + 1u) & mask;
		ht[hole] = 0u;
		for (step = 0u; step < ht_cap; step++) {
			uint32_t ent = ht[cur_b];
			uint32_t e, home, dcur, dhole;
			if (ent == 0u)
				break;
			e = ent - 1u;
			home = gfxc_bucket(t->ht_hash[h][e], mask);
			dcur = (cur_b - home) & mask;
			dhole = (hole - home) & mask;
			if (dhole < dcur) {
				ht[hole] = ent;
				ht[cur_b] = 0u;
				hole = cur_b;
			}
			cur_b = (cur_b + 1u) & mask;
		}
	}
}

static inline int gfx_bytes(size_t n, size_t size, size_t *out)
{
	if (size != 0u && n > SIZE_MAX / size)
		return 0;
	if (out)
		*out = n * size;
	return 1;
}

static int gfxc_grow(struct gfxc_tab *t, uint32_t min_cap)
{
	uint32_t ncap = t->cap ? (t->cap * 2u) : t->init_cap;
	uint64_t *nu64s = NULL;
	uint32_t *nu32s = NULL;
	uint64_t *nlf = NULL;
	uint8_t *nalive = NULL;
	uint32_t *nfnext = NULL;
	uint32_t *nht[GFXC_MAX_HT] = { NULL, NULL };
	uint64_t *nht_hash[GFXC_MAX_HT] = { NULL, NULL };
	uint8_t *nht_in[GFXC_MAX_HT] = { NULL, NULL };
	uint32_t h, s;

	if (ncap < 16u)
		ncap = 16u;
	while (ncap < min_cap) {
		if (ncap >= (UINT32_C(1) << 29))
			return -1;
		ncap *= 2u;
	}
	if (ncap > (UINT32_C(1) << 29))
		return -1;
	if (!gfx_bytes((size_t)ncap, sizeof(uint64_t), NULL))
		return -1;
	if (!gfx_bytes((size_t)ncap, 2u * sizeof(uint32_t), NULL))
		return -1;
	if (t->u64_stride > 0u) {
		size_t row_bytes = 0u;
		if (!gfx_bytes((size_t)t->u64_stride, sizeof(uint64_t), &row_bytes)
		    || !gfx_bytes((size_t)ncap, row_bytes, NULL))
			return -1;
	}
	if (t->u32_stride > 0u) {
		size_t row_bytes = 0u;
		if (!gfx_bytes((size_t)t->u32_stride, sizeof(uint32_t), &row_bytes)
		    || !gfx_bytes((size_t)ncap, row_bytes, NULL))
			return -1;
	}

	if (t->u64_stride > 0u) {
		nu64s = (uint64_t *)calloc((size_t)ncap * t->u64_stride, sizeof(uint64_t));
		if (!nu64s)
			goto oom;
	}
	if (t->u32_stride > 0u) {
		nu32s = (uint32_t *)calloc((size_t)ncap * t->u32_stride, sizeof(uint32_t));
		if (!nu32s)
			goto oom;
	}
	nlf = (uint64_t *)calloc((size_t)ncap, sizeof(uint64_t));
	nalive = (uint8_t *)calloc((size_t)ncap, sizeof(uint8_t));
	nfnext = (uint32_t *)calloc((size_t)ncap, sizeof(uint32_t));
	if (!nlf || !nalive || !nfnext)
		goto oom;

	for (h = 0u; h < t->n_ht; h++) {
		nht[h] = (uint32_t *)calloc((size_t)ncap * 2u, sizeof(uint32_t));
		nht_hash[h] = (uint64_t *)calloc((size_t)ncap, sizeof(uint64_t));
		nht_in[h] = (uint8_t *)calloc((size_t)ncap, sizeof(uint8_t));
		if (!nht[h] || !nht_hash[h] || !nht_in[h])
			goto oom;
	}

	if (t->count > 0u) {
		if (t->u64_stride > 0u && t->u64s)
			memcpy(nu64s, t->u64s, (size_t)t->count * t->u64_stride * sizeof(uint64_t));
		if (t->u32_stride > 0u && t->u32s)
			memcpy(nu32s, t->u32s, (size_t)t->count * t->u32_stride * sizeof(uint32_t));
		if (t->last_frame)
			memcpy(nlf, t->last_frame, (size_t)t->count * sizeof(uint64_t));
		if (t->alive)
			memcpy(nalive, t->alive, (size_t)t->count * sizeof(uint8_t));
		if (t->free_next)
			memcpy(nfnext, t->free_next, (size_t)t->count * sizeof(uint32_t));
		for (h = 0u; h < t->n_ht; h++) {
			memcpy(nht_hash[h], t->ht_hash[h], (size_t)t->count * sizeof(uint64_t));
			memcpy(nht_in[h], t->ht_in[h], (size_t)t->count * sizeof(uint8_t));
			for (s = 0u; s < t->count; s++) {
				if (nalive[s] && nht_in[h][s])
					gfxc_ht_insert_raw(nht[h], ncap * 2u, s, nht_hash[h][s]);
			}
		}
	}

	free(t->u64s);
	free(t->u32s);
	free(t->last_frame);
	free(t->alive);
	free(t->free_next);
	for (h = 0u; h < t->n_ht; h++) {
		free(t->ht[h]);
		free(t->ht_hash[h]);
		free(t->ht_in[h]);
		t->ht[h] = nht[h];
		t->ht_hash[h] = nht_hash[h];
		t->ht_in[h] = nht_in[h];
	}
	t->u64s = nu64s;
	t->u32s = nu32s;
	t->last_frame = nlf;
	t->alive = nalive;
	t->free_next = nfnext;
	t->cap = ncap;
	return 0;

oom:
	free(nu64s);
	free(nu32s);
	free(nlf);
	free(nalive);
	free(nfnext);
	for (h = 0u; h < GFXC_MAX_HT; h++) {
		free(nht[h]);
		free(nht_hash[h]);
		free(nht_in[h]);
	}
	return -1;
}

uint32_t CTIL_N(host_gfxcache_open)(uint32_t u64_stride, uint32_t u32_stride, uint32_t n_ht,
				    uint32_t init_cap, uint64_t est_obj_bytes, uint32_t ram_div)
{
	uint32_t i, id = 0u;
	uint64_t ram, budget, min_b;
	struct gfxc_tab *t;

	if (n_ht > GFXC_MAX_HT)
		return 0u;
	for (i = 0u; i < gfxc_pool_cap; i++) {
		if (!gfxc_pool[i].in_use) {
			id = i + 1u;
			break;
		}
	}
	if (id == 0u) {
		uint32_t ncap;
		struct gfxc_tab *np;
		if (gfxc_pool_cap >= (UINT32_C(1) << 29))
			return 0u;
		ncap = gfxc_pool_cap ? (gfxc_pool_cap * 2u) : 32u;
		if (!gfx_bytes((size_t)ncap, sizeof *np, NULL))
			return 0u;
		np = (struct gfxc_tab *)calloc((size_t)ncap, sizeof *np);
		if (!np)
			return 0u;
		if (gfxc_pool && gfxc_pool_cap > 0u)
			memcpy(np, gfxc_pool, (size_t)gfxc_pool_cap * sizeof *np);
		free(gfxc_pool);
		gfxc_pool = np;
		id = gfxc_pool_cap + 1u;
		gfxc_pool_cap = ncap;
	}

	ram = CTIL_N(host_ram_bytes)();
	min_b = (n_ht == 0u) ? GFXC_MIN_QUEUE_BUDGET : GFXC_MIN_CACHE_BUDGET;
	budget = (ram_div > 0u) ? (ram / (uint64_t)ram_div) : (ram / 128u);
	if (budget < min_b)
		budget = min_b;

	t = &gfxc_pool[id - 1u];
	memset(t, 0, sizeof *t);
	t->in_use = 1u;
	t->u64_stride = u64_stride;
	t->u32_stride = u32_stride;
	t->n_ht = n_ht;
	t->init_cap = gfxc_pow2_at_least(init_cap ? init_cap : 64u);
	t->est_obj_bytes = est_obj_bytes;
	t->default_budget_bytes = budget;
	t->budget_bytes = budget;
	t->cur_frame = 1u;
	return id;
}

void CTIL_N(host_gfxcache_close)(uint32_t tab)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	uint32_t h;
	if (!t)
		return;
	free(t->u64s);
	free(t->u32s);
	free(t->last_frame);
	free(t->alive);
	free(t->free_next);
	for (h = 0u; h < GFXC_MAX_HT; h++) {
		free(t->ht[h]);
		free(t->ht_hash[h]);
		free(t->ht_in[h]);
	}
	memset(t, 0, sizeof *t);
}

void CTIL_N(host_gfxcache_reset)(uint32_t tab)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	uint32_t h;
	if (!t)
		return;
	if (t->cap > 0u) {
		if (t->count > 0u) {
			if (t->u64_stride > 0u && t->u64s)
				memset(t->u64s, 0, (size_t)t->count * t->u64_stride * sizeof(uint64_t));
			if (t->u32_stride > 0u && t->u32s)
				memset(t->u32s, 0, (size_t)t->count * t->u32_stride * sizeof(uint32_t));
			if (t->alive)
				memset(t->alive, 0, (size_t)t->count * sizeof(uint8_t));
			if (t->last_frame)
				memset(t->last_frame, 0, (size_t)t->count * sizeof(uint64_t));
			if (t->free_next)
				memset(t->free_next, 0, (size_t)t->count * sizeof(uint32_t));
		}
		for (h = 0u; h < t->n_ht; h++) {
			if (t->ht[h])
				memset(t->ht[h], 0, (size_t)t->cap * 2u * sizeof(uint32_t));
			if (t->ht_in[h] && t->count > 0u)
				memset(t->ht_in[h], 0, (size_t)t->count * sizeof(uint8_t));
		}
	}
	t->count = 0u;
	t->live = 0u;
	t->free_head = 0u;
	t->cur_frame = 1u;
}

void CTIL_N(host_gfxcache_set_budget)(uint32_t tab, uint64_t budget_bytes)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	if (!t)
		return;
	t->budget_bytes = (budget_bytes == 0u) ? t->default_budget_bytes : budget_bytes;
}

uint64_t CTIL_N(host_gfxcache_budget)(uint32_t tab)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	return t ? t->budget_bytes : 0u;
}

uint64_t CTIL_N(host_gfxcache_entry_bytes)(uint32_t tab)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	return t ? gfxc_entry_bytes_of(t) : 0u;
}

uint64_t CTIL_N(host_gfxcache_advance_frame)(uint32_t tab)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	if (!t)
		return 1u;
	t->cur_frame++;
	if (t->cur_frame == 0u)
		t->cur_frame = 1u;
	return t->cur_frame;
}

uint64_t CTIL_N(host_gfxcache_frame)(uint32_t tab)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	return t ? t->cur_frame : 1u;
}

uint32_t CTIL_N(host_gfxcache_count)(uint32_t tab)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	return t ? t->count : 0u;
}

uint32_t CTIL_N(host_gfxcache_live)(uint32_t tab)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	return t ? t->live : 0u;
}

uint32_t CTIL_N(host_gfxcache_cap)(uint32_t tab)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	return t ? t->cap : 0u;
}

uint32_t CTIL_N(host_gfxcache_alive)(uint32_t tab, uint32_t slot)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	if (!t || slot >= t->count || !t->alive)
		return 0u;
	return t->alive[slot] ? 1u : 0u;
}

uint64_t CTIL_N(host_gfxcache_last_frame)(uint32_t tab, uint32_t slot)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	if (!t || slot >= t->count || !t->last_frame)
		return 0u;
	return t->last_frame[slot];
}

void CTIL_N(host_gfxcache_touch)(uint32_t tab, uint32_t slot)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	if (!t || slot >= t->count || !t->alive || !t->alive[slot])
		return;
	t->last_frame[slot] = t->cur_frame;
}

uint64_t CTIL_N(host_gfxcache_alloc)(uint32_t tab, uint32_t skip_slot)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	uint64_t ebytes;
	int under_budget;
	uint32_t s, i, h, victim;
	uint64_t best_frame;

	if (!t)
		return GFXC_NONE;

	ebytes = gfxc_entry_bytes_of(t);
	under_budget = (ebytes <= t->budget_bytes / ((uint64_t)t->live + 1u));

	/* 1. Under memory ceiling: reuse a freed slot first, or bump-allocate (growing as needed). */
	if (under_budget) {
		if (t->free_head != 0u) {
			s = t->free_head - 1u;
			t->free_head = t->free_next[s];
			t->free_next[s] = 0u;
			if (t->u64_stride > 0u)
				memset(t->u64s + (size_t)s * t->u64_stride, 0, (size_t)t->u64_stride * sizeof(uint64_t));
			if (t->u32_stride > 0u)
				memset(t->u32s + (size_t)s * t->u32_stride, 0, (size_t)t->u32_stride * sizeof(uint32_t));
			t->alive[s] = 1u;
			t->live++;
			t->last_frame[s] = t->cur_frame;
			return (uint64_t)s;
		}
		if (t->count < t->cap || gfxc_grow(t, t->count + 1u) == 0) {
			s = t->count++;
			t->alive[s] = 1u;
			t->live++;
			t->last_frame[s] = t->cur_frame;
			return (uint64_t)s;
		}
	}

	/* 2. Memory ceiling hit: frame-age LRU eviction of oldest entry strictly older than cur_frame. */
	victim = GFXC_NONE;
	best_frame = UINT64_MAX;
	for (i = 0u; i < t->count; i++) {
		if (!t->alive[i] || i == skip_slot)
			continue;
		if (t->last_frame[i] >= t->cur_frame)
			continue; /* NEVER evict an entry used in the current frame */
		if (t->last_frame[i] < best_frame) {
			best_frame = t->last_frame[i];
			victim = i;
		}
	}
	if (victim != GFXC_NONE) {
		for (h = 0u; h < t->n_ht; h++)
			gfxc_ht_remove_slot(t, h, victim);
		t->last_frame[victim] = t->cur_frame;
		return (uint64_t)victim | (UINT64_C(1) << 32);
	}

	/* 3. Every live entry was used in the current frame: reuse freed slot or grow gracefully instead of thrashing. */
	if (t->free_head != 0u) {
		s = t->free_head - 1u;
		t->free_head = t->free_next[s];
		t->free_next[s] = 0u;
		if (t->u64_stride > 0u)
			memset(t->u64s + (size_t)s * t->u64_stride, 0, (size_t)t->u64_stride * sizeof(uint64_t));
		if (t->u32_stride > 0u)
			memset(t->u32s + (size_t)s * t->u32_stride, 0, (size_t)t->u32_stride * sizeof(uint32_t));
		t->alive[s] = 1u;
		t->live++;
		t->last_frame[s] = t->cur_frame;
		return (uint64_t)s;
	}
	if (t->count >= t->cap && gfxc_grow(t, t->count + 1u) != 0)
		return GFXC_NONE;
	s = t->count++;
	t->alive[s] = 1u;
	t->live++;
	t->last_frame[s] = t->cur_frame;
	return (uint64_t)s;
}

void CTIL_N(host_gfxcache_free)(uint32_t tab, uint32_t slot)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	uint32_t h;
	if (!t || slot >= t->count || !t->alive || !t->alive[slot])
		return;
	for (h = 0u; h < t->n_ht; h++)
		gfxc_ht_remove_slot(t, h, slot);
	if (t->u64_stride > 0u)
		memset(t->u64s + (size_t)slot * t->u64_stride, 0, (size_t)t->u64_stride * sizeof(uint64_t));
	if (t->u32_stride > 0u)
		memset(t->u32s + (size_t)slot * t->u32_stride, 0, (size_t)t->u32_stride * sizeof(uint32_t));
	t->alive[slot] = 0u;
	t->last_frame[slot] = 0u;
	if (t->live > 0u)
		t->live--;
	t->free_next[slot] = t->free_head;
	t->free_head = slot + 1u;
}

uint64_t CTIL_N(host_gfxcache_get64)(uint32_t tab, uint32_t slot, uint32_t col)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	if (!t || slot >= t->count || col >= t->u64_stride || !t->u64s)
		return 0u;
	return t->u64s[(size_t)slot * t->u64_stride + col];
}

void CTIL_N(host_gfxcache_set64)(uint32_t tab, uint32_t slot, uint32_t col, uint64_t val)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	if (!t || slot >= t->count || col >= t->u64_stride || !t->u64s)
		return;
	t->u64s[(size_t)slot * t->u64_stride + col] = val;
}

uint32_t CTIL_N(host_gfxcache_get32)(uint32_t tab, uint32_t slot, uint32_t col)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	if (!t || slot >= t->count || col >= t->u32_stride || !t->u32s)
		return 0u;
	return t->u32s[(size_t)slot * t->u32_stride + col];
}

void CTIL_N(host_gfxcache_set32)(uint32_t tab, uint32_t slot, uint32_t col, uint32_t val)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	if (!t || slot >= t->count || col >= t->u32_stride || !t->u32s)
		return;
	t->u32s[(size_t)slot * t->u32_stride + col] = val;
}

void CTIL_N(host_gfxcache_ht_insert)(uint32_t tab, uint32_t h, uint32_t slot, uint64_t hash)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	if (!t || h >= t->n_ht || slot >= t->count || !t->alive || !t->alive[slot] || !t->ht[h])
		return;
	if (t->ht_in[h][slot])
		gfxc_ht_remove_slot(t, h, slot);
	t->ht_hash[h][slot] = hash;
	t->ht_in[h][slot] = 1u;
	gfxc_ht_insert_raw(t->ht[h], t->cap * 2u, slot, hash);
}

void CTIL_N(host_gfxcache_ht_remove)(uint32_t tab, uint32_t h, uint32_t slot)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	if (!t)
		return;
	gfxc_ht_remove_slot(t, h, slot);
}

uint32_t CTIL_N(host_gfxcache_find1)(uint32_t tab, uint32_t h, uint64_t hash, uint32_t c0, uint64_t v0)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	uint32_t ht_cap, mask, b, step;
	const uint32_t *ht;
	if (!t || h >= t->n_ht || t->cap == 0u || t->live == 0u || c0 >= t->u64_stride)
		return GFXC_NONE;
	ht = t->ht[h];
	ht_cap = t->cap * 2u;
	mask = ht_cap - 1u;
	b = gfxc_bucket(hash, mask);
	for (step = 0u; step < ht_cap; step++) {
		uint32_t ent = ht[b];
		uint32_t s;
		if (ent == 0u)
			return GFXC_NONE;
		s = ent - 1u;
		if (t->alive[s] && t->u64s[(size_t)s * t->u64_stride + c0] == v0) {
			t->last_frame[s] = t->cur_frame;
			return s;
		}
		b = (b + 1u) & mask;
	}
	return GFXC_NONE;
}

uint32_t CTIL_N(host_gfxcache_find2)(uint32_t tab, uint32_t h, uint64_t hash,
				     uint32_t c0, uint64_t v0, uint32_t c1, uint64_t v1)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	uint32_t ht_cap, mask, b, step;
	const uint32_t *ht;
	if (!t || h >= t->n_ht || t->cap == 0u || t->live == 0u || c0 >= t->u64_stride || c1 >= t->u64_stride)
		return GFXC_NONE;
	ht = t->ht[h];
	ht_cap = t->cap * 2u;
	mask = ht_cap - 1u;
	b = gfxc_bucket(hash, mask);
	for (step = 0u; step < ht_cap; step++) {
		uint32_t ent = ht[b];
		uint32_t s;
		size_t base;
		if (ent == 0u)
			return GFXC_NONE;
		s = ent - 1u;
		base = (size_t)s * t->u64_stride;
		if (t->alive[s] && t->u64s[base + c0] == v0 && t->u64s[base + c1] == v1) {
			t->last_frame[s] = t->cur_frame;
			return s;
		}
		b = (b + 1u) & mask;
	}
	return GFXC_NONE;
}

uint32_t CTIL_N(host_gfxcache_find3)(uint32_t tab, uint32_t h, uint64_t hash,
				     uint32_t c0, uint64_t v0, uint32_t c1, uint64_t v1,
				     uint32_t c2, uint64_t v2)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	uint32_t ht_cap, mask, b, step;
	const uint32_t *ht;
	if (!t || h >= t->n_ht || t->cap == 0u || t->live == 0u
	    || c0 >= t->u64_stride || c1 >= t->u64_stride || c2 >= t->u64_stride)
		return GFXC_NONE;
	ht = t->ht[h];
	ht_cap = t->cap * 2u;
	mask = ht_cap - 1u;
	b = gfxc_bucket(hash, mask);
	for (step = 0u; step < ht_cap; step++) {
		uint32_t ent = ht[b];
		uint32_t s;
		size_t base;
		if (ent == 0u)
			return GFXC_NONE;
		s = ent - 1u;
		base = (size_t)s * t->u64_stride;
		if (t->alive[s] && t->u64s[base + c0] == v0
		    && t->u64s[base + c1] == v1 && t->u64s[base + c2] == v2) {
			t->last_frame[s] = t->cur_frame;
			return s;
		}
		b = (b + 1u) & mask;
	}
	return GFXC_NONE;
}

uint32_t CTIL_N(host_gfxcache_qpush)(uint32_t tab, uint64_t val)
{
	struct gfxc_tab *t = gfxc_get_tab(tab);
	uint32_t s;
	if (!t || t->u64_stride == 0u)
		return 0u;
	if (t->count >= t->cap && gfxc_grow(t, t->count + 1u) != 0)
		return 0u;
	s = t->count++;
	t->u64s[(size_t)s * t->u64_stride] = val;
	t->alive[s] = 1u;
	t->live = t->count;
	return t->count;
}

void CTIL_N(host_gfxcache_qswap)(uint32_t tab_a, uint32_t tab_b)
{
	struct gfxc_tab *a = gfxc_get_tab(tab_a);
	struct gfxc_tab *b = gfxc_get_tab(tab_b);
	uint64_t *tu64;
	uint32_t *tu32;
	uint64_t *tlf;
	uint8_t *tal;
	uint32_t *tfn;
	uint32_t tmp;
	if (!a || !b || a == b || a->n_ht != 0u || b->n_ht != 0u
	    || a->u64_stride != b->u64_stride || a->u32_stride != b->u32_stride)
		return;
	tu64 = a->u64s; a->u64s = b->u64s; b->u64s = tu64;
	tu32 = a->u32s; a->u32s = b->u32s; b->u32s = tu32;
	tlf = a->last_frame; a->last_frame = b->last_frame; b->last_frame = tlf;
	tal = a->alive; a->alive = b->alive; b->alive = tal;
	tfn = a->free_next; a->free_next = b->free_next; b->free_next = tfn;
	tmp = a->cap; a->cap = b->cap; b->cap = tmp;
	tmp = a->count; a->count = b->count; b->count = tmp;
	tmp = a->live; a->live = b->live; b->live = tmp;
	tmp = a->free_head; a->free_head = b->free_head; b->free_head = tmp;
}

#endif /* hosted vs freestanding */

#endif /* CTIL_COMMON_GFX_CACHE_H */
