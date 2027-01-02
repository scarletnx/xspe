/* wmem_soft.h - pages of 4 KiB that a resolute places itself: the pool they come from, and the table that says which page
 * of it each 4 KiB of the guest's wide space is (unix.h, wmem_at: kit_wmem_soft, by address bits 24 up, then 12 to 23).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Two systems use it. A host whose pages are larger than 4 KiB maps the space whole, and the table has the pages that are
 * an alias or have one (../unix/unix.c). A console gives no range of addresses as large as the space, so there the table
 * has every page that was touched (CTIL_WMEM_DEMAND, ../console/conwide.h).
 *
 * Included once, by the resolute's own file, with:
 *
 *   uint64_t wmem_size                        the space's bytes, 0: not reserved
 *   void *soft_mem(bytes, what, who)          BYTES of zeros at the start of a page, or the run ends and names WHAT
 *   uint8_t *soft_below(ea)                   what the page at EA shows when the table has none for it; NULL: zeros
 *   SOFT_LOCK(), SOFT_UNLOCK()                one thread at a time in the pool and the table
 *
 * An access takes no lock: it reads the table's words with acquire loads, which pair with the release stores here.
 */
#ifndef XSPE_RESOLUTE_COMMON_WMEM_SOFT_H
#define XSPE_RESOLUTE_COMMON_WMEM_SOFT_H

#include <stddef.h>
#include <stdint.h>
#include <string.h>

#define SOFT_SLAB_PAGES 63u /* with what is kept of each, 256 KiB: whole pages on every host */

/* 64-byte-aligned 4 KiB page followed by slab free-list / refcount metadata */
struct soft_page {
	uint8_t data[4096];
	union {
		struct {
			struct soft_page *next_free;
			uint32_t refs;
		} m;
		uint8_t pad[64];
	} u;
};

struct soft_slab {
	struct soft_page pages[SOFT_SLAB_PAGES];
	struct soft_slab *next;
};

struct soft_pool {
	struct soft_slab *slabs;
	struct soft_page *free_list;
	unsigned shared;   /* pages seen at two places or more: the aliases live now (a state refuses the wide space's) */
};

static struct soft_pool wmem_pool;

static inline int soft_page_is_zero(const uint8_t *p)
{
	const uint64_t *w = (const uint64_t *)(const void *)p;
	size_t k;
	for (k = 0; k < 4096 / sizeof(uint64_t); k++)
		if (w[k] != 0)
			return 0;
	return 1;
}

/* a page with the bytes at SRC, or zeros when it is NULL */
static inline uint8_t *soft_page_alloc(struct soft_pool *pool, const uint8_t *src, const char *who)
{
	struct soft_page *sp;
	int reused = 0;
	if (pool->free_list) {
		sp = pool->free_list;
		pool->free_list = sp->u.m.next_free;
		reused = 1;
	} else {
		struct soft_slab *slab = soft_mem(sizeof(struct soft_slab), "4 KiB pages of guest memory", who);
		unsigned k;
		slab->next = pool->slabs;
		pool->slabs = slab;
		for (k = SOFT_SLAB_PAGES - 1; k >= 1; k--) {
			slab->pages[k].u.m.next_free = pool->free_list;
			pool->free_list = &slab->pages[k];
		}
		sp = &slab->pages[0];
	}
	if (src && !soft_page_is_zero(src))
		memcpy(sp->data, src, 4096);
	else if (reused)
		memset(sp->data, 0, 4096);
	sp->u.m.refs = 1;
	sp->u.m.next_free = NULL;
	return sp->data;
}

/* PG seen at one place more */
static inline void soft_page_ref(struct soft_pool *pool, uint8_t *pg)
{
	if (++((struct soft_page *)(void *)pg)->u.m.refs == 2)
		pool->shared++;
}

static inline void soft_page_release(struct soft_pool *pool, uint8_t *pg)
{
	struct soft_page *sp = (struct soft_page *)(void *)pg;
	if (--sp->u.m.refs == 0) {
		sp->u.m.next_free = pool->free_list;
		pool->free_list = sp;
	} else if (sp->u.m.refs == 1) {
		pool->shared--;
	}
}

/* ---- the wide space's table: each of these under SOFT_LOCK ---- */

static inline uint8_t ***wmem_soft_ensure_l1(const char *who)
{
	uint8_t ***l1 = CTIL_N(wmem_soft);
	if (!l1) {
		size_t n1 = (size_t)((wmem_size + ((1ull << 24) - 1)) >> 24);
		l1 = soft_mem(n1 * sizeof(uint8_t **), "the directory of the wide space's pages", who);
		CTIL_N(wmem_soft_n) = n1;
		__atomic_store_n(&CTIL_N(wmem_soft), l1, __ATOMIC_RELEASE);
	}
	return l1;
}

static inline uint8_t **wmem_soft_slot_create(uint8_t ***l1, uint64_t pn, const char *who)
{
	size_t i1 = (size_t)(pn >> 12);
	uint8_t **l2 = l1[i1];
	if (!l2) {
		l2 = soft_mem(4096u * sizeof(uint8_t *), "a table of the wide space's pages", who);
		__atomic_store_n(&l1[i1], l2, __ATOMIC_RELEASE);
	}
	return &l2[pn & 4095u];
}

static inline uint8_t **wmem_soft_slot_find(uint8_t ***l1, uint64_t pn)
{
	size_t i1 = (size_t)(pn >> 12);
	uint8_t **l2;
	if (!l1 || i1 >= CTIL_N(wmem_soft_n))
		return NULL;
	l2 = l1[i1];
	return l2 ? &l2[pn & 4095u] : NULL;
}

/* the page that SLOT, page PN's, has: made now when it has none */
static inline uint8_t *wmem_soft_slot_fill(uint8_t **slot, uint64_t pn, const char *who)
{
	uint8_t *pg = *slot;
	if (!pg) {
		pg = soft_page_alloc(&wmem_pool, soft_below(pn << 12), who);
		__atomic_store_n(slot, pg, __ATOMIC_RELEASE);
	}
	return pg;
}

/* SLOT, or NULL, has no page any more */
static inline void wmem_soft_slot_empty(uint8_t **slot)
{
	uint8_t *pg = slot ? *slot : NULL;
	if (pg) {
		__atomic_store_n(slot, NULL, __ATOMIC_RELEASE);
		soft_page_release(&wmem_pool, pg);
	}
}

static inline void wmem_soft_alias(uint64_t to, uint64_t from, uint64_t size, const char *who)
{
	uint8_t ***l1;
	uint64_t npages = size >> 12, k;
	uint64_t tp0 = to >> 12, fp0 = from >> 12;
	SOFT_LOCK();
	l1 = wmem_soft_ensure_l1(who);
	for (k = 0; k < npages; k++) {
		uint64_t tp = tp0 + k, fp = fp0 + k;
		uint8_t **tslot, *pg, *old_pg;
		if (tp == fp)
			continue;
		pg = wmem_soft_slot_fill(wmem_soft_slot_create(l1, fp, who), fp, who);
		tslot = wmem_soft_slot_create(l1, tp, who);
		old_pg = *tslot;
		if (old_pg == pg)
			continue;
		soft_page_ref(&wmem_pool, pg);
		__atomic_store_n(tslot, pg, __ATOMIC_RELEASE);
		if (old_pg)
			soft_page_release(&wmem_pool, old_pg);
	}
	SOFT_UNLOCK();
}

/* the SIZE bytes at TO, whole pages, are zeros, and no alias */
static inline void wmem_soft_unalias(uint64_t to, uint64_t size)
{
	uint8_t ***l1;
	uint64_t npages = size >> 12, k;
	uint64_t tp0 = to >> 12;
	SOFT_LOCK();
	l1 = CTIL_N(wmem_soft);
	for (k = 0; k < npages; k++) {
		uint64_t tp = tp0 + k;
		uint8_t *below = soft_below(tp << 12);
		if (below && !soft_page_is_zero(below))
			memset(below, 0, 4096);
		wmem_soft_slot_empty(wmem_soft_slot_find(l1, tp));
	}
	SOFT_UNLOCK();
}

/* The SIZE bytes at TO, on any byte, are zeros in the pages that the table has, where they are read and not under it. A
 * whole page is what lies under the table again, which the caller has made zeros; an alias that shows it keeps its bytes */
static inline void wmem_soft_zero(uint64_t to, uint64_t size)
{
	uint64_t ea = to, end = to + size;
	uint8_t ***l1;
	SOFT_LOCK();
	l1 = CTIL_N(wmem_soft);
	while (l1 && ea < end) {
		size_t i1 = (size_t)(ea >> 24);
		uint64_t room = 4096u - (ea & 4095u), n = end - ea < room ? end - ea : room;
		uint8_t **slot, *pg;
		if (i1 >= CTIL_N(wmem_soft_n))
			break;
		if (!l1[i1]) { /* 16 MiB with no page */
			ea = (uint64_t)(i1 + 1) << 24;
			continue;
		}
		slot = &l1[i1][(ea >> 12) & 4095u];
		pg = *slot;
		if (n == 4096u)
			wmem_soft_slot_empty(slot);
		else if (pg)
			memset(pg + (ea & 4095u), 0, (size_t)n);
		ea += n;
	}
	SOFT_UNLOCK();
}

#endif
