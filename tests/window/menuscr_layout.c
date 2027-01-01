/* menuscr_layout.c - the menu's screen as a protocol (tools/ctil/resolute/window/menuscr.h): its layout is the same for
 * every compiler and word size, and a picture passes whole through the three slots.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * A number here that changes is another version: MENUSCR_VERSION goes up with it.
 */
#include <stddef.h>
#include <stdio.h>
#include <string.h>

#include "menuscr.h"

static int fails;
#define IS(expr, want) do { unsigned long long a_ = (unsigned long long)(expr), b_ = (unsigned long long)(want); \
	if (a_ != b_) { fails++; printf("FAIL %s is %llu, not %llu\n", #expr, a_, b_); } } while (0)

int main(void)
{
	static struct menuscr m;
	uint32_t kit = 0, menu = 2, v;
	/* the five words of every version */
	IS(offsetof(struct menuscr, magic), 0);
	IS(offsetof(struct menuscr, version), 4);
	IS(offsetof(struct menuscr, head_bytes), 8);
	IS(offsetof(struct menuscr, kit_version), 12);
	IS(offsetof(struct menuscr, kit_head_bytes), 16);
	/* version 1 */
	IS(MENUSCR_VERSION, 1);
	IS(sizeof(struct menuscr_pad), 40);
	IS(sizeof(struct menuscr_event), 24);
	IS(sizeof(struct menuscr_picture), 24);
	IS(sizeof(struct menuscr_msg), 8);
	IS(offsetof(struct menuscr, area), 20);
	IS(offsetof(struct menuscr, slot_bytes), 24);
	IS(offsetof(struct menuscr, display), 28);
	IS(offsetof(struct menuscr, refresh_mhz), 32);
	IS(offsetof(struct menuscr, dpi), 36);
	IS(offsetof(struct menuscr, flags), 40);
	IS(offsetof(struct menuscr, event_head), 44);
	IS(offsetof(struct menuscr, shape), 48);
	IS(offsetof(struct menuscr, pad), 56);
	IS(offsetof(struct menuscr, keys), 376);
	IS(offsetof(struct menuscr, event), 888);
	IS(offsetof(struct menuscr, shown), 7032);
	IS(offsetof(struct menuscr, mid), 7036);
	IS(offsetof(struct menuscr, picture), 7040);
	IS(offsetof(struct menuscr_picture, format), 8);
	IS(offsetof(struct menuscr_picture, seq), 12);
	IS(offsetof(struct menuscr_picture, ns), 16);
	IS(offsetof(struct menuscr, sound), 7112);
	IS(sizeof(struct menuscr_sound), 144);
	IS(offsetof(struct menuscr, sound_ring), 7256);
	IS(sizeof(struct menuscr), 138328);
	IS(MENUSCR_FOCUS | MENUSCR_BACKGROUND << 4 | MENUSCR_PAUSE << 8 | MENUSCR_EXIT << 12, 0x8421);
	IS(menuscr_area() % 65536, 0);
	IS(menuscr_area() >= sizeof(struct menuscr), 1);

	/* what fits a slot */
	IS(menuscr_fits(1024, 1024, 4u << 20), 1);
	IS(menuscr_fits(1024, 1025, 4u << 20), 0);
	IS(menuscr_fits(65535, 65535, 0xFFFFFFFFu), 0);
	IS(menuscr_fits(65536, 1, 0xFFFFFFFFu), 0);
	IS(menuscr_fits(0, 1, 4096), 0);

	/* the slots: the kit shows A and then B before the menu looks; the menu gets B, whole, and no slot has two owners */
	m.mid = 1;
	v = menuscr_swap(&m, kit, MENUSCR_FRESH), kit = v & ~(uint32_t)MENUSCR_FRESH;
	IS(v, 1);
	v = menuscr_swap(&m, kit, MENUSCR_FRESH), kit = v & ~(uint32_t)MENUSCR_FRESH;
	IS(v, 0 | MENUSCR_FRESH);
	v = menuscr_swap(&m, menu, 0), menu = v & ~(uint32_t)MENUSCR_FRESH;
	IS(v, 1 | MENUSCR_FRESH);
	IS(m.mid, 2);
	IS(kit + menu + m.mid, 3);
	menuscr_store_ns(&m.pad[0].ns, UINT64_C(0x123456789ABCDEF0));
	IS(menuscr_load_ns(&m.pad[0].ns), UINT64_C(0x123456789ABCDEF0));
	IS(m.pad[0].ns, UINT64_C(0x123456789ABCDEF0));
	printf("menuscr_layout: %s\n", fails ? "FAILED" : "PASS");
	return fails != 0;
}
