/* refuse.h - included before each file of a test's other build: LV2 refuses each call of number LV2_REFUSED, and does
 * nothing for it.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#if !defined(XSPE_TESTS_LV2_REFUSE_H) && !defined(__ASSEMBLER__) /* (the program has an assembly file too) */
#define XSPE_TESTS_LV2_REFUSE_H

#include "lv2sc.h"

static inline int64_t refuse_sc(uint64_t nr, uint64_t a, uint64_t b, uint64_t c, uint64_t d, uint64_t e, uint64_t f,
				uint64_t g, uint64_t h)
{
	return nr == LV2_REFUSED ? (int32_t)0x80010004 /* ENOMEM */ : lv2_sc(nr, a, b, c, d, e, f, g, h);
}
#define lv2_sc refuse_sc

#endif
