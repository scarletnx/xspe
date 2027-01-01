/* hostcall.c - the runtime's inline functions as functions, for a kit that is no C
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * A kit in C bitcode (tools/ctil/src/cbcgen.lisp) calls each of its host's functions by an address, so the ones of the
 * headers need one: here they are not static. One file a kit, which the linker strips of what the kit does not call.
 */
#define CTIL_HOST_CALLS_HERE 1
#include "ctilrt.h"
#include <errno.h>
#include CTIL_HOST_CALLS_H   /* the kit's runtimes' headers, one #include a line */

/* a C bitcode call passes no struct by value: a function that takes or returns 128 bits has one NAME_at, with each of them by
 * its address, which need not be a multiple of 16, and the result's last */
#define READ_AT(NAME, EA)                                                                                               \
	void CTIL_N(NAME##_at)(EA ea, void *to)                                                                         \
	{                                                                                                               \
		const CTIL_N(u128) v = CTIL_N(NAME)(ea);                                                                \
		memcpy(to, &v, 16);                                                                                     \
	}
#define WRITE_AT(NAME, EA)                                                                                              \
	void CTIL_N(NAME##_at)(EA ea, const void *at)                                                                   \
	{                                                                                                               \
		CTIL_N(u128) v;                                                                                         \
		memcpy(&v, at, 16);                                                                                     \
		CTIL_N(NAME)(ea, v);                                                                                    \
	}
READ_AT(host_mem_read128, uint32_t)
WRITE_AT(host_mem_write128, uint32_t)
READ_AT(host_wmem_read128, uint64_t)
WRITE_AT(host_wmem_write128, uint64_t)
READ_AT(host_span_read128, uint64_t)
WRITE_AT(host_span_write128, uint64_t)

int *CTIL_N(errno_at)(void) { return &errno; }

/* the quotient and the remainder of 128 bits by halves */
void CTIL_N(div128_at)(uint64_t *to, uint64_t al, uint64_t ah, uint64_t bl, uint64_t bh, int sgn, int kind)
{
	const CTIL_N(u128) r = CTIL_N(div128)(CTIL_N(mk128)(ah, al), CTIL_N(mk128)(bh, bl), sgn, kind, "");
	to[0] = r.lo;
	to[1] = r.hi;
}
