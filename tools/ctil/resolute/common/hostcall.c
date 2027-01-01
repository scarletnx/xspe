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

/* ctilrt.h's of such numbers: NAME_at of rtcalls.def */
#define T_V(T) T
#define T_W(T) const void *
#define D_V(T, a)
#define D_W(T, a) CTIL_N(T) v##a; memcpy(&v##a, a, sizeof v##a);
#define A_V(a) a
#define A_W(a) v##a
#define H_V(R, NAME, ...) R CTIL_N(NAME##_at)(__VA_ARGS__)
#define H_W(R, NAME, ...) void CTIL_N(NAME##_at)(__VA_ARGS__, void *to)
#define B_V(R, CALL) return CALL;
#define B_W(R, CALL) CTIL_N(R) r = CALL; memcpy(to, &r, sizeof r);
#define RV(R, NAME, PARAMETERS)
#define RW1(K, R, NAME, KA, TA) H_##K(R, NAME, T_##KA(TA) a) { D_##KA(TA, a) B_##K(R, CTIL_N(NAME)(A_##KA(a))) }
#define RW2(K, R, NAME, KA, TA, KB, TB)                                                                                 \
	H_##K(R, NAME, T_##KA(TA) a, T_##KB(TB) b)                                                                      \
	{                                                                                                               \
		D_##KA(TA, a) D_##KB(TB, b) B_##K(R, CTIL_N(NAME)(A_##KA(a), A_##KB(b)))                                \
	}
#define RW3(K, R, NAME, KA, TA, KB, TB, KC, TC)                                                                         \
	H_##K(R, NAME, T_##KA(TA) a, T_##KB(TB) b, T_##KC(TC) c)                                                        \
	{                                                                                                               \
		D_##KA(TA, a) D_##KB(TB, b) D_##KC(TC, c) B_##K(R, CTIL_N(NAME)(A_##KA(a), A_##KB(b), A_##KC(c)))       \
	}
/* of more parameters, the first two and a sixth one's fifth can be such a number */
#define RW4(K, R, NAME, KA, TA, KB, TB, KC, TC, KD, TD)                                                                 \
	H_##K(R, NAME, T_##KA(TA) a, T_##KB(TB) b, TC c, TD d)                                                          \
	{                                                                                                               \
		D_##KA(TA, a) D_##KB(TB, b) B_##K(R, CTIL_N(NAME)(A_##KA(a), A_##KB(b), c, d))                          \
	}
#define RW5(K, R, NAME, KA, TA, KB, TB, KC, TC, KD, TD, KE, TE)                                                         \
	H_##K(R, NAME, T_##KA(TA) a, T_##KB(TB) b, TC c, TD d, TE e)                                                    \
	{                                                                                                               \
		D_##KA(TA, a) D_##KB(TB, b) B_##K(R, CTIL_N(NAME)(A_##KA(a), A_##KB(b), c, d, e))                       \
	}
#define RW6(K, R, NAME, KA, TA, KB, TB, KC, TC, KD, TD, KE, TE, KF, TF)                                                 \
	H_##K(R, NAME, TA a, TB b, TC c, TD d, T_##KE(TE) e, TF f)                                                      \
	{                                                                                                               \
		D_##KE(TE, e) B_##K(R, CTIL_N(NAME)(a, b, c, d, A_##KE(e), f))                                          \
	}
#define RW7(K, R, NAME, KA, TA, KB, TB, KC, TC, KD, TD, KE, TE, KF, TF, KG, TG)                                         \
	H_##K(R, NAME, T_##KA(TA) a, TB b, TC c, TD d, TE e, TF f, TG g)                                                \
	{                                                                                                               \
		D_##KA(TA, a) B_##K(R, CTIL_N(NAME)(A_##KA(a), b, c, d, e, f, g))                                       \
	}
#define RW8(K, R, NAME, KA, TA, KB, TB, KC, TC, KD, TD, KE, TE, KF, TF, KG, TG, KH, TH)                                 \
	H_##K(R, NAME, TA a, TB b, TC c, TD d, TE e, TF f, TG g, TH h)                                                  \
	{                                                                                                               \
		B_##K(R, CTIL_N(NAME)(a, b, c, d, e, f, g, h))                                                          \
	}
#include "rtcalls.def"

/* what the system that this file is for and its build say of themselves */
const char *CTIL_N(about)(int what)
{
	static const char *const say[] = {CTIL_LISP_IMPL_TYPE,   CTIL_LISP_IMPL_VERSION, CTIL_SOFTWARE_TYPE,
					  CTIL_SOFTWARE_VERSION, CTIL_MACHINE_TYPE,      CTIL_MACHINE_VERSION};
	return say[what];
}

int *CTIL_N(errno_at)(void) { return &errno; }

/* the quotient and the remainder of 128 bits by halves */
void CTIL_N(div128_at)(uint64_t *to, uint64_t al, uint64_t ah, uint64_t bl, uint64_t bh, int sgn, int kind)
{
	const CTIL_N(u128) r = CTIL_N(div128)(CTIL_N(mk128)(ah, al), CTIL_N(mk128)(bh, bl), sgn, kind, "");
	to[0] = r.lo;
	to[1] = r.hi;
}
