/* loops.c - what the rewritten loops call: a gather, a scatter or a copy of bytes as one operation
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * tools/ctil/src/passloop.lisp makes the forms.
 */
#include "passes.h"

#include <string.h>

/* what the rewritings of loops make: %be-gather, %be-scatter, %be-word64, %mem-get, %mem-put */
cv lw_loop_prim(fctx *c, L form, int *handled)
{
	L op = CAR(form), a = CDR(form);
	const char *n = SYM_NAME(op);
	nview nv = SYM_NV(op);
	if (NV_EQ(nv, NV(pct_BE_GATHER))) { /* (%be-gather w v a b n): gather-rewrite's */
		iv wv;
		cv v, arr, b, nb;
		unsigned w;
		if (!const_int(c, car(a), &wv) || !iv_fits_u64(wv) || iv_lo(wv) == 0 || iv_lo(wv) > 128)
			ctil_error(form, "%%BE-GATHER's width is not a constant from 1 to 128");
		w = (unsigned)iv_lo(wv);
		v = need_int(lw(c, car(CDR(a)), 1), form);
		arr = lw(c, car(CDR(CDR(a))), 1);
		b = need_int(lw(c, car(CDR(CDR(CDR(a)))), 1), form);
		nb = need_int(lw(c, car(CDR(CDR(CDR(CDR(a))))), 1), form);
		if (arr.t->k != LT_ARRAY || arr.t->elem->k != LT_INT || arr.t->elem->bits != 8 || arr.t->elem->sgn)
			ctil_error(form, "%%BE-GATHER of %s, not a byte array", lt_str(arr.t));
		{
			char *e = fmt(PFX "be_gather(%s, (const uint8_t *)(%s), %ld, %s, %s, %u, %s)",
				      conv(c, v, lt_int(0, 128), form), arr.e, arr.t->n, to_dom(b, 0, form),
				      to_dom(nb, 0, form), w, where(form));
			return w > 64 ? CV(e, lt_int(0, w)) : CV(fmt(PFX "lo64(%s)", e), lt_int(0, w));
		}
	}
	if (NV_EQ(nv, NV(pct_BE_SCATTER))) { /* (%be-scatter a b n v): scatter-rewrite's */
		cv arr = lw(c, car(a), 1), b, nb, v;
		b = need_int(lw(c, car(CDR(a)), 1), form);
		nb = need_int(lw(c, car(CDR(CDR(a))), 1), form);
		v = need_int(lw(c, car(CDR(CDR(CDR(a)))), 1), form);
		if (arr.t->k != LT_ARRAY || arr.t->elem->k != LT_INT || arr.t->elem->bits != 8 || arr.t->elem->sgn)
			ctil_error(form, "%%BE-SCATTER into %s, not a byte array", lt_str(arr.t));
		emit(c, PFX "be_scatter((uint8_t *)(%s), %s, %s, %s, %s, %s);", arr.e, arr_bound(arr.t), to_dom(b, 0, form),
		     to_dom(nb, 0, form), conv(c, v, lt_int(0, 128), form), where(form));
		return CV("0", lt_k(LT_NIL));
	}
	if (NV_EQ(nv, NV(pct_BE_WORD64))) { /* (%be-word64 a b): widen-rewrite's */
		cv arr = lw(c, car(a), 1), b = need_int(lw(c, car(CDR(a)), 1), form);
		if (arr.t->k != LT_ARRAY || arr.t->elem->k != LT_INT || arr.t->elem->bits != 8 || arr.t->elem->sgn)
			ctil_error(form, "%%BE-WORD64 of %s, not a byte array", lt_str(arr.t));
		return CV(fmt(PFX "be_word64((const uint8_t *)(%s), %s, %s, %s)", arr.e, arr_bound(arr.t),
			      to_dom(b, 0, form), where(form)),
			  lt_int(0, 64));
	}
	if (NV_EQ(nv, NV(pct_MEM_GET)) || NV_EQ(nv, NV(pct_MEM_PUT))) { /* (%mem-get a b e n): copy-rewrite's */
		int get = n[5] == 'G';
		cv arr = lw(c, car(a), 1), b, e, nb;
		b = need_int(lw(c, car(CDR(a)), 1), form);
		e = need_int(lw(c, car(CDR(CDR(a))), 1), form);
		nb = need_int(lw(c, car(CDR(CDR(CDR(a)))), 1), form);
		if (arr.t->k != LT_ARRAY || arr.t->elem->k != LT_INT || arr.t->elem->bits != 8 || arr.t->elem->sgn)
			ctil_error(form, "%s of %s, not a byte array", n, lt_str(arr.t));
		emit(c, PFX "host_mem_%s((uint8_t *)(%s) + (%s), (uint32_t)(%s), (uint32_t)(%s));", get ? "get" : "put",
		     arr.e, to_dom(b, 0, form), to_dom(e, 0, form), to_dom(nb, 0, form));
		return CV("0", lt_k(LT_NIL));
	}
	*handled = 0;
	return CV(NULL, NULL);
}
