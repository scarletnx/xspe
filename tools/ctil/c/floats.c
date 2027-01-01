/* floats.c - the IEEE primitives on the host's floats (src/core/float.lisp, docs/float.md)
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "passes.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>


/* NAME is the keyword's whole name, its colon too */
int kw_is(L x, nview name) { return SYMBOLP(x) && NV_EQ(SYM_NV(x), name); }

/* 32 for :F32, 64 for :F64, else 0 */
static int ieee_width(L x) { return kw_is(x, NV(k_F32)) ? 32 : kw_is(x, NV(k_F64)) ? 64 : 0; }

/* FADD, FSUB, FMUL, FFMA, FDIV and FSQRT on f32 and f64, and FCVT from f64 to
 * f32 (a single-precision result of a double computation), in another mode than :RNE and :RNA
 * (a constant :RTZ, :RUP or :RDN, or a mode read from the state), and their
 * FFLAGS in those modes and :RNE, lower to ctilrt.h's fdir helpers: the result
 * and the flags from the host's round to nearest even result and the sign of
 * its exact error, where the helper can be sure of them, and the reference
 * where it cannot. The form is rewritten once into
 *   (let ((#:a a) ... [(#:rm rm)]) (%IEEE-DIR op w out rm #:a ... reference))
 * so that each operand is evaluated once and the reference, the primitive's
 * own expansion, runs on the same values. */

L s_ieee_dir = ABSENT; /* %IEEE-DIR, uninterned: only passfloat.lisp's ieee-dir-form makes it */

static const struct {
	const char *cname;
	int nargs;
} ieee_dir_ops[] = {{"add", 2}, {"sub", 2}, {"mul", 2}, {"fma", 3}, {"div", 2}, {"sqrt", 1}, {"cvt", 1}};
#define IEEE_DIR_CVT 6 /* FCVT: (fcvt :f32 :f64 rm x), its operand of 64 bits, its result of 32 */

/* (%IEEE-DIR op w out rm args... reference): when out == 0 and rm == 0 (:RNE),
   dispatch straight to the host's RNE primitive (zero ErrFma/Fast2Sum overhead
   and zero fallback on subnormals/small products); otherwise the fdir helper,
   falling back to the reference where it answers 0 */
cv lw_ieee_dir(fctx *c, L form)
{
	L a = CDR(form), x;
	int k = (int)iv_to_i64(INT_IV(car(a))), w = (int)iv_to_i64(INT_IV(car(CDR(a))));
	int out = (int)iv_to_i64(INT_IV(car(CDR(CDR(a))))), n = ieee_dir_ops[k].nargs, i;
	sbuf b = {0, 0, 0}, rne = {0, 0, 0}, ref = {0, 0, 0}, *save = c->out;
	cv rm, v, fb;
	char *res, *bits, *fl, *rms;
	lt *rt;
	x = CDR(CDR(CDR(a)));
	rm = lw(c, CAR(x), 1);
	rms = conv(c, rm, lt_int(0, 64), form);
	sb_printf(&b, PFX "fdir_%s%d(", ieee_dir_ops[k].cname, w);
	if (!out) {
		if (k == IEEE_DIR_CVT)
			sb_printf(&rne, PFX "fcvt32_64(");
		else
			sb_printf(&rne, PFX "f%s%d(", ieee_dir_ops[k].cname, w);
	}
	for (i = 0, x = CDR(x); i < n; i++, x = CDR(x)) {
		char *ae;
		v = lw(c, CAR(x), 1);
		ae = conv(c, v, lt_int(0, k == IEEE_DIR_CVT ? 64 : w), form);
		sb_printf(&b, "%s, ", ae);
		if (!out)
			sb_printf(&rne, "%s%s", i ? ", " : "", ae);
	}
	c->out = &ref;
	c->ind++;
	fb = lw(c, CAR(x), 1);
	c->ind--;
	c->out = save;
	rt = out ? lt_int(0, 5) : lt_int(0, w);
	res = newtmp(c, "r");
	bits = newtmp(c, "b");
	fl = newtmp(c, "f");
	emit(c, "%s %s;", lt_ctype(rt), res);
	emit(c, "uint%d_t %s;", w, bits);
	emit(c, "uint8_t %s;", fl);
	if (!out) {
		emit(c, "if (%s == 0) {", rms);
		emit(c, "\t%s = %s);", res, sb_take(&rne));
		emit(c, "} else if (%s%s, &%s, &%s)) {", sb_take(&b), rms, bits, fl);
	} else {
		emit(c, "if (%s%s, &%s, &%s)) {", sb_take(&b), rms, bits, fl);
	}
	emit(c, "\t%s = %s;", res, out ? fl : bits);
	emit(c, "} else {");
	if (ref.n)
		sb_add(c->out, ref.p);
	emit(c, "\t%s = %s;", res, conv(c, fb, rt, form));
	emit(c, "}");
	free(ref.p);
	return CV(res, rt);
}

cv lw_ieee(fctx *c, L form, int *handled)
{
	static const struct {
		int nm; /* the name in core */
		const char *cname;
		int nargs, rm; /* rm: the primitive has a rounding mode argument */
	} ops[] = {{NM_FADD, "fadd", 2, 1}, {NM_FSUB, "fsub", 2, 1}, {NM_FMUL, "fmul", 2, 1},
		   {NM_FDIV, "fdiv", 2, 1}, {NM_FSQRT, "fsqrt", 1, 1}, {NM_FFMA, "ffma", 3, 1},
		   {NM_FEQ, "feq", 2, 0},   {NM_FLT, "flt", 2, 0},     {NM_FLE, "fle", 2, 0},
		   {NM_FUNORD, "funord", 2, 0}};
	L op = CAR(form), a = CDR(form);
	int i, j, w;
	*handled = 0;
	{
		int flags = core_sym(op, NV(FFLAGS));
		L r = memo_get(form, 3);
		if (r == ABSENT && (flags || core_sym(op, NV(FADD)) || core_sym(op, NV(FSUB)) || core_sym(op, NV(FMUL)) ||
			   core_sym(op, NV(FFMA)) || core_sym(op, NV(FDIV)) || core_sym(op, NV(FSQRT)) ||
			   core_sym(op, NV(FCVT)))) {
			r = pass_ieee_dir(c, form, flags);
			if (r != ABSENT)
				memo_put(form, 3, r);
		}
		if (r != ABSENT) {
			*handled = 1;
			return lw(c, r, 1);
		}
	}
	if (core_sym(op, NV(FCVT))) {
		/* (fcvt to from rm x): single to double is exact in every mode */
		int to = ieee_width(car(a)), from = ieee_width(car(CDR(a)));
		L rm = car(CDR(CDR(a)));
		cv x;
		if (!to || !from || to == from || !(kw_is(rm, NV(k_RNE)) || (to == 64 && is_keyword(rm))) ||
		    list_length(a) != 4)
			return CV(NULL, NULL);
		x = lw(c, car(CDR(CDR(CDR(a)))), 1);
		*handled = 1;
		return CV(fmt(PFX "fcvt%d_%d(%s)", to, from, conv(c, x, lt_int(0, from), form)), lt_int(0, to));
	}
	if (core_sym(op, NV(INT_TO_F))) {
		/* (int-to-f fmt :rne i) of an integer of at most 64 bits */
		cv x;
		w = ieee_width(car(a));
		if (!w || !kw_is(car(CDR(a)), NV(k_RNE)) || list_length(a) != 3)
			return CV(NULL, NULL);
		x = lw(c, car(CDR(CDR(a))), 1);
		need_int(x, form);
		if (is_wide(x))
			ctil_error(form, "INT-TO-F of more than 64 bits is not lowered natively yet");
		*handled = 1;
		return CV(fmt(PFX "f%d_from_%s((%s)(%s))", w, x.t->sgn ? "s64" : "u64", x.t->sgn ? "int64_t" : "uint64_t",
			      x.e),
			  lt_int(0, w));
	}
	for (i = 0; i < (int)(sizeof ops / sizeof ops[0]); i++)
		if (core_sym(op, nm_tab[ops[i].nm]))
			break;
	if (i == (int)(sizeof ops / sizeof ops[0]))
		return CV(NULL, NULL);
	w = ieee_width(car(a));
	if (!w || list_length(a) != 1 + ops[i].rm + ops[i].nargs || (ops[i].rm && !kw_is(car(CDR(a)), NV(k_RNE))))
		return CV(NULL, NULL);
	{
		sbuf b = {0, 0, 0};
		L args = ops[i].rm ? CDR(CDR(a)) : CDR(a);
		cv v[3];
		for (j = 0; j < ops[i].nargs; j++, args = CDR(args))
			v[j] = lw(c, CAR(args), 1);
		sb_printf(&b, PFX "%s%d(", ops[i].cname, w);
		for (j = 0; j < ops[i].nargs; j++)
			sb_printf(&b, "%s%s", j ? ", " : "", conv(c, v[j], lt_int(0, w), form));
		sb_add(&b, ")");
		*handled = 1;
		return CV(sb_take(&b), ops[i].rm ? lt_int(0, w) : lt_int(0, 1));
	}
}
