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

L s_ieee_dir = ABSENT; /* %IEEE-DIR, uninterned: only ieee_dir_form makes it */

static const struct {
	int nm; /* the name in core */
	const char *cname;
	int nargs;
} ieee_dir_ops[] = {{NM_FADD, "add", 2}, {NM_FSUB, "sub", 2}, {NM_FMUL, "mul", 2},
		     {NM_FFMA, "fma", 3}, {NM_FDIV, "div", 2}, {NM_FSQRT, "sqrt", 1}, {NM_FCVT, "cvt", 1}};
#define IEEE_DIR_NOPS ((int)(sizeof ieee_dir_ops / sizeof ieee_dir_ops[0]))
#define IEEE_DIR_CVT 6 /* FCVT: (fcvt :f32 :f64 rm x), its operand of 64 bits, its result of 32 */

/* the code of the rounding mode keyword rm, -1 for an expression, -2 for
   another keyword (the reference's expansion names it) */
static int ieee_rm_code(L rm)
{
	static const int names[] = {NM_k_RNE, NM_k_RNA, NM_k_RTZ, NM_k_RUP, NM_k_RDN};
	int i;
	if (!SYMBOLP(rm) || !is_keyword(rm))
		return -1;
	for (i = 0; i < 5; i++)
		if (kw_is(rm, nm_tab[names[i]]))
			return i;
	return -2;
}

/* the rewritten form of (op fmt rm args...) or (fflags op fmt rm args...
   [:tiny when]), FCVT's two formats in the place of fmt, or NULL when the
   fdir helpers do not apply */
static L ieee_dir_form(fctx *c, L form, int flags)
{
	static const char *gnames[] = {"A", "B", "C"};
	L a = flags ? CDR(CDR(form)) : CDR(form), op = flags ? car(CDR(form)) : CAR(form);
	L binds = NIL, gs = NIL, ref, rm, rmarg, dir, r, x, fmts;
	int k, w, n, code, out = 0, len, i;
	for (k = 0; k < IEEE_DIR_NOPS; k++)
		if (core_sym(op, nm_tab[ieee_dir_ops[k].nm]))
			break;
	if (k == IEEE_DIR_NOPS || !(w = ieee_width(car(a))))
		return ABSENT;
	/* the formats, then the mode and the operands */
	fmts = list1(car(a));
	if (k == IEEE_DIR_CVT) {
		if (w != 32 || ieee_width(car(CDR(a))) != 64)
			return ABSENT; /* a double as a single only: the other way is exact */
		fmts = list2(car(a), car(CDR(a)));
		a = CDR(a);
	}
	len = list_length(a);
	n = ieee_dir_ops[k].nargs;
	for (i = 0, x = a; i < n + 2 && CONSP(x); i++)
		x = CDR(x); /* x: the flags' options */
	if (flags && len == n + 4 && kw_is(car(x), NV(k_TINY)))
		out = kw_is(car(CDR(x)), NV(k_BEFORE)) ? 2 : kw_is(car(CDR(x)), NV(k_AFTER)) ? 1 : 0;
	else if (len == n + 2)
		out = flags ? 1 : 0;
	else
		return ABSENT;
	if (flags && !out)
		return ABSENT; /* the reference's expansion reports the option */
	rm = car(CDR(a));
	code = ieee_rm_code(rm);
	if (code == -2 || code == 1 || (code == 0 && !flags))
		return ABSENT;
	if (s_ieee_dir == ABSENT) {
		s_ieee_dir = make_symbol("%IEEE-DIR");
		gc_root(&s_ieee_dir);
	}
	rmarg = rm;
	if (code == -1) {
		rmarg = make_symbol("RM");
		binds = cons(list2(rmarg, rm), binds);
	}
	for (i = 0, x = CDR(CDR(a)); i < n; i++, x = CDR(x)) {
		L g = make_symbol(gnames[i]);
		binds = cons(list2(g, CAR(x)), binds);
		gs = cons(g, gs);
	}
	binds = nreverse(binds);
	gs = nreverse(gs);
	/* the reference on the bound values: the primitive's expansion */
	ref = cons(op, append2(fmts, cons(rmarg, gs)));
	if (flags)
		ref = cons(CAR(form), out == 2 ? append2(ref, list2(intern(":TINY"), intern(":BEFORE"))) : ref);
	ref = mexpand(ref, c->fenv);
	dir = cons(s_ieee_dir, cons(mk_int64(k), cons(mk_int64(w), cons(mk_int64(out),
		    cons(code == -1 ? rmarg : mk_int64(code), append2(gs, list1(ref)))))));
	r = list3(intern("LET"), binds, dir);
	OBJ_FILE(r) = OBJ_FILE(form);
	OBJ_LINE(r) = OBJ_LINE(form);
	return r;
}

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
			r = ieee_dir_form(c, form, flags);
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
