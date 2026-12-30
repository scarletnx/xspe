/* seqviews.c - sequence views: map, reduce and the like as fused loops, and their deforestation
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "passes.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>


/* ---- sequence view fusion / deforestation and build-time folded CL predicates (#5940) --------
 *
 * Standard Common Lisp sequence pipelines (REVERSE, SUBSEQ, MAP, REMOVE-IF-NOT, REMOVE-IF) are
 * treated as compile-time views rather than allocating intermediate buffers:
 *   - (reverse (reverse L)) -> L
 *   - (reverse (map 'vector f (reverse L))) -> (map 'vector f L) for pure f (including helpers)
 *   - (let* ((r (rev a)) (m (map f r)) (r2 (reverse m))) (map-into dst #'identity r2)) -> one
 *     forward CTIL_LANES loop with zero intermediate arrays and zero reversals
 *   - Fused consumers: MAP-INTO, MAP (nil/'nil), REDUCE, COUNT-IF/NOT, SOME, EVERY, FIND-IF/NOT,
 *     POSITION-IF/NOT, NREVERSE, and CORE:SCAN-INTO.
 * Build-time folded CL predicates: BOUNDP, FBOUNDP, and TYPEP (expanding DEFTYPE + SATISFIES). */

#define MEMO_SEQ_LET 32
#define MEMO_SEQ_OP  33
#define MEMO_SEQ_OR  34
#define MEMO_SEQ_IF  35

int64_t seq_i64_of(L x, L form)
{
	if (IMMP(x))
		return ctil_imm_decode(x);
	if (!INTP(x) || !iv_fits_i64(INT_IV(x)))
		ctil_error(form, "integer expected in type specifier");
	return iv_to_i64(INT_IV(x));
}

enum { SEQ_ST_MAP = 0, SEQ_ST_KEEP = 1, SEQ_ST_DROP = 2 };

enum {
	SEQ_KW_KEY = 1u << 0,
	SEQ_KW_START = 1u << 1,
	SEQ_KW_END = 1u << 2,
	SEQ_KW_FROM_END = 1u << 3,
	SEQ_KW_INITIAL_VALUE = 1u << 4,
	SEQ_KW_INCLUSIVE = 1u << 5
};

int seq_cl_op(L x, nview nv)
{
	return SYMBOLP(x) && SYM_HOME(x) == pkg_cl && NV_EQ(SYM_NV(x), nv);
}

static int seq_is_nil_designator(L x)
{
	if (x == NIL)
		return 1;
	return CONSP(x) && CAR(x) == S_QUOTE && CONSP(CDR(x)) && CDR(CDR(x)) == NIL && CAR(CDR(x)) == NIL;
}

static int seq_const_bool(L expr, const char *kwname, const char *opname, L site)
{
	if (expr == NIL)
		return 0;
	if (expr == T)
		return 1;
	if (CONSP(expr) && CAR(expr) == S_QUOTE && CONSP(CDR(expr)) && CDR(CDR(expr)) == NIL) {
		L q = CAR(CDR(expr));
		if (q == NIL)
			return 0;
		if (q == T)
			return 1;
	}
	ctil_error(site, "%s in %s requires a compile-time constant T or NIL", kwname, opname);
	return 0;
}

static int seq_same_place(L a, L b) { return equal(a, b); }

/* whether A and B are provably distinct static global arrays (ctil refuses global aliasing) */
static int seq_provably_disjoint(fctx *c, L a, L b)
{
	if (!SYMBOLP(a) || !SYMBOLP(b) || a == b)
		return 0;
	if (find_var(c, a) || find_var(c, b))
		return 0;
	return (SYM_FLAGS(a) & SF_BOUND) && (SYM_FLAGS(b) & SF_BOUND);
}

static int seq_decls_have_special(L decls)
{
	L d, s;
	for (d = decls; CONSP(d); d = CDR(d)) {
		if (!CONSP(CAR(d)))
			continue;
		for (s = CDR(CAR(d)); CONSP(s); s = CDR(s))
			if (CONSP(CAR(s)) && SYMBOLP(CAR(CAR(s))) && sym_is(CAR(CAR(s)), NV(SPECIAL)))
				return 1;
	}
	return 0;
}

static void seq_check_kws(L kws, unsigned allowed, const char *opname, L site)
{
	L p;
	for (p = kws; CONSP(p); p = CDR(CDR(p))) {
		L k = CAR(p);
		unsigned bit = 0;
		if (!CONSP(CDR(p)))
			ctil_error(site, "odd number of keyword arguments in %s", opname);
		if (!SYMBOLP(k) || SYM_HOME(k) != pkg_kw)
			ctil_error(site, "keyword expected in %s", opname);
		if (kw_is(k, NV(k_KEY)))
			bit = SEQ_KW_KEY;
		else if (kw_is(k, NV(k_START)))
			bit = SEQ_KW_START;
		else if (kw_is(k, NV(k_END)))
			bit = SEQ_KW_END;
		else if (kw_is(k, NV(k_FROM_END)))
			bit = SEQ_KW_FROM_END;
		else if (kw_is(k, NV(k_INITIAL_VALUE)))
			bit = SEQ_KW_INITIAL_VALUE;
		else if (kw_is(k, NV(k_INCLUSIVE)))
			bit = SEQ_KW_INCLUSIVE;
		if (!(allowed & bit))
			ctil_error(site, "unsupported keyword %s in %s", SYM_NAME(k), opname);
	}
	if (p != NIL)
		ctil_error(site, "malformed keyword list in %s", opname);
}

static L seq_kw_get(L kws, nview kn, int *found)
{
	L p;
	if (found)
		*found = 0;
	for (p = kws; CONSP(p) && CONSP(CDR(p)); p = CDR(CDR(p)))
		if (kw_is(CAR(p), kn)) {
			if (found)
				*found = 1;
			return CAR(CDR(p));
		}
	return ABSENT;
}

static int seq_ll_keyword_p(L s)
{
	return s == S_OPTIONAL || s == S_KEY || s == S_REST || s == S_AUX ||
	       (SYMBOLP(s) && !strcmp(SYM_NAME(s), "&ALLOW-OTHER-KEYS")) ||
	       (SYMBOLP(s) && !strcmp(SYM_NAME(s), "&BODY")) ||
	       (SYMBOLP(s) && !strcmp(SYM_NAME(s), "&WHOLE"));
}

/* extract all variable symbols bound by lambda list LL */
static L seq_ll_vars(L ll)
{
	L out = NIL, p;
	for (p = ll; CONSP(p); p = CDR(p)) {
		L e = CAR(p);
		if (SYMBOLP(e)) {
			if (!seq_ll_keyword_p(e))
				out = cons(e, out);
		} else if (CONSP(e)) {
			L v = CAR(e);
			if (CONSP(v) && CONSP(CDR(v)) && SYMBOLP(CAR(CDR(v))))
				out = cons(CAR(CDR(v)), out);
			else if (SYMBOLP(v))
				out = cons(v, out);
			if (CONSP(CDR(e)) && CONSP(CDR(CDR(e))) && SYMBOLP(CAR(CDR(CDR(e)))))
				out = cons(CAR(CDR(CDR(e))), out);
		}
	}
	return out;
}

static L seq_drop_var(L al, L v)
{
	L f = NIL, p;
	for (p = al; CONSP(p); p = CDR(p))
		if (CAR(CAR(p)) != v)
			f = cons(CAR(p), f);
	return nreverse(f);
}

static L seq_drop_vars(L al, L vars)
{
	L f = NIL, p;
	for (p = al; CONSP(p); p = CDR(p))
		if (!vf_memq(CAR(CAR(p)), vars))
			f = cons(CAR(p), f);
	return nreverse(f);
}

/* complete AST substitution of symbols in AL inside X (caller checks capture avoidance) */
static L seq_subst(L x, L al)
{
	L a;
	if (al == NIL)
		return x;
	if (SYMBOLP(x)) {
		for (a = al; CONSP(a); a = CDR(a))
			if (CAR(CAR(a)) == x)
				return CDR(CAR(a));
		return x;
	}
	if (!CONSP(x))
		return x;
	{
		L op = CAR(x), args = CDR(x);
		if (op == S_QUOTE || (SYMBOLP(op) && (sym_is(op, NV(DECLARE)) || sym_is(op, NV(GO)))))
			return x;
		if (op == S_FUNCTION) {
			if (CONSP(args) && CONSP(CAR(args)) && SYMBOLP(CAR(CAR(args))) &&
			    sym_is(CAR(CAR(args)), NV(LAMBDA)))
				return list2(op, seq_subst(CAR(args), al));
			return x;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(LET)) || sym_is(op, NV(LET_star)))) {
			int is_star = sym_is(op, NV(LET_star));
			L cur = al, nb = NIL, b;
			for (b = car(args); CONSP(b); b = CDR(b)) {
				L e = CAR(b), v = CONSP(e) ? CAR(e) : e;
				if (CONSP(e) && CONSP(CDR(e)))
					nb = cons(list2(v, seq_subst(CAR(CDR(e)), is_star ? cur : al)), nb);
				else
					nb = cons(e, nb);
				if (SYMBOLP(v))
					cur = seq_drop_var(cur, v);
			}
			{
				L decls = NIL, body = parse_body(cdr(args), &decls, NULL), out = NIL, p;
				for (p = body; CONSP(p); p = CDR(p))
					out = cons(seq_subst(CAR(p), cur), out);
				return cons(op, cons(nreverse(nb), append2(decls, nreverse(out))));
			}
		}
		if (SYMBOLP(op) && sym_is(op, NV(LAMBDA))) {
			L ll = car(args), cur = seq_drop_vars(al, seq_ll_vars(ll));
			L decls = NIL, body = parse_body(cdr(args), &decls, NULL), out = NIL, p;
			for (p = body; CONSP(p); p = CDR(p))
				out = cons(seq_subst(CAR(p), cur), out);
			return cons(op, cons(ll, append2(decls, nreverse(out))));
		}
		if (SYMBOLP(op) && (sym_is(op, NV(DOTIMES)) || sym_is(op, NV(DOLIST)))) {
			L sp = car(args), v = car(sp), cnt = seq_subst(car(CDR(sp)), al);
			L cur = SYMBOLP(v) ? seq_drop_var(al, v) : al;
			L res = CONSP(CDR(CDR(sp))) ? list1(seq_subst(car(CDR(CDR(sp))), cur)) : NIL;
			L decls = NIL, body = parse_body(cdr(args), &decls, NULL), out = NIL, p;
			for (p = body; CONSP(p); p = CDR(p))
				out = cons(seq_subst(CAR(p), cur), out);
			return cons(op, cons(cons(v, cons(cnt, res)), append2(decls, nreverse(out))));
		}
		if (SYMBOLP(op) && (sym_is(op, NV(DO)) || sym_is(op, NV(DO_star)))) {
			int is_star = sym_is(op, NV(DO_star));
			L vlist = car(args), endcl = car(cdr(args)), cur = al, b, nb = NIL, nb2 = NIL;
			for (b = vlist; CONSP(b); b = CDR(b)) {
				L e = CAR(b), v = CONSP(e) ? CAR(e) : e;
				if (CONSP(e) && CONSP(CDR(e))) {
					L init = seq_subst(CAR(CDR(e)), is_star ? cur : al);
					nb = cons(cons(v, cons(init, CDR(CDR(e)))), nb);
				} else
					nb = cons(e, nb);
				if (SYMBOLP(v))
					cur = seq_drop_var(cur, v);
			}
			for (b = nreverse(nb); CONSP(b); b = CDR(b)) {
				L e = CAR(b);
				if (CONSP(e) && CONSP(CDR(e)) && CONSP(CDR(CDR(e))))
					nb2 = cons(list3(CAR(e), CAR(CDR(e)), seq_subst(CAR(CDR(CDR(e))), cur)), nb2);
				else
					nb2 = cons(e, nb2);
			}
			{
				L nend = NIL, p, decls = NIL, body = parse_body(cdr(cdr(args)), &decls, NULL), out = NIL;
				for (p = endcl; CONSP(p); p = CDR(p))
					nend = cons(seq_subst(CAR(p), cur), nend);
				for (p = body; CONSP(p); p = CDR(p))
					out = cons(CONSP(CAR(p)) ? seq_subst(CAR(p), cur) : CAR(p), out);
				return cons(op, cons(nreverse(nb2), cons(nreverse(nend), append2(decls, nreverse(out)))));
			}
		}
		if (SYMBOLP(op) && sym_is(op, NV(MULTIPLE_VALUE_BIND))) {
			L vars = car(args), vf = seq_subst(car(cdr(args)), al), cur = seq_drop_vars(al, vars);
			L decls = NIL, body = parse_body(cdr(cdr(args)), &decls, NULL), out = NIL, p;
			for (p = body; CONSP(p); p = CDR(p))
				out = cons(seq_subst(CAR(p), cur), out);
			return cons(op, cons(vars, cons(vf, append2(decls, nreverse(out)))));
		}
		if (SYMBOLP(op) && (sym_is(op, NV(FLET)) || sym_is(op, NV(LABELS)))) {
			L fns = car(args), nfns = NIL, f;
			for (f = fns; CONSP(f); f = CDR(f)) {
				L fd = CAR(f), fn_name = car(fd), ll = car(cdr(fd));
				L fcur = seq_drop_vars(al, seq_ll_vars(ll));
				L fdecls = NIL, fbody = parse_body(cdr(cdr(fd)), &fdecls, NULL), fout = NIL, p;
				for (p = fbody; CONSP(p); p = CDR(p))
					fout = cons(seq_subst(CAR(p), fcur), fout);
				nfns = cons(cons(fn_name, cons(ll, append2(fdecls, nreverse(fout)))), nfns);
			}
			{
				L decls = NIL, body = parse_body(cdr(args), &decls, NULL), out = NIL, p;
				for (p = body; CONSP(p); p = CDR(p))
					out = cons(seq_subst(CAR(p), al), out);
				return cons(op, cons(nreverse(nfns), append2(decls, nreverse(out))));
			}
		}
		if (SYMBOLP(op) && sym_is(op, NV(COND))) {
			L clauses = NIL, cl;
			for (cl = args; CONSP(cl); cl = CDR(cl)) {
				L c2 = NIL, p;
				for (p = CAR(cl); CONSP(p); p = CDR(p))
					c2 = cons(seq_subst(CAR(p), al), c2);
				clauses = cons(nreverse(c2), clauses);
			}
			return cons(op, nreverse(clauses));
		}
		if (SYMBOLP(op) && (sym_is(op, NV(CASE)) || sym_is(op, NV(ECASE)) || sym_is(op, NV(CCASE)))) {
			L kf = seq_subst(car(args), al), clauses = NIL, cl;
			for (cl = cdr(args); CONSP(cl); cl = CDR(cl)) {
				L keys = car(CAR(cl)), c2 = NIL, p;
				for (p = cdr(CAR(cl)); CONSP(p); p = CDR(p))
					c2 = cons(seq_subst(CAR(p), al), c2);
				clauses = cons(cons(keys, nreverse(c2)), clauses);
			}
			return cons(op, cons(kf, nreverse(clauses)));
		}
		if (SYMBOLP(op) && (sym_is(op, NV(BLOCK)) || sym_is(op, NV(RETURN_FROM)) || sym_is(op, NV(THE)))) {
			L tag = car(args), out = NIL, p;
			for (p = cdr(args); CONSP(p); p = CDR(p))
				out = cons(seq_subst(CAR(p), al), out);
			return cons(op, cons(tag, nreverse(out)));
		}
		if (SYMBOLP(op) && sym_is(op, NV(SETQ))) {
			L out = NIL, p;
			for (p = args; CONSP(p) && CONSP(CDR(p)); p = CDR(CDR(p))) {
				out = cons(CAR(p), out);
				out = cons(seq_subst(CAR(CDR(p)), al), out);
			}
			return cons(op, nreverse(out));
		}
		if (SYMBOLP(op) && sym_is(op, NV(TAGBODY))) {
			L out = NIL, p;
			for (p = args; CONSP(p); p = CDR(p))
				out = cons(CONSP(CAR(p)) ? seq_subst(CAR(p), al) : CAR(p), out);
			return cons(op, nreverse(out));
		}
		{
			L nop = CONSP(op) ? seq_subst(op, al) : op;
			L out = NIL, p;
			for (p = args; CONSP(p); p = CDR(p))
				out = cons(seq_subst(CAR(p), al), out);
			return cons(nop, nreverse(out));
		}
	}
}

/* collect all free variable symbols referenced by X (excluding BOUND, keywords, T/NIL) */
static void seq_collect_free_vars(L x, L bound, L *out)
{
	if (SYMBOLP(x)) {
		if (x != NIL && x != T && SYM_HOME(x) != pkg_kw && !vf_memq(x, bound) && !vf_memq(x, *out))
			*out = cons(x, *out);
		return;
	}
	if (!CONSP(x))
		return;
	{
		L op = CAR(x), args = CDR(x);
		if (op == S_QUOTE || (SYMBOLP(op) && (sym_is(op, NV(DECLARE)) || sym_is(op, NV(GO)))))
			return;
		if (op == S_FUNCTION) {
			if (CONSP(args) && CONSP(CAR(args)) && SYMBOLP(CAR(CAR(args))) &&
			    sym_is(CAR(CAR(args)), NV(LAMBDA)))
				seq_collect_free_vars(CAR(args), bound, out);
			return;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(LET)) || sym_is(op, NV(LET_star)))) {
			int is_star = sym_is(op, NV(LET_star));
			L nb = bound, b, p;
			for (b = car(args); CONSP(b); b = CDR(b)) {
				L e = CAR(b), v = CONSP(e) ? CAR(e) : e;
				if (CONSP(e) && CONSP(CDR(e)))
					seq_collect_free_vars(CAR(CDR(e)), is_star ? nb : bound, out);
				if (SYMBOLP(v))
					nb = cons(v, nb);
			}
			for (p = parse_body(cdr(args), NULL, NULL); CONSP(p); p = CDR(p))
				seq_collect_free_vars(CAR(p), nb, out);
			return;
		}
		if (SYMBOLP(op) && sym_is(op, NV(LAMBDA))) {
			L nb = append2(seq_ll_vars(car(args)), bound), p;
			for (p = parse_body(cdr(args), NULL, NULL); CONSP(p); p = CDR(p))
				seq_collect_free_vars(CAR(p), nb, out);
			return;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(DOTIMES)) || sym_is(op, NV(DOLIST)))) {
			L sp = car(args), v = car(sp), nb = SYMBOLP(v) ? cons(v, bound) : bound, p;
			seq_collect_free_vars(car(CDR(sp)), bound, out);
			if (CONSP(CDR(CDR(sp))))
				seq_collect_free_vars(car(CDR(CDR(sp))), nb, out);
			for (p = parse_body(cdr(args), NULL, NULL); CONSP(p); p = CDR(p))
				seq_collect_free_vars(CAR(p), nb, out);
			return;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(DO)) || sym_is(op, NV(DO_star)))) {
			int is_star = sym_is(op, NV(DO_star));
			L vlist = car(args), endcl = car(cdr(args)), nb = bound, b, p;
			for (b = vlist; CONSP(b); b = CDR(b)) {
				L e = CAR(b), v = CONSP(e) ? CAR(e) : e;
				if (CONSP(e) && CONSP(CDR(e)))
					seq_collect_free_vars(CAR(CDR(e)), is_star ? nb : bound, out);
				if (SYMBOLP(v))
					nb = cons(v, nb);
			}
			for (b = vlist; CONSP(b); b = CDR(b))
				if (CONSP(CAR(b)) && CONSP(CDR(CAR(b))) && CONSP(CDR(CDR(CAR(b)))))
					seq_collect_free_vars(CAR(CDR(CDR(CAR(b)))), nb, out);
			for (p = endcl; CONSP(p); p = CDR(p))
				seq_collect_free_vars(CAR(p), nb, out);
			for (p = parse_body(cdr(cdr(args)), NULL, NULL); CONSP(p); p = CDR(p))
				if (CONSP(CAR(p)))
					seq_collect_free_vars(CAR(p), nb, out);
			return;
		}
		if (SYMBOLP(op) && sym_is(op, NV(MULTIPLE_VALUE_BIND))) {
			L nb = append2(car(args), bound), p;
			seq_collect_free_vars(car(cdr(args)), bound, out);
			for (p = parse_body(cdr(cdr(args)), NULL, NULL); CONSP(p); p = CDR(p))
				seq_collect_free_vars(CAR(p), nb, out);
			return;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(FLET)) || sym_is(op, NV(LABELS)))) {
			L f, p;
			for (f = car(args); CONSP(f); f = CDR(f)) {
				L fd = CAR(f), fnb = append2(seq_ll_vars(car(cdr(fd))), bound);
				for (p = parse_body(cdr(cdr(fd)), NULL, NULL); CONSP(p); p = CDR(p))
					seq_collect_free_vars(CAR(p), fnb, out);
			}
			for (p = parse_body(cdr(args), NULL, NULL); CONSP(p); p = CDR(p))
				seq_collect_free_vars(CAR(p), bound, out);
			return;
		}
		if (SYMBOLP(op) && sym_is(op, NV(COND))) {
			L cl, p;
			for (cl = args; CONSP(cl); cl = CDR(cl))
				for (p = CAR(cl); CONSP(p); p = CDR(p))
					seq_collect_free_vars(CAR(p), bound, out);
			return;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(CASE)) || sym_is(op, NV(ECASE)) || sym_is(op, NV(CCASE)))) {
			L cl, p;
			seq_collect_free_vars(car(args), bound, out);
			for (cl = cdr(args); CONSP(cl); cl = CDR(cl))
				for (p = cdr(CAR(cl)); CONSP(p); p = CDR(p))
					seq_collect_free_vars(CAR(p), bound, out);
			return;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(BLOCK)) || sym_is(op, NV(RETURN_FROM)) || sym_is(op, NV(THE)))) {
			L p;
			for (p = cdr(args); CONSP(p); p = CDR(p))
				seq_collect_free_vars(CAR(p), bound, out);
			return;
		}
		if (SYMBOLP(op) && sym_is(op, NV(SETQ))) {
			L p;
			for (p = args; CONSP(p) && CONSP(CDR(p)); p = CDR(CDR(p))) {
				seq_collect_free_vars(CAR(p), bound, out);
				seq_collect_free_vars(CAR(CDR(p)), bound, out);
			}
			return;
		}
		if (SYMBOLP(op) && sym_is(op, NV(TAGBODY))) {
			L p;
			for (p = args; CONSP(p); p = CDR(p))
				if (CONSP(CAR(p)))
					seq_collect_free_vars(CAR(p), bound, out);
			return;
		}
		if (CONSP(op))
			seq_collect_free_vars(op, bound, out);
		for (; CONSP(args); args = CDR(args))
			seq_collect_free_vars(CAR(args), bound, out);
	}
}

/* whether X contains any binding form that binds a symbol in FVS (or LOOP/MACROLET) */
static int seq_binds_any(L x, L fvs)
{
	if (fvs == NIL || !CONSP(x))
		return 0;
	{
		L op = CAR(x), args = CDR(x), p;
		if (op == S_QUOTE || (SYMBOLP(op) && (sym_is(op, NV(DECLARE)) || sym_is(op, NV(GO)))))
			return 0;
		if (op == S_FUNCTION)
			return CONSP(args) && CONSP(CAR(args)) && seq_binds_any(CAR(args), fvs);
		if (SYMBOLP(op) && (sym_is(op, NV(LOOP)) || sym_is(op, NV(MACROLET))))
			return 1;
		if (SYMBOLP(op) && (sym_is(op, NV(LET)) || sym_is(op, NV(LET_star)) || sym_is(op, NV(DO)) ||
				    sym_is(op, NV(DO_star)))) {
			for (p = car(args); CONSP(p); p = CDR(p)) {
				L e = CAR(p), v = CONSP(e) ? CAR(e) : e;
				if (SYMBOLP(v) && vf_memq(v, fvs))
					return 1;
				if (CONSP(e))
					for (L q = CDR(e); CONSP(q); q = CDR(q))
						if (seq_binds_any(CAR(q), fvs))
							return 1;
			}
			for (p = cdr(args); CONSP(p); p = CDR(p))
				if (seq_binds_any(CAR(p), fvs))
					return 1;
			return 0;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(DOTIMES)) || sym_is(op, NV(DOLIST)))) {
			L sp = car(args), v = car(sp);
			if (SYMBOLP(v) && vf_memq(v, fvs))
				return 1;
			for (p = cdr(sp); CONSP(p); p = CDR(p))
				if (seq_binds_any(CAR(p), fvs))
					return 1;
			for (p = cdr(args); CONSP(p); p = CDR(p))
				if (seq_binds_any(CAR(p), fvs))
					return 1;
			return 0;
		}
		if (SYMBOLP(op) && sym_is(op, NV(LAMBDA))) {
			L vs = seq_ll_vars(car(args));
			for (p = vs; CONSP(p); p = CDR(p))
				if (vf_memq(CAR(p), fvs))
					return 1;
			for (p = cdr(args); CONSP(p); p = CDR(p))
				if (seq_binds_any(CAR(p), fvs))
					return 1;
			return 0;
		}
		if (SYMBOLP(op) && sym_is(op, NV(MULTIPLE_VALUE_BIND))) {
			for (p = car(args); CONSP(p); p = CDR(p))
				if (vf_memq(CAR(p), fvs))
					return 1;
			for (p = cdr(args); CONSP(p); p = CDR(p))
				if (seq_binds_any(CAR(p), fvs))
					return 1;
			return 0;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(FLET)) || sym_is(op, NV(LABELS)))) {
			for (p = car(args); CONSP(p); p = CDR(p)) {
				L vs = seq_ll_vars(car(cdr(CAR(p))));
				for (L q = vs; CONSP(q); q = CDR(q))
					if (vf_memq(CAR(q), fvs))
						return 1;
				for (L q = cdr(cdr(CAR(p))); CONSP(q); q = CDR(q))
					if (seq_binds_any(CAR(q), fvs))
						return 1;
			}
			for (p = cdr(args); CONSP(p); p = CDR(p))
				if (seq_binds_any(CAR(p), fvs))
					return 1;
			return 0;
		}
		if (CONSP(op) && seq_binds_any(op, fvs))
			return 1;
		for (p = args; CONSP(p); p = CDR(p))
			if (seq_binds_any(CAR(p), fvs))
				return 1;
		return 0;
	}
}

/* count free occurrences of SYM inside X */
static int seq_count_occ(L x, L sym)
{
	int n = 0;
	if (x == sym)
		return 1;
	if (!CONSP(x))
		return 0;
	{
		L op = CAR(x), args = CDR(x), p;
		if (op == S_QUOTE || (SYMBOLP(op) && (sym_is(op, NV(DECLARE)) || sym_is(op, NV(GO)))))
			return 0;
		if (op == S_FUNCTION)
			return (CONSP(args) && CONSP(CAR(args))) ? seq_count_occ(CAR(args), sym) : 0;
		if (SYMBOLP(op) && (sym_is(op, NV(LET)) || sym_is(op, NV(LET_star)))) {
			int is_star = sym_is(op, NV(LET_star)), shad = 0;
			for (p = car(args); CONSP(p); p = CDR(p)) {
				L e = CAR(p), v = CONSP(e) ? CAR(e) : e;
				if (CONSP(e) && CONSP(CDR(e)) && !(is_star && shad))
					n += seq_count_occ(CAR(CDR(e)), sym);
				if (v == sym)
					shad = 1;
			}
			if (!shad)
				for (p = parse_body(cdr(args), NULL, NULL); CONSP(p); p = CDR(p))
					n += seq_count_occ(CAR(p), sym);
			return n;
		}
		if (SYMBOLP(op) && sym_is(op, NV(LAMBDA))) {
			if (vf_memq(sym, seq_ll_vars(car(args))))
				return 0;
			for (p = parse_body(cdr(args), NULL, NULL); CONSP(p); p = CDR(p))
				n += seq_count_occ(CAR(p), sym);
			return n;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(DOTIMES)) || sym_is(op, NV(DOLIST)))) {
			L sp = car(args), v = car(sp);
			n += seq_count_occ(car(CDR(sp)), sym);
			if (v != sym) {
				if (CONSP(CDR(CDR(sp))))
					n += seq_count_occ(car(CDR(CDR(sp))), sym);
				for (p = parse_body(cdr(args), NULL, NULL); CONSP(p); p = CDR(p))
					n += seq_count_occ(CAR(p), sym);
			}
			return n;
		}
		if (SYMBOLP(op) && sym_is(op, NV(COND))) {
			for (p = args; CONSP(p); p = CDR(p))
				for (L q = CAR(p); CONSP(q); q = CDR(q))
					n += seq_count_occ(CAR(q), sym);
			return n;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(CASE)) || sym_is(op, NV(ECASE)) || sym_is(op, NV(CCASE)))) {
			n += seq_count_occ(car(args), sym);
			for (p = cdr(args); CONSP(p); p = CDR(p))
				for (L q = cdr(CAR(p)); CONSP(q); q = CDR(q))
					n += seq_count_occ(CAR(q), sym);
			return n;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(BLOCK)) || sym_is(op, NV(RETURN_FROM)) || sym_is(op, NV(THE)))) {
			for (p = cdr(args); CONSP(p); p = CDR(p))
				n += seq_count_occ(CAR(p), sym);
			return n;
		}
		if (CONSP(op))
			n += seq_count_occ(op, sym);
		for (p = args; CONSP(p); p = CDR(p))
			n += seq_count_occ(CAR(p), sym);
		return n;
	}
}

/* unwrap a function designator (#'fn, 'fn, (lambda ...)) into a callable AST */
static L seq_unwrap_fn(L fn_form)
{
	if (CONSP(fn_form) && (CAR(fn_form) == S_FUNCTION || CAR(fn_form) == S_QUOTE) &&
	    CONSP(CDR(fn_form)) && CDR(CDR(fn_form)) == NIL)
		return CAR(CDR(fn_form));
	if (CONSP(fn_form) && SYMBOLP(CAR(fn_form)) && sym_is(CAR(fn_form), NV(LAMBDA)))
		return fn_form;
	return ABSENT;
}

/* apply function designator FN_FORM to ARGS; inline pure single-expression leaf user DEFUNs
 * so independent :lanes loops (e.g. (map 'vector #'sf-xform ...)) stay leaf bodies and vectorise */
static L seq_apply_fn(L fn_form, L args, L site)
{
	L fn = seq_unwrap_fn(fn_form);
	if (fn == ABSENT)
		ctil_error(site, "sequence operator needs a constant function or lambda designator");
	if (SYMBOLP(fn)) {
		if (seq_cl_op(fn, NV(IDENTITY)) && list_length(args) == 1)
			return CAR(args);
		if (SYM_HOME(fn) != pkg_cl && host_entry(fn) == ABSENT && (SYM_FLAGS(fn) & SF_FBOUND) &&
		    !(SYM_FLAGS(fn) & (SF_MACRO | SF_SPECOP)) && KIND(SYM_FN(fn)) == K_FN) {
			L fobj = SYM_FN(fn), params = FN_PARAMS(fobj), p, a, decls = NIL, body, inner, binds = NIL;
			if (FN_ENV(fobj) == NIL && FN_FENV(fobj) == NIL && list_length(params) == list_length(args)) {
				int ok = 1;
				for (p = params; CONSP(p); p = CDR(p))
					if (!SYMBOLP(CAR(p)) || seq_ll_keyword_p(CAR(p)) ||
					    (SYM_FLAGS(CAR(p)) & SF_SPECIAL)) {
						ok = 0;
						break;
					}
				if (ok) {
					body = parse_body(FN_BODY(fobj), &decls, NULL);
					if (CONSP(body) && CDR(body) == NIL && !seq_decls_have_special(decls)) {
						inner = CAR(body);
						while (CONSP(inner) && SYMBOLP(CAR(inner)) &&
						       NV_EQ(SYM_NV(CAR(inner)), NV(BLOCK)) && CONSP(CDR(inner)) &&
						       CONSP(CDR(CDR(inner))) && CDR(CDR(CDR(inner))) == NIL) {
							L next = car(CDR(CDR(inner)));
							if (tree_has(next, cl_sym("RETURN-FROM"))) {
								ok = 0;
								break;
							}
							inner = next;
						}
						if (ok && !tree_has(inner, fn) &&
						    vf_pure(inner, NIL, vf_bind_ll(params, NIL), 0) &&
						    indep_leaf(inner, NIL, 0)) {
							for (p = params, a = args; CONSP(p); p = CDR(p), a = CDR(a))
								binds = cons(list2(CAR(p), CAR(a)), binds);
							return copy_loc(cons(cl_sym("LET"),
									     cons(nreverse(binds),
										  append2(decls, list1(inner)))),
									site);
						}
					}
				}
			}
		}
		return copy_loc(cons(fn, args), site);
	}
	if (CONSP(fn) && SYMBOLP(CAR(fn)) && sym_is(CAR(fn), NV(LAMBDA))) {
		L params = car(CDR(fn)), decls = NIL, body = parse_body(CDR(CDR(fn)), &decls, NULL);
		L binds = NIL, p = params, a = args;
		for (; CONSP(p) && CONSP(a); p = CDR(p), a = CDR(a)) {
			if (!SYMBOLP(CAR(p)) || seq_ll_keyword_p(CAR(p)))
				ctil_error(site, "unsupported lambda-list keyword in sequence operator");
			binds = cons(list2(CAR(p), CAR(a)), binds);
		}
		if (p != NIL || a != NIL)
			ctil_error(site, "lambda arity mismatch in sequence operator");
		return copy_loc(cons(cl_sym("LET"), cons(nreverse(binds), append2(decls, body))), site);
	}
	ctil_error(site, "unsupported function designator in sequence operator");
	return NIL;
}

/* whether function designator FN_FORM is side-effect-free */
static int seq_fn_pure(L fn_form, L fenv)
{
	L fn = seq_unwrap_fn(fn_form);
	if (fn == ABSENT)
		return 0;
	if (SYMBOLP(fn)) {
		if (seq_cl_op(fn, NV(IDENTITY)))
			return 1;
		return vf_pure(list2(fn, mk_int64(0)), fenv, NIL, 0);
	}
	if (CONSP(fn) && SYMBOLP(CAR(fn)) && sym_is(CAR(fn), NV(LAMBDA))) {
		L params = car(CDR(fn)), body = parse_body(CDR(CDR(fn)), NULL, NULL);
		return vf_pure(cons(cl_sym("PROGN"), body), fenv, vf_bind_ll(params, NIL), 0);
	}
	return 0;
}

static int seq_ast_reads_array(L x)
{
	return tree_has(x, cl_sym("AREF")) || tree_has(x, cl_sym("SVREF")) || tree_has(x, cl_sym("ELT")) ||
	       tree_has(x, cl_sym("ROW-MAJOR-AREF"));
}

static int seq_fn_reads_array(L fn_form)
{
	L fn = seq_unwrap_fn(fn_form);
	if (fn == ABSENT)
		return 1;
	if (SYMBOLP(fn)) {
		if (SYM_HOME(fn) == pkg_cl)
			return seq_cl_op(fn, NV(AREF)) || seq_cl_op(fn, NV(SVREF)) || seq_cl_op(fn, NV(ELT)) ||
			       seq_cl_op(fn, NV(ROW_MAJOR_AREF));
		if ((SYM_FLAGS(fn) & SF_FBOUND) && KIND(SYM_FN(fn)) == K_FN)
			return seq_ast_reads_array(FN_BODY(SYM_FN(fn)));
		return 1;
	}
	return seq_ast_reads_array(fn);
}

/* CL 0-argument identity for REDUCE on an empty sequence without :INITIAL-VALUE */
static L seq_zero_arg_id(L fn_form)
{
	L fn = seq_unwrap_fn(fn_form);
	if (!SYMBOLP(fn) || SYM_HOME(fn) != pkg_cl)
		return ABSENT;
	if (NV_EQ(SYM_NV(fn), NV(plus)) || NV_EQ(SYM_NV(fn), NV(LOGIOR)) || NV_EQ(SYM_NV(fn), NV(LOGXOR)))
		return mk_int64(0);
	if (NV_EQ(SYM_NV(fn), NV(star)))
		return mk_int64(1);
	if (NV_EQ(SYM_NV(fn), NV(LOGAND)))
		return mk_int64(-1);
	return ABSENT;
}

static int seq_has_filter(const seq_view *v)
{
	int i;
	for (i = 0; i < v->nstages; i++)
		if (v->stages[i].kind != SEQ_ST_MAP)
			return 1;
	return 0;
}

static int seq_stages_pure(const seq_view *v, L fenv)
{
	int i;
	for (i = 0; i < v->nstages; i++) {
		if (!seq_fn_pure(v->stages[i].fn, fenv))
			return 0;
		if (v->stages[i].key != ABSENT && !seq_fn_pure(v->stages[i].key, fenv))
			return 0;
	}
	return 1;
}

/* unfold a single-expression user helper (defun f (a ...) <view-expr>) transparently */
static L seq_unfold_helper(fctx *c, L form, L fenv, L *pre_binds, int emit_binds, int depth, L *out_fenv)
{
	L op, fn, params, decls = NIL, body, args, p, a, al = NIL, fvs = NIL;
	if (depth >= 8 || !CONSP(form) || !SYMBOLP(CAR(form)))
		return ABSENT;
	op = CAR(form);
	if (SYM_HOME(op) == pkg_cl || (SYM_FLAGS(op) & (SF_SPECOP | SF_MACRO)))
		return ABSENT;
	if (host_entry(op) != ABSENT || !(SYM_FLAGS(op) & SF_FBOUND) || KIND(SYM_FN(op)) != K_FN)
		return ABSENT;
	fn = SYM_FN(op);
	if (FN_ENV(fn) != NIL)
		return ABSENT;
	params = FN_PARAMS(fn);
	for (p = params; CONSP(p); p = CDR(p))
		if (!SYMBOLP(CAR(p)) || seq_ll_keyword_p(CAR(p)) || (SYM_FLAGS(CAR(p)) & SF_SPECIAL))
			return ABSENT;
	args = CDR(form);
	if (list_length(params) != list_length(args))
		return ABSENT;
	body = parse_body(FN_BODY(fn), &decls, NULL);
	if (!CONSP(body) || CDR(body) != NIL || seq_decls_have_special(decls))
		return ABSENT;
	{
		L e = CAR(body);
		L fn_fenv = FN_FENV(fn);
		while (CONSP(e) && SYMBOLP(CAR(e)) && NV_EQ(SYM_NV(CAR(e)), NV(BLOCK)) && CONSP(CDR(e)) &&
		       CONSP(CDR(CDR(e))) && CDR(CDR(CDR(e))) == NIL) {
			L inner = car(CDR(CDR(e)));
			if (tree_has(inner, cl_sym("RETURN-FROM")))
				return ABSENT;
			e = inner;
		}
		if (!seq_is_view_form(c, e, fn_fenv, depth + 1))
			return ABSENT;
		for (p = params, a = args; CONSP(p); p = CDR(p), a = CDR(a)) {
			L av = CAR(a);
			int is_v = seq_is_view_form(c, av, fenv, depth + 1);
			if (is_v && seq_count_occ(e, CAR(p)) > 1)
				return ABSENT; /* would multi-evaluate view argument */
			if (emit_binds && pre_binds && !SYMBOLP(av) && !INTP(av) && !is_v) {
				L g = make_symbol("SA");
				*pre_binds = cons(list2(g, av), *pre_binds);
				av = g;
			}
			seq_collect_free_vars(av, NIL, &fvs);
			al = cons(cons(CAR(p), av), al);
		}
		if (seq_binds_any(e, fvs))
			return ABSENT; /* avoid capturing free variables of caller arguments */
		if (out_fenv)
			*out_fenv = fn_fenv;
		return seq_subst(e, al);
	}
}

int seq_is_view_form(fctx *c, L expr, L fenv, int depth)
{
	L op, m;
	if (depth >= 12 || !CONSP(expr) || !SYMBOLP(CAR(expr)))
		return 0;
	m = mexpand1(expr, fenv);
	if (m != expr)
		return seq_is_view_form(c, m, fenv, depth + 1);
	op = CAR(expr);
	if (seq_cl_op(op, NV(REVERSE)) && list_length(CDR(expr)) == 1)
		return 1;
	if (seq_cl_op(op, NV(SUBSEQ)) && (list_length(CDR(expr)) == 2 || list_length(CDR(expr)) == 3))
		return 1;
	if (seq_cl_op(op, NV(MAP)) && list_length(CDR(expr)) == 3 && !seq_is_nil_designator(car(CDR(expr))))
		return 1;
	if ((seq_cl_op(op, NV(REMOVE_IF_NOT)) || seq_cl_op(op, NV(REMOVE_IF))) && list_length(CDR(expr)) >= 2)
		return 1;
	return seq_unfold_helper(c, expr, fenv, NULL, 0, depth + 1, NULL) != ABSENT;
}

/* apply a [s_expr, e_expr) slice onto view V with single evaluation & runtime bounds trap */
static int seq_apply_slice(seq_view *v, L s_expr, L e_expr, L fenv, L site, int emit_binds, L *out_start_sym)
{
	if (seq_has_filter(v)) {
		if (emit_binds)
			ctil_error(site, "SUBSEQ / :START / :END on a filtered sequence view is not supported");
		return 0;
	}
	if (!seq_stages_pure(v, fenv)) {
		if (emit_binds)
			ctil_error(site, "SUBSEQ / :START / :END below an impure MAP stage is not supported");
		return 0;
	}
	if (!emit_binds) {
		if (s_expr != ABSENT && !vf_pure(s_expr, fenv, NIL, 0))
			return 0;
		if (e_expr != ABSENT && !seq_is_nil_designator(e_expr) && !vf_pure(e_expr, fenv, NIL, 0))
			return 0;
		v->has_slice = 1;
		return 1;
	}
	{
		int first_slice = (v->start_sym == ABSENT);
		L old_s = first_slice ? mk_int64(0) : v->start_sym;
		L old_e, old_len, s_sym, e_sym, chk, ns, ne, nl;
		if (first_slice) {
			L len0 = make_symbol("SL");
			v->pre_binds = cons(list2(len0, list2(cl_sym("LENGTH"), v->base_sym)), v->pre_binds);
			old_e = len0;
			old_len = len0;
		} else {
			old_e = v->end_sym;
			old_len = v->len_sym;
		}
		if (s_expr == ABSENT) {
			s_sym = mk_int64(0);
		} else {
			s_sym = make_symbol("SS");
			v->pre_binds = cons(list2(s_sym, s_expr), v->pre_binds);
		}
		if (e_expr == ABSENT || seq_is_nil_designator(e_expr)) {
			e_sym = old_len;
		} else {
			e_sym = make_symbol("SE");
			v->pre_binds = cons(list2(e_sym, e_expr), v->pre_binds);
		}
		chk = make_symbol("SC");
		v->pre_binds = cons(list2(chk, copy_loc(list4(cl_sym("%SEQ-BOUNDS"), s_sym, e_sym, old_len), site)),
				    v->pre_binds);
		ns = make_symbol("NS");
		ne = make_symbol("NE");
		nl = make_symbol("NL");
		if (!v->rev) {
			v->pre_binds = cons(list2(ns, first_slice ? s_sym : list3(cl_sym("+"), old_s, s_sym)), v->pre_binds);
			v->pre_binds = cons(list2(ne, first_slice ? e_sym : list3(cl_sym("+"), old_s, e_sym)), v->pre_binds);
		} else {
			v->pre_binds = cons(list2(ns, list3(cl_sym("-"), old_e, e_sym)), v->pre_binds);
			v->pre_binds = cons(list2(ne, list3(cl_sym("-"), old_e, s_sym)), v->pre_binds);
		}
		v->pre_binds = cons(list2(nl, list3(cl_sym("-"), e_sym, s_sym)), v->pre_binds);
		v->start_sym = ns;
		v->end_sym = ne;
		v->len_sym = nl;
		v->has_slice = 1;
		if (out_start_sym)
			*out_start_sym = s_sym;
		return 1;
	}
}

int seq_parse_view(fctx *c, L expr, L fenv, seq_view *v, int emit_binds, int depth)
{
	L m;
	if (depth >= 16)
		return 0;
	if (CONSP(expr) && SYMBOLP(CAR(expr))) {
		m = mexpand1(expr, fenv);
		if (m != expr)
			return seq_parse_view(c, m, fenv, v, emit_binds, depth + 1);
	}
	if (CONSP(expr) && SYMBOLP(CAR(expr))) {
		L op = CAR(expr), a = CDR(expr);
		if (seq_cl_op(op, NV(REVERSE)) && list_length(a) == 1) {
			if (!seq_parse_view(c, CAR(a), fenv, v, emit_binds, depth + 1))
				return 0;
			if (!seq_stages_pure(v, fenv))
				return 0;
			v->rev ^= 1;
			return 1;
		}
		if (seq_cl_op(op, NV(SUBSEQ)) && (list_length(a) == 2 || list_length(a) == 3)) {
			L s_expr = car(CDR(a)), e_expr = CONSP(CDR(CDR(a))) ? car(CDR(CDR(a))) : ABSENT;
			if (!seq_parse_view(c, CAR(a), fenv, v, emit_binds, depth + 1))
				return 0;
			return seq_apply_slice(v, s_expr, e_expr, fenv, expr, emit_binds, NULL);
		}
		if (seq_cl_op(op, NV(MAP)) && list_length(a) == 3 && !seq_is_nil_designator(CAR(a))) {
			L fn = car(CDR(a)), sub = car(CDR(CDR(a)));
			if (!seq_parse_view(c, sub, fenv, v, emit_binds, depth + 1))
				return 0;
			if (v->nstages >= 16)
				return 0;
			v->stages[v->nstages].kind = SEQ_ST_MAP;
			v->stages[v->nstages].fn = fn;
			v->stages[v->nstages].key = ABSENT;
			v->nstages++;
			return 1;
		}
		if ((seq_cl_op(op, NV(REMOVE_IF_NOT)) || seq_cl_op(op, NV(REMOVE_IF))) && list_length(a) >= 2) {
			L pred = CAR(a), sub = car(CDR(a)), kws = CDR(CDR(a));
			int has_key = 0;
			L key;
			if (emit_binds)
				seq_check_kws(kws, SEQ_KW_KEY, SYM_NAME(op), expr);
			key = seq_kw_get(kws, NV(k_KEY), &has_key);
			if (has_key && seq_is_nil_designator(key))
				has_key = 0;
			if (!seq_parse_view(c, sub, fenv, v, emit_binds, depth + 1))
				return 0;
			if (v->nstages >= 16)
				return 0;
			v->stages[v->nstages].kind = seq_cl_op(op, NV(REMOVE_IF_NOT)) ? SEQ_ST_KEEP : SEQ_ST_DROP;
			v->stages[v->nstages].fn = pred;
			v->stages[v->nstages].key = has_key ? key : ABSENT;
			v->nstages++;
			return 1;
		}
		{
			L hbinds = NIL, hfenv = fenv;
			L unf = seq_unfold_helper(c, expr, fenv, emit_binds ? &hbinds : NULL, emit_binds, depth + 1, &hfenv);
			if (unf != ABSENT) {
				if (!seq_parse_view(c, unf, hfenv, v, emit_binds, depth + 1))
					return 0;
				if (emit_binds && hbinds != NIL) {
					/* prepend helper argument bindings BEFORE view's own bindings */
					L rev_v = nreverse(v->pre_binds), p;
					L merged = hbinds;
					for (p = rev_v; CONSP(p); p = CDR(p))
						merged = cons(CAR(p), merged);
					v->pre_binds = merged;
				}
				return 1;
			}
		}
	}
	v->base_expr = expr;
	v->start_sym = ABSENT;
	v->end_sym = ABSENT;
	v->len_sym = ABSENT;
	v->pre_binds = NIL;
	v->rev = 0;
	v->has_slice = 0;
	v->nstages = 0;
	if (SYMBOLP(expr)) {
		v->base_sym = expr;
	} else if (emit_binds) {
		v->base_sym = make_symbol("SB");
		v->pre_binds = cons(list2(v->base_sym, expr), NIL);
	} else {
		v->base_sym = expr;
	}
	return 1;
}

/* whether EXPR is a pure sequence view (safe to move past pure expressions) */
static int seq_view_pure(fctx *c, L expr, L fenv)
{
	seq_view v;
	if (!seq_is_view_form(c, expr, fenv, 0))
		return 0;
	if (!seq_parse_view(c, expr, fenv, &v, 0, 0))
		return 0;
	if (!seq_stages_pure(&v, fenv))
		return 0;
	return vf_pure(v.base_expr, fenv, NIL, 0);
}

/* whether evaluating X has no side effects (stores, global mutations, host calls) */
static int seq_expr_pure(fctx *c, L x)
{
	if (!CONSP(x))
		return 1;
	if (CAR(x) == S_FUNCTION || (SYMBOLP(CAR(x)) && sym_is(CAR(x), NV(LAMBDA))))
		return 1;
	if (vf_pure(x, c->fenv, NIL, 0))
		return 1;
	return seq_view_pure(c, x, c->fenv);
}

/* count uses of SYM in X in left-to-right eval order, setting *bad = 1 if any use is:
 *  - not in a sequence-view slot,
 *  - inside a loop / lambda / local function,
 *  - under a binding that shadows a free variable of SYM's init (FVS), or
 *  - after any intervening impure expression (*saw_impure). */
static int seq_check_var_uses_d(fctx *c, L x, L sym, L fvs, int in_seq_pos, int in_loop, int shadowed_fv,
				int *saw_impure, int *bad, int depth)
{
	int cnt = 0;
	if (*bad)
		return 0;
	if (depth > 64) {
		*bad = 1;
		return 1;
	}
	if (x == sym) {
		if (!in_seq_pos || in_loop || shadowed_fv || *saw_impure)
			*bad = 1;
		return 1;
	}
	if (!CONSP(x))
		return 0;
	if (!tree_has(x, sym)) {
		if (!seq_expr_pure(c, x))
			*saw_impure = 1;
		return 0;
	}
	{
		L op = CAR(x), a = CDR(x), p;
		if (op == S_QUOTE || (SYMBOLP(op) && (sym_is(op, NV(DECLARE)) || sym_is(op, NV(GO)))))
			return 0;
		if (op == S_FUNCTION) {
			if (CONSP(a) && CONSP(CAR(a)))
				return seq_check_var_uses_d(c, CAR(a), sym, fvs, 0, 1, shadowed_fv, saw_impure, bad,
							    depth + 1);
			return 0;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(LOOP)) || sym_is(op, NV(TAGBODY)) || sym_is(op, NV(MACROLET)))) {
			*bad = 1;
			return 1;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(LET)) || sym_is(op, NV(LET_star)))) {
			int is_star = sym_is(op, NV(LET_star)), sh = shadowed_fv, sym_shad = 0;
			for (p = car(a); CONSP(p); p = CDR(p)) {
				L e = CAR(p), v = CONSP(e) ? CAR(e) : e;
				if (CONSP(e) && CONSP(CDR(e)) && !(is_star && sym_shad))
					cnt += seq_check_var_uses_d(c, CAR(CDR(e)), sym, fvs, 0, in_loop,
								    is_star ? sh : shadowed_fv, saw_impure, bad,
								    depth + 1);
				if (v == sym)
					sym_shad = 1;
				if (SYMBOLP(v) && vf_memq(v, fvs))
					sh = 1;
			}
			if (!sym_shad)
				for (p = parse_body(cdr(a), NULL, NULL); CONSP(p); p = CDR(p))
					cnt += seq_check_var_uses_d(c, CAR(p), sym, fvs, 0, in_loop, sh, saw_impure,
								    bad, depth + 1);
			return cnt;
		}
		if (SYMBOLP(op) && sym_is(op, NV(LAMBDA))) {
			L vs = seq_ll_vars(car(a));
			int sh = shadowed_fv;
			if (vf_memq(sym, vs))
				return 0;
			for (p = vs; CONSP(p); p = CDR(p))
				if (vf_memq(CAR(p), fvs))
					sh = 1;
			for (p = parse_body(cdr(a), NULL, NULL); CONSP(p); p = CDR(p))
				cnt += seq_check_var_uses_d(c, CAR(p), sym, fvs, 0, 1, sh, saw_impure, bad, depth + 1);
			return cnt;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(DOTIMES)) || sym_is(op, NV(DOLIST)))) {
			L sp = car(a), v = car(sp);
			int sh = shadowed_fv || (SYMBOLP(v) && vf_memq(v, fvs));
			cnt += seq_check_var_uses_d(c, car(CDR(sp)), sym, fvs, 0, in_loop, shadowed_fv, saw_impure, bad,
						    depth + 1);
			if (v != sym) {
				if (CONSP(CDR(CDR(sp))))
					cnt += seq_check_var_uses_d(c, car(CDR(CDR(sp))), sym, fvs, 0, 1, sh,
								    saw_impure, bad, depth + 1);
				for (p = parse_body(cdr(a), NULL, NULL); CONSP(p); p = CDR(p))
					cnt += seq_check_var_uses_d(c, CAR(p), sym, fvs, 0, 1, sh, saw_impure, bad,
								    depth + 1);
			}
			return cnt;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(DO)) || sym_is(op, NV(DO_star)))) {
			int is_star = sym_is(op, NV(DO_star)), sh = shadowed_fv, sym_shad = 0;
			for (p = car(a); CONSP(p); p = CDR(p)) {
				L e = CAR(p), v = CONSP(e) ? CAR(e) : e;
				if (CONSP(e) && CONSP(CDR(e)) && !(is_star && sym_shad))
					cnt += seq_check_var_uses_d(c, CAR(CDR(e)), sym, fvs, 0, in_loop,
								    is_star ? sh : shadowed_fv, saw_impure, bad,
								    depth + 1);
				if (v == sym)
					sym_shad = 1;
				if (SYMBOLP(v) && vf_memq(v, fvs))
					sh = 1;
			}
			if (!sym_shad) {
				for (p = car(a); CONSP(p); p = CDR(p))
					if (CONSP(CAR(p)) && CONSP(CDR(CAR(p))) && CONSP(CDR(CDR(CAR(p)))))
						cnt += seq_check_var_uses_d(c, CAR(CDR(CDR(CAR(p)))), sym, fvs, 0, 1,
									    sh, saw_impure, bad, depth + 1);
				for (p = car(cdr(a)); CONSP(p); p = CDR(p))
					cnt += seq_check_var_uses_d(c, CAR(p), sym, fvs, 0, 1, sh, saw_impure, bad,
								    depth + 1);
				for (p = parse_body(cdr(cdr(a)), NULL, NULL); CONSP(p); p = CDR(p))
					if (CONSP(CAR(p)))
						cnt += seq_check_var_uses_d(c, CAR(p), sym, fvs, 0, 1, sh, saw_impure,
									    bad, depth + 1);
			}
			return cnt;
		}
		if (SYMBOLP(op) && sym_is(op, NV(MULTIPLE_VALUE_BIND))) {
			L vars = car(a);
			int sh = shadowed_fv;
			cnt += seq_check_var_uses_d(c, car(cdr(a)), sym, fvs, 0, in_loop, shadowed_fv, saw_impure, bad,
						    depth + 1);
			if (vf_memq(sym, vars))
				return cnt;
			for (p = vars; CONSP(p); p = CDR(p))
				if (vf_memq(CAR(p), fvs))
					sh = 1;
			for (p = parse_body(cdr(cdr(a)), NULL, NULL); CONSP(p); p = CDR(p))
				cnt += seq_check_var_uses_d(c, CAR(p), sym, fvs, 0, in_loop, sh, saw_impure, bad,
							    depth + 1);
			return cnt;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(FLET)) || sym_is(op, NV(LABELS)))) {
			for (p = car(a); CONSP(p); p = CDR(p)) {
				L fd = CAR(p), vs = seq_ll_vars(car(cdr(fd)));
				int fsh = shadowed_fv;
				if (vf_memq(sym, vs))
					continue;
				for (L q = vs; CONSP(q); q = CDR(q))
					if (vf_memq(CAR(q), fvs))
						fsh = 1;
				for (L q = parse_body(cdr(cdr(fd)), NULL, NULL); CONSP(q); q = CDR(q))
					cnt += seq_check_var_uses_d(c, CAR(q), sym, fvs, 0, 1, fsh, saw_impure, bad,
								    depth + 1);
			}
			for (p = parse_body(cdr(a), NULL, NULL); CONSP(p); p = CDR(p))
				cnt += seq_check_var_uses_d(c, CAR(p), sym, fvs, 0, in_loop, shadowed_fv, saw_impure,
							    bad, depth + 1);
			return cnt;
		}
		if (SYMBOLP(op) && sym_is(op, NV(COND))) {
			for (p = a; CONSP(p); p = CDR(p))
				for (L q = CAR(p); CONSP(q); q = CDR(q))
					cnt += seq_check_var_uses_d(c, CAR(q), sym, fvs, 0, in_loop, shadowed_fv,
								    saw_impure, bad, depth + 1);
			return cnt;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(CASE)) || sym_is(op, NV(ECASE)) || sym_is(op, NV(CCASE)))) {
			cnt += seq_check_var_uses_d(c, car(a), sym, fvs, 0, in_loop, shadowed_fv, saw_impure, bad,
						    depth + 1);
			for (p = cdr(a); CONSP(p); p = CDR(p))
				for (L q = cdr(CAR(p)); CONSP(q); q = CDR(q))
					cnt += seq_check_var_uses_d(c, CAR(q), sym, fvs, 0, in_loop, shadowed_fv,
								    saw_impure, bad, depth + 1);
			return cnt;
		}
		if (SYMBOLP(op) && (sym_is(op, NV(BLOCK)) || sym_is(op, NV(RETURN_FROM)) || sym_is(op, NV(THE)))) {
			for (p = cdr(a); CONSP(p); p = CDR(p))
				cnt += seq_check_var_uses_d(c, CAR(p), sym, fvs, 0, in_loop, shadowed_fv, saw_impure,
							    bad, depth + 1);
			return cnt;
		}
		if (SYMBOLP(op) && sym_is(op, NV(SETQ))) {
			for (p = a; CONSP(p) && CONSP(CDR(p)); p = CDR(CDR(p))) {
				if (CAR(p) == sym) {
					*bad = 1;
					cnt++;
				}
				cnt += seq_check_var_uses_d(c, CAR(CDR(p)), sym, fvs, 0, in_loop, shadowed_fv,
							    saw_impure, bad, depth + 1);
				*saw_impure = 1;
			}
			return cnt;
		}
		if (SYMBOLP(op) && (seq_cl_op(op, NV(REVERSE)) || seq_cl_op(op, NV(SUBSEQ)))) {
			cnt += seq_check_var_uses_d(c, car(a), sym, fvs, 1, in_loop, shadowed_fv, saw_impure, bad,
						    depth + 1);
			for (a = cdr(a); CONSP(a); a = CDR(a))
				cnt += seq_check_var_uses_d(c, CAR(a), sym, fvs, 0, in_loop, shadowed_fv, saw_impure,
							    bad, depth + 1);
			return cnt;
		}
		if (SYMBOLP(op) && (seq_cl_op(op, NV(MAP)) || seq_cl_op(op, NV(MAP_INTO)))) {
			cnt += seq_check_var_uses_d(c, car(a), sym, fvs, 0, in_loop, shadowed_fv, saw_impure, bad,
						    depth + 1);
			cnt += seq_check_var_uses_d(c, car(cdr(a)), sym, fvs, 0, in_loop, shadowed_fv, saw_impure, bad,
						    depth + 1);
			for (a = cdr(cdr(a)); CONSP(a); a = CDR(a))
				cnt += seq_check_var_uses_d(c, CAR(a), sym, fvs, 1, in_loop, shadowed_fv, saw_impure,
							    bad, depth + 1);
			return cnt;
		}
		if (SYMBOLP(op) && (seq_cl_op(op, NV(REDUCE)) || seq_cl_op(op, NV(REMOVE_IF_NOT)) ||
				    seq_cl_op(op, NV(REMOVE_IF)) || seq_cl_op(op, NV(COUNT_IF)) ||
				    seq_cl_op(op, NV(COUNT_IF_NOT)) || seq_cl_op(op, NV(FIND_IF)) ||
				    seq_cl_op(op, NV(FIND_IF_NOT)) || seq_cl_op(op, NV(POSITION_IF)) ||
				    seq_cl_op(op, NV(POSITION_IF_NOT)))) {
			cnt += seq_check_var_uses_d(c, car(a), sym, fvs, 0, in_loop, shadowed_fv, saw_impure, bad,
						    depth + 1);
			cnt += seq_check_var_uses_d(c, car(cdr(a)), sym, fvs, 1, in_loop, shadowed_fv, saw_impure, bad,
						    depth + 1);
			for (a = cdr(cdr(a)); CONSP(a); a = CDR(a))
				cnt += seq_check_var_uses_d(c, CAR(a), sym, fvs, 0, in_loop, shadowed_fv, saw_impure,
							    bad, depth + 1);
			return cnt;
		}
		if (SYMBOLP(op) && (seq_cl_op(op, NV(SOME)) || seq_cl_op(op, NV(EVERY)))) {
			cnt += seq_check_var_uses_d(c, car(a), sym, fvs, 0, in_loop, shadowed_fv, saw_impure, bad,
						    depth + 1);
			for (a = cdr(a); CONSP(a); a = CDR(a))
				cnt += seq_check_var_uses_d(c, CAR(a), sym, fvs, 1, in_loop, shadowed_fv, saw_impure,
							    bad, depth + 1);
			return cnt;
		}
		if (SYMBOLP(op) && core_sym(op, NV(SCAN_INTO))) {
			cnt += seq_check_var_uses_d(c, car(a), sym, fvs, 0, in_loop, shadowed_fv, saw_impure, bad,
						    depth + 1);
			cnt += seq_check_var_uses_d(c, car(cdr(a)), sym, fvs, 0, in_loop, shadowed_fv, saw_impure, bad,
						    depth + 1);
			cnt += seq_check_var_uses_d(c, car(cdr(cdr(a))), sym, fvs, 1, in_loop, shadowed_fv, saw_impure,
						    bad, depth + 1);
			for (a = cdr(cdr(cdr(a))); CONSP(a); a = CDR(a))
				cnt += seq_check_var_uses_d(c, CAR(a), sym, fvs, 0, in_loop, shadowed_fv, saw_impure,
							    bad, depth + 1);
			return cnt;
		}
		if (SYMBOLP(op) && seq_is_view_form(c, x, c->fenv, 0)) {
			for (; CONSP(a); a = CDR(a))
				cnt += seq_check_var_uses_d(c, CAR(a), sym, fvs, 1, in_loop, shadowed_fv, saw_impure,
							    bad, depth + 1);
			return cnt;
		}
		if (SYMBOLP(op) && !(SYM_FLAGS(op) & SF_SPECOP)) {
			L m = mexpand1(x, c->fenv);
			if (m != x)
				return seq_check_var_uses_d(c, m, sym, fvs, in_seq_pos, in_loop, shadowed_fv,
							    saw_impure, bad, depth + 1);
			if (SYM_FLAGS(op) & SF_MACRO) {
				*bad = 1;
				return 1;
			}
		}
		if (CONSP(op))
			cnt += seq_check_var_uses_d(c, op, sym, fvs, 0, in_loop, shadowed_fv, saw_impure, bad,
						    depth + 1);
		for (; CONSP(a); a = CDR(a))
			cnt += seq_check_var_uses_d(c, CAR(a), sym, fvs, 0, in_loop, shadowed_fv, saw_impure, bad,
						    depth + 1);
		return cnt;
	}
}

static int seq_check_var_uses(fctx *c, L x, L sym, L fvs, int in_seq_pos, int in_loop, int shadowed_fv,
			      int *saw_impure, int *bad)
{
	return seq_check_var_uses_d(c, x, sym, fvs, in_seq_pos, in_loop, shadowed_fv, saw_impure, bad, 0);
}

/* inline single-use pure view bindings in LET/LET* when capture-free and mutation-free before use */
L seq_let_fuse_rewrite(fctx *c, L form)
{
	L r = memo_get(form, MEMO_SEQ_LET);
	L op, binds, decls = NIL, body, b, kept = NIL, al = NIL;
	int changed = 0, is_star;
	if (r != ABSENT)
		return r == NIL ? ABSENT : r;
	memo_put(form, MEMO_SEQ_LET, NIL);
	op = CAR(form);
	is_star = sym_is(op, NV(LET_star));
	binds = car(CDR(form));
	body = parse_body(CDR(CDR(form)), &decls, NULL);
	if (decls != NIL)
		return ABSENT;
	for (b = binds; CONSP(b); b = CDR(b)) {
		L e = CAR(b);
		if (CONSP(e) && SYMBOLP(CAR(e)) && CONSP(CDR(e))) {
			L v = CAR(e), init = is_star ? seq_subst(CAR(CDR(e)), al) : CAR(CDR(e));
			if (!(SYM_FLAGS(v) & SF_SPECIAL) && seq_view_pure(c, init, c->fenv)) {
				int bad = 0, uses = 0, shadowed = 0, assigned = 0, saw_impure = 0, fv_shad = 0;
				L fvs = NIL, p;
				seq_collect_free_vars(init, NIL, &fvs);
				if (!is_star) {
					/* parallel LET: no other binding may shadow any free var of INIT,
					 * and later binding inits evaluated before body must be pure */
					for (p = binds; CONSP(p); p = CDR(p)) {
						L be = CAR(p), bvar = CONSP(be) ? CAR(be) : be;
						if (p == b)
							continue;
						if (SYMBOLP(bvar) && vf_memq(bvar, fvs)) {
							bad = 1;
							break;
						}
					}
					for (p = CDR(b); !bad && CONSP(p); p = CDR(p)) {
						L be = CAR(p);
						L binit = (CONSP(be) && CONSP(CDR(be))) ? CAR(CDR(be)) : NIL;
						if (!seq_expr_pure(c, binit))
							saw_impure = 1;
					}
				} else {
					for (p = CDR(b); CONSP(p); p = CDR(p)) {
						L be = CAR(p);
						L bvar = CONSP(be) ? CAR(be) : be;
						L binit = (CONSP(be) && CONSP(CDR(be))) ? CAR(CDR(be)) : NIL;
						if (body_assigns_list(list1(binit), v, c->fenv, 0)) {
							assigned = 1;
							break;
						}
						uses += seq_check_var_uses(c, binit, v, fvs, 0, 0, fv_shad, &saw_impure, &bad);
						if (bvar == v) {
							shadowed = 1;
							break;
						}
						if (SYMBOLP(bvar) && vf_memq(bvar, fvs))
							fv_shad = 1;
					}
				}
				if (!bad && !assigned && !shadowed) {
					if (body_assigns_list(body, v, c->fenv, 0))
						assigned = 1;
					else
						for (p = body; CONSP(p); p = CDR(p))
							uses += seq_check_var_uses(c, CAR(p), v, fvs, 0, 0, fv_shad, &saw_impure,
										   &bad);
				}
				if (!assigned && !bad && uses == 1) {
					al = cons(cons(v, init), al);
					changed = 1;
					continue;
				}
			}
			kept = cons(list2(v, init), kept);
		} else
			kept = cons(e, kept);
	}
	if (!changed)
		return ABSENT;
	{
		L nb = NIL, p;
		for (p = body; CONSP(p); p = CDR(p))
			nb = cons(seq_subst(CAR(p), al), nb);
		nb = nreverse(nb);
		kept = nreverse(kept);
		r = kept == NIL ? (CDR(nb) == NIL ? CAR(nb) : cons(cl_sym("PROGN"), nb))
				: cons(op, cons(kept, nb));
		r = copy_loc(r, form);
		memo_put(form, MEMO_SEQ_LET, r);
		return r;
	}
}

/* prepare base/start/end/cnt bindings and element-index expression for a seq_view */
typedef struct seq_loop_prep {
	L binds;     /* LET* bindings to prepend (in reverse order before nreverse) */
	L base_sym;  /* symbol holding base array */
	L cnt_sym;   /* count of elements in the base slice */
	L start_sym; /* ABSENT if 0 */
	L end_sym;   /* ABSENT if cnt == (length base) */
	int rev;
} seq_loop_prep;

static void seq_prep_view(const seq_view *v, seq_loop_prep *p)
{
	p->binds = NIL;
	p->rev = v->rev;
	p->base_sym = v->base_sym;
	if (v->start_sym == ABSENT) {
		p->start_sym = ABSENT;
		p->end_sym = ABSENT;
		p->cnt_sym = make_symbol("SN");
		p->binds = cons(list2(p->cnt_sym, list2(cl_sym("LENGTH"), p->base_sym)), p->binds);
	} else {
		p->start_sym = v->start_sym;
		p->end_sym = v->end_sym;
		p->cnt_sym = v->len_sym;
	}
}

static void seq_append_rev_binds(L *dst_rev, L src_rev)
{
	L q;
	for (q = nreverse(src_rev); CONSP(q); q = CDR(q))
		*dst_rev = cons(CAR(q), *dst_rev);
}

static L seq_phys_index(const seq_loop_prep *p, L idx_expr)
{
	if (!p->rev) {
		if (p->start_sym == ABSENT)
			return idx_expr;
		return list3(cl_sym("+"), p->start_sym, idx_expr);
	}
	if (p->end_sym == ABSENT)
		return list4(cl_sym("-"), p->cnt_sym, mk_int64(1), idx_expr);
	return list4(cl_sym("-"), p->end_sym, mk_int64(1), idx_expr);
}

/* wrap LEAF_BODY (consuming FINAL_ELEM) with view V's element fetch and transform/filter stages */
static L seq_wrap_stages(const seq_view *v, const seq_loop_prep *p, L idx_expr, L *final_elem_out, L leaf_body, L site)
{
	L e0 = make_symbol("SE");
	L cur = e0;
	L in_s[16], out_s[16];
	int k;
	for (k = 0; k < v->nstages; k++) {
		in_s[k] = cur;
		if (v->stages[k].kind == SEQ_ST_MAP) {
			out_s[k] = make_symbol("SM");
			cur = out_s[k];
		} else
			out_s[k] = cur;
	}
	if (final_elem_out) {
		if (*final_elem_out != ABSENT && *final_elem_out != cur)
			leaf_body = seq_subst(leaf_body, list1(cons(*final_elem_out, cur)));
		*final_elem_out = cur;
	}
	for (k = v->nstages - 1; k >= 0; k--) {
		if (v->stages[k].kind == SEQ_ST_MAP) {
			L val = seq_apply_fn(v->stages[k].fn, list1(in_s[k]), site);
			leaf_body = list3(cl_sym("LET"), list1(list2(out_s[k], val)), leaf_body);
		} else {
			L arg = v->stages[k].key != ABSENT
				    ? seq_apply_fn(v->stages[k].key, list1(in_s[k]), site)
				    : in_s[k];
			L cond = seq_apply_fn(v->stages[k].fn, list1(arg), site);
			leaf_body = v->stages[k].kind == SEQ_ST_KEEP
					? list3(cl_sym("IF"), cond, leaf_body)
					: list4(cl_sym("IF"), cond, NIL, leaf_body);
		}
	}
	return list3(cl_sym("LET"), list1(list2(e0, list3(cl_sym("AREF"), p->base_sym, seq_phys_index(p, idx_expr)))),
		     leaf_body);
}

/* rewrite MAP-INTO / MAP(nil/'nil) over 1..4 fused views */
static L seq_rewrite_map(fctx *c, L form, int is_into)
{
	L a = CDR(form), dst_expr = is_into ? car(a) : NIL;
	L fn = car(cdr(a)), seqs = cdr(cdr(a));
	seq_view vs[4];
	seq_loop_prep ps[4];
	L binds = NIL, dst_sym = NIL, cnt_sym, ivar, elem_syms[4];
	int nseq = 0, i, any_filter = 0, emit_lanes;
	if (list_length(a) < 3)
		ctil_error(form, "%s expects at least 3 arguments", is_into ? "MAP-INTO" : "MAP");
	if (is_into) {
		/* evaluate dst_expr BEFORE input sequences (CL left-to-right order) */
		if (SYMBOLP(dst_expr))
			dst_sym = dst_expr;
		else {
			dst_sym = make_symbol("SD");
			binds = cons(list2(dst_sym, dst_expr), binds);
		}
	}
	for (; CONSP(seqs); seqs = CDR(seqs)) {
		if (nseq >= 4)
			ctil_error(form, "MAP/MAP-INTO supports at most 4 input sequences");
		if (!seq_parse_view(c, CAR(seqs), c->fenv, &vs[nseq], 1, 0))
			return ABSENT;
		if (seq_has_filter(&vs[nseq]))
			any_filter = 1;
		nseq++;
	}
	if (nseq == 0 || (any_filter && nseq > 1))
		return ABSENT;
	emit_lanes = seq_fn_pure(fn, c->fenv);
	if (is_into && seq_fn_reads_array(fn))
		emit_lanes = 0;
	if (is_into && SYMBOLP(dst_expr)) {
		L ufn = seq_unwrap_fn(fn);
		if (tree_has(fn, dst_expr))
			emit_lanes = 0;
		else if (SYMBOLP(ufn) && (SYM_FLAGS(ufn) & SF_FBOUND) && KIND(SYM_FN(ufn)) == K_FN &&
			 tree_has(FN_BODY(SYM_FN(ufn)), dst_expr))
			emit_lanes = 0;
	}
	for (i = 0; i < nseq; i++) {
		if (!seq_stages_pure(&vs[i], c->fenv))
			emit_lanes = 0;
		if (is_into) {
			int k;
			for (k = 0; k < vs[i].nstages; k++)
				if (seq_fn_reads_array(vs[i].stages[k].fn) ||
				    (vs[i].stages[k].key != ABSENT && seq_fn_reads_array(vs[i].stages[k].key)))
					emit_lanes = 0;
			if (SYMBOLP(dst_expr)) {
				for (k = 0; k < vs[i].nstages; k++)
					if (tree_has(vs[i].stages[k].fn, dst_expr) ||
					    (vs[i].stages[k].key != ABSENT && tree_has(vs[i].stages[k].key, dst_expr)))
						emit_lanes = 0;
			}
			if (seq_same_place(dst_expr, vs[i].base_expr)) {
				if (vs[i].rev != 0 || vs[i].has_slice || seq_has_filter(&vs[i]))
					ctil_error(form,
						   "MAP-INTO destination aliases input sequence with non-identity indexing");
				emit_lanes = 0;
			} else if (!SYMBOLP(dst_expr) || !SYMBOLP(vs[i].base_expr)) {
				emit_lanes = 0;
			}
		}
	}
	for (i = 0; i < nseq; i++) {
		seq_append_rev_binds(&binds, vs[i].pre_binds);
		if (is_into && !seq_same_place(dst_expr, vs[i].base_expr) &&
		    !seq_provably_disjoint(c, dst_expr, vs[i].base_expr) &&
		    (vs[i].rev != 0 || vs[i].has_slice || seq_has_filter(&vs[i]))) {
			L achk = make_symbol("SA");
			binds = cons(list2(achk, copy_loc(list3(cl_sym("%SEQ-NO-ALIAS"), dst_sym, vs[i].base_sym), form)),
				     binds);
		}
		seq_prep_view(&vs[i], &ps[i]);
		seq_append_rev_binds(&binds, ps[i].binds);
	}
	cnt_sym = make_symbol("SC");
	{
		L min_args = NIL;
		if (is_into && !any_filter)
			min_args = cons(list2(cl_sym("LENGTH"), dst_sym), min_args);
		for (i = 0; i < nseq; i++)
			min_args = cons(ps[i].cnt_sym, min_args);
		min_args = nreverse(min_args);
		binds = cons(list2(cnt_sym, CDR(min_args) == NIL ? CAR(min_args) : cons(cl_sym("MIN"), min_args)), binds);
	}
	ivar = make_symbol("SI");
	if (any_filter) {
		L out_sym = make_symbol("SO"), dlen = is_into ? make_symbol("SDL") : NIL;
		L fe = make_symbol("FE"), call_val, body, loop;
		if (is_into)
			binds = cons(list2(dlen, list2(cl_sym("LENGTH"), dst_sym)), binds);
		binds = cons(list2(out_sym, mk_int64(0)), binds);
		call_val = seq_apply_fn(fn, list1(fe), form);
		body = is_into
			   ? list3(cl_sym("IF"), list3(cl_sym("<"), out_sym, dlen),
				   list3(cl_sym("PROGN"),
					 list3(cl_sym("SETF"), list3(cl_sym("AREF"), dst_sym, out_sym), call_val),
					 list3(cl_sym("SETQ"), out_sym,
					       list3(cl_sym("LDB"), list3(cl_sym("BYTE"), mk_int64(32), mk_int64(0)),
						     list3(cl_sym("+"), out_sym, mk_int64(1))))))
			   : call_val;
		body = seq_wrap_stages(&vs[0], &ps[0], ivar, &fe, body, form);
		loop = list3(cl_sym("DOTIMES"), list2(ivar, cnt_sym), body);
		return copy_loc(list3(cl_sym("LET*"), nreverse(binds),
				      is_into ? list3(cl_sym("PROGN"), loop, dst_sym) : list3(cl_sym("PROGN"), loop, NIL)),
				form);
	}
	{
		L args = NIL, body, loop;
		for (i = 0; i < nseq; i++) {
			elem_syms[i] = make_symbol("FE");
			args = cons(elem_syms[i], args);
		}
		body = seq_apply_fn(fn, nreverse(args), form);
		if (is_into && SYMBOLP(dst_expr) && tree_has(body, dst_expr))
			emit_lanes = 0;
		if (is_into)
			body = list3(cl_sym("SETF"), list3(cl_sym("AREF"), dst_sym, ivar), body);
		for (i = nseq - 1; i >= 0; i--)
			body = seq_wrap_stages(&vs[i], &ps[i], ivar, &elem_syms[i], body, form);
		if (emit_lanes && pg_exits(body, c->fenv, NIL, NIL, 0))
			emit_lanes = 0;
		if (emit_lanes) {
			L indep_decl = list2(cl_sym("DECLARE"), list2(sym_in("CORE", "INDEPENDENT"), intern(":LANES")));
			loop = list4(cl_sym("DOTIMES"), list2(ivar, cnt_sym), indep_decl, body);
		} else {
			loop = list3(cl_sym("DOTIMES"), list2(ivar, cnt_sym), body);
		}
		return copy_loc(list3(cl_sym("LET*"), nreverse(binds),
				      is_into ? list3(cl_sym("PROGN"), loop, dst_sym) : list3(cl_sym("PROGN"), loop, NIL)),
				form);
	}
}

/* rewrite REDUCE over a fused sequence view */
static L seq_rewrite_reduce(fctx *c, L form)
{
	L a = CDR(form), fn, seq_expr, kws;
	int has_iv = 0, has_key = 0, has_fe = 0, has_st = 0, has_en = 0, from_end;
	L iv_expr, key_expr, fe_expr, st_expr, en_expr;
	seq_view v;
	seq_loop_prep p;
	L binds = NIL, acc_sym, ivar, fe_sym, step, body, loop;
	if (list_length(a) < 2)
		ctil_error(form, "REDUCE expects at least 2 arguments");
	fn = car(a);
	seq_expr = car(CDR(a));
	kws = CDR(CDR(a));
	seq_check_kws(kws, SEQ_KW_KEY | SEQ_KW_START | SEQ_KW_END | SEQ_KW_FROM_END | SEQ_KW_INITIAL_VALUE, "REDUCE",
		      form);
	iv_expr = seq_kw_get(kws, NV(k_INITIAL_VALUE), &has_iv);
	key_expr = seq_kw_get(kws, NV(k_KEY), &has_key);
	fe_expr = seq_kw_get(kws, NV(k_FROM_END), &has_fe);
	st_expr = seq_kw_get(kws, NV(k_START), &has_st);
	en_expr = seq_kw_get(kws, NV(k_END), &has_en);
	if (has_key && seq_is_nil_designator(key_expr))
		has_key = 0;
	from_end = has_fe ? seq_const_bool(fe_expr, ":FROM-END", "REDUCE", form) : 0;
	if (!seq_parse_view(c, seq_expr, c->fenv, &v, 1, 0))
		return ABSENT;
	if (has_st || has_en) {
		if (!seq_apply_slice(&v, has_st ? st_expr : ABSENT, has_en ? en_expr : ABSENT, c->fenv, form, 1, NULL))
			return ABSENT;
	}
	if (from_end) {
		if (!seq_stages_pure(&v, c->fenv))
			ctil_error(form, "REDUCE :FROM-END on a view with impure stages is not supported");
		v.rev ^= 1;
	}
	if (has_key) {
		if (v.nstages >= 16)
			return ABSENT;
		v.stages[v.nstages].kind = SEQ_ST_MAP;
		v.stages[v.nstages].fn = key_expr;
		v.stages[v.nstages].key = ABSENT;
		v.nstages++;
	}
	if (has_iv && (v.nstages > 0 || v.rev != 0 || v.has_slice) && !seq_expr_pure(c, iv_expr))
		ctil_error(form, "REDUCE with impure :INITIAL-VALUE over a transformed sequence view is not supported");
	seq_append_rev_binds(&binds, v.pre_binds);
	seq_prep_view(&v, &p);
	seq_append_rev_binds(&binds, p.binds);
	acc_sym = make_symbol("RA");
	ivar = make_symbol("RI");
	fe_sym = make_symbol("FE");
	if (has_iv) {
		binds = cons(list2(acc_sym, iv_expr), binds);
		step = list3(cl_sym("SETQ"), acc_sym,
			     seq_apply_fn(fn, from_end ? list2(fe_sym, acc_sym) : list2(acc_sym, fe_sym), form));
		body = seq_wrap_stages(&v, &p, ivar, &fe_sym, step, form);
		loop = list3(cl_sym("DOTIMES"), list3(ivar, p.cnt_sym, acc_sym), body);
	} else {
		L empty_id = seq_zero_arg_id(fn);
		L empty_expr = empty_id != ABSENT
				   ? empty_id
				   : copy_loc(list2(cl_sym("%SEQ-TRAP"),
						    mk_str("REDUCE of empty sequence without :INITIAL-VALUE", 45)),
					      form);
		if (!seq_has_filter(&v)) {
			/* initialize acc directly from element 0 so float/struct element types join cleanly */
			L fe0 = make_symbol("F0");
			L elem0 = seq_wrap_stages(&v, &p, mk_int64(0), &fe0, fe0, form);
			L idx1 = list3(cl_sym("+"), ivar, mk_int64(1));
			step = list3(cl_sym("SETQ"), acc_sym,
				     seq_apply_fn(fn, from_end ? list2(fe_sym, acc_sym) : list2(acc_sym, fe_sym), form));
			body = seq_wrap_stages(&v, &p, idx1, &fe_sym, step, form);
			loop = list4(cl_sym("IF"), list3(cl_sym("="), p.cnt_sym, mk_int64(0)), empty_expr,
				     list3(cl_sym("LET"), list1(list2(acc_sym, elem0)),
					   list3(cl_sym("DOTIMES"),
						 list3(ivar, list3(cl_sym("-"), p.cnt_sym, mk_int64(1)), acc_sym),
						 body)));
		} else {
			L has_sym = make_symbol("RH");
			binds = cons(list2(acc_sym, empty_id != ABSENT ? empty_id : mk_int64(0)), binds);
			binds = cons(list2(has_sym, NIL), binds);
			step = list4(cl_sym("IF"), has_sym,
				     list3(cl_sym("SETQ"), acc_sym,
					   seq_apply_fn(fn, from_end ? list2(fe_sym, acc_sym) : list2(acc_sym, fe_sym),
							form)),
				     list3(cl_sym("PROGN"), list3(cl_sym("SETQ"), acc_sym, fe_sym),
					   list3(cl_sym("SETQ"), has_sym, T)));
			body = seq_wrap_stages(&v, &p, ivar, &fe_sym, step, form);
			loop = list3(cl_sym("DOTIMES"),
				     list3(ivar, p.cnt_sym, list4(cl_sym("IF"), has_sym, acc_sym, empty_expr)), body);
		}
	}
	return copy_loc(list3(cl_sym("LET*"), nreverse(binds), loop), form);
}

/* rewrite COUNT-IF / COUNT-IF-NOT over a fused view (supports :KEY, :START, :END, :FROM-END) */
static L seq_rewrite_count(fctx *c, L form, int invert)
{
	L a = CDR(form), pred, seq_expr, kws;
	int has_key = 0, has_st = 0, has_en = 0, has_fe = 0, from_end;
	L key_expr, st_expr, en_expr, fe_expr;
	seq_view v;
	seq_loop_prep p;
	L binds = NIL, cnt_sym, ivar, fe_sym, arg, test, step, body, loop;
	const char *opname = invert ? "COUNT-IF-NOT" : "COUNT-IF";
	if (list_length(a) < 2)
		ctil_error(form, "%s expects at least 2 arguments", opname);
	pred = car(a);
	seq_expr = car(CDR(a));
	kws = CDR(CDR(a));
	seq_check_kws(kws, SEQ_KW_KEY | SEQ_KW_START | SEQ_KW_END | SEQ_KW_FROM_END, opname, form);
	key_expr = seq_kw_get(kws, NV(k_KEY), &has_key);
	st_expr = seq_kw_get(kws, NV(k_START), &has_st);
	en_expr = seq_kw_get(kws, NV(k_END), &has_en);
	fe_expr = seq_kw_get(kws, NV(k_FROM_END), &has_fe);
	if (has_key && seq_is_nil_designator(key_expr))
		has_key = 0;
	from_end = has_fe ? seq_const_bool(fe_expr, ":FROM-END", opname, form) : 0;
	if (!seq_parse_view(c, seq_expr, c->fenv, &v, 1, 0))
		return ABSENT;
	if (has_st || has_en) {
		if (!seq_apply_slice(&v, has_st ? st_expr : ABSENT, has_en ? en_expr : ABSENT, c->fenv, form, 1, NULL))
			return ABSENT;
	}
	if (from_end) {
		if (!seq_stages_pure(&v, c->fenv))
			ctil_error(form, "%s :FROM-END on a view with impure stages is not supported", opname);
		v.rev ^= 1;
	}
	seq_append_rev_binds(&binds, v.pre_binds);
	seq_prep_view(&v, &p);
	seq_append_rev_binds(&binds, p.binds);
	cnt_sym = make_symbol("CC");
	ivar = make_symbol("CI");
	fe_sym = make_symbol("FE");
	binds = cons(list2(cnt_sym, mk_int64(0)), binds);
	arg = has_key ? seq_apply_fn(key_expr, list1(fe_sym), form) : fe_sym;
	test = seq_apply_fn(pred, list1(arg), form);
	if (invert)
		test = list2(cl_sym("NOT"), test);
	step = list3(cl_sym("IF"), test,
		     list3(cl_sym("SETQ"), cnt_sym,
			   list3(cl_sym("LDB"), list3(cl_sym("BYTE"), mk_int64(32), mk_int64(0)),
				 list3(cl_sym("+"), cnt_sym, mk_int64(1)))));
	body = seq_wrap_stages(&v, &p, ivar, &fe_sym, step, form);
	loop = list3(cl_sym("DOTIMES"), list3(ivar, p.cnt_sym, cnt_sym), body);
	return copy_loc(list3(cl_sym("LET*"), nreverse(binds), loop), form);
}

/* rewrite SOME / EVERY over 1..4 fused views */
static L seq_rewrite_quant(fctx *c, L form, int is_every)
{
	L a = CDR(form), pred = car(a), seqs = cdr(a);
	seq_view vs[4];
	seq_loop_prep ps[4];
	L binds = NIL, cnt_sym, ivar, blk, elem_syms[4], min_args = NIL, args = NIL, test, body;
	int nseq = 0, i, any_filter = 0;
	if (list_length(a) < 2)
		ctil_error(form, "%s expects at least 2 arguments", is_every ? "EVERY" : "SOME");
	for (; CONSP(seqs); seqs = CDR(seqs)) {
		if (nseq >= 4)
			ctil_error(form, "SOME/EVERY supports at most 4 input sequences");
		if (!seq_parse_view(c, CAR(seqs), c->fenv, &vs[nseq], 1, 0))
			return ABSENT;
		if (!seq_stages_pure(&vs[nseq], c->fenv))
			ctil_error(form, "%s on a view with impure stages is not supported", is_every ? "EVERY" : "SOME");
		if (seq_has_filter(&vs[nseq]))
			any_filter = 1;
		nseq++;
	}
	if (nseq == 0 || (any_filter && nseq > 1))
		return ABSENT;
	for (i = 0; i < nseq; i++) {
		seq_append_rev_binds(&binds, vs[i].pre_binds);
		seq_prep_view(&vs[i], &ps[i]);
		seq_append_rev_binds(&binds, ps[i].binds);
		min_args = cons(ps[i].cnt_sym, min_args);
	}
	min_args = nreverse(min_args);
	cnt_sym = make_symbol("QN");
	binds = cons(list2(cnt_sym, CDR(min_args) == NIL ? CAR(min_args) : cons(cl_sym("MIN"), min_args)), binds);
	ivar = make_symbol("QI");
	blk = make_symbol("QB");
	for (i = 0; i < nseq; i++) {
		elem_syms[i] = make_symbol("FE");
		args = cons(elem_syms[i], args);
	}
	test = seq_apply_fn(pred, nreverse(args), form);
	body = is_every ? list4(cl_sym("IF"), test, NIL, list3(cl_sym("RETURN-FROM"), blk, NIL))
			: list3(cl_sym("IF"), test, list3(cl_sym("RETURN-FROM"), blk, T));
	for (i = nseq - 1; i >= 0; i--)
		body = seq_wrap_stages(&vs[i], &ps[i], ivar, &elem_syms[i], body, form);
	return copy_loc(list3(cl_sym("LET*"), nreverse(binds),
			      list3(cl_sym("BLOCK"), blk,
				    list3(cl_sym("DOTIMES"), list3(ivar, cnt_sym, is_every ? T : NIL), body))),
			form);
}

/* rewrite FIND-IF/NOT and POSITION-IF/NOT over a fused view, with explicit not-found FALLBACK
 * (or boolean hit/miss result when BOOL_MODE is nonzero) */
static L seq_rewrite_find_pos(fctx *c, L form, int is_pos, int invert, L fallback, int bool_mode)
{
	L a = CDR(form), pred, seq_expr, kws;
	int has_key = 0, has_fe = 0, has_st = 0, has_en = 0, from_end, filtered;
	L key_expr, fe_expr, st_expr, en_expr, c_start = mk_int64(0);
	seq_view v;
	seq_loop_prep p;
	L binds = NIL, ivar, blk, fe_sym, arg, test, ret_val, step, body;
	const char *opname = is_pos ? (invert ? "POSITION-IF-NOT" : "POSITION-IF")
				    : (invert ? "FIND-IF-NOT" : "FIND-IF");
	if (list_length(a) < 2)
		ctil_error(form, "%s expects at least 2 arguments", opname);
	pred = car(a);
	seq_expr = car(CDR(a));
	kws = CDR(CDR(a));
	seq_check_kws(kws, SEQ_KW_KEY | SEQ_KW_START | SEQ_KW_END | SEQ_KW_FROM_END, opname, form);
	key_expr = seq_kw_get(kws, NV(k_KEY), &has_key);
	fe_expr = seq_kw_get(kws, NV(k_FROM_END), &has_fe);
	st_expr = seq_kw_get(kws, NV(k_START), &has_st);
	en_expr = seq_kw_get(kws, NV(k_END), &has_en);
	if (has_key && seq_is_nil_designator(key_expr))
		has_key = 0;
	from_end = has_fe ? seq_const_bool(fe_expr, ":FROM-END", opname, form) : 0;
	if (!seq_parse_view(c, seq_expr, c->fenv, &v, 1, 0))
		return ABSENT;
	if (!seq_stages_pure(&v, c->fenv))
		ctil_error(form, "%s on a view with impure stages is not supported", opname);
	filtered = seq_has_filter(&v);
	if (has_st || has_en) {
		if (!seq_apply_slice(&v, has_st ? st_expr : ABSENT, has_en ? en_expr : ABSENT, c->fenv, form, 1,
				     &c_start))
			return ABSENT;
	}
	/* for filtered POSITION-IF :FROM-END T, iterate forward and track the last match's logical
	 * output index so the returned index is 0-based from the start of the filtered sequence */
	if (from_end && !(filtered && is_pos && !bool_mode)) {
		if (!seq_stages_pure(&v, c->fenv))
			ctil_error(form, "%s :FROM-END on a view with impure stages is not supported", opname);
		v.rev ^= 1;
	}
	seq_append_rev_binds(&binds, v.pre_binds);
	seq_prep_view(&v, &p);
	seq_append_rev_binds(&binds, p.binds);
	ivar = make_symbol("FI");
	blk = make_symbol("FB");
	fe_sym = make_symbol("FE");
	arg = has_key ? seq_apply_fn(key_expr, list1(fe_sym), form) : fe_sym;
	test = seq_apply_fn(pred, list1(arg), form);
	if (invert)
		test = list2(cl_sym("NOT"), test);
	if (bool_mode) {
		ret_val = is_pos ? T : list4(cl_sym("IF"), fe_sym, T, NIL);
		step = list3(cl_sym("IF"), test, list3(cl_sym("RETURN-FROM"), blk, ret_val));
		body = seq_wrap_stages(&v, &p, ivar, &fe_sym, step, form);
		return copy_loc(list3(cl_sym("LET*"), nreverse(binds),
				      list3(cl_sym("BLOCK"), blk,
					    list3(cl_sym("DOTIMES"), list3(ivar, p.cnt_sym, NIL), body))),
				form);
	}
	if (is_pos) {
		if (filtered) {
			L pos_sym = make_symbol("FP");
			binds = cons(list2(pos_sym, mk_int64(0)), binds);
			if (from_end) {
				L found_sym = make_symbol("FF"), ans_sym = make_symbol("FA");
				binds = cons(list2(found_sym, NIL), binds);
				binds = cons(list2(ans_sym, mk_int64(0)), binds);
				step = list3(cl_sym("PROGN"),
					     list3(cl_sym("IF"), test,
						   list3(cl_sym("PROGN"), list3(cl_sym("SETQ"), ans_sym, pos_sym),
							 list3(cl_sym("SETQ"), found_sym, T))),
					     list3(cl_sym("SETQ"), pos_sym, list3(cl_sym("+"), pos_sym, mk_int64(1))));
				body = seq_wrap_stages(&v, &p, ivar, &fe_sym, step, form);
				return copy_loc(list3(cl_sym("LET*"), nreverse(binds),
						      list3(cl_sym("DOTIMES"),
							    list3(ivar, p.cnt_sym,
								  list4(cl_sym("IF"), found_sym, ans_sym, fallback)),
							    body)),
						form);
			}
			ret_val = pos_sym;
			step = list3(cl_sym("PROGN"),
				     list3(cl_sym("IF"), test, list3(cl_sym("RETURN-FROM"), blk, ret_val)),
				     list3(cl_sym("SETQ"), pos_sym, list3(cl_sym("+"), pos_sym, mk_int64(1))));
		} else {
			/* sequence-relative index in input sequence:
			 *   forward:  c_start + fi
			 *   from-end: (c_start + cnt) - 1 - fi */
			if (from_end) {
				L end_rel = has_st ? list3(cl_sym("+"), c_start, p.cnt_sym) : p.cnt_sym;
				ret_val = list4(cl_sym("-"), end_rel, mk_int64(1), ivar);
			} else if (has_st) {
				ret_val = list3(cl_sym("+"), c_start, ivar);
			} else {
				ret_val = ivar;
			}
			step = list3(cl_sym("IF"), test, list3(cl_sym("RETURN-FROM"), blk, ret_val));
		}
	} else {
		step = list3(cl_sym("IF"), test,
			     list3(cl_sym("RETURN-FROM"), blk, list4(cl_sym("IF"), fe_sym, fe_sym, fallback)));
	}
	body = seq_wrap_stages(&v, &p, ivar, &fe_sym, step, form);
	return copy_loc(list3(cl_sym("LET*"), nreverse(binds),
			      list3(cl_sym("BLOCK"), blk,
				    list3(cl_sym("DOTIMES"), list3(ivar, p.cnt_sym, fallback), body))),
			form);
}

/* rewrite CORE:SCAN-INTO over a fused view (supports (reverse src) for zero-alloc suffix scan) */
static L seq_rewrite_scan_into(fctx *c, L form)
{
	L a = CDR(form), dst_expr, fn, seq_expr, kws;
	int has_iv = 0, has_inc = 0, inclusive, filtered;
	L iv_expr, inc_expr;
	seq_view v;
	seq_loop_prep p;
	L binds = NIL, dst_sym, acc_sym, ivar, fe_sym, out_sym = NIL, dlen = NIL, cnt_sym, step, body, loop;
	if (list_length(a) < 3)
		ctil_error(form, "SCAN-INTO expects at least 3 arguments");
	dst_expr = car(a);
	fn = car(CDR(a));
	seq_expr = car(CDR(CDR(a)));
	kws = CDR(CDR(CDR(a)));
	seq_check_kws(kws, SEQ_KW_INITIAL_VALUE | SEQ_KW_INCLUSIVE, "SCAN-INTO", form);
	iv_expr = seq_kw_get(kws, NV(k_INITIAL_VALUE), &has_iv);
	inc_expr = seq_kw_get(kws, NV(k_INCLUSIVE), &has_inc);
	inclusive = has_inc ? seq_const_bool(inc_expr, ":INCLUSIVE", "SCAN-INTO", form) : 0;
	/* evaluate dst_expr BEFORE seq_expr */
	if (SYMBOLP(dst_expr))
		dst_sym = dst_expr;
	else {
		dst_sym = make_symbol("SD");
		binds = cons(list2(dst_sym, dst_expr), binds);
	}
	if (!seq_parse_view(c, seq_expr, c->fenv, &v, 1, 0))
		return ABSENT;
	filtered = seq_has_filter(&v);
	if (seq_same_place(dst_expr, v.base_expr) && (v.rev != 0 || v.has_slice || filtered))
		ctil_error(form, "SCAN-INTO destination aliases input sequence with non-identity indexing");
	if (has_iv && (v.nstages > 0 || v.rev != 0 || v.has_slice) && !seq_expr_pure(c, iv_expr))
		ctil_error(form,
			   "SCAN-INTO with impure :INITIAL-VALUE over a transformed sequence view is not supported");
	seq_append_rev_binds(&binds, v.pre_binds);
	if (!seq_same_place(dst_expr, v.base_expr) && !seq_provably_disjoint(c, dst_expr, v.base_expr) &&
	    (v.rev != 0 || v.has_slice || filtered)) {
		L achk = make_symbol("SA");
		binds = cons(list2(achk, copy_loc(list3(cl_sym("%SEQ-NO-ALIAS"), dst_sym, v.base_sym), form)), binds);
	}
	seq_prep_view(&v, &p);
	seq_append_rev_binds(&binds, p.binds);
	acc_sym = make_symbol("SA");
	ivar = make_symbol("SI");
	fe_sym = make_symbol("FE");
	binds = cons(list2(acc_sym, has_iv ? iv_expr : mk_int64(0)), binds);
	if (filtered) {
		out_sym = make_symbol("SO");
		dlen = make_symbol("SDL");
		binds = cons(list2(dlen, list2(cl_sym("LENGTH"), dst_sym)), binds);
		binds = cons(list2(out_sym, mk_int64(0)), binds);
		cnt_sym = p.cnt_sym;
		step = inclusive
			   ? list3(cl_sym("IF"), list3(cl_sym("<"), out_sym, dlen),
				   list4(cl_sym("PROGN"),
					 list3(cl_sym("SETQ"), acc_sym, seq_apply_fn(fn, list2(acc_sym, fe_sym), form)),
					 list3(cl_sym("SETF"), list3(cl_sym("AREF"), dst_sym, out_sym), acc_sym),
					 list3(cl_sym("SETQ"), out_sym, list3(cl_sym("+"), out_sym, mk_int64(1)))))
			   : list3(cl_sym("IF"), list3(cl_sym("<"), out_sym, dlen),
				   list4(cl_sym("PROGN"),
					 list3(cl_sym("SETF"), list3(cl_sym("AREF"), dst_sym, out_sym), acc_sym),
					 list3(cl_sym("SETQ"), acc_sym, seq_apply_fn(fn, list2(acc_sym, fe_sym), form)),
					 list3(cl_sym("SETQ"), out_sym, list3(cl_sym("+"), out_sym, mk_int64(1)))));
	} else {
		cnt_sym = make_symbol("SC");
		binds = cons(list2(cnt_sym, list3(cl_sym("MIN"), list2(cl_sym("LENGTH"), dst_sym), p.cnt_sym)), binds);
		step = inclusive
			   ? list3(cl_sym("PROGN"),
				   list3(cl_sym("SETQ"), acc_sym, seq_apply_fn(fn, list2(acc_sym, fe_sym), form)),
				   list3(cl_sym("SETF"), list3(cl_sym("AREF"), dst_sym, ivar), acc_sym))
			   : list3(cl_sym("PROGN"),
				   list3(cl_sym("SETF"), list3(cl_sym("AREF"), dst_sym, ivar), acc_sym),
				   list3(cl_sym("SETQ"), acc_sym, seq_apply_fn(fn, list2(acc_sym, fe_sym), form)));
	}
	body = seq_wrap_stages(&v, &p, ivar, &fe_sym, step, form);
	loop = list3(cl_sym("DOTIMES"), list3(ivar, cnt_sym, acc_sym), body);
	return copy_loc(list3(cl_sym("LET*"), nreverse(binds), loop), form);
}

/* rewrite NREVERSE on an array as an in-place 2-pointer swap loop (0 allocations) */
static L seq_rewrite_nreverse(L form)
{
	L arr_expr, arr_sym, binds = NIL, n_sym, half_sym, i_sym, j_sym, tmp_sym, body, loop;
	if (list_length(CDR(form)) != 1)
		ctil_error(form, "NREVERSE expects 1 argument");
	arr_expr = car(CDR(form));
	if (SYMBOLP(arr_expr))
		arr_sym = arr_expr;
	else {
		arr_sym = make_symbol("NR");
		binds = cons(list2(arr_sym, arr_expr), binds);
	}
	n_sym = make_symbol("NN");
	half_sym = make_symbol("NH");
	i_sym = make_symbol("NI");
	j_sym = make_symbol("NJ");
	tmp_sym = make_symbol("NT");
	binds = cons(list2(n_sym, list2(cl_sym("LENGTH"), arr_sym)), binds);
	binds = cons(list2(half_sym, list3(cl_sym("ASH"), n_sym, mk_int64(-1))), binds);
	body = list3(cl_sym("LET*"),
		     list2(list2(j_sym, list4(cl_sym("-"), n_sym, mk_int64(1), i_sym)),
			   list2(tmp_sym, list3(cl_sym("AREF"), arr_sym, i_sym))),
		     list3(cl_sym("PROGN"),
			   list3(cl_sym("SETF"), list3(cl_sym("AREF"), arr_sym, i_sym),
				 list3(cl_sym("AREF"), arr_sym, j_sym)),
			   list3(cl_sym("SETF"), list3(cl_sym("AREF"), arr_sym, j_sym), tmp_sym)));
	loop = list3(cl_sym("DOTIMES"), list3(i_sym, half_sym, arr_sym), body);
	return copy_loc(list3(cl_sym("LET*"), nreverse(binds), loop), form);
}

int seq_is_find_pos(L x, int *is_pos, int *invert)
{
	L op;
	if (!CONSP(x) || !SYMBOLP(CAR(x)))
		return 0;
	op = CAR(x);
	if (seq_cl_op(op, NV(POSITION_IF)) || seq_cl_op(op, NV(POSITION_IF_NOT))) {
		*is_pos = 1;
		*invert = seq_cl_op(op, NV(POSITION_IF_NOT));
		return 1;
	}
	if (seq_cl_op(op, NV(FIND_IF)) || seq_cl_op(op, NV(FIND_IF_NOT))) {
		*is_pos = 0;
		*invert = seq_cl_op(op, NV(FIND_IF_NOT));
		return 1;
	}
	return 0;
}

/* intercept (OR (POSITION-IF/FIND-IF ...) fallback) */
L seq_or_rewrite(fctx *c, L form)
{
	L a = CDR(form), first, rest, r;
	int is_pos = 0, invert = 0;
	if (!CONSP(a) || !CONSP(CDR(a)))
		return ABSENT;
	first = CAR(a);
	if (!seq_is_find_pos(first, &is_pos, &invert))
		return ABSENT;
	if ((r = memo_get(form, MEMO_SEQ_OR)) != ABSENT)
		return r == NIL ? ABSENT : r;
	memo_put(form, MEMO_SEQ_OR, NIL);
	rest = CDR(CDR(a)) == NIL ? CAR(CDR(a)) : cons(cl_sym("OR"), CDR(a));
	r = seq_rewrite_find_pos(c, first, is_pos, invert, rest, 0);
	if (r != ABSENT)
		memo_put(form, MEMO_SEQ_OR, r);
	return r;
}

/* memoized boolean test rewrite for (IF/NOT/NULL (POSITION-IF/FIND-IF ...) ...) */
L seq_find_pos_bool_memo(fctx *c, L expr, int is_pos, int invert)
{
	L r = memo_get(expr, MEMO_SEQ_IF);
	if (r != ABSENT)
		return r == NIL ? ABSENT : r;
	memo_put(expr, MEMO_SEQ_IF, NIL);
	r = seq_rewrite_find_pos(c, expr, is_pos, invert, NIL, 1);
	if (r != ABSENT)
		memo_put(expr, MEMO_SEQ_IF, r);
	return r;
}

/* the sequence views' own primitives, and the functions of a sequence, as fused loops */
cv lw_seq_prim(fctx *c, L form, int want, int *handled)
{
	L op = CAR(form), a = CDR(form);
	nview nv = SYM_NV(op);
	/* internal sequence bounds check, alias check, and trap emitted by sequence view lowering */
	if (NV_EQ(nv, NV(pct_SEQ_TRAP))) {
		L msg = car(a);
		emit(c, PFX "trap(%s, %s);", STRP(msg) ? c_string(msg) : "\"sequence error\"", where(form));
		return CV("0", lt_k(LT_BOT));
	}
	if (NV_EQ(nv, NV(pct_SEQ_NO_ALIAS))) {
		cv x = lw(c, car(a), 1), y = lw(c, car(CDR(a)), 1);
		if (x.t->k != LT_ARRAY || y.t->k != LT_ARRAY)
			ctil_error(form, "%%SEQ-NO-ALIAS expects array operands");
		emit(c, "if ((const void *)(%s) == (const void *)(%s)) " PFX
			"trap(\"sequence destination aliases input\", %s);",
		     x.e, y.e, where(form));
		return CV("0u", lt_int(0, 1));
	}
	if (NV_EQ(nv, NV(pct_SEQ_BOUNDS))) {
		L sf = car(a), ef = car(CDR(a)), lf = car(CDR(CDR(a)));
		iv ks, ke, kl;
		cv s = materialise(c, lw(c, sf, 1));
		cv e = materialise(c, lw(c, ef, 1));
		cv l = materialise(c, lw(c, lf, 1));
		if (s.t->k != LT_INT || e.t->k != LT_INT || l.t->k != LT_INT || s.t->bits > 64 || e.t->bits > 64 ||
		    l.t->bits > 64)
			ctil_error(form, "sequence bounds must be 64-bit integers");
		if (const_int(c, sf, &ks) && const_int(c, ef, &ke) && const_int(c, lf, &kl) && iv_fits_i64(ks) &&
		    iv_fits_i64(ke) && iv_fits_i64(kl)) {
			int64_t sv = iv_to_i64(ks), ev = iv_to_i64(ke), lv = iv_to_i64(kl);
			if (sv < 0 || ev < sv || ev > lv)
				emit(c, PFX "trap(\"sequence bounds out of range\", %s);", where(form));
			return CV("0u", lt_int(0, 1));
		}
		{
			sbuf cond = {0, 0, 0};
			int any = 0;
			if (s.t->sgn) {
				sb_printf(&cond, "((int64_t)(%s) < 0)", s.e);
				any = 1;
			}
			if (e.t->sgn) {
				if (any)
					sb_add(&cond, " || ");
				sb_printf(&cond, "((int64_t)(%s) < 0)", e.e);
				any = 1;
			}
			if (any)
				sb_add(&cond, " || ");
			sb_printf(&cond, "((uint64_t)(%s) > (uint64_t)(%s)) || ((uint64_t)(%s) > (uint64_t)(%s))", s.e,
				  e.e, e.e, l.e);
			emit(c, "if (%s) " PFX "trap(\"sequence bounds out of range\", %s);", sb_take(&cond),
			     where(form));
		}
		return CV("0u", lt_int(0, 1));
	}
	/* zero-allocation fused CL sequence views and consumers (#5940) */
	if (SYM_HOME(op) == pkg_cl &&
	    (NV_EQ(nv, NV(FIND_IF)) || NV_EQ(nv, NV(FIND_IF_NOT)) || NV_EQ(nv, NV(POSITION_IF)) ||
	     NV_EQ(nv, NV(POSITION_IF_NOT)))) {
		ctil_error(form, "%s may return NIL on miss; wrap in (OR (%s ...) default) or use in an IF/NOT test",
			   SYM_NAME(op), SYM_NAME(op));
	}
	if ((SYM_HOME(op) == pkg_cl &&
	     (NV_EQ(nv, NV(MAP_INTO)) || (NV_EQ(nv, NV(MAP)) && seq_is_nil_designator(car(a))) || NV_EQ(nv, NV(REDUCE)) ||
	      NV_EQ(nv, NV(COUNT_IF)) || NV_EQ(nv, NV(COUNT_IF_NOT)) || NV_EQ(nv, NV(SOME)) || NV_EQ(nv, NV(EVERY)) ||
	      NV_EQ(nv, NV(NREVERSE)))) ||
	    core_sym(op, NV(SCAN_INTO))) {
		L r = memo_get(form, MEMO_SEQ_OP);
		if (r == ABSENT) {
			if (NV_EQ(nv, NV(MAP_INTO)))
				r = seq_rewrite_map(c, form, 1);
			else if (NV_EQ(nv, NV(MAP)))
				r = seq_rewrite_map(c, form, 0);
			else if (NV_EQ(nv, NV(REDUCE)))
				r = seq_rewrite_reduce(c, form);
			else if (NV_EQ(nv, NV(COUNT_IF)) || NV_EQ(nv, NV(COUNT_IF_NOT)))
				r = seq_rewrite_count(c, form, NV_EQ(nv, NV(COUNT_IF_NOT)));
			else if (NV_EQ(nv, NV(SOME)) || NV_EQ(nv, NV(EVERY)))
				r = seq_rewrite_quant(c, form, NV_EQ(nv, NV(EVERY)));
			else if (NV_EQ(nv, NV(NREVERSE)))
				r = seq_rewrite_nreverse(form);
			else
				r = seq_rewrite_scan_into(c, form);
			memo_put(form, MEMO_SEQ_OP, r == ABSENT ? NIL : r);
		} else if (r == NIL)
			r = ABSENT;
		if (r != ABSENT) {
			lowered_as(form, r);
			return lw_tail(c, r, want);
		}
	}
	*handled = 0;
	return CV(NULL, NULL);
}
