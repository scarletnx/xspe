/* promote.c - loop-invariant array elements kept in variables
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "passes.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>


/* ---- loop-invariant array-element scalar promotion (Issue #5319) ----------------
 *
 * Promotes provably loop-invariant, provably disjoint (AREF arr idx) reads and
 * writes out of a DOTIMES loop into typed lexical scalars, writing back modified
 * scalars on every loop exit (normal exit + early RETURN / RETURN-FROM).
 *
 * Soundness & concurrency invariants:
 *   - Never promotes atomic memo arrays, GPU epoch arrays, volatile/host-backed
 *     globals, weak-section globals, or arrays accessed across locks/barriers/waits
 *     or any host / impure function call.
 *   - For any written array: all accesses in the loop must canonicalize to
 *     (same-base + const-offset); any variant index or distinct base bails on
 *     that array. Only distinct global arrays are provably disjoint; any
 *     non-global array alongside another array (when any is written) or any
 *     non-symbol array write bails on all arrays.
 *   - Trap safety: a slot is promoted only if evaluated unconditionally on the
 *     first iteration or statically in-bounds (0 <= const_idx < array_len),
 *     and the promoted loop is guarded by (> nn 0). */

#define MEMO_LSP_RES 27
#define MEMO_LSP_SKIP 28
#define LSP_MAX_BODY_CONSES 4096

static int lsp_sym_in_weak_globals(L sym)
{
	L g;
	for (g = core_value("*CTIL-WEAK-GLOBALS*"); CONSP(g); g = CDR(g))
		if (CONSP(CAR(g)) && CAR(CAR(g)) == sym)
			return 1;
	return 0;
}

static L lsp_elem_type_spec(lt *elem)
{
	if (!elem)
		return ABSENT;
	if (elem->k == LT_F32)
		return cl_sym("SINGLE-FLOAT");
	if (elem->k == LT_F64)
		return cl_sym("DOUBLE-FLOAT");
	if (elem->k == LT_INT && elem->bits >= 1 && elem->bits <= 64)
		return list2(cl_sym(elem->sgn ? "SIGNED-BYTE" : "UNSIGNED-BYTE"), mk_int64(elem->bits));
	return ABSENT;
}

static int lsp_arr_ok(fctx *c, L sym, lt **elem_out, int64_t *len_out, int *is_glob_out)
{
	var *v;
	lt *t = NULL;
	int is_glob = 0;
	if (!SYMBOLP(sym))
		return 0;
	if (indep_is_memo_arr(c, sym, c->fenv) || gpu_epoch_of_form(c, sym, c->fenv))
		return 0;
	v = find_var(c, sym);
	if (v) {
		if (!v->t || v->t->k != LT_ARRAY)
			return 0;
		t = v->t;
	} else if ((SYM_FLAGS(sym) & SF_SPECIAL) && !(SYM_FLAGS(sym) & SF_CONST)) {
		gvar *g;
		if (lsp_sym_in_weak_globals(sym))
			return 0;
		g = get_gvar(sym, sym);
		if (!g || !g->t || g->t->k != LT_ARRAY || g->is_host_var || g->is_volatile)
			return 0;
		t = g->t;
		is_glob = 1;
	} else
		return 0;
	if (!t->elem || lsp_elem_type_spec(t->elem) == ABSENT)
		return 0;
	*elem_out = t->elem;
	*len_out = t->ne ? -1 : (int64_t)t->n;
	*is_glob_out = is_glob;
	return 1;
}

static int lsp_is_pure_prim(nview nv)
{
	return NV_EQ(nv, NV(plus)) || NV_EQ(nv, NV(minus)) || NV_EQ(nv, NV(star)) || NV_EQ(nv, NV(slash)) ||
	       NV_EQ(nv, NV(1_plus)) || NV_EQ(nv, NV(1_minus)) || NV_EQ(nv, NV(ASH)) || NV_EQ(nv, NV(LOGAND)) ||
	       NV_EQ(nv, NV(LOGIOR)) || NV_EQ(nv, NV(LOGXOR)) || NV_EQ(nv, NV(LOGNOT)) || NV_EQ(nv, NV(LOGTEST)) ||
	       NV_EQ(nv, NV(LOGBITP)) || NV_EQ(nv, NV(LOGCOUNT)) || NV_EQ(nv, NV(INTEGER_LENGTH)) ||
	       NV_EQ(nv, NV(MOD)) || NV_EQ(nv, NV(REM)) || NV_EQ(nv, NV(TRUNCATE)) || NV_EQ(nv, NV(FLOOR)) ||
	       NV_EQ(nv, NV(CEILING)) || NV_EQ(nv, NV(ABS)) || NV_EQ(nv, NV(MIN)) || NV_EQ(nv, NV(MAX)) ||
	       NV_EQ(nv, NV(eq)) || NV_EQ(nv, NV(slash_eq)) || NV_EQ(nv, NV(lt)) || NV_EQ(nv, NV(lt_eq)) ||
	       NV_EQ(nv, NV(gt)) || NV_EQ(nv, NV(gt_eq)) || NV_EQ(nv, NV(EQ)) || NV_EQ(nv, NV(EQL)) ||
	       NV_EQ(nv, NV(NOT)) || NV_EQ(nv, NV(NULL)) || NV_EQ(nv, NV(ZEROP)) || NV_EQ(nv, NV(PLUSP)) ||
	       NV_EQ(nv, NV(MINUSP)) || NV_EQ(nv, NV(EVENP)) || NV_EQ(nv, NV(ODDP)) || NV_EQ(nv, NV(FLOAT)) ||
	       NV_EQ(nv, NV(LDB)) || NV_EQ(nv, NV(BYTE)) || NV_EQ(nv, NV(DPB)) || NV_EQ(nv, NV(EXPT)) ||
	       NV_EQ(nv, NV(SQRT)) || NV_EQ(nv, NV(VALUES)) || NV_EQ(nv, NV(LENGTH)) ||
	       NV_EQ(nv, NV(ARRAY_TOTAL_SIZE));
}

static int lsp_params_pure(L params, L fenv, L visited, int depth, L *bound_out)
{
	L p, bound = NIL;
	if (depth > 48)
		return 0;
	for (p = params; CONSP(p); p = CDR(p)) {
		L spec = CAR(p);
		if (SYMBOLP(spec)) {
			if (SYM_NAME(spec)[0] != '&')
				bound = cons(spec, bound);
		} else if (CONSP(spec)) {
			L var = CAR(spec);
			if (CONSP(var) && CONSP(CDR(var)))
				var = CAR(CDR(var)); /* ((:kw var) init [svar]) */
			if (CONSP(CDR(spec)) &&
			    !lsp_pure_form(CAR(CDR(spec)), fenv, bound, visited, depth + 1))
				return 0;
			if (SYMBOLP(var))
				bound = cons(var, bound);
			if (CONSP(CDR(spec)) && CONSP(CDR(CDR(spec))) && SYMBOLP(CAR(CDR(CDR(spec)))))
				bound = cons(CAR(CDR(CDR(spec))), bound);
		}
	}
	if (SYMBOLP(p) && p != NIL)
		bound = cons(p, bound);
	if (bound_out)
		*bound_out = bound;
	return 1;
}

static int lsp_pure_list(L forms, L fenv, L bound, L visited, int depth)
{
	for (; CONSP(forms); forms = CDR(forms))
		if (!lsp_pure_form(CAR(forms), fenv, bound, visited, depth))
			return 0;
	return 1;
}

int lsp_pure_form(L form, L fenv, L bound, L visited, int depth)
{
	L op, a, m;
	nview nv;
	if (depth > 48)
		return 0;
	if (!CONSP(form)) {
		if (!SYMBOLP(form) || form == T || form == NIL || is_keyword(form))
			return 1;
		if (vf_memq(form, bound))
			return 1;
		if ((SYM_FLAGS(form) & SF_CONST) && (SYM_FLAGS(form) & SF_BOUND))
			return 1;
		return 0; /* free global variable */
	}
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op))
		return 0;
	nv = SYM_NV(op);
	if (op == S_QUOTE || op == S_DECLARE)
		return 1;
	if (core_sym(op, NV(WEAK_SECTION)) || NV_EQ(nv, NV(STRONGLY)))
		return 0;
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (NV_EQ(nv, NV(SETQ))) {
			for (; CONSP(a) && CONSP(CDR(a)); a = CDR(CDR(a))) {
				if (!vf_memq(CAR(a), bound))
					return 0;
				if (!lsp_pure_form(CAR(CDR(a)), fenv, bound, visited, depth + 1))
					return 0;
			}
			return 1;
		}
		if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
			L b, nb = bound;
			for (b = car(a); CONSP(b); b = CDR(b)) {
				L x = CAR(b);
				if (CONSP(x) &&
				    !lsp_pure_form(car(CDR(x)), fenv, NV_EQ(nv, NV(LET_star)) ? nb : bound, visited,
						   depth + 1))
					return 0;
				nb = cons(CONSP(x) ? CAR(x) : x, nb);
			}
			return lsp_pure_list(cdr(a), fenv, nb, visited, depth + 1);
		}
		if (NV_EQ(nv, NV(MULTIPLE_VALUE_BIND)))
			return lsp_pure_form(car(CDR(a)), fenv, bound, visited, depth + 1) &&
			       lsp_pure_list(CDR(CDR(a)), fenv, vf_bind_ll(car(a), bound), visited, depth + 1);
		if (NV_EQ(nv, NV(MACROLET)))
			return lsp_pure_list(cdr(a), fenv_add_macrolet(car(a), fenv), bound, visited, depth + 1);
		if (NV_EQ(nv, NV(BLOCK)) || NV_EQ(nv, NV(RETURN_FROM)) || NV_EQ(nv, NV(THE)) ||
		    NV_EQ(nv, NV(EVAL_WHEN)))
			return lsp_pure_list(cdr(a), fenv, bound, visited, depth + 1);
		if (NV_EQ(nv, NV(IF)) || NV_EQ(nv, NV(PROGN)) || NV_EQ(nv, NV(LOCALLY)) ||
		    NV_EQ(nv, NV(MULTIPLE_VALUE_PROG1)) || NV_EQ(nv, NV(VALUES)))
			return lsp_pure_list(a, fenv, bound, visited, depth + 1);
		return 0;
	}
	if (host_entry(op) != ABSENT)
		return 0;
	if (lsp_is_pure_prim(nv))
		return lsp_pure_list(a, fenv, bound, visited, depth + 1);
	if (SYM_HOME(op) && NV_EQ(SYM_HOME(op)->nv, NV(CORE))) {
		if (NV_EQ(nv, NV(WRAP)) || NV_EQ(nv, NV(pct_BITS_FLOAT)) || NV_EQ(nv, NV(pct_FLOAT_BITS)))
			return lsp_pure_list(a, fenv, bound, visited, depth + 1);
	}
	m = mexpand1(form, fenv);
	if (m != form)
		return lsp_pure_form(m, fenv, bound, visited, depth + 1);
	if (SYM_FN(op) != ABSENT && KIND(SYM_FN(op)) == K_FN) {
		L f = SYM_FN(op), pbound = NIL, nvis;
		if (!lsp_pure_list(a, fenv, bound, visited, depth + 1))
			return 0;
		if (vf_memq(op, visited))
			return 1;
		nvis = cons(op, visited);
		if (!lsp_params_pure(FN_PARAMS(f), FN_FENV(f), nvis, depth + 1, &pbound))
			return 0;
		return lsp_pure_list(parse_body(FN_BODY(f), NULL, NULL), FN_FENV(f), pbound, nvis, depth + 1);
	}
	return 0;
}

static int lsp_match_aref_read(L form, L *arr_out, L *idx_out)
{
	L op, a;
	nview nv;
	if (!CONSP(form) || !SYMBOLP(CAR(form)))
		return 0;
	op = CAR(form);
	a = CDR(form);
	nv = SYM_NV(op);
	if ((NV_EQ(nv, NV(AREF)) || NV_EQ(nv, NV(SVREF)) || NV_EQ(nv, NV(ELT)) || NV_EQ(nv, NV(ROW_MAJOR_AREF))) &&
	    list_length(a) == 2) {
		*arr_out = CAR(a);
		*idx_out = CAR(CDR(a));
		return 1;
	}
	return 0;
}

static int lsp_match_aref_write(L form, L *arr_out, L *idx_out, L *val_out)
{
	L op, a;
	nview nv;
	if (!CONSP(form) || !SYMBOLP(CAR(form)))
		return 0;
	op = CAR(form);
	a = CDR(form);
	nv = SYM_NV(op);
	if (NV_EQ(nv, NV(SETF)) && list_length(a) == 2 && lsp_match_aref_read(CAR(a), arr_out, idx_out)) {
		*val_out = CAR(CDR(a));
		return 1;
	}
	if (NV_EQ(nv, NV(pct_SET_SVREF)) && list_length(a) == 3) {
		*arr_out = CAR(a);
		*idx_out = CAR(CDR(a));
		*val_out = CAR(CDR(CDR(a)));
		return 1;
	}
	if (NV_EQ(nv, NV(FUNCALL)) && list_length(a) == 4) {
		L f = CAR(a), name = ABSENT;
		if (CONSP(f) && (CAR(f) == S_FUNCTION || CAR(f) == S_QUOTE))
			name = fn_name_sym(car(CDR(f)));
		if (name != ABSENT && (NV_EQ(SYM_NV(name), NV(setf_AREF)) || NV_EQ(SYM_NV(name), NV(setf_SVREF)) ||
				       NV_EQ(SYM_NV(name), NV(setf_ELT)))) {
			*val_out = CAR(CDR(a));
			*arr_out = CAR(CDR(CDR(a)));
			*idx_out = CAR(CDR(CDR(CDR(a))));
			return 1;
		}
	}
	return 0;
}

static int lsp_pass1_list(lsp_ctx *ctx, L forms, L fenv, L bound, int depth)
{
	for (; CONSP(forms); forms = CDR(forms))
		if (!lsp_pass1_form(ctx, CAR(forms), fenv, bound, depth))
			return 0;
	return 1;
}

int lsp_pass1_form(lsp_ctx *ctx, L form, L fenv, L bound, int depth)
{
	L op, a, m, arr, idx, val;
	nview nv;
	if (!CONSP(form))
		return 1;
	if (depth > 256)
		return 0;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op))
		return 0;
	nv = SYM_NV(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE)
		return 1;
	if (core_sym(op, NV(WEAK_SECTION)) || NV_EQ(nv, NV(STRONGLY)))
		return 0;
	if (lsp_match_aref_write(form, &arr, &idx, &val))
		return lsp_pass1_form(ctx, arr, fenv, bound, depth + 1) &&
		       lsp_pass1_form(ctx, idx, fenv, bound, depth + 1) &&
		       lsp_pass1_form(ctx, val, fenv, bound, depth + 1);
	if (lsp_match_aref_read(form, &arr, &idx))
		return lsp_pass1_form(ctx, arr, fenv, bound, depth + 1) &&
		       lsp_pass1_form(ctx, idx, fenv, bound, depth + 1);
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (NV_EQ(nv, NV(SETQ))) {
			for (; CONSP(a) && CONSP(CDR(a)); a = CDR(CDR(a))) {
				L sym = CAR(a);
				if (SYMBOLP(sym) && !vf_memq(sym, bound) && !vf_memq(sym, ctx->mut_vars))
					ctx->mut_vars = cons(sym, ctx->mut_vars);
				if (!lsp_pass1_form(ctx, CAR(CDR(a)), fenv, bound, depth + 1))
					return 0;
			}
			return 1;
		}
		if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
			L b, nb = bound;
			for (b = car(a); CONSP(b); b = CDR(b)) {
				L x = CAR(b);
				if (CONSP(x) &&
				    !lsp_pass1_form(ctx, car(CDR(x)), fenv, NV_EQ(nv, NV(LET_star)) ? nb : bound,
						    depth + 1))
					return 0;
				nb = cons(CONSP(x) ? CAR(x) : x, nb);
			}
			return lsp_pass1_list(ctx, cdr(a), fenv, nb, depth + 1);
		}
		if (NV_EQ(nv, NV(MULTIPLE_VALUE_BIND)))
			return lsp_pass1_form(ctx, car(CDR(a)), fenv, bound, depth + 1) &&
			       lsp_pass1_list(ctx, CDR(CDR(a)), fenv, vf_bind_ll(car(a), bound), depth + 1);
		if (NV_EQ(nv, NV(MACROLET)))
			return lsp_pass1_list(ctx, cdr(a), fenv_add_macrolet(car(a), fenv), bound, depth + 1);
		if (NV_EQ(nv, NV(BLOCK)) || NV_EQ(nv, NV(RETURN_FROM)) || NV_EQ(nv, NV(THE)) ||
		    NV_EQ(nv, NV(EVAL_WHEN)))
			return lsp_pass1_list(ctx, cdr(a), fenv, bound, depth + 1);
		if (NV_EQ(nv, NV(IF)) || NV_EQ(nv, NV(PROGN)) || NV_EQ(nv, NV(LOCALLY)) ||
		    NV_EQ(nv, NV(MULTIPLE_VALUE_PROG1)) || NV_EQ(nv, NV(VALUES)))
			return lsp_pass1_list(ctx, a, fenv, bound, depth + 1);
		return 0; /* TAGBODY, GO, FLET, LABELS, UNWIND-PROTECT, CATCH, THROW */
	}
	if (NV_EQ(nv, NV(DOTIMES))) {
		L spec = car(a);
		if (!CONSP(spec) || !SYMBOLP(CAR(spec)) || (list_length(spec) != 2 && list_length(spec) != 3))
			return 0;
		if (!lsp_pass1_form(ctx, car(CDR(spec)), fenv, bound, depth + 1))
			return 0;
		{
			L nb = cons(CAR(spec), bound);
			if (list_length(spec) == 3 && !lsp_pass1_form(ctx, car(CDR(CDR(spec))), fenv, nb, depth + 1))
				return 0;
			return lsp_pass1_list(ctx, parse_body(cdr(a), NULL, NULL), fenv, nb, depth + 1);
		}
	}
	if (NV_EQ(nv, NV(RETURN)))
		return lsp_pass1_list(ctx, a, fenv, bound, depth + 1);
	if (host_entry(op) != ABSENT)
		return 0;
	if (lsp_is_pure_prim(nv))
		return lsp_pass1_list(ctx, a, fenv, bound, depth + 1);
	if (SYM_HOME(op) && NV_EQ(SYM_HOME(op)->nv, NV(CORE))) {
		if (NV_EQ(nv, NV(WRAP)) || NV_EQ(nv, NV(pct_BITS_FLOAT)) || NV_EQ(nv, NV(pct_FLOAT_BITS)))
			return lsp_pass1_list(ctx, a, fenv, bound, depth + 1);
	}
	m = mexpand1(form, fenv);
	if (m != form)
		return lsp_pass1_form(ctx, m, fenv, bound, depth + 1);
	if (SYM_FN(op) != ABSENT && KIND(SYM_FN(op)) == K_FN) {
		L f = SYM_FN(op), pbound = NIL, vis = list1(op);
		if (!lsp_pass1_list(ctx, a, fenv, bound, depth + 1))
			return 0;
		if (!lsp_params_pure(FN_PARAMS(f), FN_FENV(f), vis, 0, &pbound))
			return 0;
		return lsp_pure_list(parse_body(FN_BODY(f), NULL, NULL), FN_FENV(f), pbound, vis, 0);
	}
	return 0;
}

static int lsp_var_assigned(L form, L sym, L fenv, int depth)
{
	L op, a, m;
	nview nv;
	if (depth > 128)
		return 1;
	if (!CONSP(form))
		return 0;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op))
		return 1;
	nv = SYM_NV(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE)
		return 0;
	if (NV_EQ(nv, NV(SETQ))) {
		for (; CONSP(a) && CONSP(CDR(a)); a = CDR(CDR(a)))
			if (CAR(a) == sym || lsp_var_assigned(CAR(CDR(a)), sym, fenv, depth + 1))
				return 1;
		return 0;
	}
	if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
		L b;
		int shadowed = 0;
		for (b = car(a); CONSP(b); b = CDR(b)) {
			L x = CAR(b), vs = CONSP(x) ? CAR(x) : x;
			if (CONSP(x) && (!shadowed || NV_EQ(nv, NV(LET))) &&
			    lsp_var_assigned(car(CDR(x)), sym, fenv, depth + 1))
				return 1;
			if (vs == sym)
				shadowed = 1;
		}
		if (shadowed)
			return 0;
		for (b = cdr(a); CONSP(b); b = CDR(b))
			if (lsp_var_assigned(CAR(b), sym, fenv, depth + 1))
				return 1;
		return 0;
	}
	if (NV_EQ(nv, NV(MACROLET))) {
		L nf = fenv_add_macrolet(car(a), fenv), b;
		for (b = cdr(a); CONSP(b); b = CDR(b))
			if (lsp_var_assigned(CAR(b), sym, nf, depth + 1))
				return 1;
		return 0;
	}
	if (!(SYM_FLAGS(op) & SF_SPECOP)) {
		m = mexpand1(form, fenv);
		if (m != form)
			return lsp_var_assigned(m, sym, fenv, depth + 1);
	}
	for (; CONSP(a); a = CDR(a))
		if (lsp_var_assigned(CAR(a), sym, fenv, depth + 1))
			return 1;
	return 0;
}

static int lsp_let_var_assigned(L rest_binds, L body, L vs, int is_star, L fenv)
{
	L p;
	if (is_star) {
		for (p = rest_binds; CONSP(p); p = CDR(p)) {
			L x = CAR(p), bsym = CONSP(x) ? CAR(x) : x;
			if (CONSP(x) && lsp_var_assigned(car(CDR(x)), vs, fenv, 0))
				return 1;
			if (bsym == vs)
				return 0;
		}
	}
	return lsp_var_assigned(cons(cl_sym("PROGN"), body), vs, fenv, 0);
}

static L lsp_lalias_lookup(L lalias, L sym)
{
	for (; CONSP(lalias); lalias = CDR(lalias))
		if (CAR(CAR(lalias)) == sym)
			return CDR(CAR(lalias));
	return ABSENT;
}

static L lsp_lalias_shadow_list(L vars, L lalias)
{
	for (; CONSP(vars); vars = CDR(vars))
		if (SYMBOLP(CAR(vars)))
			lalias = cons(cons(CAR(vars), NIL), lalias);
	return lalias;
}

/* Canonicalize an index expression into (base_sym, int64_t off). base_sym == NIL means constant off. */
static int lsp_canon_idx(lsp_ctx *ctx, L e, L bound, L lalias, L fenv, L *base_out, int64_t *off_out, int depth)
{
	iv k;
	if (depth > 32)
		return 0;
	if (INTP(e)) {
		int64_t o;
		k = INT_IV(e);
		if (!iv_fits_i64(k))
			return 0;
		o = iv_to_i64(k);
		if (o == INT64_MIN)
			return 0;
		*base_out = NIL;
		*off_out = o;
		return 1;
	}
	if (SYMBOLP(e)) {
		L al = lsp_lalias_lookup(lalias, e);
		if (al != ABSENT) {
			if (!CONSP(al))
				return 0;
			*base_out = CAR(al);
			*off_out = iv_to_i64(INT_IV(CDR(al)));
			return 1;
		}
		if (vf_memq(e, bound) || vf_memq(e, ctx->mut_vars))
			return 0;
		if ((SYM_FLAGS(e) & SF_CONST) && (SYM_FLAGS(e) & SF_BOUND) && INTP(SYM_VALUE(e))) {
			int64_t o;
			k = INT_IV(SYM_VALUE(e));
			if (!iv_fits_i64(k))
				return 0;
			o = iv_to_i64(k);
			if (o == INT64_MIN)
				return 0;
			*base_out = NIL;
			*off_out = o;
			return 1;
		}
		if (find_var(ctx->c, e)) {
			*base_out = e;
			*off_out = 0;
			return 1;
		}
		return 0;
	}
	if (!CONSP(e) || !SYMBOLP(CAR(e)))
		return 0;
	{
		L op = CAR(e), a = CDR(e);
		nview nv = SYM_NV(op);
		if (NV_EQ(nv, NV(1_plus)) && list_length(a) == 1) {
			L b;
			int64_t o;
			if (!lsp_canon_idx(ctx, CAR(a), bound, lalias, fenv, &b, &o, depth + 1) || o > INT64_MAX - 1)
				return 0;
			*base_out = b;
			*off_out = o + 1;
			return 1;
		}
		if (NV_EQ(nv, NV(1_minus)) && list_length(a) == 1) {
			L b;
			int64_t o;
			if (!lsp_canon_idx(ctx, CAR(a), bound, lalias, fenv, &b, &o, depth + 1) || o <= INT64_MIN + 1)
				return 0;
			*base_out = b;
			*off_out = o - 1;
			return 1;
		}
		if (NV_EQ(nv, NV(plus)) && CONSP(a)) {
			L b = NIL, p;
			int64_t o = 0;
			for (p = a; CONSP(p); p = CDR(p)) {
				L tb;
				int64_t to;
				if (!lsp_canon_idx(ctx, CAR(p), bound, lalias, fenv, &tb, &to, depth + 1))
					return 0;
				if (tb != NIL) {
					if (b != NIL)
						return 0;
					b = tb;
				}
				if ((to > 0 && o > INT64_MAX - to) || (to < 0 && o < INT64_MIN - to))
					return 0;
				o += to;
			}
			if (o == INT64_MIN)
				return 0;
			*base_out = b;
			*off_out = o;
			return 1;
		}
		if (NV_EQ(nv, NV(minus)) && list_length(a) == 2) {
			L b1, b2;
			int64_t o1, o2;
			if (!lsp_canon_idx(ctx, CAR(a), bound, lalias, fenv, &b1, &o1, depth + 1) ||
			    !lsp_canon_idx(ctx, CAR(CDR(a)), bound, lalias, fenv, &b2, &o2, depth + 1))
				return 0;
			if (b2 != NIL)
				return 0;
			if ((o2 < 0 && o1 > INT64_MAX + o2) || (o2 > 0 && o1 < INT64_MIN + o2))
				return 0;
			if (o1 - o2 == INT64_MIN)
				return 0;
			*base_out = b1;
			*off_out = o1 - o2;
			return 1;
		}
		if (!(SYM_FLAGS(op) & SF_SPECOP)) {
			L m = mexpand1(e, fenv);
			if (m != e)
				return lsp_canon_idx(ctx, m, bound, lalias, fenv, base_out, off_out, depth + 1);
		}
	}
	return 0;
}

static L lsp_lalias_bind(lsp_ctx *ctx, L x, L vs, L rest_binds, L body, L decl_ty, int is_star, L eval_bound,
			 L eval_alias, L cur_alias, L fenv)
{
	if (!SYMBOLP(vs))
		return cur_alias;
	if (CONSP(x) && decl_type_of(decl_ty, vs) == ABSENT &&
	    !lsp_let_var_assigned(rest_binds, body, vs, is_star, fenv)) {
		L abase;
		int64_t aoff;
		if (lsp_canon_idx(ctx, car(CDR(x)), eval_bound, eval_alias, fenv, &abase, &aoff, 0))
			return cons(cons(vs, cons(abase, mk_int64(aoff))), cur_alias);
	}
	return cons(cons(vs, NIL), cur_alias);
}

static int lsp_find_or_add_arr(lsp_ctx *ctx, L sym)
{
	int i;
	for (i = 0; i < ctx->narrs; i++)
		if (ctx->arrs[i].sym == sym)
			return i;
	if (ctx->narrs >= LSP_MAX_ARRS) {
		ctx->arr_overflow = 1;
		return -1;
	}
	i = ctx->narrs++;
	memset(&ctx->arrs[i], 0, sizeof ctx->arrs[i]);
	ctx->arrs[i].sym = sym;
	if (vf_memq(sym, ctx->mut_vars) ||
	    !lsp_arr_ok(ctx->c, sym, &ctx->arrs[i].elem, &ctx->arrs[i].len, &ctx->arrs[i].is_global))
		ctx->arrs[i].bad = 1;
	return i;
}

static void lsp_record_access(lsp_ctx *ctx, L arr, L idx, int is_write, int uncond, L bound, L lalias, L fenv)
{
	int ai, si;
	L base;
	int64_t off;
	if (!SYMBOLP(arr)) {
		if (is_write)
			ctx->has_non_sym_write = 1;
		return;
	}
	if (vf_memq(arr, bound))
		return; /* loop-local array */
	ai = lsp_find_or_add_arr(ctx, arr);
	if (ai < 0)
		return;
	if (is_write)
		ctx->arrs[ai].written = 1;
	if (ctx->arrs[ai].bad)
		return;
	if (!lsp_canon_idx(ctx, idx, bound, lalias, fenv, &base, &off, 0)) {
		ctx->arrs[ai].bad = 1;
		return;
	}
	if (!ctx->arrs[ai].has_base) {
		ctx->arrs[ai].has_base = 1;
		ctx->arrs[ai].base = base;
	} else if (ctx->arrs[ai].base != base)
		ctx->arrs[ai].multi_base = 1;
	for (si = 0; si < ctx->nslots; si++) {
		if (ctx->slots[si].arr_i == ai && ctx->slots[si].base == base && ctx->slots[si].off == off) {
			if (is_write) {
				ctx->slots[si].writes++;
				if (uncond)
					ctx->slots[si].uncond_write = 1;
			} else
				ctx->slots[si].reads++;
			if (uncond)
				ctx->slots[si].uncond = 1;
			return;
		}
	}
	if (ctx->nslots >= LSP_MAX_SLOTS) {
		ctx->arrs[ai].bad = 1;
		return;
	}
	si = ctx->nslots++;
	memset(&ctx->slots[si], 0, sizeof ctx->slots[si]);
	ctx->slots[si].arr_i = ai;
	ctx->slots[si].base = base;
	ctx->slots[si].off = off;
	ctx->slots[si].reads = is_write ? 0 : 1;
	ctx->slots[si].writes = is_write ? 1 : 0;
	ctx->slots[si].uncond = uncond;
	ctx->slots[si].uncond_write = (is_write && uncond) ? 1 : 0;
}

static void lsp_mark_arr_bad_if_sym(lsp_ctx *ctx, L sym, L bound)
{
	int ai;
	if (!SYMBOLP(sym) || vf_memq(sym, bound))
		return;
	if (find_var(ctx->c, sym)) {
		var *v = find_var(ctx->c, sym);
		if (!v->t || v->t->k != LT_ARRAY)
			return;
	} else if ((SYM_FLAGS(sym) & SF_SPECIAL) && !(SYM_FLAGS(sym) & SF_CONST)) {
		gvar *g = get_gvar(sym, sym);
		if (!g || !g->t || g->t->k != LT_ARRAY)
			return;
	} else
		return;
	ai = lsp_find_or_add_arr(ctx, sym);
	if (ai >= 0)
		ctx->arrs[ai].bad = 1;
}

static void lsp_pass2_list(lsp_ctx *ctx, L forms, L fenv, L bound, L lalias, int *uncond, int *may_exit, int depth)
{
	for (; CONSP(forms); forms = CDR(forms))
		lsp_pass2_form(ctx, CAR(forms), fenv, bound, lalias, uncond, may_exit, depth);
}

void lsp_pass2_form(lsp_ctx *ctx, L form, L fenv, L bound, L lalias, int *uncond, int *may_exit, int depth)
{
	L op, a, m, arr, idx, val;
	nview nv;
	if (!CONSP(form)) {
		if (SYMBOLP(form))
			lsp_mark_arr_bad_if_sym(ctx, form, bound);
		return;
	}
	if (depth > 256)
		return;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op))
		return;
	nv = SYM_NV(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE)
		return;
	if (lsp_match_aref_write(form, &arr, &idx, &val)) {
		if (!SYMBOLP(arr))
			lsp_pass2_form(ctx, arr, fenv, bound, lalias, uncond, may_exit, depth + 1);
		lsp_pass2_form(ctx, idx, fenv, bound, lalias, uncond, may_exit, depth + 1);
		lsp_pass2_form(ctx, val, fenv, bound, lalias, uncond, may_exit, depth + 1);
		lsp_record_access(ctx, arr, idx, 1, *uncond, bound, lalias, fenv);
		return;
	}
	if (lsp_match_aref_read(form, &arr, &idx)) {
		if (!SYMBOLP(arr))
			lsp_pass2_form(ctx, arr, fenv, bound, lalias, uncond, may_exit, depth + 1);
		lsp_pass2_form(ctx, idx, fenv, bound, lalias, uncond, may_exit, depth + 1);
		lsp_record_access(ctx, arr, idx, 0, *uncond, bound, lalias, fenv);
		return;
	}
	if (NV_EQ(nv, NV(LENGTH)) || NV_EQ(nv, NV(ARRAY_TOTAL_SIZE))) {
		L p;
		for (p = a; CONSP(p); p = CDR(p))
			if (!SYMBOLP(CAR(p)))
				lsp_pass2_form(ctx, CAR(p), fenv, bound, lalias, uncond, may_exit, depth + 1);
		return;
	}
	if (NV_EQ(nv, NV(IF))) {
		int u0 = 0, u1 = 0, m0 = 0, m1 = 0;
		lsp_pass2_form(ctx, car(a), fenv, bound, lalias, uncond, may_exit, depth + 1);
		if (CONSP(CDR(a)))
			lsp_pass2_form(ctx, car(CDR(a)), fenv, bound, lalias, &u0, &m0, depth + 1);
		if (CONSP(CDR(a)) && CONSP(CDR(CDR(a))))
			lsp_pass2_form(ctx, car(CDR(CDR(a))), fenv, bound, lalias, &u1, &m1, depth + 1);
		if (m0 || m1) {
			*uncond = 0;
			*may_exit = 1;
		}
		return;
	}
	if (NV_EQ(nv, NV(WHEN)) || NV_EQ(nv, NV(UNLESS))) {
		int u0 = 0, m0 = 0;
		lsp_pass2_form(ctx, car(a), fenv, bound, lalias, uncond, may_exit, depth + 1);
		lsp_pass2_list(ctx, cdr(a), fenv, bound, lalias, &u0, &m0, depth + 1);
		if (m0) {
			*uncond = 0;
			*may_exit = 1;
		}
		return;
	}
	if (NV_EQ(nv, NV(RETURN)) || NV_EQ(nv, NV(RETURN_FROM))) {
		lsp_pass2_list(ctx, NV_EQ(nv, NV(RETURN_FROM)) ? cdr(a) : a, fenv, bound, lalias, uncond, may_exit,
			       depth + 1);
		*uncond = 0;
		*may_exit = 1;
		return;
	}
	if (NV_EQ(nv, NV(SETQ))) {
		for (; CONSP(a) && CONSP(CDR(a)); a = CDR(CDR(a)))
			lsp_pass2_form(ctx, CAR(CDR(a)), fenv, bound, lalias, uncond, may_exit, depth + 1);
		return;
	}
	if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
		L b, nb = bound, na = lalias, decls = NIL, decl_ty = NIL, body = parse_body(cdr(a), &decls, NULL);
		int is_star = NV_EQ(nv, NV(LET_star));
		decl_types(decls, &decl_ty);
		for (b = car(a); CONSP(b); b = CDR(b)) {
			L x = CAR(b), vs = CONSP(x) ? CAR(x) : x, init = CONSP(x) ? car(CDR(x)) : NIL;
			L eb = is_star ? nb : bound, ea = is_star ? na : lalias;
			if (CONSP(x))
				lsp_pass2_form(ctx, init, fenv, eb, ea, uncond, may_exit, depth + 1);
			na = lsp_lalias_bind(ctx, x, vs, CDR(b), body, decl_ty, is_star, eb, ea, na, fenv);
			nb = cons(vs, nb);
		}
		lsp_pass2_list(ctx, body, fenv, nb, na, uncond, may_exit, depth + 1);
		return;
	}
	if (NV_EQ(nv, NV(MULTIPLE_VALUE_BIND))) {
		L vars = car(a);
		lsp_pass2_form(ctx, car(CDR(a)), fenv, bound, lalias, uncond, may_exit, depth + 1);
		lsp_pass2_list(ctx, CDR(CDR(a)), fenv, vf_bind_ll(vars, bound), lsp_lalias_shadow_list(vars, lalias),
			       uncond, may_exit, depth + 1);
		return;
	}
	if (NV_EQ(nv, NV(MACROLET))) {
		lsp_pass2_list(ctx, cdr(a), fenv_add_macrolet(car(a), fenv), bound, lalias, uncond, may_exit,
			       depth + 1);
		return;
	}
	if (NV_EQ(nv, NV(BLOCK)) || NV_EQ(nv, NV(THE)) || NV_EQ(nv, NV(EVAL_WHEN))) {
		lsp_pass2_list(ctx, cdr(a), fenv, bound, lalias, uncond, may_exit, depth + 1);
		return;
	}
	if (NV_EQ(nv, NV(PROGN)) || NV_EQ(nv, NV(LOCALLY)) || NV_EQ(nv, NV(MULTIPLE_VALUE_PROG1)) ||
	    NV_EQ(nv, NV(VALUES))) {
		lsp_pass2_list(ctx, a, fenv, bound, lalias, uncond, may_exit, depth + 1);
		return;
	}
	if (NV_EQ(nv, NV(DOTIMES))) {
		L spec = car(a), iv = CAR(spec), nb = cons(iv, bound), na = cons(cons(iv, NIL), lalias);
		int u0 = 0, m0 = 0;
		lsp_pass2_form(ctx, car(CDR(spec)), fenv, bound, lalias, uncond, may_exit, depth + 1);
		lsp_pass2_list(ctx, parse_body(cdr(a), NULL, NULL), fenv, nb, na, &u0, &m0, depth + 1);
		if (m0) {
			*uncond = 0;
			*may_exit = 1;
		}
		if (list_length(spec) == 3)
			lsp_pass2_form(ctx, car(CDR(CDR(spec))), fenv, nb, na, uncond, may_exit, depth + 1);
		return;
	}
	if (!(SYM_FLAGS(op) & SF_SPECOP)) {
		m = mexpand1(form, fenv);
		if (m != form) {
			lsp_pass2_form(ctx, m, fenv, bound, lalias, uncond, may_exit, depth + 1);
			return;
		}
	}
	lsp_pass2_list(ctx, a, fenv, bound, lalias, uncond, may_exit, depth + 1);
}

static int lsp_find_promoted_slot(lsp_ctx *ctx, L arr, L idx, L bound, L lalias, L fenv)
{
	int ai, si;
	L base;
	int64_t off;
	if (!SYMBOLP(arr) || vf_memq(arr, bound))
		return -1;
	for (ai = 0; ai < ctx->narrs; ai++)
		if (ctx->arrs[ai].sym == arr)
			break;
	if (ai >= ctx->narrs || ctx->arrs[ai].bad)
		return -1;
	if (!lsp_canon_idx(ctx, idx, bound, lalias, fenv, &base, &off, 0))
		return -1;
	for (si = 0; si < ctx->nslots; si++)
		if (ctx->slots[si].promote && ctx->slots[si].arr_i == ai && ctx->slots[si].base == base &&
		    ctx->slots[si].off == off)
			return si;
	return -1;
}

static L lsp_make_writebacks(lsp_ctx *ctx, L src_loc)
{
	L wb = NIL;
	int si;
	for (si = ctx->nslots - 1; si >= 0; si--) {
		if (ctx->slots[si].promote && ctx->slots[si].writes > 0) {
			L arr = ctx->arrs[ctx->slots[si].arr_i].sym;
			L st = copy_loc(list3(cl_sym("SETF"), list3(cl_sym("AREF"), arr, ctx->slots[si].ksym),
					      ctx->slots[si].ssym),
					src_loc);
			wb = cons(st, wb);
		}
	}
	return wb;
}

static L lsp_rw_list(lsp_ctx *ctx, L forms, L fenv, L bound, L inner_blks, L lalias, L lsp_blk, int has_written,
		     int *changed, int depth)
{
	L head = NIL, *tail = &head;
	for (; CONSP(forms); forms = CDR(forms)) {
		L r = lsp_rw_form(ctx, CAR(forms), fenv, bound, inner_blks, lalias, lsp_blk, has_written, changed,
				  depth);
		*tail = copy_loc(cons(r, NIL), forms);
		tail = &CDR(*tail);
	}
	return head;
}

L lsp_rw_form(lsp_ctx *ctx, L form, L fenv, L bound, L inner_blks, L lalias, L lsp_blk, int has_written,
		     int *changed, int depth)
{
	L op, a, m, arr, idx, val;
	nview nv;
	if (!CONSP(form) || depth > 256)
		return form;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op))
		return form;
	nv = SYM_NV(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE)
		return form;
	if (lsp_match_aref_write(form, &arr, &idx, &val)) {
		int si = lsp_find_promoted_slot(ctx, arr, idx, bound, lalias, fenv);
		L rval = lsp_rw_form(ctx, val, fenv, bound, inner_blks, lalias, lsp_blk, has_written, changed,
				     depth + 1);
		if (si >= 0) {
			*changed = 1;
			return copy_loc(list3(cl_sym("SETQ"), ctx->slots[si].ssym, rval), form);
		}
		{
			L rarr = SYMBOLP(arr) ? arr
					      : lsp_rw_form(ctx, arr, fenv, bound, inner_blks, lalias, lsp_blk,
							    has_written, changed, depth + 1);
			L ridx = lsp_rw_form(ctx, idx, fenv, bound, inner_blks, lalias, lsp_blk, has_written, changed,
					     depth + 1);
			if (NV_EQ(nv, NV(SETF)))
				return copy_loc(list3(op, copy_loc(list3(CAR(CAR(a)), rarr, ridx), CAR(a)), rval),
						form);
			if (NV_EQ(nv, NV(pct_SET_SVREF)))
				return copy_loc(list4(op, rarr, ridx, rval), form);
			return copy_loc(cons(op, cons(CAR(a), list3(rval, rarr, ridx))), form);
		}
	}
	if (lsp_match_aref_read(form, &arr, &idx)) {
		int si = lsp_find_promoted_slot(ctx, arr, idx, bound, lalias, fenv);
		if (si >= 0) {
			*changed = 1;
			return ctx->slots[si].ssym;
		}
		{
			L rarr = SYMBOLP(arr) ? arr
					      : lsp_rw_form(ctx, arr, fenv, bound, inner_blks, lalias, lsp_blk,
							    has_written, changed, depth + 1);
			L ridx = lsp_rw_form(ctx, idx, fenv, bound, inner_blks, lalias, lsp_blk, has_written, changed,
					     depth + 1);
			return copy_loc(list3(op, rarr, ridx), form);
		}
	}
	if (NV_EQ(nv, NV(RETURN)) || NV_EQ(nv, NV(RETURN_FROM))) {
		L target = NV_EQ(nv, NV(RETURN)) ? NIL : car(a);
		L expr = NV_EQ(nv, NV(RETURN)) ? (CONSP(a) ? CAR(a) : NIL) : (CONSP(CDR(a)) ? CAR(CDR(a)) : NIL);
		L rexpr = lsp_rw_form(ctx, expr, fenv, bound, inner_blks, lalias, lsp_blk, has_written, changed,
				      depth + 1);
		if (has_written && !vf_memq(target, inner_blks)) {
			L dst = target == NIL ? lsp_blk : target;
			L wb = lsp_make_writebacks(ctx, form);
			*changed = 1;
			if (rexpr == NIL)
				return copy_loc(cons(cl_sym("PROGN"),
						     append2(wb, list1(copy_loc(list3(cl_sym("RETURN-FROM"), dst, NIL),
										form)))),
						form);
			return copy_loc(
			    list3(cl_sym("RETURN-FROM"), dst,
				  copy_loc(cons(cl_sym("MULTIPLE-VALUE-PROG1"), cons(rexpr, wb)), form)),
			    form);
		}
		return NV_EQ(nv, NV(RETURN)) ? copy_loc(list2(op, rexpr), form)
					     : copy_loc(list3(op, target, rexpr), form);
	}
	if (NV_EQ(nv, NV(SETQ))) {
		L head = NIL, *tail = &head, p;
		for (p = a; CONSP(p) && CONSP(CDR(p)); p = CDR(CDR(p))) {
			L rv = lsp_rw_form(ctx, CAR(CDR(p)), fenv, bound, inner_blks, lalias, lsp_blk, has_written,
					   changed, depth + 1);
			*tail = cons(CAR(p), cons(rv, NIL));
			tail = &CDR(CDR(*tail));
		}
		return copy_loc(cons(op, head), form);
	}
	if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
		L b, nb = bound, na = lalias, decls = NIL, decl_ty = NIL, body = parse_body(cdr(a), &decls, NULL);
		L bhead = NIL, *btail = &bhead;
		int is_star = NV_EQ(nv, NV(LET_star));
		decl_types(decls, &decl_ty);
		for (b = car(a); CONSP(b); b = CDR(b)) {
			L x = CAR(b), vs = CONSP(x) ? CAR(x) : x, init = CONSP(x) ? car(CDR(x)) : NIL;
			L eb = is_star ? nb : bound, ea = is_star ? na : lalias;
			if (CONSP(x)) {
				L rinit = lsp_rw_form(ctx, init, fenv, eb, inner_blks, ea, lsp_blk, has_written,
						      changed, depth + 1);
				*btail = cons(copy_loc(list2(vs, rinit), x), NIL);
			} else
				*btail = cons(x, NIL);
			btail = &CDR(*btail);
			na = lsp_lalias_bind(ctx, x, vs, CDR(b), body, decl_ty, is_star, eb, ea, na, fenv);
			nb = cons(vs, nb);
		}
		return copy_loc(cons(op, cons(bhead,
					      append2(copy_tree_loc(decls),
						      lsp_rw_list(ctx, body, fenv, nb, inner_blks, na, lsp_blk,
								  has_written, changed, depth + 1)))),
				form);
	}
	if (NV_EQ(nv, NV(MULTIPLE_VALUE_BIND))) {
		L vars = car(a), vform = car(CDR(a)), decls = NIL, body = parse_body(CDR(CDR(a)), &decls, NULL);
		L rv = lsp_rw_form(ctx, vform, fenv, bound, inner_blks, lalias, lsp_blk, has_written, changed,
				   depth + 1);
		return copy_loc(cons(op, cons(copy_tree_loc(vars),
					      cons(rv, append2(copy_tree_loc(decls),
							       lsp_rw_list(ctx, body, fenv, vf_bind_ll(vars, bound),
									   inner_blks,
									   lsp_lalias_shadow_list(vars, lalias),
									   lsp_blk, has_written, changed, depth + 1))))),
				form);
	}
	if (NV_EQ(nv, NV(MACROLET))) {
		L nf = fenv_add_macrolet(car(a), fenv), decls = NIL, body = parse_body(cdr(a), &decls, NULL);
		return copy_loc(cons(op, cons(copy_tree_loc(car(a)),
					      append2(copy_tree_loc(decls),
						      lsp_rw_list(ctx, body, nf, bound, inner_blks, lalias, lsp_blk,
								  has_written, changed, depth + 1)))),
				form);
	}
	if (NV_EQ(nv, NV(BLOCK))) {
		L bname = car(a);
		return copy_loc(cons(op, cons(bname,
					      lsp_rw_list(ctx, cdr(a), fenv, bound, cons(bname, inner_blks), lalias,
							  lsp_blk, has_written, changed, depth + 1))),
				form);
	}
	if (NV_EQ(nv, NV(THE)) || NV_EQ(nv, NV(EVAL_WHEN)))
		return copy_loc(cons(op, cons(copy_tree_loc(car(a)),
					      lsp_rw_list(ctx, cdr(a), fenv, bound, inner_blks, lalias, lsp_blk,
							  has_written, changed, depth + 1))),
				form);
	if (NV_EQ(nv, NV(DOTIMES))) {
		L spec = car(a), iv = CAR(spec), cnt = car(CDR(spec)), decls = NIL,
		  body = parse_body(cdr(a), &decls, NULL);
		L rcnt = lsp_rw_form(ctx, cnt, fenv, bound, inner_blks, lalias, lsp_blk, has_written, changed,
				     depth + 1);
		L nb = cons(iv, bound), nib = cons(NIL, inner_blks), na = cons(cons(iv, NIL), lalias);
		L rspec = list_length(spec) == 3
			      ? list3(iv, rcnt,
				      lsp_rw_form(ctx, car(CDR(CDR(spec))), fenv, nb, nib, na, lsp_blk, has_written,
						  changed, depth + 1))
			      : list2(iv, rcnt);
		return copy_loc(cons(op, cons(rspec,
					      append2(copy_tree_loc(decls),
						      lsp_rw_list(ctx, body, fenv, nb, nib, na, lsp_blk, has_written,
								  changed, depth + 1)))),
				form);
	}
	if (!(SYM_FLAGS(op) & SF_SPECOP)) {
		m = mexpand1(form, fenv);
		if (m != form) {
			int sub_ch = 0;
			L rm = lsp_rw_form(ctx, m, fenv, bound, inner_blks, lalias, lsp_blk, has_written, &sub_ch,
					   depth + 1);
			if (sub_ch) {
				*changed = 1;
				return rm;
			}
			return form;
		}
	}
	return copy_loc(cons(op, lsp_rw_list(ctx, a, fenv, bound, inner_blks, lalias, lsp_blk, has_written, changed,
					     depth + 1)),
			form);
}

static L lsp_idx_form(L base, int64_t off)
{
	if (base == NIL)
		return mk_int64(off);
	if (off == 0)
		return base;
	if (off > 0)
		return list3(cl_sym("+"), base, mk_int64(off));
	return list3(cl_sym("-"), base, mk_int64(-off));
}

static L lsp_memo_get(fctx *c, L form)
{
	int64_t sid = c->sp ? (int64_t)c->sp->id : 0;
	L al = memo_get(form, MEMO_LSP_RES);
	if (al == ABSENT)
		return ABSENT;
	for (; CONSP(al); al = CDR(al)) {
		L e = CAR(al);
		if (CONSP(e) && INTP(CAR(e)) && iv_to_i64(INT_IV(CAR(e))) == sid)
			return CDR(e);
	}
	return ABSENT;
}

static void lsp_memo_put(fctx *c, L form, L val)
{
	int64_t sid = c->sp ? (int64_t)c->sp->id : 0;
	L al = memo_get(form, MEMO_LSP_RES);
	if (al == ABSENT)
		al = NIL;
	memo_put(form, MEMO_LSP_RES, cons(cons(mk_int64(sid), val), al));
}

L loop_scalar_promo_rewrite(fctx *c, L form)
{
	L spec, decls = NIL, forms, ivar, n, res = NIL, r;
	int has_res, ai, si, n_promote = 0, has_written = 0;
	int n_non_glob = 0, any_written = 0;
	iv nc;
	lsp_ctx ctx;
	if (memo_get(form, 5) != ABSENT || memo_get(form, MEMO_LSP_SKIP) != ABSENT)
		return ABSENT;
	if ((r = lsp_memo_get(c, form)) != ABSENT)
		return r == NIL ? ABSENT : r;
	spec = car(CDR(form));
	if (!CONSP(spec) || (list_length(spec) != 2 && list_length(spec) != 3) || !SYMBOLP(CAR(spec)))
		return ABSENT;
	ivar = CAR(spec);
	n = car(CDR(spec));
	has_res = list_length(spec) == 3;
	if (has_res)
		res = car(CDR(CDR(spec)));
	if (tree_has(n, ivar))
		return ABSENT;
	if (const_int(c, n, &nc) && (!iv_fits_u64(nc) || iv_negp(nc) || iv_lo(nc) <= 1))
		return ABSENT;
	forms = parse_body(CDR(CDR(form)), &decls, NULL);
	if (!CONSP(forms) || vf_size(forms) > LSP_MAX_BODY_CONSES || lu_has_tagbody(forms)) {
		lsp_memo_put(c, form, NIL);
		return ABSENT;
	}
	memset(&ctx, 0, sizeof ctx);
	ctx.c = c;
	ctx.mut_vars = NIL;
	if (!lsp_pass1_list(&ctx, forms, c->fenv, list1(ivar), 0)) {
		lsp_memo_put(c, form, NIL);
		return ABSENT;
	}
	{
		int uncond = 1, may_exit = 0;
		lsp_pass2_list(&ctx, forms, c->fenv, list1(ivar), NIL, &uncond, &may_exit, 0);
	}
	if (ctx.arr_overflow) {
		lsp_memo_put(c, form, NIL);
		return ABSENT;
	}
	for (ai = 0; ai < ctx.narrs; ai++) {
		if (ctx.arrs[ai].written && ctx.arrs[ai].multi_base)
			ctx.arrs[ai].bad = 1;
		if (!ctx.arrs[ai].is_global)
			n_non_glob++;
		if (ctx.arrs[ai].written)
			any_written = 1;
	}
	if ((n_non_glob >= 1 && ctx.narrs >= 2 && any_written) || ctx.has_non_sym_write) {
		for (ai = 0; ai < ctx.narrs; ai++)
			ctx.arrs[ai].bad = 1;
	}
	for (si = 0; si < ctx.nslots; si++) {
		lsp_arr *a = &ctx.arrs[ctx.slots[si].arr_i];
		int in_bounds = ctx.slots[si].base == NIL && ctx.slots[si].off >= 0 && a->len > 0 &&
				ctx.slots[si].off < a->len;
		if (a->bad)
			continue;
		if (ctx.slots[si].writes > 0) {
			if (!ctx.slots[si].uncond_write)
				continue;
		} else if (!ctx.slots[si].uncond && !in_bounds)
			continue;
		ctx.slots[si].promote = 1;
		ctx.slots[si].ksym = make_symbol("LSP-K");
		ctx.slots[si].ssym = make_symbol("LSP-S");
		n_promote++;
		if (ctx.slots[si].writes > 0)
			has_written = 1;
	}
	if (!n_promote) {
		lsp_memo_put(c, form, NIL);
		return ABSENT;
	}
	{
		L nn = make_symbol("LSP-N");
		L lsp_blk = make_symbol("LSP-BLK");
		L kbinds = NIL, sbinds = NIL, sdecls = NIL, rbody, inner_loop, loop_res, wrapped, zero_branch;
		int changed = 0;
		for (si = ctx.nslots - 1; si >= 0; si--) {
			if (!ctx.slots[si].promote)
				continue;
			{
				lsp_arr *a = &ctx.arrs[ctx.slots[si].arr_i];
				L tspec = lsp_elem_type_spec(a->elem);
				kbinds = cons(list2(ctx.slots[si].ksym, lsp_idx_form(ctx.slots[si].base, ctx.slots[si].off)),
					      kbinds);
				sbinds = cons(list2(ctx.slots[si].ssym,
						    list3(cl_sym("AREF"), a->sym, ctx.slots[si].ksym)),
					      sbinds);
				sdecls = cons(list3(cl_sym("TYPE"), tspec, ctx.slots[si].ssym), sdecls);
			}
		}
		rbody = lsp_rw_list(&ctx, forms, c->fenv, list1(ivar), NIL, NIL, lsp_blk, has_written, &changed, 0);
		if (!changed) {
			lsp_memo_put(c, form, NIL);
			return ABSENT;
		}
		if (has_written) {
			L wb = lsp_make_writebacks(&ctx, form);
			loop_res = copy_loc(cons(cl_sym("PROGN"),
						 append2(wb, list1(has_res ? copy_tree_loc(res) : NIL))),
					    form);
			inner_loop = copy_loc(cons(cl_sym("DOTIMES"),
						   cons(list3(ivar, nn, loop_res),
							append2(copy_tree_loc(decls), rbody))),
					      form);
			memo_put(inner_loop, MEMO_LSP_SKIP, T);
			wrapped = copy_loc(list3(cl_sym("BLOCK"), lsp_blk, inner_loop), form);
		} else {
			L lspec = has_res ? list3(ivar, nn, copy_tree_loc(res)) : list2(ivar, nn);
			inner_loop = copy_loc(cons(cl_sym("DOTIMES"),
						   cons(lspec, append2(copy_tree_loc(decls), rbody))),
					      form);
			memo_put(inner_loop, MEMO_LSP_SKIP, T);
			wrapped = inner_loop;
		}
		if (has_res) {
			zero_branch = copy_loc(cons(cl_sym("DOTIMES"),
						    cons(list3(ivar, mk_int64(0), copy_tree_loc(res)),
							 copy_tree_loc(decls))),
					       form);
			memo_put(zero_branch, 5, T);
			memo_put(zero_branch, MEMO_LSP_SKIP, T);
		} else
			zero_branch = NIL;
		r = copy_loc(list3(cl_sym("LET"), list1(list2(nn, n)),
				   list4(cl_sym("IF"), list3(cl_sym(">"), nn, mk_int64(0)),
					 list3(cl_sym("LET"), kbinds,
					       list4(cl_sym("LET"), sbinds, cons(cl_sym("DECLARE"), sdecls),
						     wrapped)),
					 zero_branch)),
			     form);
		lsp_memo_put(c, form, r);
		return r;
	}
}
