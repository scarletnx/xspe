/* vmap.c - lane maps that share their operands, lowered lane by lane
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "passes.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>


/* whether symbol S occurs in X */
int vf_occurs(L x, L s)
{
	for (; CONSP(x); x = CDR(x))
		if (vf_occurs(CAR(x), s))
			return 1;
	return x == s;
}

/* X with each subform EQUAL to a key of the alist AL replaced by its value (symbols by EQ) */
static L vf_subst(L x, L al)
{
	L a;
	for (a = al; CONSP(a); a = CDR(a))
		if (SYMBOLP(CAR(CAR(a))) ? x == CAR(CAR(a)) : equal(x, CAR(CAR(a))))
			return CDR(CAR(a));
	if (!CONSP(x))
		return x;
	return cons(vf_subst(CAR(x), al), vf_subst(CDR(x), al));
}

/* the conses of X */
int vf_size(L x)
{
	int n = 0;
	for (; CONSP(x); x = CDR(x))
		n += 1 + vf_size(CAR(x));
	return n;
}

/* the places in X EQUAL to Y */
static int vf_count(L x, L y)
{
	int n;
	if (equal(x, y))
		return 1;
	for (n = 0; CONSP(x); x = CDR(x))
		n += vf_count(CAR(x), y);
	return n;
}

/* whether X reads no variable but the lane's elements PS (keywords, NIL and T aside): HEAD, X is an
   operator's place */
static int vf_closed(L x, L ps, int head, int *uses)
{
	if (SYMBOLP(x)) {
		if (head || x == NIL || x == T || is_keyword(x))
			return 1;
		if (vf_memq(x, ps)) {
			*uses = 1;
			return 1;
		}
		return 0;
	}
	if (!CONSP(x))
		return 1;
	if (sym_is(CAR(x), NV(QUOTE)) || sym_is(CAR(x), NV(FUNCTION)) || sym_is(CAR(x), NV(LAMBDA)))
		return 0;
	if (!vf_closed(CAR(x), ps, 1, uses))
		return 0;
	for (x = CDR(x); CONSP(x); x = CDR(x))
		if (!vf_closed(CAR(x), ps, 0, uses))
			return 0;
	return x == NIL;
}

/* the calls in X (and in them) over the lane's elements PS alone, onto OUT */
static L vf_candidates(fctx *c, L x, L ps, L out)
{
	int uses = 0;
	(void)c;
	if (!CONSP(x))
		return out;
	if (SYMBOLP(CAR(x)) && vf_closed(x, ps, 0, &uses) && uses)
		out = cons(x, out);
	for (; CONSP(x); x = CDR(x))
		out = vf_candidates(c, CAR(x), ps, out);
	return out;
}

/* (vmap w (lambda params . body) args...): W, its params and its args, or 0 */
static int vf_vmap(L init, L *params, L *args)
{
	L fn;
	if (!CONSP(init) || !core_sym(CAR(init), NV(VMAP)) || list_length(init) < 4 || !INTP(car(CDR(init))))
		return 0;
	fn = car(CDR(CDR(init)));
	if (!CONSP(fn) || !sym_is(CAR(fn), NV(LAMBDA)) || list_length(fn) < 3)
		return 0;
	*params = car(CDR(fn));
	*args = CDR(CDR(CDR(init)));
	if (list_length(*params) != list_length(*args))
		return 0;
	return (int)iv_to_i64(INT_IV(car(CDR(init))));
}

/* ---- effect-free forms, through the functions they call ---- */

static L vf_pure_memo = ABSENT; /* function symbol -> T effect-free, NIL not, 2 while walked */

int vf_memq(L x, L l)
{
	for (; CONSP(l); l = CDR(l))
		if (CAR(l) == x)
			return 1;
	return 0;
}

/* the builtins that change or make something, or reach outside: a call of one has an effect (a fresh
   object's identity is one: two maps that shared it would share it) */
int vf_effect_prim(const char *n)
{
	static const char *const bad[] = {
	    "RPLACA", "RPLACD", "NCONC", "NREVERSE", "SET", "INTERN", "MAKE-SYMBOL", "GENSYM", "%SORT", "GETHASH",
	    "REMHASH", "CLRHASH", "VECTOR", "MAKE-STRING-OUTPUT-STREAM", "GET-OUTPUT-STREAM-STRING", "WRITE-STRING",
	    "WRITE-CHAR", "WRITE-BYTE", "PRINT", "PRIN1", "PRINC", "TERPRI", "FRESH-LINE", "FORMAT", "ERROR",
	    "FINISH-OUTPUT", "FORCE-OUTPUT",
	    "GET-INTERNAL-REAL-TIME", "FUNCALL", "APPLY", "EVAL", "CONS", "LIST", "LIST*", "APPEND", "COPY-LIST",
	    "MAKE-LIST", "RANDOM", "THROW", "SIGNAL", NULL};
	if (!strncmp(n, "%SET", 4) || !strncmp(n, "%MAKE", 5) || !strncmp(n, "%PUT", 4) || !strncmp(n, "%WRITE", 6) ||
	    strstr(n, "STRUCT-SET") || strstr(n, "HASH-PAIRS") || !strncmp(n, "%LIST-TO", 8))
		return 1;
	static nview bad_nv[sizeof bad / sizeof *bad];
	nview v;
	return np_find(n, strlen(n), &v) && nv_member(v, bad, bad_nv);
}

int vf_pure_list(L forms, L fenv, L bound, int depth)
{
	for (; CONSP(forms); forms = CDR(forms))
		if (!vf_pure(CAR(forms), fenv, bound, depth))
			return 0;
	return 1;
}

/* the variables of lambda list LL onto BOUND */
L vf_bind_ll(L ll, L bound)
{
	for (; CONSP(ll); ll = CDR(ll))
		if (SYMBOLP(CAR(ll)))
			bound = cons(CAR(ll), bound);
		else if (CONSP(CAR(ll)) && SYMBOLP(CAR(CAR(ll))))
			bound = cons(CAR(CAR(ll)), bound);
	if (SYMBOLP(ll) && ll != NIL)
		bound = cons(ll, bound);
	return bound;
}

/* whether evaluating FORM changes nothing and reaches nothing outside (it may read the state): no SETQ but
   of a variable bound inside it (BOUND), no host function, no builtin that changes or makes something, and
   the same of each function it calls (a call of one that calls itself is taken as the rest of it is) */
int vf_pure(L form, L fenv, L bound, int depth)
{
	L op, a, m;
	nview nv = NV_NONE;
	if (!CONSP(form))
		return 1;
	if (depth > 4000)
		return 0;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op))
		return 0; /* ((lambda ...) ...): not walked */
	nv = SYM_NV(op);
	if (op == S_QUOTE || op == S_DECLARE || NV_EQ(nv, NV(GO)))
		return 1;
	if (op == S_FUNCTION)
		return 0;
	if (NV_EQ(nv, NV(BYTE)) && SYM_HOME(op) == pkg_cl)
		return vf_pure_list(a, fenv, bound, depth + 1);
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
			L b, nb = bound;
			for (b = car(a); CONSP(b); b = CDR(b)) {
				L x = CAR(b);
				if (CONSP(x) && !vf_pure(car(CDR(x)), fenv, NV_EQ(nv, NV(LET_star)) ? nb : bound, depth + 1))
					return 0;
				nb = cons(CONSP(x) ? CAR(x) : x, nb);
			}
			return vf_pure_list(cdr(a), fenv, nb, depth + 1);
		}
		if (NV_EQ(nv, NV(SETQ))) {
			for (; CONSP(a) && CONSP(CDR(a)); a = CDR(CDR(a)))
				if (!vf_memq(CAR(a), bound) || !vf_pure(CAR(CDR(a)), fenv, bound, depth + 1))
					return 0;
			return 1;
		}
		if (NV_EQ(nv, NV(MULTIPLE_VALUE_BIND)))
			return vf_pure(car(CDR(a)), fenv, bound, depth + 1) &&
			       vf_pure_list(CDR(CDR(a)), fenv, vf_bind_ll(car(a), bound), depth + 1);
		if (NV_EQ(nv, NV(MACROLET)))
			return vf_pure_list(cdr(a), fenv_add_macrolet(car(a), fenv), bound, depth + 1);
		if (NV_EQ(nv, NV(BLOCK)) || NV_EQ(nv, NV(RETURN_FROM)) || NV_EQ(nv, NV(THE)) || NV_EQ(nv, NV(EVAL_WHEN)))
			return vf_pure_list(cdr(a), fenv, bound, depth + 1);
		if (NV_EQ(nv, NV(IF)) || NV_EQ(nv, NV(PROGN)) || NV_EQ(nv, NV(LOCALLY)) || NV_EQ(nv, NV(TAGBODY)) ||
		    NV_EQ(nv, NV(MULTIPLE_VALUE_PROG1)) || NV_EQ(nv, NV(MULTIPLE_VALUE_CALL)) || NV_EQ(nv, NV(VALUES)))
			return vf_pure_list(a, fenv, bound, depth + 1);
		return 0; /* FLET, LABELS, CATCH, UNWIND-PROTECT, PROGV ...: not walked */
	}
	m = mexpand1(form, fenv);
	if (m != form)
		return vf_pure(m, fenv, bound, depth + 1);
	if (host_entry(op) != ABSENT)
		return 0;
	if (!(SYM_FLAGS(op) & SF_FBOUND))
		return 0;
	if (KIND(SYM_FN(op)) == K_PRIM) {
		if (vf_effect_prim(PRIM_NAME(SYM_FN(op))))
			return 0;
	} else if (KIND(SYM_FN(op)) == K_FN) {
		int found;
		L st;
		if (vf_pure_memo == ABSENT) {
			vf_pure_memo = mk_hash(0);
			gc_root(&vf_pure_memo);
		}
		st = hash_get(vf_pure_memo, op, &found);
		if (!found) {
			L fn = SYM_FN(op);
			int ok;
			hash_put(vf_pure_memo, op, mk_int64(2)); /* walking it: a call back in is taken as the rest */
			ok = vf_pure_list(parse_body(FN_BODY(fn), NULL, NULL), FN_FENV(fn), vf_bind_ll(FN_PARAMS(fn), NIL),
					  depth + 1);
			hash_put(vf_pure_memo, op, ok ? T : NIL);
			if (!ok)
				return 0;
		} else if (st == NIL)
			return 0;
	} else
		return 0;
	return vf_pure_list(a, fenv, bound, depth + 1);
}

L vmap_fuse_rewrite(fctx *c, L form)
{
	L r = memo_get(form, 13), bindings, b, before = NIL, run = NIL, after, args = NIL, ps, al, bodies = NIL;
	L asyms = NIL, out = NIL, decl = NIL, vars = NIL, cands = NIL, shared = NIL, x;
	int w = 0, n, k, decls;
	if (r != ABSENT)
		return r == NIL ? ABSENT : r;
	memo_put(form, 13, NIL);
	bindings = car(CDR(form));
	{
		L d = NIL;
		parse_body(CDR(CDR(form)), &d, NULL);
		decls = d != NIL;
	}
	/* the first run of two or more lane maps of one width over the same operands */
	for (b = bindings; CONSP(b); b = CDR(b)) {
		L x0 = CAR(b), p, a, rb;
		int w1;
		if (CONSP(x0) && SYMBOLP(CAR(x0)) && (w1 = vf_vmap(car(CDR(x0)), &p, &a)) > 0 && 128 % w1 == 0 &&
		    (run == NIL || (w1 == w && equal(a, args)))) {
			for (rb = run; CONSP(rb); rb = CDR(rb))
				if (vf_occurs(car(CDR(CAR(rb))), CAR(x0)) || vf_occurs(car(CDR(x0)), CAR(CAR(rb))))
					break;
			if (rb == NIL) {
				if (run == NIL) {
					w = w1;
					args = a;
				}
				run = cons(x0, run);
				continue;
			}
		}
		if (list_length(run) >= 2)
			break;
		/* not a run yet: what came before it */
		for (; CONSP(run); run = CDR(run))
			before = cons(CAR(run), before);
		before = cons(x0, before);
		w = 0;
		args = NIL;
	}
	if (list_length(run) < 2 || decls)
		return ABSENT;
	after = b;
	run = nreverse(run);
	before = nreverse(before);
	for (x = args; CONSP(x); x = CDR(x))
		if (!vf_pure(CAR(x), c->fenv, NIL, 0))
			return ABSENT;
	n = 128 / w;
	/* each map's body with its params renamed to the first map's */
	{
		L p0 = NIL, a0;
		vf_vmap(car(CDR(CAR(run))), &p0, &a0);
		ps = p0;
		for (b = run; CONSP(b); b = CDR(b)) {
			L p, a, fn = car(CDR(CDR(car(CDR(CAR(b)))))), body;
			vf_vmap(car(CDR(CAR(b))), &p, &a);
			body = CDR(CDR(fn));
			body = CDR(body) == NIL ? CAR(body) : cons(cl_sym("PROGN"), body);
			for (al = NIL, x = ps; CONSP(p); p = CDR(p), x = CDR(x))
				al = cons(cons(CAR(p), CAR(x)), al);
			bodies = cons(vf_subst(body, al), bodies);
		}
		bodies = nreverse(bodies);
	}
	/* the subforms shared: over the lane's elements alone, effect-free, at more than one place, the
	   largest first; SHARED holds the smaller ones first, each read by the ones after it */
	for (b = bodies; CONSP(b); b = CDR(b))
		cands = vf_candidates(c, CAR(b), ps, cands);
	for (;;) {
		L best = ABSENT;
		int bs = 0;
		for (x = cands; CONSP(x); x = CDR(x)) {
			int cnt = 0, sz = vf_size(CAR(x));
			for (b = bodies; CONSP(b); b = CDR(b))
				cnt += vf_count(CAR(b), CAR(x));
			if (cnt >= 2 && sz > bs && vf_pure(CAR(x), c->fenv, NIL, 0)) {
				best = CAR(x);
				bs = sz;
			}
		}
		if (best == ABSENT)
			break;
		{
			/* also in the larger ones bound before it, which then read it: it is bound first */
			L t = make_symbol("SHARED"), nb = NIL, al1 = list1(cons(best, t));
			for (b = bodies; CONSP(b); b = CDR(b))
				nb = cons(vf_subst(CAR(b), al1), nb);
			bodies = nreverse(nb);
			for (b = shared; CONSP(b); b = CDR(b))
				CDR(CAR(b)) = vf_subst(CDR(CAR(b)), al1);
			shared = cons(cons(t, best), shared);
		}
	}
	if (shared == NIL)
		return ABSENT; /* nothing to share: VMAP's own lowering */
	/* the operands, once */
	for (x = args; CONSP(x); x = CDR(x)) {
		L s = make_symbol("A");
		asyms = cons(s, asyms);
		out = cons(list2(s, CAR(x)), out);
	}
	asyms = nreverse(asyms);
	/* each lane: its elements, the shared subforms, each map's body */
	{
		L results = NIL; /* per map: the lanes' result symbols, lane 0 first */
		for (b = run; CONSP(b); b = CDR(b))
			results = cons(NIL, results);
		for (k = 0; k < n; k++) {
			L lal = NIL, rr, nr = NIL;
			for (x = ps, al = asyms; CONSP(x); x = CDR(x), al = CDR(al)) {
				L s = make_symbol("P");
				out = cons(list2(s, list3(cl_sym("LDB"), list3(cl_sym("BYTE"), mk_int64(w), mk_int64((int64_t)w * k)),
							     CAR(al))),
					   out);
				vars = cons(s, vars);
				lal = cons(cons(CAR(x), s), lal);
			}
			for (x = shared; CONSP(x); x = CDR(x)) {
				L s = make_symbol("SHARED");
				out = cons(list2(s, vf_subst(CDR(CAR(x)), lal)), out);
				lal = cons(cons(CAR(CAR(x)), s), lal);
			}
			for (x = bodies, rr = results; CONSP(x); x = CDR(x), rr = CDR(rr)) {
				L s = make_symbol("R");
				out = cons(list2(s, vf_subst(CAR(x), lal)), out);
				nr = cons(cons(s, CAR(rr)), nr);
			}
			results = nreverse(nr);
		}
		for (b = run, x = results; CONSP(b); b = CDR(b), x = CDR(x)) {
			L terms = NIL, rs = nreverse(CAR(x)), q;
			for (k = 0, q = rs; CONSP(q); q = CDR(q), k++)
				terms = cons(list3(cl_sym("ASH"),
						   list3(cl_sym("LDB"), list3(cl_sym("BYTE"), mk_int64(w), mk_int64(0)), CAR(q)),
						   mk_int64((int64_t)w * k)),
					     terms);
			out = cons(list2(CAR(CAR(b)), cons(cl_sym("LOGIOR"), nreverse(terms))), out);
		}
	}
	decl = list2(cl_sym("DECLARE"),
		     cons(cl_sym("TYPE"), cons(list2(cl_sym("UNSIGNED-BYTE"), mk_int64(w)), nreverse(vars))));
	r = list4(cl_sym("LET*"), nreverse(out), decl, cons(cl_sym("LET*"), cons(after, CDR(CDR(form)))));
	if (before != NIL)
		r = list3(cl_sym("LET*"), before, r);
	memo_put(form, 13, r);
	return r;
}
