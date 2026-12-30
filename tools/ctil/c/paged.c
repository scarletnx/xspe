/* paged.c - calls once for each page (DEFINE-PAGED, docs/ctil.md "Calls once for each page")
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "passes.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>


/* ---- calls once for each page (DEFINE-PAGED, docs/ctil.md "Calls once for each page") ----------------
 * (define-paged FN ARG BITS) declares that FN keeps the low BITS bits of its argument ARG in its result,
 * that the other bits depend only on that argument's page (its other bits), on FN's other arguments and on
 * memory, and that a call may be skipped when the same call of the page was made and no memory changed
 * since. Inside a DOTIMES that stores nothing (pg_walk), FN's calls are then computed once for each page:
 * the loop opens FN's scope (%PAGED-SCOPE), and each call looks in a table of its spec first (lw_call). The
 * scope and the tables are each thread's own (__thread): a thread that stores is not in another's scope. */

static L pg_seen = ABSENT; /* paged functions whose scope variables are declared */

static int pg_info(L fsym, int *arg, int *bits)
{
	L pl, v;
	if (!SYMBOLP(fsym))
		return 0;
	for (pl = SYM_PLIST(fsym); CONSP(pl) && CONSP(CDR(pl)); pl = CDR(CDR(pl)))
		if (kw_is(CAR(pl), NV(k_CTIL_PAGED))) {
			v = CAR(CDR(pl));
			if (!CONSP(v) || !INTP(CAR(v)) || !CONSP(CDR(v)) || !INTP(CAR(CDR(v))) ||
			    !iv_fits_i64(INT_IV(CAR(v))) || !iv_fits_i64(INT_IV(CAR(CDR(v)))))
				return 0;
			*arg = (int)iv_to_i64(INT_IV(CAR(v)));
			*bits = (int)iv_to_i64(INT_IV(CAR(CDR(v))));
			return *arg >= 0 && *bits > 0 && *bits < 64;
		}
	return 0;
}

/* S's table of its results by page, once: its return and its parameters are final */
static void pg_table(spec *s)
{
	char *tab = fmt("pgt_%s", s->cname);
	int pa, pb, i;
	if (s->pgtab != 1 || !pg_info(s->sym, &pa, &pb) || s->ret->k != LT_INT || s->ret->bits > 64)
		return; /* used by a discarded pass alone, when the return is no such integer */
	s->pgtab |= 2;
	sb_printf(&structs_out, "struct %s_e {\n\tuint64_t gen, key;\n\t%s val;\n", tab, lt_ctype(s->ret));
	for (i = 0; i < s->nargs; i++)
		if (i != pa)
			sb_printf(&structs_out, "\t%s a%d;\n", lt_ctype(s->plt[i]), i);
	if (ctil_opt.emit_parts > 1 && !lowering_engine) {
		sb_printf(&structs_out,
			  "};\n#if defined(CTIL_TLS_BY_CALL) && !defined(CTIL_ONE_THREAD)\n"
			  "#ifdef CTIL_PART0\n"
			  "extern __thread CTIL_PART_VIS struct %s_e %s[1024] __attribute__((unused));\n"
			  "#else\n"
			  "extern CTIL_PART_VIS struct %s_e *%s_addr(void);\n"
			  "#define %s (%s_addr())\n"
			  "#endif\n"
			  "#else\n"
			  "extern __thread CTIL_PART_VIS struct %s_e %s[1024] __attribute__((unused));\n"
			  "#endif\n\n",
			  tab, tab, tab, tab, tab, tab, tab, tab);
		sb_printf(&part0_defs,
			  "__thread CTIL_PART_VIS struct %s_e %s[1024] __attribute__((unused));\n"
			  "#if defined(CTIL_TLS_BY_CALL) && !defined(CTIL_ONE_THREAD)\n"
			  "CTIL_PART_VIS struct %s_e *%s_addr(void) { return %s; }\n"
			  "#endif\n\n",
			  tab, tab, tab, tab, tab);
	} else {
		sb_printf(&structs_out, "};\nstatic __thread struct %s_e %s[1024] __attribute__((unused));\n\n", tab, tab);
	}
}

/* FSYM's scope: open (pgo_) while a loop that stores nothing runs, and its generation (pgg_) */
static void pg_declare(L fsym)
{
	int found;
	if (pg_seen == ABSENT) {
		pg_seen = mk_hash(0);
		gc_root(&pg_seen);
	}
	hash_get(pg_seen, fsym, &found);
	if (found)
		return;
	hash_put(pg_seen, fsym, T);
	if (ctil_opt.emit_parts > 1 && !lowering_engine) {
		const char *pgo = mangle("pgo_", fsym), *pgg = mangle("pgg_", fsym);
		sb_printf(&structs_out,
			  "extern __thread CTIL_PART_VIS int %s __attribute__((unused));\n"
			  "extern __thread CTIL_PART_VIS uint64_t %s __attribute__((unused));\n\n",
			  pgo, pgg);
		sb_printf(&part0_defs,
			  "__thread CTIL_PART_VIS int %s __attribute__((unused));\n"
			  "__thread CTIL_PART_VIS uint64_t %s __attribute__((unused));\n\n",
			  pgo, pgg);
	} else {
		sb_printf(&structs_out, "static __thread int %s __attribute__((unused));\nstatic __thread uint64_t %s __attribute__((unused));\n\n",
			  mangle("pgo_", fsym), mangle("pgg_", fsym));
	}
}

static int pg_walk_list(L forms, L fenv, L *calls, int depth)
{
	for (; CONSP(forms); forms = CDR(forms))
		if (pg_walk(CAR(forms), fenv, calls, depth))
			return 1;
	return 0;
}

static L pg_fns = ABSENT; /* function -> 1 stores (or not known), 0 stores nothing; T while walked */

int pg_member(L x, L list)
{
	for (; CONSP(list); list = CDR(list))
		if (CAR(list) == x)
			return 1;
	return 0;
}

/* 1 when FORM may store into memory: a global's SETQ, a slot's or an element's store, a byte copy, a host
 * function that STORELESS-HOSTS does not list, a function that does so; the paged functions it calls (their
 * own effects are declared skippable) are added to *CALLS */
int pg_walk(L form, L fenv, L *calls, int depth)
{
	L op, a, m, f;
	nview nv = NV_NONE;
	int pa, pb, found;
	if (!CONSP(form))
		return 0;
	if (depth > 4000)
		return 1;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op))
		return pg_walk_list(form, fenv, calls, depth + 1);
	nv = SYM_NV(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE || NV_EQ(nv, NV(GO)) || NV_EQ(nv, NV(pct_SLOT_OFFSET)) ||
	    NV_EQ(nv, NV(pct_ENTRY_ADDRESS)) || NV_EQ(nv, NV(LOAD_TIME_VALUE)))
		return 0;
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
			L b;
			for (b = car(a); CONSP(b); b = CDR(b))
				if (CONSP(CAR(b)) && pg_walk(car(CDR(CAR(b))), fenv, calls, depth + 1))
					return 1;
			return pg_walk_list(cdr(a), fenv, calls, depth + 1);
		}
		if (NV_EQ(nv, NV(SETQ))) {
			for (; CONSP(a); a = cdr(CDR(a))) {
				if (!SYMBOLP(CAR(a)) || (SYM_FLAGS(CAR(a)) & SF_SPECIAL))
					return 1;
				if (pg_walk(car(CDR(a)), fenv, calls, depth + 1))
					return 1;
			}
			return 0;
		}
		if (NV_EQ(nv, NV(MACROLET)))
			return pg_walk_list(cdr(a), fenv_add_macrolet(car(a), fenv), calls, depth + 1);
		if (NV_EQ(nv, NV(BLOCK)) || NV_EQ(nv, NV(RETURN_FROM)) || NV_EQ(nv, NV(THE)) || NV_EQ(nv, NV(EVAL_WHEN)) ||
		    NV_EQ(nv, NV(MULTIPLE_VALUE_BIND)))
			return pg_walk_list(cdr(a), fenv, calls, depth + 1);
		if (NV_EQ(nv, NV(TAGBODY))) {
			for (; CONSP(a); a = CDR(a))
				if (CONSP(CAR(a)) && pg_walk(CAR(a), fenv, calls, depth + 1))
					return 1;
			return 0;
		}
		return pg_walk_list(a, fenv, calls, depth + 1);
	}
	m = mexpand(form, fenv);
	if (m != form)
		return pg_walk(m, fenv, calls, depth + 1);
	if (NV_EQ(nv, NV(pct_STRUCT_SET)) || NV_EQ(nv, NV(pct_SET_SVREF)) || NV_EQ(nv, NV(pct_BE_SCATTER)) ||
	    NV_EQ(nv, NV(pct_MEM_GET)) || NV_EQ(nv, NV(pct_MEM_PUT)))
		return 1;
	if (NV_EQ(nv, NV(FUNCALL))) {
		L fn = car(a);
		if (!CONSP(fn) || (CAR(fn) != S_FUNCTION && CAR(fn) != S_QUOTE) || !SYMBOLP(car(CDR(fn))))
			return 1;
		op = car(CDR(fn));
		if (!strncmp(SYM_NAME(op), "(SETF ", 6))
			return 1;
		a = CDR(a);
	}
	if (pg_info(op, &pa, &pb)) {
		if (!pg_member(op, *calls))
			*calls = cons(op, *calls);
		return pg_walk_list(a, fenv, calls, depth + 1);
	}
	if (host_entry(op) != ABSENT) {
		if (!pg_member(op, core_value("*CTIL-STORELESS-HOSTS*")))
			return 1;
	} else if ((SYM_FLAGS(op) & SF_FBOUND) && KIND(SYM_FN(op)) == K_FN) {
		L r, fn = SYM_FN(op), mine = NIL;
		if (pg_fns == ABSENT) {
			pg_fns = mk_hash(0);
			gc_root(&pg_fns);
		}
		r = hash_get(pg_fns, op, &found);
		if (found && r == T)
			return 1; /* recursion: not known */
		if (!found) {
			int w;
			hash_put(pg_fns, op, T);
			w = pg_walk_list(parse_body(FN_BODY(fn), NULL, NULL), FN_FENV(fn), &mine, depth + 1);
			r = cons(w ? T : NIL, mine);
			hash_put(pg_fns, op, r);
		}
		if (CAR(r) != NIL)
			return 1;
		for (f = CDR(r); CONSP(f); f = CDR(f))
			if (!pg_member(CAR(f), *calls))
				*calls = cons(CAR(f), *calls);
	}
	return pg_walk_list(a, fenv, calls, depth + 1);
}

/* 1 when FORM leaves itself by a RETURN-FROM or GO to a block or tag that it does not make */
int pg_exits(L form, L fenv, L blocks, L tags, int depth)
{
	L op, a, m, p;
	nview nv = NV_NONE;
	if (!CONSP(form))
		return 0;
	if (depth > 4000)
		return 1;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op)) {
		for (p = form; CONSP(p); p = CDR(p))
			if (pg_exits(CAR(p), fenv, blocks, tags, depth + 1))
				return 1;
		return 0;
	}
	nv = SYM_NV(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE)
		return 0;
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (NV_EQ(nv, NV(GO)))
			return !pg_member(car(a), tags);
		if (NV_EQ(nv, NV(RETURN_FROM))) {
			if (!pg_member(car(a), blocks))
				return 1;
			a = cdr(a);
		} else if (NV_EQ(nv, NV(BLOCK))) {
			blocks = cons(car(a), blocks);
			a = cdr(a);
		} else if (NV_EQ(nv, NV(TAGBODY))) {
			for (p = a; CONSP(p); p = CDR(p))
				if (!CONSP(CAR(p)))
					tags = cons(CAR(p), tags);
		} else if (NV_EQ(nv, NV(MACROLET))) {
			fenv = fenv_add_macrolet(car(a), fenv);
			a = cdr(a);
		} else if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
			for (p = car(a); CONSP(p); p = CDR(p))
				if (CONSP(CAR(p)) && pg_exits(car(CDR(CAR(p))), fenv, blocks, tags, depth + 1))
					return 1;
			a = cdr(a);
		}
		for (p = a; CONSP(p); p = CDR(p))
			if (pg_exits(CAR(p), fenv, blocks, tags, depth + 1))
				return 1;
		return 0;
	}
	m = mexpand(form, fenv);
	if (m != form)
		return pg_exits(m, fenv, blocks, tags, depth + 1);
	for (p = a; CONSP(p); p = CDR(p))
		if (pg_exits(CAR(p), fenv, blocks, tags, depth + 1))
			return 1;
	return 0;
}

static L pg_inner = ABSENT; /* the DOTIMES a %PAGED-SCOPE is lowering: not wrapped again */

/* (dotimes ...) -> (%paged-scope (FN...) (dotimes ...)) when it stores nothing, leaves only by its end and
 * calls paged functions FN...; ABSENT otherwise */
L paged_scope_rewrite(fctx *c, L form)
{
	L calls = NIL, r;
	if (form == pg_inner) {
		pg_inner = ABSENT;
		return ABSENT;
	}
	if ((r = memo_get(form, 10)) != ABSENT)
		return r == NIL ? ABSENT : r;
	if (list_length(car(CDR(form))) > 2 || pg_exits(form, c->fenv, NIL, NIL, 0) ||
	    pg_walk(form, c->fenv, &calls, 0) || calls == NIL) {
		memo_put(form, 10, NIL);
		return ABSENT;
	}
	r = list3(cl_sym("%PAGED-SCOPE"), calls, form);
	memo_put(form, 10, r);
	return r;
}

/* %paged-scope: paged_scope_rewrite's */
cv lw_paged_prim(fctx *c, L form, int *handled)
{
	L a = CDR(form);
	nview nv = SYM_NV(CAR(form));
	if (NV_EQ(nv, NV(pct_PAGED_SCOPE))) { /* (%paged-scope (fn...) loop): paged_scope_rewrite's */
		L f, saved = ABSENT;
		char **sv;
		int k = 0, i;
		for (f = car(a); CONSP(f); f = CDR(f))
			k++;
		sv = ctil_alloc(sizeof(char *) * (size_t)(k ? k : 1));
		for (f = car(a), i = 0; CONSP(f); f = CDR(f), i++) {
			char *open = mangle("pgo_", CAR(f));
			pg_declare(CAR(f));
			sv[i] = newtmp(c, "pgs");
			emit(c, "int %s = %s;", sv[i], open);
			emit(c, "if (!%s)", sv[i]);
			emit(c, "\t%s++;", mangle("pgg_", CAR(f)));
			emit(c, "%s = 1;", open);
		}
		saved = pg_inner;
		pg_inner = car(CDR(a));
		lw(c, car(CDR(a)), 0);
		pg_inner = saved;
		for (f = car(a), i = 0; CONSP(f); f = CDR(f), i++)
			emit(c, "%s = %s;", mangle("pgo_", CAR(f)), sv[i]);
		return CV("0", lt_k(LT_NIL));
	}
	*handled = 0;
	return CV(NULL, NULL);
}

/* The call of spec S with the values V of types PLT into the new variable T, when its function is paged: its table
 * first, while a loop has its scope open */
int pass_call(fctx *c, spec *s, cv *v, lt **plt, int n, char *t, L form)
{
	L fsym = s->sym;
	int i, pa, pb;
	if (!pg_info(fsym, &pa, &pb))
		return 0;
	{
		char *tab = fmt("pgt_%s", s->cname), *pe = newtmp(c, "pe"), *pk = newtmp(c, "pk");
		char *open = mangle("pgo_", fsym), *gen = mangle("pgg_", fsym), **an;
		const char *rt = lt_ctype(s->ret);
		sbuf hit = {0, 0, 0}, put = {0, 0, 0}, call = {0, 0, 0};
		if (pa >= n || s->ret->k != LT_INT || s->ret->bits > 64 || plt[pa]->k != LT_INT ||
		    plt[pa]->bits > 64)
			ctil_error(form, "DEFINE-PAGED %s: its argument %d and its result must be integers of "
					 "64 bits or fewer", SYM_NAME(fsym), pa);
		pg_declare(fsym);
		/* the table holds the result: declared when no later pass can widen it */
		s->pgtab |= 1;
		if (s->state == 2)
			pg_table(s);
		an = ctil_alloc(sizeof(char *) * (size_t)n);
		emit(c, "%s %s;", rt, t);
		emit(c, "{");
		for (i = 0; i < n; i++) {
			an[i] = newtmp(c, "pa");
			emit(c, "%s %s = %s;", lt_ctype(plt[i]), an[i], conv(c, v[i], plt[i], form));
		}
		emit(c, "uint64_t %s = (uint64_t)%s >> %d;", pk, an[pa], pb);
		emit(c, "struct %s_e *%s = &%s[%s & 1023u];", tab, pe, tab, pk);
		sb_printf(&hit, "%s && %s->gen == %s && %s->key == %s", open, pe, gen, pe, pk);
		sb_printf(&call, "%s(", s->cname);
		for (i = 0; i < n; i++) {
			sb_printf(&call, "%s%s", i ? ", " : "", an[i]);
			if (i != pa) {
				sb_printf(&hit, " && %s->a%d == %s", pe, i, an[i]);
				sb_printf(&put, " %s->a%d = %s;", pe, i, an[i]);
			}
		}
		sb_add(&call, ")");
		emit(c, "if (%s)", sb_take(&hit));
		emit(c, "\t%s = (%s)(%s->val | ((%s)%s & %s));", t, rt, pe, rt, an[pa],
		     u_lit((UINT64_C(1) << pb) - 1));
		emit(c, "else {");
		emit(c, "\t%s = %s;", t, sb_take(&call));
		emit(c, "\tif (%s) {", open);
		emit(c, "\t\t%s->gen = %s; %s->key = %s; %s->val = (%s)(%s & ~(%s)%s);%s", pe, gen, pe,
		     pk, pe, rt, t, rt, u_lit((UINT64_C(1) << pb) - 1), put.p ? put.p : "");
		emit(c, "\t}");
		emit(c, "}");
		emit(c, "}");
		free(hit.p);
		free(put.p);
	}
	return 1;
}

/* S is lowered: its return and its parameters are final */
void pass_spec_done(spec *s) { pg_table(s); }
