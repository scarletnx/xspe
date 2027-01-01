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
 * since. Inside a DOTIMES that stores nothing (passpaged.lisp), FN's calls are then computed once for each page:
 * the loop opens FN's scope (%PAGED-SCOPE), and each call looks in a table of its spec first (lw_call). The
 * scope and the tables are each thread's own (__thread): a thread that stores is not in another's scope. */

static L pg_seen = ABSENT; /* paged functions whose scope variables are declared */

int pg_info(L fsym, int *arg, int *bits)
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

static L pg_inner = ABSENT; /* the DOTIMES a %PAGED-SCOPE is lowering: not wrapped again */

/* (dotimes ...) -> (%paged-scope (FN...) (dotimes ...)) via passpaged.lisp; ABSENT otherwise */
L paged_scope_rewrite(fctx *c, L form)
{
	if (form == pg_inner) {
		pg_inner = ABSENT;
		return ABSENT;
	}
	return pass_paged(c, form);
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
