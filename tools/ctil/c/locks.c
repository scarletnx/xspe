/* locks.c - weak waits, weak sections, and the operations a held lock forbids (src/core/wait.lisp, lock.lisp)
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "passes.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>


static int hoist_walk_list(L clock, L forms, L fenv, L seen, int depth)
{
	for (; CONSP(forms); forms = CDR(forms))
		if (!hoist_walk(clock, CAR(forms), fenv, seen, depth))
			return 0;
	return 1;
}

int hoist_walk(L clock, L form, L fenv, L seen, int depth)
{
	L op, a, m, f;
	nview nv = NV_NONE;
	int found;
	if (!CONSP(form))
		return 1;
	if (depth > 2000)
		return 0;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op))
		return hoist_walk_list(clock, form, fenv, seen, depth + 1);
	nv = SYM_NV(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE || NV_EQ(nv, NV(GO)))
		return 1;
	if (core_sym(op, NV(WAIT_FOR)) || core_sym(op, NV(WAIT_UNTIL)))
		return 0;
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
			L b;
			for (b = car(a); CONSP(b); b = CDR(b))
				if (CONSP(CAR(b)) && !hoist_walk(clock, car(CDR(CAR(b))), fenv, seen, depth + 1))
					return 0;
			return hoist_walk_list(clock, cdr(a), fenv, seen, depth + 1);
		}
		if (NV_EQ(nv, NV(MACROLET)))
			return hoist_walk_list(clock, cdr(a), fenv_add_macrolet(car(a), fenv), seen, depth + 1);
		if (NV_EQ(nv, NV(BLOCK)) || NV_EQ(nv, NV(RETURN_FROM)) || NV_EQ(nv, NV(THE)) || NV_EQ(nv, NV(EVAL_WHEN)))
			return hoist_walk_list(clock, cdr(a), fenv, seen, depth + 1);
		return hoist_walk_list(clock, a, fenv, seen, depth + 1);
	}
	m = mexpand(form, fenv);
	if (m != form)
		return hoist_walk(clock, m, fenv, seen, depth + 1);
	if (op == clock)
		return 0;
	if (host_entry(op) != ABSENT) {
		for (f = core_value("*CTIL-LOCK-FREE-HOSTS*"); CONSP(f); f = CDR(f))
			if (CAR(f) == op)
				break;
		if (!CONSP(f))
			return 0;
	} else if ((SYM_FLAGS(op) & SF_FBOUND) && KIND(SYM_FN(op)) == K_FN) {
		hash_get(seen, op, &found);
		if (!found) {
			L fn = SYM_FN(op);
			hash_put(seen, op, T);
			if (!hoist_walk_list(clock, parse_body(FN_BODY(fn), NULL, NULL), FN_FENV(fn), seen, depth + 1))
				return 0;
		}
	}
	return hoist_walk_list(clock, a, fenv, seen, depth + 1);
}

static L hoist_seen = ABSENT; /* the functions one hoist's walk went into: a hash table */

/* BODY with the start of its first weak WAIT-FOR at its head, or BODY */
L weak_wait_hoist(fctx *c, L body)
{
	L memo, p, before = NIL, wf = ABSENT, weakp, findw, clock, start, rest, out;
	int k;
	if (!CONSP(body) || !CONSP(CDR(body)))
		return body;
	if ((memo = memo_get(body, 8)) != ABSENT)
		return memo;
	weakp = sym_in("CORE", "WAIT-WEAK-P");
	findw = sym_in("CORE", "FIND-WAIT");
	out = body;
	for (p = body, k = 0; weakp != ABSENT && findw != ABSENT && CONSP(p); p = CDR(p), k++) {
		L f = CAR(p);
		if (CONSP(f) && core_sym(CAR(f), NV(WAIT_FOR)) && CONSP(CDR(f)) && CONSP(car(CDR(f)))) {
			L name = car(car(CDR(f)));
			if (k > 0 &&
			    eval(list3(weakp, list2(S_QUOTE, name), list2(S_QUOTE, f)), NIL, NIL) != NIL)
				wf = p;
			break;
		}
	}
	if (wf != ABSENT) {
		L f = CAR(wf), name = car(car(CDR(f)));
		L entry = eval(list3(findw, list2(S_QUOTE, name), list2(S_QUOTE, f)), NIL, NIL);
		clock = ABSENT;
		for (p = CDR(entry); CONSP(p) && CONSP(CDR(p)); p = CDR(CDR(p)))
			if (kw_is(CAR(p), NV(k_CLOCK)))
				clock = CAR(CDR(p));
		if (hoist_seen == ABSENT)
			gc_root(&hoist_seen);
		hoist_seen = mk_hash(0);
		for (p = body; p != wf; p = CDR(p))
			if (!hoist_walk(clock, CAR(p), c->fenv, hoist_seen, 0))
				break;
		if (p == wf && clock != ABSENT) {
			start = make_symbol("START");
			for (p = body; p != wf; p = CDR(p))
				before = cons(CAR(p), before);
			rest = cons(list3(sym_in("CORE", "WAIT-UNTIL"), car(CDR(f)),
					  list3(sym_in("COMMON-LISP", "+"), start, car(CDR(CDR(f))))),
				    CDR(wf));
			for (; CONSP(before); before = CDR(before))
				rest = cons(CAR(before), rest);
			out = list1(cons(sym_in("COMMON-LISP", "LET"),
					 cons(list1(list2(start, list1(clock))), rest)));
		}
	}
	memo_put(body, 8, out);
	return out;
}

static L weak_seen = ABSENT; /* the functions walked: a hash table */

L core_value(const char *name)
{
	L s = sym_in("CORE", name);
	return s != ABSENT && (SYM_FLAGS(s) & SF_BOUND) ? SYM_VALUE(s) : NIL;
}

static char *weak_chain(wchain *ch)
{
	sbuf b = {0, 0, 0};
	wchain *stack[64];
	int n = 0;
	for (; ch && n < 64; ch = ch->up)
		stack[n++] = ch;
	while (n--)
		sb_printf(&b, "%s%s", SYM_NAME(stack[n]->fn), n ? " -> " : "");
	return sb_take(&b);
}

static const char *weak_lock_role(L lock, L host)
{
	L l, p;
	for (l = core_value("*CTIL-LOCKS*"); CONSP(l); l = CDR(l)) {
		if (!NV_EQ(SYM_NV(car(CAR(l))), SYM_NV(lock)))
			continue;
		for (p = CDR(CAR(l)); CONSP(p) && CONSP(CDR(p)); p = CDR(CDR(p))) {
			L v = CAR(CDR(p)), w;
			if (v == host)
				return kw_is(CAR(p), NV(k_TAKE)) ? "takes the lock" : "lets the lock go";
			for (w = v; CONSP(w); w = CDR(w))
				if (CAR(w) == host)
					return "waits on the lock";
		}
	}
	return NULL;
}

static void weak_global(L lock, L sym, L form, wchain *ch, int assigned)
{
	L g;
	for (g = core_value("*CTIL-WEAK-GLOBALS*"); CONSP(g); g = CDR(g))
		if (car(CAR(g)) == sym) {
			if (assigned && kw_is(cdr(CAR(g)), NV(k_FROZEN)))
				ctil_error(form, "a section that runs without the lock %s assigns the global %s, declared "
						 ":frozen (through %s): only inside STRONGLY",
					   SYM_NAME(lock), SYM_NAME(sym), weak_chain(ch));
			return;
		}
	ctil_error(form, "a section that runs without the lock %s %s the global %s, which no WEAK-GLOBALS "
			 "declares (through %s): only inside STRONGLY",
		   SYM_NAME(lock), assigned ? "assigns" : "refers to", SYM_NAME(sym), weak_chain(ch));
}

static int weak_is_global(L x) { return SYMBOLP(x) && (SYM_FLAGS(x) & SF_SPECIAL) && !(SYM_FLAGS(x) & SF_CONST); }

static void weak_walk_list(L lock, L forms, L fenv, wchain *ch, int depth)
{
	for (; CONSP(forms); forms = CDR(forms))
		weak_walk(lock, CAR(forms), fenv, ch, depth);
}

static void weak_walk_fn(L lock, L fsym, wchain *ch, int depth)
{
	L fn = SYM_FN(fsym), save_pkg = code_pkg;
	wchain here;
	int found;
	if (weak_seen == ABSENT) {
		weak_seen = mk_hash(0);
		gc_root(&weak_seen);
	}
	hash_get(weak_seen, fsym, &found);
	if (found)
		return;
	hash_put(weak_seen, fsym, lock);
	here.fn = fsym;
	here.up = ch;
	code_pkg = FN_PKG(fn);
	weak_walk_list(lock, parse_body(FN_BODY(fn), NULL, NULL), FN_FENV(fn), &here, depth + 1);
	code_pkg = save_pkg;
}

void weak_walk(L lock, L form, L fenv, wchain *ch, int depth)
{
	L op, a, m;
	nview nv = NV_NONE;
	if (depth > 4000)
		ctil_error(form, "a section that runs without the lock %s is too deep to check (through %s)",
			   SYM_NAME(lock), weak_chain(ch));
	if (weak_is_global(form)) {
		weak_global(lock, form, form, ch, 0);
		return;
	}
	if (!CONSP(form))
		return;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op)) {
		weak_walk_list(lock, form, fenv, ch, depth + 1);
		return;
	}
	nv = SYM_NV(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE || NV_EQ(nv, NV(GO)) || NV_EQ(nv, NV(pct_SLOT_OFFSET)) ||
	    NV_EQ(nv, NV(pct_ENTRY_ADDRESS)) || NV_EQ(nv, NV(LOAD_TIME_VALUE)) || core_sym(op, NV(STRONGLY)))
		return;
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
			L b;
			for (b = car(a); CONSP(b); b = CDR(b))
				if (CONSP(CAR(b)))
					weak_walk(lock, car(CDR(CAR(b))), fenv, ch, depth + 1);
			weak_walk_list(lock, cdr(a), fenv, ch, depth + 1);
		} else if (NV_EQ(nv, NV(SETQ))) {
			for (; CONSP(a); a = cdr(CDR(a))) {
				if (weak_is_global(CAR(a)))
					weak_global(lock, CAR(a), form, ch, 1);
				weak_walk(lock, car(CDR(a)), fenv, ch, depth + 1);
			}
		} else if (NV_EQ(nv, NV(MACROLET)))
			weak_walk_list(lock, cdr(a), fenv_add_macrolet(car(a), fenv), ch, depth + 1);
		else if (NV_EQ(nv, NV(BLOCK)) || NV_EQ(nv, NV(RETURN_FROM)) || NV_EQ(nv, NV(THE)) ||
			 NV_EQ(nv, NV(EVAL_WHEN)) || NV_EQ(nv, NV(MULTIPLE_VALUE_BIND)))
			weak_walk_list(lock, cdr(a), fenv, ch, depth + 1);
		else if (NV_EQ(nv, NV(TAGBODY))) {
			for (; CONSP(a); a = CDR(a))
				if (CONSP(CAR(a)))
					weak_walk(lock, CAR(a), fenv, ch, depth + 1);
		} else
			weak_walk_list(lock, a, fenv, ch, depth + 1);
		return;
	}
	m = mexpand1(form, fenv);
	if (m != form) {
		weak_walk(lock, m, fenv, ch, depth + 1);
		return;
	}
	if (NV_EQ(nv, NV(FUNCALL)) && CONSP(a) && CONSP(CAR(a)) && CAR(CAR(a)) == S_FUNCTION &&
	    SYMBOLP(car(CDR(CAR(a))))) {
		op = car(CDR(CAR(a)));
		a = CDR(a);
	}
	/* text goes out by HOST-WRITE-BUF, whatever form or function writes it (text_rewrite) */
	if (text_form_p(form))
		ctil_error(form, "a section that runs without the lock %s writes text, by %s (through %s): only inside STRONGLY",
			   SYM_NAME(lock), SYM_NAME(op), weak_chain(ch));
	if (host_entry(op) != ABSENT) {
		L f;
		const char *role = weak_lock_role(lock, op);
		if (role)
			ctil_error(form, "a section that runs without the lock %s %s, by %s (through %s)", SYM_NAME(lock),
				   role, SYM_NAME(op), weak_chain(ch));
		for (f = core_value("*CTIL-LOCK-FREE-HOSTS*"); CONSP(f); f = CDR(f))
			if (CAR(f) == op)
				break;
		if (!CONSP(f))
			ctil_error(form, "a section that runs without the lock %s calls the host function %s, which no "
					 "LOCK-FREE-HOSTS lists (through %s): only inside STRONGLY",
				   SYM_NAME(lock), SYM_NAME(op), weak_chain(ch));
	} else if ((SYM_FLAGS(op) & SF_FBOUND) && KIND(SYM_FN(op)) == K_FN)
		weak_walk_fn(lock, op, ch, depth);
	weak_walk_list(lock, a, fenv, ch, depth + 1);
}

/* (weak-section (LOCK) form else): the macro gives FORM where the build
 * weakens LOCK and ELSE elsewhere; here FORM is checked before it is lowered */
cv lw_weak_section(fctx *c, L form, int want)
{
	L lock = car(car(CDR(form))), body = car(CDR(CDR(form)));
	L weakened = sym_in("CORE", "LOCK-WEAKENED-P");
	if (weakened == ABSENT ||
	    eval(list3(weakened, list2(S_QUOTE, lock), list2(S_QUOTE, form)), NIL, NIL) == NIL)
		return lw_tail(c, car(CDR(CDR(CDR(form)))), want);
	if (memo_get(form, 7) == ABSENT) {
		wchain here;
		here.fn = c->sp->sym;
		here.up = NULL;
		weak_walk(lock, body, c->fenv, &here, 0);
		memo_put(form, 7, T);
	}
	return lw_tail(c, body, want);
}

static L never_eff = ABSENT;
static L never_eff_weak = ABSENT;
static L never_seen0 = ABSENT;
static L never_seen_w0 = ABSENT;
static L never_seen1 = ABSENT;
static L never_reach_id = ABSENT;
static L never_scc0 = ABSENT;
static L never_scc1 = ABSENT;

static L unwrap_funcall_target(L fnform)
{
	if (CONSP(fnform) && (CAR(fnform) == S_FUNCTION || CAR(fnform) == S_QUOTE)) {
		L tgt = car(CDR(fnform));
		if (SYMBOLP(tgt) ||
		    (CONSP(tgt) && SYMBOLP(CAR(tgt)) && NV_EQ(SYM_NV(CAR(tgt)), NV(SETF)) &&
		     CONSP(CDR(tgt)) && SYMBOLP(CAR(CDR(tgt)))))
			return fn_name_sym(tgt);
	}
	return ABSENT;
}

static int never_class_bit(const never_ctx *ctx, L cls)
{
	int i;
	if (!SYMBOLP(cls))
		return -1;
	for (i = 0; i < ctx->nnevers; i++)
		if (NV_EQ(SYM_NV(ctx->nevers[i]), SYM_NV(cls)))
			return i;
	return -1;
}

static uint64_t never_op_mask(const never_ctx *ctx, L op)
{
	uint64_t m = 0;
	L p;
	for (p = ctx->host_does; CONSP(p); p = CDR(p)) {
		L e = CAR(p);
		if (CONSP(e) && CAR(e) == op) {
			int b = never_class_bit(ctx, CDR(e));
			if (b >= 0)
				m |= (uint64_t)1 << b;
		}
	}
	return m;
}

static uint64_t never_fn_allow_mask(const never_ctx *ctx, L fn)
{
	uint64_t m = 0;
	L p;
	for (p = ctx->allows; CONSP(p); p = CDR(p)) {
		L e = CAR(p);
		if (!CONSP(e) || !SYMBOLP(CAR(e)) || !CONSP(CDR(e)) || !CONSP(CDR(CDR(e))))
			continue;
		if (NV_EQ(SYM_NV(CAR(e)), SYM_NV(ctx->lock)) && CAR(CDR(CDR(e))) == fn) {
			int b = never_class_bit(ctx, CAR(CDR(e)));
			if (b >= 0)
				m |= (uint64_t)1 << b;
		}
	}
	return m;
}

static int lock_delta_step(int d, int op_d)
{
	if (op_d > 0)
		return d < 1 ? d + 1 : 1;
	if (op_d < 0)
		return d > -1 ? d - 1 : -1;
	return d;
}

static int lock_delta_list(never_ctx *ctx, L forms, L fenv, dlfun *dlfuns, int d, int *jumped, int *may_acq,
			   delta_blk *blks, delta_tb *tbs, int in_weak, int ast_depth, int call_depth)
{
	for (; CONSP(forms); forms = CDR(forms))
		d = lock_delta_form(ctx, CAR(forms), fenv, dlfuns, d, jumped, may_acq, blks, tbs, in_weak, ast_depth, call_depth);
	return d;
}

static int lock_delta_params(never_ctx *ctx, L params, L fenv, dlfun *dlfuns, int d, int *jumped, int *may_acq,
			     delta_blk *blks, delta_tb *tbs, int in_weak, int ast_depth, int call_depth)
{
	int opt = 0;
	L p;
	for (p = params; CONSP(p); p = CDR(p)) {
		L x = CAR(p);
		if (x == S_OPTIONAL || x == S_KEY || x == S_AUX) {
			opt = 1;
			continue;
		}
		if (x == S_REST || x == S_BODY || x == S_ALLOW_OTHER_KEYS)
			continue;
		if (opt && CONSP(x) && CONSP(CDR(x))) {
			int id = lock_delta_form(ctx, CAR(CDR(x)), fenv, dlfuns, 0, jumped, may_acq, blks, tbs, in_weak,
						 ast_depth + 1, call_depth);
			if (id > 0)
				d = lock_delta_step(d, 1);
		}
	}
	return d;
}

int lock_delta_form(never_ctx *ctx, L form, L fenv, dlfun *dlfuns, int d, int *jumped, int *may_acq,
			   delta_blk *blks, delta_tb *tbs, int in_weak, int ast_depth, int call_depth)
{
	L op, a, m;
	nview nv;
	int msteps = 0;
again:
	if (ast_depth > 4000)
		ctil_error(form, "lock %s :never delta check is too deep", SYM_NAME(ctx->lock));
	if (!CONSP(form))
		return d;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op))
		return lock_delta_list(ctx, form, fenv, dlfuns, d, jumped, may_acq, blks, tbs, in_weak, ast_depth + 1, call_depth);
	nv = SYM_NV(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE || NV_EQ(nv, NV(pct_SLOT_OFFSET)) ||
	    NV_EQ(nv, NV(pct_ENTRY_ADDRESS)) || NV_EQ(nv, NV(LOAD_TIME_VALUE)))
		return d;
	if (core_sym(op, NV(WITHOUT_LOCK)) && CONSP(a) && CONSP(CAR(a)) && SYMBOLP(CAR(CAR(a)))) {
		if (NV_EQ(SYM_NV(CAR(CAR(a))), SYM_NV(ctx->lock))) {
			int inner_d = lock_delta_list(ctx, CDR(a), fenv, dlfuns, 0, jumped, may_acq, blks, tbs, 0,
						      ast_depth + 1, call_depth);
			return inner_d > 0 ? lock_delta_step(d, 1) : d;
		}
		return lock_delta_list(ctx, CDR(a), fenv, dlfuns, d, jumped, may_acq, blks, tbs, in_weak, ast_depth + 1, call_depth);
	}
	if (core_sym(op, NV(STRONGLY)) && CONSP(a) && CONSP(CAR(a)) && SYMBOLP(CAR(CAR(a)))) {
		if (NV_EQ(SYM_NV(CAR(CAR(a))), SYM_NV(ctx->lock))) {
			if (in_weak)
				return lock_delta_list(ctx, CDR(a), fenv, dlfuns, lock_delta_step(d, 1), jumped, may_acq,
						       blks, tbs, 0, ast_depth + 1, call_depth);
			return lock_delta_list(ctx, CDR(a), fenv, dlfuns, d, jumped, may_acq, blks, tbs, 0,
					       ast_depth + 1, call_depth);
		}
		return lock_delta_list(ctx, CDR(a), fenv, dlfuns, d, jumped, may_acq, blks, tbs, in_weak, ast_depth + 1, call_depth);
	}
	if (core_sym(op, NV(WEAK_SECTION)) && CONSP(a) && CONSP(CAR(a)) && SYMBOLP(CAR(CAR(a)))) {
		L wlock = CAR(CAR(a)), wbody = car(CDR(a)), ebody = car(cdr(CDR(a)));
		if (ctx->weakened_fn != ABSENT &&
		    eval(list3(ctx->weakened_fn, list2(S_QUOTE, wlock), list2(S_QUOTE, form)), NIL, NIL) != NIL) {
			int same = NV_EQ(SYM_NV(wlock), SYM_NV(ctx->lock));
			int wd = lock_delta_form(ctx, wbody, fenv, dlfuns, same ? 0 : d, jumped, may_acq, blks, tbs,
						 same ? 1 : in_weak, ast_depth + 1, call_depth);
			if (same)
				return wd > 0 ? lock_delta_step(d, 1) : d;
			return wd;
		}
		return lock_delta_form(ctx, ebody, fenv, dlfuns, d, jumped, may_acq, blks, tbs, in_weak, ast_depth + 1, call_depth);
	}
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (NV_EQ(nv, NV(RETURN_FROM))) {
			L bname = car(a);
			delta_blk *b;
			d = lock_delta_list(ctx, cdr(a), fenv, dlfuns, d, jumped, may_acq, blks, tbs, in_weak, ast_depth + 1, call_depth);
			for (b = blks; b; b = b->up)
				if (b->name == bname) {
					if (d > 0)
						b->exit_pos = 1;
					if (d >= 0)
						b->exit_nonneg = 1;
					return d;
				}
			if (d > 0)
				*may_acq = 1;
			*jumped = 1;
			return d;
		}
		if (NV_EQ(nv, NV(GO))) {
			if (CONSP(a)) {
				L tag = CAR(a);
				delta_tb *t;
				for (t = tbs; t; t = t->up) {
					int i;
					for (i = 0; i < t->ntags; i++)
						if (eql(t->tags[i], tag)) {
							if (d > 0)
								t->go_pos = 1;
							t->go_any = 1;
							return d;
						}
					t->go_any = 1;
				}
			}
			if (d > 0)
				*may_acq = 1;
			*jumped = 1;
			return d;
		}
		if (NV_EQ(nv, NV(IF))) {
			int any_pos = 0, all_neg = 1, cur_d = d, ifsteps = 0;
			for (;;) {
				L test = car(a), th = car(cdr(a)), el = car(cdr(cdr(a))), tm;
				int d0 = lock_delta_form(ctx, test, fenv, dlfuns, cur_d, jumped, may_acq, blks, tbs, in_weak,
							 ast_depth + 1, call_depth);
				tm = mexpand(test, fenv);
				if (tm == T) {
					int dt = lock_delta_form(ctx, th, fenv, dlfuns, d0, jumped, may_acq, blks, tbs, in_weak,
								 ast_depth + 1, call_depth);
					if (dt > 0)
						any_pos = 1;
					if (dt != -1)
						all_neg = 0;
					return any_pos ? 1 : (all_neg ? -1 : 0);
				}
				if (tm != NIL) {
					int j1 = 0, ma1 = 0;
					int d1 = lock_delta_form(ctx, th, fenv, dlfuns, d0, &j1, &ma1, blks, tbs, in_weak,
								 ast_depth + 1, call_depth);
					if (j1)
						*jumped = 1;
					if (ma1)
						*may_acq = 1;
					if (d1 > 0)
						any_pos = 1;
					if (d1 != -1)
						all_neg = 0;
				}
				cur_d = d0;
				while (CONSP(el) && SYMBOLP(CAR(el)) && !(SYM_FLAGS(CAR(el)) & SF_SPECOP) &&
				       !fenv_local_fn(fenv, CAR(el)) && !core_sym(CAR(el), NV(WITHOUT_LOCK)) &&
				       !core_sym(CAR(el), NV(STRONGLY)) && !core_sym(CAR(el), NV(WEAK_SECTION))) {
					L em = mexpand1(el, fenv);
					if (em == el)
						break;
					el = em;
					if (++ifsteps > 20000)
						ctil_error(el, "lock %s :never delta IF chain too long", SYM_NAME(ctx->lock));
				}
				if (CONSP(el) && SYMBOLP(CAR(el)) && (SYM_FLAGS(CAR(el)) & SF_SPECOP) &&
				    NV_EQ(SYM_NV(CAR(el)), NV(IF))) {
					a = CDR(el);
					continue;
				}
				{
					int j2 = 0, ma2 = 0;
					int d2 = lock_delta_form(ctx, el, fenv, dlfuns, cur_d, &j2, &ma2, blks, tbs, in_weak,
								 ast_depth + 1, call_depth);
					if (j2)
						*jumped = 1;
					if (ma2)
						*may_acq = 1;
					if (d2 > 0)
						any_pos = 1;
					if (d2 != -1)
						all_neg = 0;
					return any_pos ? 1 : (all_neg ? -1 : 0);
				}
			}
		}
		if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
			L b;
			for (b = car(a); CONSP(b); b = CDR(b))
				if (CONSP(CAR(b)))
					d = lock_delta_form(ctx, car(CDR(CAR(b))), fenv, dlfuns, d, jumped, may_acq, blks, tbs, in_weak,
							    ast_depth + 1, call_depth);
			return lock_delta_list(ctx, cdr(a), fenv, dlfuns, d, jumped, may_acq, blks, tbs, in_weak, ast_depth + 1, call_depth);
		}
		if (NV_EQ(nv, NV(SETQ))) {
			for (; CONSP(a); a = cdr(CDR(a)))
				d = lock_delta_form(ctx, car(CDR(a)), fenv, dlfuns, d, jumped, may_acq, blks, tbs, in_weak,
						    ast_depth + 1, call_depth);
			return d;
		}
		if (NV_EQ(nv, NV(MACROLET)))
			return lock_delta_list(ctx, cdr(a), fenv_add_macrolet(car(a), fenv), dlfuns, d, jumped, may_acq,
					       blks, tbs, in_weak, ast_depth + 1, call_depth);
		if (NV_EQ(nv, NV(FLET)) || NV_EQ(nv, NV(LABELS))) {
			int labels = NV_EQ(nv, NV(LABELS));
			L p, inner = fenv;
			dlfun stack_nodes[32];
			dlfun *nodes = stack_nodes;
			dlfun *cur = dlfuns;
			int cap = 0, nn = 0, i, res;
			for (p = car(a); CONSP(p); p = CDR(p))
				if (CONSP(CAR(p))) {
					inner = cons(cons(fn_name_sym(CAR(CAR(p))), T), inner);
					cap++;
				}
			if (cap > 32) {
				nodes = (dlfun *)malloc((size_t)cap * sizeof(dlfun));
				if (!nodes)
					ctil_error(form, "out of memory in lock %s :never delta check", SYM_NAME(ctx->lock));
			}
			for (p = car(a); CONSP(p); p = CDR(p))
				if (CONSP(CAR(p)) && CONSP(CDR(CAR(p)))) {
					nodes[nn].name = fn_name_sym(CAR(CAR(p)));
					nodes[nn].params = CAR(CDR(CAR(p)));
					nodes[nn].body = parse_body(CDR(CDR(CAR(p))), NULL, NULL);
					nodes[nn].fenv = labels ? inner : fenv;
					nodes[nn].up = cur;
					nodes[nn].call_lfuns = NULL;
					nodes[nn].active[0] = nodes[nn].active[1] = 0;
					nodes[nn].hit[0] = nodes[nn].hit[1] = 0;
					nodes[nn].val[0] = nodes[nn].val[1] = 0;
					cur = &nodes[nn];
					nn++;
				}
			for (i = 0; i < nn; i++)
				nodes[i].call_lfuns = labels ? cur : dlfuns;
			res = lock_delta_list(ctx, cdr(a), inner, cur, d, jumped, may_acq, blks, tbs, in_weak, ast_depth + 1, call_depth);
			if (nodes != stack_nodes)
				free(nodes);
			return res;
		}
		if (NV_EQ(nv, NV(BLOCK))) {
			delta_blk blk;
			blk.name = car(a);
			blk.exit_pos = 0;
			blk.exit_nonneg = 0;
			blk.up = blks;
			d = lock_delta_list(ctx, cdr(a), fenv, dlfuns, d, jumped, may_acq, &blk, tbs, in_weak, ast_depth + 1, call_depth);
			if (blk.exit_pos && d <= 0)
				return 1;
			if (blk.exit_nonneg && d < 0)
				return 0;
			return d;
		}
		if (NV_EQ(nv, NV(THE)) || NV_EQ(nv, NV(EVAL_WHEN)) || NV_EQ(nv, NV(MULTIPLE_VALUE_BIND)))
			return lock_delta_list(ctx, cdr(a), fenv, dlfuns, d, jumped, may_acq, blks, tbs, in_weak, ast_depth + 1, call_depth);
		if (NV_EQ(nv, NV(TAGBODY))) {
			L s_tags[32];
			L *tags = s_tags;
			delta_tb tb;
			L p;
			int cap = 0, nt = 0;
			for (p = a; CONSP(p); p = CDR(p))
				if (!CONSP(CAR(p)))
					cap++;
			if (cap > 32) {
				tags = (L *)malloc((size_t)cap * sizeof(L));
				if (!tags)
					ctil_error(form, "out of memory in lock %s :never delta check", SYM_NAME(ctx->lock));
			}
			for (p = a; CONSP(p); p = CDR(p))
				if (!CONSP(CAR(p)))
					tags[nt++] = CAR(p);
			tb.tags = tags;
			tb.ntags = nt;
			tb.go_pos = 0;
			tb.go_any = 0;
			tb.up = tbs;
			for (p = a; CONSP(p); p = CDR(p))
				if (CONSP(CAR(p)))
					d = lock_delta_form(ctx, CAR(p), fenv, dlfuns, d, jumped, may_acq, blks, &tb, in_weak,
							    ast_depth + 1, call_depth);
			if (tb.go_pos && d <= 0)
				d = 1;
			if (tb.go_any && d < 0)
				d = 0;
			if (tags != s_tags)
				free(tags);
			return d;
		}
		return lock_delta_list(ctx, a, fenv, dlfuns, d, jumped, may_acq, blks, tbs, in_weak, ast_depth + 1, call_depth);
	}
	if (!fenv_local_fn(fenv, op)) {
		m = mexpand1(form, fenv);
		if (m != form) {
			if (++msteps > 4000)
				ctil_error(form, "lock %s :never delta macro expansion too deep", SYM_NAME(ctx->lock));
			form = m;
			goto again;
		}
	}
	if (NV_EQ(nv, NV(FUNCALL)) && CONSP(a)) {
		L tgt = unwrap_funcall_target(CAR(a));
		if (tgt != ABSENT) {
			op = tgt;
			a = CDR(a);
		}
	}
	d = lock_delta_list(ctx, a, fenv, dlfuns, d, jumped, may_acq, blks, tbs, in_weak, ast_depth + 1, call_depth);
	{
		dlfun *lf;
		int wk = in_weak ? 1 : 0;
		for (lf = dlfuns; lf; lf = lf->up)
			if (lf->name == op) {
				int iter, res = 0;
				if (lf->active[wk]) {
					lf->hit[wk] = 1;
					return lock_delta_step(d, lf->val[wk]);
				}
				lf->active[wk] = 1;
				lf->val[wk] = 0;
				for (iter = 0; iter < 4; iter++) {
					int lj = 0, lma = 0, nd;
					lf->hit[wk] = 0;
					nd = lock_delta_params(ctx, lf->params, lf->fenv, lf->call_lfuns, 0, &lj, &lma,
							       blks, tbs, wk, ast_depth + 1, call_depth + 1);
					nd = lock_delta_list(ctx, lf->body, lf->fenv, lf->call_lfuns, nd, &lj, &lma,
							     blks, tbs, wk, ast_depth + 1, call_depth + 1);
					if (lma || nd > 0)
						nd = 1;
					else if (lj && nd < 0)
						nd = 0;
					res = nd;
					if (!lf->hit[wk] || res == lf->val[wk])
						break;
					lf->val[wk] = res;
				}
				lf->active[wk] = 0;
				return lock_delta_step(d, res);
			}
	}
	if (fenv_local_fn(fenv, op))
		return d;
	return lock_delta_step(d, lock_delta_fn(ctx, op, in_weak, call_depth + 1));
}

static int lock_reach_intern(never_ctx *ctx, lock_reach *rc, L fsym)
{
	int found, id;
	L v;
	if (!SYMBOLP(fsym) || !(SYM_FLAGS(fsym) & SF_FBOUND) || KIND(SYM_FN(fsym)) != K_FN)
		return -1;
	v = hash_get(never_reach_id, fsym, &found);
	if (found)
		return (int)iv_to_i64(INT_IV(v));
	if (rc->nfn >= rc->cap_fn) {
		int nc = rc->cap_fn ? rc->cap_fn * 2 : 256;
		rc->syms = (L *)realloc(rc->syms, (size_t)nc * sizeof(L));
		rc->rev_head = (int *)realloc(rc->rev_head, (size_t)nc * sizeof(int));
		rc->can_reach = (unsigned char *)realloc(rc->can_reach, (size_t)nc);
		if (!rc->syms || !rc->rev_head || !rc->can_reach)
			ctil_error(fsym, "out of memory in lock %s :never reachability scan", SYM_NAME(ctx->lock));
		rc->cap_fn = nc;
	}
	id = rc->nfn++;
	rc->syms[id] = fsym;
	rc->rev_head[id] = -1;
	rc->can_reach[id] = 0;
	hash_put(never_reach_id, fsym, mk_int64(id));
	return id;
}

static void lock_reach_add_rev(never_ctx *ctx, lock_reach *rc, int callee, int caller)
{
	int e;
	if (callee < 0 || caller < 0 || callee == caller)
		return;
	if (rc->nedge >= rc->cap_edge) {
		int nc = rc->cap_edge ? rc->cap_edge * 2 : 512;
		rc->rev_to = (int *)realloc(rc->rev_to, (size_t)nc * sizeof(int));
		rc->rev_next = (int *)realloc(rc->rev_next, (size_t)nc * sizeof(int));
		if (!rc->rev_to || !rc->rev_next)
			ctil_error(ABSENT, "out of memory in lock %s :never reachability scan", SYM_NAME(ctx->lock));
		rc->cap_edge = nc;
	}
	e = rc->nedge++;
	rc->rev_to[e] = caller;
	rc->rev_next[e] = rc->rev_head[callee];
	rc->rev_head[callee] = e;
}

static void lock_reach_scan_list(never_ctx *ctx, lock_reach *rc, int caller, L forms, L fenv, int depth)
{
	for (; CONSP(forms); forms = CDR(forms))
		lock_reach_scan_form(ctx, rc, caller, CAR(forms), fenv, depth);
}

static void lock_reach_scan_params(never_ctx *ctx, lock_reach *rc, int caller, L params, L fenv, int depth)
{
	int opt = 0;
	L p;
	for (p = params; CONSP(p); p = CDR(p)) {
		L x = CAR(p);
		if (x == S_OPTIONAL || x == S_KEY || x == S_AUX) {
			opt = 1;
			continue;
		}
		if (x == S_REST || x == S_BODY || x == S_ALLOW_OTHER_KEYS)
			continue;
		if (opt && CONSP(x) && CONSP(CDR(x)))
			lock_reach_scan_form(ctx, rc, caller, CAR(CDR(x)), fenv, depth + 1);
	}
}

void lock_reach_scan_form(never_ctx *ctx, lock_reach *rc, int caller, L form, L fenv, int depth)
{
	L op, a, m;
	nview nv;
	int msteps = 0;
again:
	if (depth > 4000)
		ctil_error(form, "lock %s :never reachability scan is too deep", SYM_NAME(ctx->lock));
	if (!CONSP(form))
		return;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op)) {
		lock_reach_scan_list(ctx, rc, caller, form, fenv, depth + 1);
		return;
	}
	nv = SYM_NV(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE || NV_EQ(nv, NV(pct_SLOT_OFFSET)) ||
	    NV_EQ(nv, NV(pct_ENTRY_ADDRESS)) || NV_EQ(nv, NV(LOAD_TIME_VALUE)))
		return;
	if (core_sym(op, NV(WITHOUT_LOCK)) && CONSP(a) && CONSP(CAR(a)) && SYMBOLP(CAR(CAR(a)))) {
		lock_reach_scan_list(ctx, rc, caller, CDR(a), fenv, depth + 1);
		return;
	}
	if (core_sym(op, NV(STRONGLY)) && CONSP(a) && CONSP(CAR(a)) && SYMBOLP(CAR(CAR(a)))) {
		if (NV_EQ(SYM_NV(CAR(CAR(a))), SYM_NV(ctx->lock)))
			rc->can_reach[caller] = 1;
		lock_reach_scan_list(ctx, rc, caller, CDR(a), fenv, depth + 1);
		return;
	}
	if (core_sym(op, NV(WEAK_SECTION)) && CONSP(a) && CONSP(CAR(a)) && SYMBOLP(CAR(CAR(a)))) {
		lock_reach_scan_form(ctx, rc, caller, car(CDR(a)), fenv, depth + 1);
		lock_reach_scan_form(ctx, rc, caller, car(cdr(CDR(a))), fenv, depth + 1);
		return;
	}
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (NV_EQ(nv, NV(GO)))
			return;
		if (NV_EQ(nv, NV(IF))) {
			int ifsteps = 0;
			for (;;) {
				L test = car(a), th = car(cdr(a)), el = car(cdr(cdr(a))), tm;
				lock_reach_scan_form(ctx, rc, caller, test, fenv, depth + 1);
				tm = mexpand(test, fenv);
				if (tm == T) {
					lock_reach_scan_form(ctx, rc, caller, th, fenv, depth + 1);
					return;
				}
				if (tm != NIL)
					lock_reach_scan_form(ctx, rc, caller, th, fenv, depth + 1);
				while (CONSP(el) && SYMBOLP(CAR(el)) && !(SYM_FLAGS(CAR(el)) & SF_SPECOP) &&
				       !fenv_local_fn(fenv, CAR(el)) && !core_sym(CAR(el), NV(WITHOUT_LOCK)) &&
				       !core_sym(CAR(el), NV(STRONGLY)) && !core_sym(CAR(el), NV(WEAK_SECTION))) {
					L em = mexpand1(el, fenv);
					if (em == el)
						break;
					el = em;
					if (++ifsteps > 20000)
						ctil_error(el, "lock %s :never reachability IF chain too long", SYM_NAME(ctx->lock));
				}
				if (CONSP(el) && SYMBOLP(CAR(el)) && (SYM_FLAGS(CAR(el)) & SF_SPECOP) &&
				    NV_EQ(SYM_NV(CAR(el)), NV(IF))) {
					a = CDR(el);
					continue;
				}
				lock_reach_scan_form(ctx, rc, caller, el, fenv, depth + 1);
				return;
			}
		}
		if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
			L b;
			for (b = car(a); CONSP(b); b = CDR(b))
				if (CONSP(CAR(b)))
					lock_reach_scan_form(ctx, rc, caller, car(CDR(CAR(b))), fenv, depth + 1);
			lock_reach_scan_list(ctx, rc, caller, cdr(a), fenv, depth + 1);
			return;
		}
		if (NV_EQ(nv, NV(SETQ))) {
			for (; CONSP(a); a = cdr(CDR(a)))
				lock_reach_scan_form(ctx, rc, caller, car(CDR(a)), fenv, depth + 1);
			return;
		}
		if (NV_EQ(nv, NV(MACROLET))) {
			lock_reach_scan_list(ctx, rc, caller, cdr(a), fenv_add_macrolet(car(a), fenv), depth + 1);
			return;
		}
		if (NV_EQ(nv, NV(FLET)) || NV_EQ(nv, NV(LABELS))) {
			int labels = NV_EQ(nv, NV(LABELS));
			L p, inner = fenv;
			for (p = car(a); CONSP(p); p = CDR(p))
				if (CONSP(CAR(p)))
					inner = cons(cons(fn_name_sym(CAR(CAR(p))), T), inner);
			for (p = car(a); CONSP(p); p = CDR(p))
				if (CONSP(CAR(p)) && CONSP(CDR(CAR(p)))) {
					L lfenv = labels ? inner : fenv;
					lock_reach_scan_params(ctx, rc, caller, CAR(CDR(CAR(p))), lfenv, depth + 1);
					lock_reach_scan_list(ctx, rc, caller, parse_body(CDR(CDR(CAR(p))), NULL, NULL), lfenv, depth + 1);
				}
			lock_reach_scan_list(ctx, rc, caller, cdr(a), inner, depth + 1);
			return;
		}
		if (NV_EQ(nv, NV(BLOCK)) || NV_EQ(nv, NV(RETURN_FROM)) || NV_EQ(nv, NV(THE)) ||
		    NV_EQ(nv, NV(EVAL_WHEN)) || NV_EQ(nv, NV(MULTIPLE_VALUE_BIND))) {
			lock_reach_scan_list(ctx, rc, caller, cdr(a), fenv, depth + 1);
			return;
		}
		if (NV_EQ(nv, NV(TAGBODY))) {
			L p;
			for (p = a; CONSP(p); p = CDR(p))
				if (CONSP(CAR(p)))
					lock_reach_scan_form(ctx, rc, caller, CAR(p), fenv, depth + 1);
			return;
		}
		lock_reach_scan_list(ctx, rc, caller, a, fenv, depth + 1);
		return;
	}
	if (!fenv_local_fn(fenv, op)) {
		m = mexpand1(form, fenv);
		if (m != form) {
			if (++msteps > 4000)
				ctil_error(form, "lock %s :never reachability macro expansion too deep", SYM_NAME(ctx->lock));
			form = m;
			goto again;
		}
	}
	if (NV_EQ(nv, NV(FUNCALL)) && CONSP(a)) {
		L tgt = unwrap_funcall_target(CAR(a));
		if (tgt != ABSENT) {
			op = tgt;
			a = CDR(a);
		}
	}
	lock_reach_scan_list(ctx, rc, caller, a, fenv, depth + 1);
	if (fenv_local_fn(fenv, op))
		return;
	if ((ctx->take != NIL && op == ctx->take) || (ctx->release != NIL && op == ctx->release) ||
	    (ctx->upgrade != NIL && op == ctx->upgrade)) {
		rc->can_reach[caller] = 1;
		return;
	}
	{
		int cid = lock_reach_intern(ctx, rc, op);
		if (cid >= 0)
			lock_reach_add_rev(ctx, rc, cid, caller);
	}
}

static unsigned char *lock_reach_build(never_ctx *ctx, L *esyms, int nent)
{
	lock_reach rc;
	int k, qi, head = 0, tail = 0;
	int *bfs = NULL;
	memset(&rc, 0, sizeof rc);
	for (k = 0; k < nent; k++)
		lock_reach_intern(ctx, &rc, esyms[k]);
	for (qi = 0; qi < rc.nfn; qi++) {
		L fsym = rc.syms[qi], fn = SYM_FN(fsym), save_pkg = code_pkg;
		code_pkg = FN_PKG(fn);
		lock_reach_scan_params(ctx, &rc, qi, FN_PARAMS(fn), FN_FENV(fn), 0);
		lock_reach_scan_list(ctx, &rc, qi, parse_body(FN_BODY(fn), NULL, NULL), FN_FENV(fn), 0);
		code_pkg = save_pkg;
	}
	if (rc.nfn > 0) {
		bfs = (int *)malloc((size_t)rc.nfn * sizeof(int));
		if (!bfs)
			ctil_error(ABSENT, "out of memory in lock %s :never reachability BFS", SYM_NAME(ctx->lock));
		for (k = 0; k < rc.nfn; k++)
			if (rc.can_reach[k])
				bfs[tail++] = k;
		while (head < tail) {
			int u = bfs[head++], e;
			for (e = rc.rev_head[u]; e >= 0; e = rc.rev_next[e]) {
				int p = rc.rev_to[e];
				if (!rc.can_reach[p]) {
					rc.can_reach[p] = 1;
					bfs[tail++] = p;
				}
			}
		}
		free(bfs);
	}
	free(rc.syms);
	free(rc.rev_head);
	free(rc.rev_to);
	free(rc.rev_next);
	return rc.can_reach;
}

static int lock_delta_eval_one(never_ctx *ctx, L fsym, int wk, int call_depth)
{
	L fn = SYM_FN(fsym), save_pkg = code_pkg;
	int jumped = 0, may_acq = 0, nd;
	code_pkg = FN_PKG(fn);
	nd = lock_delta_params(ctx, FN_PARAMS(fn), FN_FENV(fn), NULL, 0, &jumped, &may_acq, NULL, NULL, wk, 0, call_depth);
	nd = lock_delta_list(ctx, parse_body(FN_BODY(fn), NULL, NULL), FN_FENV(fn), NULL, nd, &jumped, &may_acq,
			     NULL, NULL, wk, 0, call_depth);
	code_pkg = save_pkg;
	if (may_acq || nd > 0)
		nd = 1;
	else if (jumped && nd < 0)
		nd = 0;
	return nd;
}

int lock_delta_fn(never_ctx *ctx, L fsym, int in_weak, int call_depth)
{
	L v, sv, eff_tab, scc_tab;
	int found, sfound, sid, parent, d;
	int wk = in_weak ? 1 : 0;
	if (!SYMBOLP(fsym))
		return 0;
	if (ctx->take != NIL && fsym == ctx->take)
		return 1;
	if (ctx->release != NIL && fsym == ctx->release)
		return -1;
	if (!(SYM_FLAGS(fsym) & SF_FBOUND) || KIND(SYM_FN(fsym)) != K_FN)
		return 0;
	eff_tab = wk ? never_eff_weak : never_eff;
	v = hash_get(eff_tab, fsym, &found);
	if (found)
		return (int)iv_to_i64(INT_IV(v));
	if (ctx->reach_can) {
		int rfound;
		L rid = hash_get(never_reach_id, fsym, &rfound);
		if (rfound && !ctx->reach_can[(int)iv_to_i64(INT_IV(rid))]) {
			hash_put(eff_tab, fsym, mk_int64(0));
			return 0;
		}
	}
	scc_tab = wk ? never_scc1 : never_scc0;
	sv = hash_get(scc_tab, fsym, &sfound);
	if (sfound) {
		delta_scc_node *sn;
		sid = (int)iv_to_i64(INT_IV(sv));
		sn = &ctx->scc_nodes[sid];
		if (ctx->scc_eval && sn->in_scc)
			return sn->val;
		if (sn->on_stack) {
			if (ctx->scc_cur >= 0) {
				if (sid == ctx->scc_cur)
					sn->self_loop = 1;
				if (sn->dfn < ctx->scc_nodes[ctx->scc_cur].low)
					ctx->scc_nodes[ctx->scc_cur].low = sn->dfn;
			}
			return sn->val;
		}
		return sn->val;
	}
	if (call_depth > 4096)
		ctil_error(fsym, "lock %s :never delta call chain is too deep at %s", SYM_NAME(ctx->lock), SYM_NAME(fsym));
	if (ctx->scc_n >= ctx->scc_cap) {
		int nc = ctx->scc_cap ? ctx->scc_cap * 2 : 64;
		ctx->scc_nodes = (delta_scc_node *)realloc(ctx->scc_nodes, (size_t)nc * sizeof(delta_scc_node));
		if (!ctx->scc_nodes)
			ctil_error(fsym, "out of memory in lock %s :never delta check", SYM_NAME(ctx->lock));
		ctx->scc_cap = nc;
	}
	if (ctx->scc_sp >= ctx->scc_stack_cap) {
		int nc = ctx->scc_stack_cap ? ctx->scc_stack_cap * 2 : 64;
		ctx->scc_stack = (int *)realloc(ctx->scc_stack, (size_t)nc * sizeof(int));
		if (!ctx->scc_stack)
			ctil_error(fsym, "out of memory in lock %s :never delta check", SYM_NAME(ctx->lock));
		ctx->scc_stack_cap = nc;
	}
	sid = ctx->scc_n++;
	ctx->scc_nodes[sid].fsym = fsym;
	ctx->scc_nodes[sid].wk = wk;
	ctx->scc_nodes[sid].dfn = ++ctx->scc_dfn;
	ctx->scc_nodes[sid].low = ctx->scc_nodes[sid].dfn;
	ctx->scc_nodes[sid].val = 0;
	ctx->scc_nodes[sid].on_stack = 1;
	ctx->scc_nodes[sid].in_scc = 0;
	ctx->scc_nodes[sid].self_loop = 0;
	hash_put(scc_tab, fsym, mk_int64(sid));
	ctx->scc_stack[ctx->scc_sp++] = sid;
	parent = ctx->scc_cur;
	ctx->scc_cur = sid;
	d = lock_delta_eval_one(ctx, fsym, wk, call_depth + 1);
	ctx->scc_cur = parent;
	ctx->scc_nodes[sid].val = d;
	if (parent >= 0 && ctx->scc_nodes[sid].low < ctx->scc_nodes[parent].low)
		ctx->scc_nodes[parent].low = ctx->scc_nodes[sid].low;
	if (ctx->scc_nodes[sid].low == ctx->scc_nodes[sid].dfn) {
		int smem[64];
		int *members = smem;
		int m = 0, mi, cap = 64;
		for (;;) {
			int w = ctx->scc_stack[--ctx->scc_sp];
			if (m >= cap) {
				int nc = cap * 2;
				int *nb = (int *)malloc((size_t)nc * sizeof(int));
				if (!nb)
					ctil_error(fsym, "out of memory in lock %s :never delta SCC", SYM_NAME(ctx->lock));
				memcpy(nb, members, (size_t)m * sizeof(int));
				if (members != smem)
					free(members);
				members = nb;
				cap = nc;
			}
			members[m++] = w;
			ctx->scc_nodes[w].on_stack = 0;
			ctx->scc_nodes[w].in_scc = 1;
			if (w == sid)
				break;
		}
		if (m > 1 || ctx->scc_nodes[sid].self_loop) {
			int prev_eval = ctx->scc_eval, iter, max_iter = m * 2 + 4;
			if (max_iter > 64)
				max_iter = 64;
			ctx->scc_eval = 1;
			for (iter = 0; iter < max_iter; iter++) {
				int changed = 0;
				for (mi = 0; mi < m; mi++) {
					int mid = members[mi];
					int nv = lock_delta_eval_one(ctx, ctx->scc_nodes[mid].fsym,
								     ctx->scc_nodes[mid].wk, call_depth + 1);
					if (nv != ctx->scc_nodes[mid].val) {
						ctx->scc_nodes[mid].val = nv;
						changed = 1;
					}
				}
				if (!changed)
					break;
			}
			ctx->scc_eval = prev_eval;
		}
		for (mi = 0; mi < m; mi++) {
			int mid = members[mi];
			L mtab = ctx->scc_nodes[mid].wk ? never_eff_weak : never_eff;
			ctx->scc_nodes[mid].in_scc = 0;
			hash_put(mtab, ctx->scc_nodes[mid].fsym, mk_int64(ctx->scc_nodes[mid].val));
		}
		d = ctx->scc_nodes[sid].val;
		if (members != smem)
			free(members);
	}
	return d;
}

static int never_walk_list(never_ctx *ctx, L forms, L fenv, nlfun *lfuns, tb_ctx *tbs, walk_blk *wblks,
			   wchain *ch, int held, int in_weak, uint64_t active, int depth)
{
	for (; CONSP(forms); forms = CDR(forms))
		held = never_walk(ctx, CAR(forms), fenv, lfuns, tbs, wblks, ch, held, held ? 0 : in_weak, active, depth);
	return held;
}

static int never_walk_params(never_ctx *ctx, L params, L fenv, nlfun *lfuns, tb_ctx *tbs, walk_blk *wblks,
			     wchain *ch, int held, int in_weak, uint64_t active, int depth)
{
	int opt = 0;
	L p;
	for (p = params; CONSP(p); p = CDR(p)) {
		L x = CAR(p);
		if (x == S_OPTIONAL || x == S_KEY || x == S_AUX) {
			opt = 1;
			continue;
		}
		if (x == S_REST || x == S_BODY || x == S_ALLOW_OTHER_KEYS)
			continue;
		if (opt && CONSP(x) && CONSP(CDR(x))) {
			int h_out = never_walk(ctx, CAR(CDR(x)), fenv, lfuns, tbs, wblks, ch, held, held ? 0 : in_weak, active, depth + 1);
			held |= h_out;
		}
	}
	return held;
}

static void never_walk_fn(never_ctx *ctx, L fsym, wchain *ch, int held, int in_weak, uint64_t active, int depth)
{
	L fn = SYM_FN(fsym), save_pkg = code_pkg, tab, prev;
	uint64_t child_active = active & ~never_fn_allow_mask(ctx, fsym);
	uint64_t prev_mask = 0;
	int found, h, wk = held ? 0 : (in_weak ? 1 : 0);
	wchain here;
	if (!child_active)
		return;
	tab = held ? never_seen1 : (wk ? never_seen_w0 : never_seen0);
	prev = hash_get(tab, fsym, &found);
	if (found)
		prev_mask = iv_lo(INT_IV(prev));
	if ((prev_mask & child_active) == child_active)
		return;
	hash_put(tab, fsym, mk_int_u64(prev_mask | child_active));
	here.fn = fsym;
	here.up = ch;
	code_pkg = FN_PKG(fn);
	h = never_walk_params(ctx, FN_PARAMS(fn), FN_FENV(fn), NULL, NULL, NULL, &here, held, wk, child_active, depth + 1);
	never_walk_list(ctx, parse_body(FN_BODY(fn), NULL, NULL), FN_FENV(fn), NULL, NULL, NULL, &here, h, h ? 0 : wk, child_active, depth + 1);
	code_pkg = save_pkg;
}

int never_walk(never_ctx *ctx, L form, L fenv, nlfun *lfuns, tb_ctx *tbs, walk_blk *wblks,
		      wchain *ch, int held, int in_weak, uint64_t active, int depth)
{
	L op, a, m;
	nview nv;
	int msteps = 0;
	if (held)
		in_weak = 0;
again:
	if (depth > 4000)
		ctil_error(form, "lock %s :never check is too deep (through %s)", SYM_NAME(ctx->lock), weak_chain(ch));
	if (!CONSP(form))
		return held;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op))
		return never_walk_list(ctx, form, fenv, lfuns, tbs, wblks, ch, held, in_weak, active, depth + 1);
	nv = SYM_NV(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE || NV_EQ(nv, NV(pct_SLOT_OFFSET)) ||
	    NV_EQ(nv, NV(pct_ENTRY_ADDRESS)) || NV_EQ(nv, NV(LOAD_TIME_VALUE)))
		return held;
	if (core_sym(op, NV(WITHOUT_LOCK)) && CONSP(a) && CONSP(CAR(a)) && SYMBOLP(CAR(CAR(a)))) {
		if (NV_EQ(SYM_NV(CAR(CAR(a))), SYM_NV(ctx->lock))) {
			int h_out = never_walk_list(ctx, CDR(a), fenv, lfuns, tbs, wblks, ch, 0, 0, active, depth + 1);
			return held | h_out;
		}
		return never_walk_list(ctx, CDR(a), fenv, lfuns, tbs, wblks, ch, held, in_weak, active, depth + 1);
	}
	if (core_sym(op, NV(STRONGLY)) && CONSP(a) && CONSP(CAR(a)) && SYMBOLP(CAR(CAR(a)))) {
		if (NV_EQ(SYM_NV(CAR(CAR(a))), SYM_NV(ctx->lock))) {
			if (in_weak)
				return never_walk_list(ctx, CDR(a), fenv, lfuns, tbs, wblks, ch, 1, 0, active, depth + 1);
			return never_walk_list(ctx, CDR(a), fenv, lfuns, tbs, wblks, ch, held, 0, active, depth + 1);
		}
		return never_walk_list(ctx, CDR(a), fenv, lfuns, tbs, wblks, ch, held, in_weak, active, depth + 1);
	}
	if (core_sym(op, NV(WEAK_SECTION)) && CONSP(a) && CONSP(CAR(a)) && SYMBOLP(CAR(CAR(a)))) {
		L wlock = CAR(CAR(a)), wbody = car(CDR(a)), ebody = car(cdr(CDR(a)));
		if (ctx->weakened_fn != ABSENT &&
		    eval(list3(ctx->weakened_fn, list2(S_QUOTE, wlock), list2(S_QUOTE, form)), NIL, NIL) != NIL) {
			int same = NV_EQ(SYM_NV(wlock), SYM_NV(ctx->lock));
			int h_out = never_walk(ctx, wbody, fenv, lfuns, tbs, wblks, ch, same ? 0 : held, same ? 1 : in_weak, active, depth + 1);
			return same ? (held | h_out) : h_out;
		}
		return never_walk(ctx, ebody, fenv, lfuns, tbs, wblks, ch, held, in_weak, active, depth + 1);
	}
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (NV_EQ(nv, NV(GO))) {
			if (held && CONSP(a)) {
				L tag = CAR(a);
				tb_ctx *t;
				for (t = tbs; t; t = t->up) {
					int i;
					for (i = 0; i < t->ntags; i++)
						if (eql(t->tags[i], tag)) {
							t->go_held[i] = 1;
							return held;
						}
				}
			}
			return held;
		}
		if (NV_EQ(nv, NV(IF))) {
			int out_h = 0, cur_h = held, ifsteps = 0;
			for (;;) {
				L test = car(a), th = car(cdr(a)), el = car(cdr(cdr(a))), tm;
				int h0 = never_walk(ctx, test, fenv, lfuns, tbs, wblks, ch, cur_h, cur_h ? 0 : in_weak, active, depth + 1);
				tm = mexpand(test, fenv);
				if (tm == T)
					return out_h | never_walk(ctx, th, fenv, lfuns, tbs, wblks, ch, h0, h0 ? 0 : in_weak, active, depth + 1);
				if (tm != NIL)
					out_h |= never_walk(ctx, th, fenv, lfuns, tbs, wblks, ch, h0, h0 ? 0 : in_weak, active, depth + 1);
				cur_h = h0;
				while (CONSP(el) && SYMBOLP(CAR(el)) && !(SYM_FLAGS(CAR(el)) & SF_SPECOP) &&
				       !fenv_local_fn(fenv, CAR(el)) && !core_sym(CAR(el), NV(WITHOUT_LOCK)) &&
				       !core_sym(CAR(el), NV(STRONGLY)) && !core_sym(CAR(el), NV(WEAK_SECTION))) {
					L em = mexpand1(el, fenv);
					if (em == el)
						break;
					el = em;
					if (++ifsteps > 20000)
						ctil_error(el, "lock %s :never IF chain too long (through %s)",
							   SYM_NAME(ctx->lock), weak_chain(ch));
				}
				if (CONSP(el) && SYMBOLP(CAR(el)) && (SYM_FLAGS(CAR(el)) & SF_SPECOP) &&
				    NV_EQ(SYM_NV(CAR(el)), NV(IF))) {
					a = CDR(el);
					continue;
				}
				return out_h | never_walk(ctx, el, fenv, lfuns, tbs, wblks, ch, cur_h, cur_h ? 0 : in_weak, active, depth + 1);
			}
		}
		if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
			L b;
			for (b = car(a); CONSP(b); b = CDR(b))
				if (CONSP(CAR(b)))
					held = never_walk(ctx, car(CDR(CAR(b))), fenv, lfuns, tbs, wblks, ch, held, held ? 0 : in_weak, active, depth + 1);
			return never_walk_list(ctx, cdr(a), fenv, lfuns, tbs, wblks, ch, held, held ? 0 : in_weak, active, depth + 1);
		}
		if (NV_EQ(nv, NV(SETQ))) {
			for (; CONSP(a); a = cdr(CDR(a)))
				held = never_walk(ctx, car(CDR(a)), fenv, lfuns, tbs, wblks, ch, held, held ? 0 : in_weak, active, depth + 1);
			return held;
		}
		if (NV_EQ(nv, NV(MACROLET)))
			return never_walk_list(ctx, cdr(a), fenv_add_macrolet(car(a), fenv), lfuns, tbs, wblks, ch, held, in_weak, active, depth + 1);
		if (NV_EQ(nv, NV(FLET)) || NV_EQ(nv, NV(LABELS))) {
			int labels = NV_EQ(nv, NV(LABELS));
			L p, inner = fenv;
			nlfun stack_nodes[32];
			nlfun *nodes = stack_nodes;
			int cap = 0, nn = 0, i, res;
			nlfun *cur = lfuns;
			for (p = car(a); CONSP(p); p = CDR(p))
				if (CONSP(CAR(p))) {
					inner = cons(cons(fn_name_sym(CAR(CAR(p))), T), inner);
					cap++;
				}
			if (cap > 32) {
				nodes = (nlfun *)malloc((size_t)cap * sizeof(nlfun));
				if (!nodes)
					ctil_error(form, "out of memory in lock %s :never check", SYM_NAME(ctx->lock));
			}
			for (p = car(a); CONSP(p); p = CDR(p))
				if (CONSP(CAR(p)) && CONSP(CDR(CAR(p)))) {
					nodes[nn].name = fn_name_sym(CAR(CAR(p)));
					nodes[nn].params = CAR(CDR(CAR(p)));
					nodes[nn].body = parse_body(CDR(CDR(CAR(p))), NULL, NULL);
					nodes[nn].fenv = labels ? inner : fenv;
					nodes[nn].up = cur;
					nodes[nn].call_lfuns = NULL;
					nodes[nn].group_end = lfuns;
					nodes[nn].seen0 = 0;
					nodes[nn].seen_w0 = 0;
					nodes[nn].seen1 = 0;
					nodes[nn].out_held0 = -1;
					nodes[nn].out_held_w0 = -1;
					nodes[nn].out_held1 = -1;
					nodes[nn].in_prog0 = 0;
					nodes[nn].in_prog_w0 = 0;
					nodes[nn].in_prog1 = 0;
					nodes[nn].cycled0 = 0;
					nodes[nn].cycled_w0 = 0;
					nodes[nn].cycled1 = 0;
					cur = &nodes[nn];
					nn++;
				}
			for (i = 0; i < nn; i++)
				nodes[i].call_lfuns = labels ? cur : lfuns;
			res = never_walk_list(ctx, cdr(a), inner, cur, tbs, wblks, ch, held, in_weak, active, depth + 1);
			if (nodes != stack_nodes)
				free(nodes);
			return res;
		}
		if (NV_EQ(nv, NV(BLOCK))) {
			walk_blk wb;
			wb.name = car(a);
			wb.exit_held = 0;
			wb.up = wblks;
			held = never_walk_list(ctx, cdr(a), fenv, lfuns, tbs, &wb, ch, held, in_weak, active, depth + 1);
			return held | wb.exit_held;
		}
		if (NV_EQ(nv, NV(RETURN_FROM))) {
			L bname = car(a);
			walk_blk *wb;
			held = never_walk_list(ctx, cdr(a), fenv, lfuns, tbs, wblks, ch, held, in_weak, active, depth + 1);
			for (wb = wblks; wb; wb = wb->up)
				if (wb->name == bname) {
					wb->exit_held |= held;
					break;
				}
			return held;
		}
		if (NV_EQ(nv, NV(THE)) || NV_EQ(nv, NV(EVAL_WHEN)) || NV_EQ(nv, NV(MULTIPLE_VALUE_BIND)))
			return never_walk_list(ctx, cdr(a), fenv, lfuns, tbs, wblks, ch, held, in_weak, active, depth + 1);
		if (NV_EQ(nv, NV(TAGBODY))) {
			L s_tags[32], s_tails[32];
			unsigned char s_go[32], s_walked[32];
			L *tags = s_tags, *tails = s_tails;
			unsigned char *go_held = s_go, *walked = s_walked;
			tb_ctx tb;
			int cap = 0, nt = 0, h = held, again;
			L p;
			for (p = a; CONSP(p); p = CDR(p))
				if (!CONSP(CAR(p)))
					cap++;
			if (cap > 32) {
				tags = (L *)malloc((size_t)cap * sizeof(L));
				tails = (L *)malloc((size_t)cap * sizeof(L));
				go_held = (unsigned char *)malloc((size_t)cap);
				walked = (unsigned char *)malloc((size_t)cap);
				if (!tags || !tails || !go_held || !walked)
					ctil_error(form, "out of memory in lock %s :never check", SYM_NAME(ctx->lock));
			}
			for (p = a; CONSP(p); p = CDR(p))
				if (!CONSP(CAR(p))) {
					tags[nt] = CAR(p);
					tails[nt] = CDR(p);
					go_held[nt] = 0;
					walked[nt] = 0;
					nt++;
				}
			tb.tags = tags;
			tb.tails = tails;
			tb.go_held = go_held;
			tb.ntags = nt;
			tb.up = tbs;
			for (p = a; CONSP(p); p = CDR(p))
				if (CONSP(CAR(p)))
					h = never_walk(ctx, CAR(p), fenv, lfuns, &tb, wblks, ch, h, h ? 0 : in_weak, active, depth + 1);
			do {
				int i;
				again = 0;
				for (i = 0; i < nt; i++)
					if (go_held[i] && !walked[i]) {
						int h2 = 1;
						walked[i] = 1;
						again = 1;
						for (p = tails[i]; CONSP(p); p = CDR(p))
							if (CONSP(CAR(p)))
								h2 = never_walk(ctx, CAR(p), fenv, lfuns, &tb, wblks, ch, h2, 0, active, depth + 1);
						h |= h2;
					}
			} while (again);
			if (tags != s_tags) {
				free(tags);
				free(tails);
				free(go_held);
				free(walked);
			}
			return h;
		}
		return never_walk_list(ctx, a, fenv, lfuns, tbs, wblks, ch, held, in_weak, active, depth + 1);
	}
	if (!fenv_local_fn(fenv, op)) {
		m = mexpand1(form, fenv);
		if (m != form) {
			if (++msteps > 4000)
				ctil_error(form, "lock %s :never macro expansion too deep (through %s)",
					   SYM_NAME(ctx->lock), weak_chain(ch));
			form = m;
			goto again;
		}
	}
	if (NV_EQ(nv, NV(FUNCALL)) && CONSP(a)) {
		L tgt = unwrap_funcall_target(CAR(a));
		if (tgt != ABSENT) {
			op = tgt;
			a = CDR(a);
		}
	}
	held = never_walk_list(ctx, a, fenv, lfuns, tbs, wblks, ch, held, held ? 0 : in_weak, active, depth + 1);
	if (held)
		in_weak = 0;
	if (held && active) {
		uint64_t bad = never_op_mask(ctx, op) & active & ~never_fn_allow_mask(ctx, op);
		if (bad) {
			int b = 0;
			while (b < ctx->nnevers && !(bad & ((uint64_t)1 << b)))
				b++;
			ctil_error(form, "while the lock %s is held, %s is reached, which %s forbids (%s, through %s)",
				   SYM_NAME(ctx->lock), SYM_NAME(op), SYM_NAME(ctx->lock),
				   SYM_NAME(ctx->nevers[b]), weak_chain(ch));
		}
	}
	{
		nlfun *lf;
		int wk = held ? 0 : (in_weak ? 1 : 0);
		for (lf = lfuns; lf; lf = lf->up)
			if (lf->name == op) {
				uint64_t *seen = held ? &lf->seen1 : (wk ? &lf->seen_w0 : &lf->seen0);
				int *out_h = held ? &lf->out_held1 : (wk ? &lf->out_held_w0 : &lf->out_held0);
				int *in_prog = held ? &lf->in_prog1 : (wk ? &lf->in_prog_w0 : &lf->in_prog0);
				int *cycled = held ? &lf->cycled1 : (wk ? &lf->cycled_w0 : &lf->cycled0);
				if (*in_prog) {
					*cycled = 1;
					return (*out_h >= 0) ? *out_h : held;
				}
				if ((*seen & active) == active)
					return (*out_h >= 0) ? *out_h : held;
				*seen |= active;
				*in_prog = 1;
				{
					int cur_out = held;
					*out_h = cur_out;
					for (;;) {
						int h_out;
						*cycled = 0;
						h_out = never_walk_params(ctx, lf->params, lf->fenv, lf->call_lfuns,
									  tbs, wblks, ch, held, wk, active, depth + 1);
						h_out = never_walk_list(ctx, lf->body, lf->fenv, lf->call_lfuns,
									tbs, wblks, ch, h_out, h_out ? 0 : wk, active, depth + 1);
						if (*cycled && h_out > cur_out) {
							nlfun *s;
							cur_out = h_out;
							*out_h = cur_out;
							for (s = lf->call_lfuns; s && s != lf->group_end; s = s->up)
								if (s != lf) {
									s->seen0 &= ~active;
									s->seen_w0 &= ~active;
									s->seen1 &= ~active;
								}
							continue;
						}
						*out_h = h_out;
						break;
					}
					*in_prog = 0;
					return *out_h;
				}
			}
	}
	if ((SYM_FLAGS(op) & SF_FBOUND) && KIND(SYM_FN(op)) == K_FN)
		never_walk_fn(ctx, op, ch, held, held ? 0 : in_weak, active, depth);
	{
		int d = lock_delta_fn(ctx, op, held ? 0 : in_weak, 0);
		if (d > 0)
			held = 1;
		else if (d < 0)
			held = 0;
	}
	return held;
}

void refuse_lock_nevers(L *esyms, int nent)
{
	L locks = core_value("*CTIL-LOCKS*"), l;
	if (never_eff == ABSENT) {
		gc_root(&never_eff);
		gc_root(&never_eff_weak);
		gc_root(&never_seen0);
		gc_root(&never_seen_w0);
		gc_root(&never_seen1);
		gc_root(&never_reach_id);
		gc_root(&never_scc0);
		gc_root(&never_scc1);
	}
	for (l = locks; CONSP(l); l = CDR(l)) {
		L entry = CAR(l), p, nevers = NIL, take = NIL, release = NIL, upgrade = NIL;
		never_ctx ctx;
		int k;
		if (!CONSP(entry) || !SYMBOLP(CAR(entry)))
			continue;
		for (p = CDR(entry); CONSP(p) && CONSP(CDR(p)); p = CDR(CDR(p))) {
			L kw = CAR(p), val = CAR(CDR(p));
			if (kw_is(kw, NV(k_TAKE)))
				take = val;
			else if (kw_is(kw, NV(k_RELEASE)))
				release = val;
			else if (kw_is(kw, NV(k_UPGRADE)))
				upgrade = val;
			else if (kw_is(kw, NV(k_NEVER)))
				nevers = val;
		}
		if (!CONSP(nevers))
			continue;
		memset(&ctx, 0, sizeof ctx);
		ctx.lock = CAR(entry);
		ctx.take = take;
		ctx.release = release;
		ctx.upgrade = upgrade;
		ctx.host_does = core_value("*CTIL-HOST-DOES*");
		ctx.allows = core_value("*CTIL-LOCK-ALLOWS*");
		ctx.weakened_fn = sym_in("CORE", "LOCK-WEAKENED-P");
		ctx.scc_cur = -1;
		for (p = nevers; CONSP(p); p = CDR(p)) {
			if (!SYMBOLP(CAR(p)))
				ctil_error(entry, "DEFLOCK %s: :never class is not a symbol", SYM_NAME(ctx.lock));
			if (never_class_bit(&ctx, CAR(p)) >= 0)
				continue;
			if (ctx.nnevers >= 64)
				ctil_error(entry, "DEFLOCK %s: more than 64 :never classes", SYM_NAME(ctx.lock));
			ctx.nevers[ctx.nnevers] = CAR(p);
			ctx.all_mask |= (uint64_t)1 << ctx.nnevers;
			ctx.nnevers++;
		}
		never_eff = mk_hash(0);
		never_eff_weak = mk_hash(0);
		never_seen0 = mk_hash(0);
		never_seen_w0 = mk_hash(0);
		never_seen1 = mk_hash(0);
		never_reach_id = mk_hash(0);
		never_scc0 = mk_hash(0);
		never_scc1 = mk_hash(0);
		ctx.reach_can = lock_reach_build(&ctx, esyms, nent);
		for (k = 0; k < nent; k++)
			if ((SYM_FLAGS(esyms[k]) & SF_FBOUND) && KIND(SYM_FN(esyms[k])) == K_FN)
				never_walk_fn(&ctx, esyms[k], NULL, 0, 0, ctx.all_mask, 0);
		free(ctx.reach_can);
		free(ctx.scc_nodes);
		free(ctx.scc_stack);
	}
	never_eff = NIL;
	never_eff_weak = NIL;
	never_seen0 = NIL;
	never_seen_w0 = NIL;
	never_seen1 = NIL;
	never_reach_id = NIL;
	never_scc0 = NIL;
	never_scc1 = NIL;
}
