/* passhost.c - the engine passcore's side of C: its entries, called by the lowering, and the functions it calls
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The passes in Lisp (tools/ctil/src/pass*.lisp) reach btil's objects through the functions below, which
 * passheap.lisp declares: a handle is an L. They go when the heap and the lowering are Lisp too.
 */
#include "passes.h"
#include "engine.h"

#include <stdlib.h>
#include <string.h>

static fctx *cur; /* the function whose form a pass has */

/* ---- cells and symbols ---- */

uint32_t pasc_host_h_kind(uint32_t h) { return (uint32_t)KIND(h); }
uint32_t pasc_host_hp_car(uint32_t h) { return car(h); }
uint32_t pasc_host_hp_cdr(uint32_t h) { return cdr(h); }
uint32_t pasc_host_hp_cons(uint32_t a, uint32_t d) { return cons(a, d); }
uint32_t pasc_host_hp_set_car(uint32_t h, uint32_t a) { return CAR(h) = a; }
uint32_t pasc_host_hp_copy_loc(uint32_t h, uint32_t from) { return copy_loc(h, from); }
uint32_t pasc_host_hp_int(int64_t v) { return mk_int64(v); }
uint32_t pasc_host_hp_int_is(uint32_t h, int64_t v) { return INTP(h) && iv_eq(INT_IV(h), iv_from_i64(v)); }
uint32_t pasc_host_hp_u64_p(uint32_t h) { return INTP(h) && !iv_negp(INT_IV(h)) && iv_fits_u64(INT_IV(h)); }
uint64_t pasc_host_hp_u64(uint32_t h) { return iv_lo(INT_IV(h)); }
uint32_t pasc_host_hp_equal(uint32_t a, uint32_t b) { return equal(a, b) != 0; }
uint32_t pasc_host_sym_name(uint32_t h) { return SYMBOLP(h) ? SYM_NV(h).pos : 0; }
uint32_t pasc_host_sym_flags(uint32_t h) { return SYMBOLP(h) ? SYM_FLAGS(h) : 0; }
uint32_t pasc_host_sym_fn(uint32_t h) { return SYM_FN(h); }
uint32_t pasc_host_sym_keyword_p(uint32_t h) { return is_keyword(h) != 0; }
uint32_t pasc_host_fn_params(uint32_t h) { return FN_PARAMS(h); }
uint32_t pasc_host_fn_body(uint32_t h) { return FN_BODY(h); }
uint32_t pasc_host_fn_fenv(uint32_t h) { return FN_FENV(h); }

/* ---- names: the position in names.h's pool ---- */

static char name_buf[64]; /* the name PASC_HOST_NM_BYTE makes */
static size_t name_n;

static nview name_view(uint32_t n) { return (nview){n, np_size(n)}; }

void pasc_host_nm_byte(uint32_t b)
{
	if (name_n >= sizeof name_buf)
		ctil_error(ABSENT, "passcore: a name of more than %d bytes", (int)sizeof name_buf);
	name_buf[name_n++] = (char)b;
}
uint32_t pasc_host_nm_made(void)
{
	nview v = np_intern(name_buf, name_n);
	name_n = 0;
	return v.pos;
}
uint32_t pasc_host_nm_len(uint32_t n) { return np_size(n); }
uint32_t pasc_host_nm_at(uint32_t n, uint32_t i) { return (unsigned char)np_str(name_view(n))[i]; }
uint32_t pasc_host_nm_cl_symbol(uint32_t n) { return cl_sym(np_str(name_view(n))); }
uint32_t pasc_host_hp_gensym(uint32_t n) { return make_symbol(np_str(name_view(n))); }
uint32_t pasc_host_prim_name(uint32_t h)
{
	const char *s = PRIM_NAME(h);
	return np_intern(s, strlen(s)).pos;
}
uint32_t pasc_host_core_value(uint32_t n) { return core_value(np_str(name_view(n))); }

/* ---- the lowering ---- */

uint32_t pasc_host_memo_get(uint32_t form, uint32_t tag) { return memo_get(form, (int)tag); }
void pasc_host_memo_put(uint32_t form, uint32_t tag, uint32_t v) { memo_put(form, (int)tag, v); }
uint32_t pasc_host_cur_fenv(void) { return cur->fenv; }
/* the variable SYM of the function: 0 none, 2 an array of a block, 1 another */
uint32_t pasc_host_cur_var(uint32_t sym)
{
	var *v = find_var(cur, sym);
	return !v ? 0 : v->t && v->t->k == LT_ARRAY && v->t->local ? 2 : 1;
}
uint32_t pasc_host_mexpand(uint32_t form, uint32_t fenv) { return mexpand(form, fenv); }
uint32_t pasc_host_mexpand1(uint32_t form, uint32_t fenv) { return mexpand1(form, fenv); }
uint32_t pasc_host_fenv_macrolet(uint32_t defs, uint32_t fenv) { return fenv_add_macrolet(defs, fenv); }
uint32_t pasc_host_body_forms(uint32_t body) { return parse_body(body, NULL, NULL); }
uint32_t pasc_host_body_decls(uint32_t body)
{
	L decls = NIL;
	parse_body(body, &decls, NULL);
	return decls;
}
/* the value of a constant integer form, or ABSENT */
uint32_t pasc_host_const_int(uint32_t form)
{
	iv v;
	return const_int(cur, form, &v) ? mk_int(v) : ABSENT;
}
uint32_t pasc_host_const_kw_p(uint32_t form)
{
	iv v;
	return const_kw(cur, form, &v) != 0;
}
uint32_t pasc_host_form_pure_p(uint32_t form, uint32_t fenv) { return vf_pure(form, fenv, NIL, 0) != 0; }
/* the elements of the array FORM when they are bytes, else 0; STATIC_ONLY: 0 too where their number is no constant.
 * Its code is made for its type alone: the form that comes makes it again */
uint64_t pasc_host_byte_array_size(uint32_t form, uint32_t static_only)
{
	sbuf scratch = {0, 0, 0};
	sbuf *save = cur->out;
	cv a;
	cur->out = &scratch;
	a = lw(cur, form, 1);
	cur->out = save;
	free(scratch.p);
	if (a.t->k != LT_ARRAY || (static_only && a.t->ne) || a.t->elem->k != LT_INT || a.t->elem->bits != 8 ||
	    a.t->elem->sgn || a.t->n <= 0)
		return 0;
	return (uint64_t)a.t->n;
}
uint32_t pasc_host_struct_parent(uint32_t name) { return struct_parent(name); }
uint32_t pasc_host_struct_slots(uint32_t name) { return struct_slots(name); }
uint32_t pasc_host_defhost_entry(uint32_t sym) { return host_entry(sym); }
/* the host's function named N in the package of the symbol LIKE, or ABSENT */
uint32_t pasc_host_defhost_named(uint32_t like, uint32_t n)
{
	int st;
	L s;
	if (!SYM_HOME(like))
		return ABSENT;
	s = pkg_find_symbol(SYM_HOME(like), np_str(name_view(n)), (int)np_size(n), &st);
	return st && s != ABSENT && host_entry(s) != ABSENT ? s : ABSENT;
}
uint32_t pasc_host_setf_name(uint32_t name) { return fn_name_sym(name); }

/* ---- the entries ---- */

/* entry NAME of passcore on FORM of the function C: a form, or ABSENT also where this ctil has no engine */
static L pass_run(fctx *c, const char *name, L form)
{
	const struct ctil_engine_entry *e = engine_entry("PASSCORE", name);
	uint64_t a[CTIL_ENGINE_ARGS] = {0};
	fctx *save = cur;
	L r;
	if (!e)
		return ABSENT;
	cur = c;
	a[0] = form;
	r = (L)e->call(a);
	cur = save;
	return r;
}

L pass_loop(fctx *c, L form) { return pass_run(c, "PAS-LOOP", form); }
