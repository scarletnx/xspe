/* loops.c - rewritings of loops: byte gathers and scatters, byte copies, fission, widening, unswitching
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "passes.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>


/* ---- byte gathers ------------------------------------------------------------------------------- */

/* A loop that gathers N bytes of a byte array big-endian, a byte at a time, wrapping at the array's end
 * (an SPU local store's load):
 *   (dotimes (i n) (setq v (wrap w (logior (ash v 8) BYTE))))
 * where BYTE expands to (aref a (logand (+ base i) m)), M = 2^k - 1 a constant and A a byte array of
 * M + 1 elements, is lowered as
 *   (let* ((#:n n) (#:b (logand base m)))
 *     (if (and (<= #:n 16) (<= (+ #:b #:n) (+ m 1)))
 *         (setq v (%be-gather w v a #:b #:n))    ; the bytes in one load and a byte swap
 *         (dotimes (i #:n) BODY)))               ; the loop, where they wrap
 * A and BASE (a symbol or an integer) are evaluated once: the loop changes only V. */

int tree_has(L x, L s)
{
	for (; CONSP(x); x = CDR(x))
		if (tree_has(CAR(x), s))
			return 1;
	return x == s;
}

L be_gather_rewrite(fctx *c, L form)
{
	L spec, body, i, n, set, v, wf, y, p, q, byte, arr, idx, s, mf, base, x1, x2, nn, bb, fallback;
	iv wv, mv;
	uint64_t m;
	int k;
	if (memo_get(form, 5) != ABSENT) /* a fallback loop this made */
		return ABSENT;
	/* the same form each time it is lowered (its gensyms keep their types) */
	if ((fallback = memo_get(form, 6)) != ABSENT)
		return fallback;
	spec = car(CDR(form));
	body = CDR(CDR(form));
	if (!CONSP(spec) || list_length(spec) != 2 || !SYMBOLP(CAR(spec)) || list_length(body) != 1)
		return ABSENT;
	i = CAR(spec);
	n = car(CDR(spec));
	set = CAR(body);
	if (!CONSP(set) || !sym_is(CAR(set), NV(SETQ)) || list_length(CDR(set)) != 2 || !SYMBOLP(car(CDR(set))))
		return ABSENT;
	v = car(CDR(set));
	if (v == i || !binop(car(CDR(CDR(set))), NV(WRAP), &wf, &y) || !const_int(c, wf, &wv) || !iv_fits_u64(wv) ||
	    iv_lo(wv) == 0 || iv_lo(wv) > 128)
		return ABSENT;
	if (!binop(y, NV(LOGIOR), &p, &q))
		return ABSENT;
	if (binop(q, NV(ASH), &x1, &x2) && x1 == v && INTP(x2) && iv_eq(INT_IV(x2), iv_from_i64(8))) {
		L t = p; p = q; q = t;
	}
	if (!binop(p, NV(ASH), &x1, &x2) || x1 != v || !INTP(x2) || !iv_eq(INT_IV(x2), iv_from_i64(8)))
		return ABSENT;
	for (byte = q, k = 0; CONSP(byte) && !sym_is(CAR(byte), NV(AREF)) && k < 8; k++)
		byte = mexpand(byte, c->fenv);
	if (!binop(byte, NV(AREF), &arr, &idx) || !binop(idx, NV(LOGAND), &s, &mf))
		return ABSENT;
	if (!const_int(c, mf, &mv)) {
		L t = s; s = mf; mf = t;
		if (!const_int(c, mf, &mv))
			return ABSENT;
	}
	if (!iv_fits_u64(mv) || (m = iv_lo(mv)) == 0 || ((m + 1) & m) != 0 || m > ((uint64_t)1 << 32))
		return ABSENT;
	if (!binop(s, NV(plus), &x1, &x2))
		return ABSENT;
	if (x1 == i)
		base = x2;
	else if (x2 == i)
		base = x1;
	else
		return ABSENT;
	if (!(INTP(base) || (SYMBOLP(base) && base != v && base != i)) || tree_has(arr, v) || tree_has(arr, i) ||
	    tree_has(n, v))
		return ABSENT;
	{ /* the array's type: bytes, M + 1 of them (its code is made again by the form below) */
		sbuf scratch = {0, 0, 0};
		sbuf *save = c->out;
		cv at;
		c->out = &scratch;
		at = lw(c, arr, 1);
		c->out = save;
		free(scratch.p);
		if (at.t->k != LT_ARRAY || at.t->elem->k != LT_INT || at.t->elem->bits != 8 || at.t->elem->sgn ||
		    (uint64_t)at.t->n != m + 1)
			return ABSENT;
	}
	nn = make_symbol("N");
	bb = make_symbol("B");
	/* the loop where the bytes wrap: the same, marked so as not to be matched again */
	fallback = list3(cl_sym("DOTIMES"), list2(i, nn), set);
	OBJ_FILE(fallback) = OBJ_FILE(form);
	OBJ_LINE(fallback) = OBJ_LINE(form);
	memo_put(fallback, 5, T);
	{
		L m1 = mk_int(iv_add(mv, iv_from_i64(1), &k));
		L test = list3(cl_sym("AND"), list3(cl_sym("<="), nn, mk_int64(16)),
			       list3(cl_sym("<="), list3(cl_sym("+"), bb, nn), m1));
		L fast = list3(cl_sym("SETQ"), v,
			       cons(cl_sym("%BE-GATHER"), cons(wf, cons(v, cons(arr, list2(bb, nn))))));
		L r = list3(cl_sym("LET*"), list2(list2(nn, n), list2(bb, list3(cl_sym("LOGAND"), base, mf))),
			    list4(cl_sym("IF"), test, fast, fallback));
		OBJ_FILE(r) = OBJ_FILE(form);
		OBJ_LINE(r) = OBJ_LINE(form);
		memo_put(form, 6, r);
		return r;
	}
}

/* Its counterpart for stores:
 *   (dotimes (i n) (setf BYTE (ldb (byte 8 (* 8 (- n 1 i))) v)))
 * with BYTE as above and N the loop's count, is lowered as
 *   (let* ((#:n n) (#:b (logand base m)))
 *     (if (and (<= #:n 16) (<= (+ #:b #:n) (+ m 1)))
 *         (%be-scatter a #:b #:n v)              ; the bytes in one byte swap and one store
 *         (dotimes (i #:n) BODY)))
 * A, BASE and V are evaluated once: the loop changes only the array. */

/* (* 8 (- N 1 I)), either factor first */
static int be_byte_shift(L f, L n, L i)
{
	L x, y, d;
	if (!binop(f, NV(star), &x, &y))
		return 0;
	d = INTP(x) && iv_eq(INT_IV(x), iv_from_i64(8)) ? y : INTP(y) && iv_eq(INT_IV(y), iv_from_i64(8)) ? x : ABSENT;
	return d != ABSENT && CONSP(d) && sym_is(CAR(d), NV(minus)) && list_length(CDR(d)) == 3 && car(CDR(d)) == n &&
	       INTP(car(CDR(CDR(d)))) && iv_eq(INT_IV(car(CDR(CDR(d)))), iv_from_i64(1)) && car(CDR(CDR(CDR(d)))) == i;
}

L be_scatter_rewrite(fctx *c, L form)
{
	L spec, body, i, n, set, place, val, bs, v, w, pos, arr, idx, s, mf, base, x1, x2, nn, bb, fallback;
	iv mv;
	uint64_t m;
	int k;
	if (memo_get(form, 5) != ABSENT)
		return ABSENT;
	if ((fallback = memo_get(form, 6)) != ABSENT)
		return fallback;
	spec = car(CDR(form));
	body = CDR(CDR(form));
	if (!CONSP(spec) || list_length(spec) != 2 || !SYMBOLP(CAR(spec)) || list_length(body) != 1)
		return ABSENT;
	i = CAR(spec);
	n = car(CDR(spec));
	set = CAR(body);
	if (!binop(set, NV(SETF), &place, &val) || !binop(val, NV(LDB), &bs, &v) || !binop(bs, NV(BYTE), &w, &pos) ||
	    !INTP(w) || !iv_eq(INT_IV(w), iv_from_i64(8)) || !SYMBOLP(n) || n == i || !be_byte_shift(pos, n, i) ||
	    tree_has(v, i))
		return ABSENT;
	for (k = 0; CONSP(place) && !sym_is(CAR(place), NV(AREF)) && k < 8; k++)
		place = mexpand(place, c->fenv);
	if (!binop(place, NV(AREF), &arr, &idx) || !binop(idx, NV(LOGAND), &s, &mf))
		return ABSENT;
	if (!const_int(c, mf, &mv)) {
		L t = s; s = mf; mf = t;
		if (!const_int(c, mf, &mv))
			return ABSENT;
	}
	if (!iv_fits_u64(mv) || (m = iv_lo(mv)) == 0 || ((m + 1) & m) != 0 || m > ((uint64_t)1 << 32))
		return ABSENT;
	if (!binop(s, NV(plus), &x1, &x2))
		return ABSENT;
	if (x1 == i)
		base = x2;
	else if (x2 == i)
		base = x1;
	else
		return ABSENT;
	if (!(INTP(base) || (SYMBOLP(base) && base != i)) || tree_has(arr, i))
		return ABSENT;
	{ /* bytes, M + 1 of them */
		sbuf scratch = {0, 0, 0};
		sbuf *save = c->out;
		cv at;
		c->out = &scratch;
		at = lw(c, arr, 1);
		c->out = save;
		free(scratch.p);
		if (at.t->k != LT_ARRAY || at.t->elem->k != LT_INT || at.t->elem->bits != 8 || at.t->elem->sgn ||
		    (uint64_t)at.t->n != m + 1)
			return ABSENT;
	}
	nn = make_symbol("N");
	bb = make_symbol("B");
	/* the loop as written, for where the bytes wrap; N there is the original count, which it does not change */
	fallback = list3(cl_sym("DOTIMES"), list2(i, nn), set);
	OBJ_FILE(fallback) = OBJ_FILE(form);
	OBJ_LINE(fallback) = OBJ_LINE(form);
	memo_put(fallback, 5, T);
	{
		L m1 = mk_int(iv_add(mv, iv_from_i64(1), &k));
		L test = list3(cl_sym("AND"), list3(cl_sym("<="), nn, mk_int64(16)),
			       list3(cl_sym("<="), list3(cl_sym("+"), bb, nn), m1));
		L fast = cons(cl_sym("%BE-SCATTER"), cons(arr, cons(bb, list2(nn, v))));
		L r = list3(cl_sym("LET*"), list2(list2(nn, n), list2(bb, list3(cl_sym("LOGAND"), base, mf))),
			    list4(cl_sym("IF"), test, fast, fallback));
		OBJ_FILE(r) = OBJ_FILE(form);
		OBJ_LINE(r) = OBJ_LINE(form);
		memo_put(form, 6, r);
		return r;
	}
}

L copy_tree_loc(L x)
{
	if (!CONSP(x))
		return x;
	return copy_loc(cons(copy_tree_loc(CAR(x)), copy_tree_loc(CDR(x))), x);
}

static int addr_plus_i(L f, L i, L *base)
{
	L x1, x2;
	if (!binop(f, NV(plus), &x1, &x2))
		return 0;
	*base = x1 == i ? x2 : x2 == i ? x1 : ABSENT;
	return *base != ABSENT && (INTP(*base) || (SYMBOLP(*base) && *base != i));
}

/* root defining struct for slot IDX of SNAME (follows :include inheritance) */
static L struct_slot_root(L sname, int idx)
{
	while (SYMBOLP(sname) && sname != NIL) {
		L p = struct_parent(sname);
		if (p == NIL || !SYMBOLP(p))
			break;
		if (idx < list_length(struct_slots(p)))
			sname = p;
		else
			break;
	}
	return sname;
}

/* whether OP is a defstruct slot reader: root struct and slot index in *root_out, *idx_out */
static int struct_accessor_info(L op, L *root_out, int *idx_out)
{
	L fn, body, e, qtype, idxf;
	int idx;
	if (!SYMBOLP(op) || !(SYM_FLAGS(op) & SF_FBOUND) || KIND(SYM_FN(op)) != K_FN)
		return 0;
	fn = SYM_FN(op);
	if (!CONSP(FN_PARAMS(fn)) || CDR(FN_PARAMS(fn)) != NIL || !SYMBOLP(CAR(FN_PARAMS(fn))))
		return 0;
	body = parse_body(FN_BODY(fn), NULL, NULL);
	if (!CONSP(body) || CDR(body) != NIL)
		return 0;
	e = CAR(body);
	while (CONSP(e) && (sym_is(CAR(e), NV(BLOCK)) || sym_is(CAR(e), NV(THE))) && list_length(e) == 3)
		e = car(CDR(CDR(e)));
	if (!CONSP(e) || !sym_is(CAR(e), NV(pct_STRUCT_REF)) || list_length(e) != 4)
		return 0;
	if (car(CDR(e)) != CAR(FN_PARAMS(fn)))
		return 0;
	qtype = car(CDR(CDR(e)));
	idxf = car(CDR(CDR(CDR(e))));
	if (!CONSP(qtype) || CAR(qtype) != S_QUOTE || !SYMBOLP(car(CDR(qtype))) || !INTP(idxf))
		return 0;
	idx = (int)iv_to_i64(INT_IV(idxf));
	if (idx < 0)
		return 0;
	*idx_out = idx;
	*root_out = struct_slot_root(car(CDR(qtype)), idx);
	return 1;
}

enum { AP_UNKNOWN = 0, AP_GLOBAL, AP_SLOT, AP_LOCAL };

typedef struct {
	int kind;
	L sym;   /* AP_GLOBAL: global symbol; AP_SLOT: root struct symbol */
	int idx; /* AP_SLOT: slot index */
	var *v;  /* AP_LOCAL: local stack array var */
} arr_prov;

static void array_prov(fctx *c, L a, arr_prov *p)
{
	int k;
	p->kind = AP_UNKNOWN;
	p->sym = NIL;
	p->idx = -1;
	p->v = NULL;
	for (k = 0; CONSP(a) && k < 8; k++) {
		L m = mexpand1(a, c->fenv);
		if (m == a)
			break;
		a = m;
	}
	if (SYMBOLP(a)) {
		var *v = find_var(c, a);
		if (v) {
			if (v->t && v->t->k == LT_ARRAY && v->t->local) {
				p->kind = AP_LOCAL;
				p->v = v;
			}
			return;
		}
		if (SYM_FLAGS(a) & SF_BOUND) {
			p->kind = AP_GLOBAL;
			p->sym = a;
		}
		return;
	}
	if (CONSP(a) && SYMBOLP(CAR(a))) {
		L root;
		int idx;
		if (sym_is(CAR(a), NV(pct_STRUCT_REF)) && list_length(a) == 4) {
			L qtype = car(CDR(CDR(a))), idxf = car(CDR(CDR(CDR(a))));
			if (CONSP(qtype) && CAR(qtype) == S_QUOTE && SYMBOLP(car(CDR(qtype))) && INTP(idxf)) {
				idx = (int)iv_to_i64(INT_IV(idxf));
				if (idx >= 0) {
					p->kind = AP_SLOT;
					p->sym = struct_slot_root(car(CDR(qtype)), idx);
					p->idx = idx;
				}
			}
			return;
		}
		if (list_length(a) == 2 && struct_accessor_info(CAR(a), &root, &idx)) {
			p->kind = AP_SLOT;
			p->sym = root;
			p->idx = idx;
		}
	}
}

/* provably non-aliasing byte arrays: distinct globals, distinct embedded struct array slots,
   distinct local make-array bindings, or across those disjoint storage classes. Unknown/parameter
   arrays are conservatively treated as may-alias. */
static int arrays_disjoint(fctx *c, L a1, L a2)
{
	arr_prov p1, p2;
	array_prov(c, a1, &p1);
	array_prov(c, a2, &p2);
	if (p1.kind == AP_UNKNOWN || p2.kind == AP_UNKNOWN)
		return 0;
	if (p1.kind != p2.kind)
		return 1;
	if (p1.kind == AP_GLOBAL)
		return p1.sym != p2.sym;
	if (p1.kind == AP_SLOT)
		return p1.sym != p2.sym || p1.idx != p2.idx;
	return p1.v != p2.v;
}

typedef struct {
	L arr;
	L base;
	L mask_f;
	uint64_t size;
	int wrapped;
} byte_place;

/* (aref A (logand (+ B i) M)) of a byte array of M + 1 elements, OR plain (aref A (+ B i)) / (aref A i)
   of a static byte array of SIZE elements */
static int byte_array_place(fctx *c, L place, L i, byte_place *bp)
{
	L arr, idx, s, mk, base;
	iv mv;
	uint64_t m = 0;
	int k, wrapped = 0;
	for (k = 0; CONSP(place) && !sym_is(CAR(place), NV(AREF)) && k < 8; k++)
		place = mexpand(place, c->fenv);
	if (!binop(place, NV(AREF), &arr, &idx) || tree_has(arr, i) || !vf_pure(arr, c->fenv, NIL, 0))
		return 0;
	if (binop(idx, NV(LOGAND), &s, &mk)) {
		if (!const_int(c, mk, &mv)) {
			L t = s;
			s = mk;
			mk = t;
			if (!const_int(c, mk, &mv))
				return 0;
		}
		if (!iv_fits_u64(mv) || (m = iv_lo(mv)) == 0 || ((m + 1) & m) != 0 || m > ((uint64_t)1 << 32))
			return 0;
		if (s == i)
			base = mk_int64(0);
		else if (!addr_plus_i(s, i, &base))
			return 0;
		wrapped = 1;
	} else if (idx == i) {
		base = mk_int64(0);
		mk = ABSENT;
	} else if (addr_plus_i(idx, i, &base)) {
		mk = ABSENT;
	} else {
		return 0;
	}
	{
		sbuf scratch = {0, 0, 0};
		sbuf *save = c->out;
		cv at;
		c->out = &scratch;
		at = lw(c, arr, 1);
		c->out = save;
		free(scratch.p);
		if (at.t->k != LT_ARRAY || at.t->ne || at.t->elem->k != LT_INT || at.t->elem->bits != 8 ||
		    at.t->elem->sgn || at.t->n <= 0)
			return 0;
		if (wrapped && (uint64_t)at.t->n != m + 1)
			return 0;
		bp->arr = arr;
		bp->base = base;
		bp->mask_f = mk;
		bp->size = (uint64_t)at.t->n;
		bp->wrapped = wrapped;
		return 1;
	}
}

/* (OP (ldb (byte 32 0) (+ E i)) ...) or (OP (ldb (byte 32 0) i) ...) of host function OP: E in *e */
static int guest_byte_at(fctx *c, L f, nview op, L i, L *e)
{
	L addr, bs, x, w, pos;
	int k;
	if (!CONSP(f) || !sym_is(CAR(f), op) || !CONSP(CDR(f)))
		return 0;
	addr = car(CDR(f));
	for (k = 0; CONSP(addr) && !sym_is(CAR(addr), NV(LDB)) && k < 8; k++)
		addr = mexpand1(addr, c->fenv);
	if (!binop(addr, NV(LDB), &bs, &x) || !binop(bs, NV(BYTE), &w, &pos) || !INTP(w) ||
	    !iv_eq(INT_IV(w), iv_from_i64(32)) || !INTP(pos) || !iv_eq(INT_IV(pos), iv_from_i64(0)))
		return 0;
	if (x == i) {
		*e = mk_int64(0);
		return 1;
	}
	return addr_plus_i(x, i, e);
}

/* overflow-free bounds check: 0 <= n and (wrapped: n <= size - b; plain: 0 <= b <= size and n <= size - b) */
static L range_guard(L nn, L bb, uint64_t size, int wrapped)
{
	L sz = mk_int(iv_from_u64(size));
	L rem = list3(cl_sym("-"), sz, bb);
	L fits = list3(cl_sym("<="), nn, rem);
	L nn_ge = list3(cl_sym(">="), nn, mk_int64(0));
	if (wrapped)
		return list3(cl_sym("AND"), nn_ge, fits);
	return cons(cl_sym("AND"),
		    cons(nn_ge, cons(list3(cl_sym(">="), bb, mk_int64(0)),
				     list2(list3(cl_sym("<="), bb, sz), fits))));
}

static L bp_aref_expr(const byte_place *bp, L a_sym, L b_sym, L i_sym)
{
	L idx;
	if (bp->wrapped)
		idx = list3(cl_sym("LOGAND"), list3(cl_sym("+"), b_sym, i_sym), bp->mask_f);
	else if (INTP(bp->base) && iv_eq(INT_IV(bp->base), iv_from_i64(0)))
		idx = i_sym;
	else
		idx = list3(cl_sym("+"), b_sym, i_sym);
	return list3(cl_sym("AREF"), a_sym, idx);
}

L byte_copy_rewrite(fctx *c, L form)
{
	L spec, body, i, n, f, place, val, e = ABSENT, nn, bb, fallback, prim;
	byte_place bp;
	int k;
	if (memo_get(form, 5) != ABSENT)
		return ABSENT;
	if ((fallback = memo_get(form, 9)) != ABSENT)
		return fallback;
	spec = car(CDR(form));
	body = CDR(CDR(form));
	if (!CONSP(spec) || list_length(spec) != 2 || !SYMBOLP(CAR(spec)) || list_length(body) != 1)
		return ABSENT;
	i = CAR(spec);
	n = car(CDR(spec));
	f = CAR(body);
	for (k = 0; CONSP(f) && !sym_is(CAR(f), NV(SETF)) && !sym_is(CAR(f), NV(HOST_MEM_WRITE8)) && k < 8; k++)
		f = mexpand(f, c->fenv);
	if (binop(f, NV(SETF), &place, &val)) {
		for (k = 0; CONSP(val) && !sym_is(CAR(val), NV(HOST_MEM_READ8)) && k < 8; k++)
			val = mexpand(val, c->fenv);
		if (!byte_array_place(c, place, i, &bp) || !guest_byte_at(c, val, NV(HOST_MEM_READ8), i, &e) ||
		    list_length(val) != 2)
			return ABSENT;
		prim = cl_sym("%MEM-GET");
	} else if (guest_byte_at(c, f, NV(HOST_MEM_WRITE8), i, &e) && list_length(f) == 3) {
		L bs, x, w, pos, v = car(CDR(CDR(f)));
		if (!binop(v, NV(LDB), &bs, &x) || !binop(bs, NV(BYTE), &w, &pos) || !INTP(w) ||
		    !iv_eq(INT_IV(w), iv_from_i64(8)) || !INTP(pos) || !iv_eq(INT_IV(pos), iv_from_i64(0)) ||
		    !byte_array_place(c, x, i, &bp))
			return ABSENT;
		prim = cl_sym("%MEM-PUT");
	} else
		return ABSENT;
	if (tree_has(n, i))
		return ABSENT;
	nn = make_symbol("N");
	bb = make_symbol("B");
	fallback = copy_loc(list3(cl_sym("DOTIMES"), list2(i, nn), copy_tree_loc(CAR(body))), form);
	memo_put(fallback, 5, T);
	memo_put(fallback, 24, T);
	{
		L b_init = bp.wrapped ? list3(cl_sym("LOGAND"), bp.base, bp.mask_f) : bp.base;
		L test = range_guard(nn, bb, bp.size, bp.wrapped);
		L fast = copy_loc(cons(prim, cons(bp.arr, cons(bb, list2(e, nn)))), form);
		L r = copy_loc(list3(cl_sym("LET*"), list2(list2(nn, n), list2(bb, b_init)),
				     list4(cl_sym("IF"), test, fast, fallback)),
			       form);
		memo_put(form, 9, r);
		return r;
	}
}

/* ---- loop fission for bulk host_mem_get fusion ------------------------------------------------------
 *
 * A counted byte loop reading contiguous guest memory into two or more provably disjoint byte arrays:
 *   (dotimes (i n) (let ((b (mem-read 8 (+ e i)))) (setf place1 b place2 b ...)))
 * or sequential:
 *   (dotimes (i n) (setf place1 (mem-read 8 (+ e i))) (setf place2 place1))
 * splits into a single-sink guest-memory read loop into place1 (which byte_copy_rewrite turns into
 * %mem-get -> host_mem_get) followed by array-to-array byte copy loops from place1 to place2...
 * Guarded so that place1 never wraps onto itself and no plain sink can trap out of order. */

enum { FISS_MAX_SINKS = 4 };

static int fiss_collect_setf_b(L forms, L b, L *places, int *nsinks)
{
	for (; CONSP(forms); forms = CDR(forms)) {
		L f = CAR(forms), p;
		if (!CONSP(f) || !sym_is(CAR(f), NV(SETF)))
			return 0;
		p = CDR(f);
		if (!CONSP(p) || (list_length(p) & 1) != 0)
			return 0;
		for (; CONSP(p); p = CDR(CDR(p))) {
			if (CAR(CDR(p)) != b || *nsinks >= FISS_MAX_SINKS)
				return 0;
			places[(*nsinks)++] = CAR(p);
		}
	}
	return *nsinks >= 2;
}

L loop_fission_rewrite(fctx *c, L form)
{
	L spec, body, decls = NIL, i, n, e = ABSENT, b = NIL, mem_op = ABSENT;
	L places[FISS_MAX_SINKS], r, fallback;
	byte_place bp[FISS_MAX_SINKS];
	int nsinks = 0, k, j;
	if (memo_get(form, 5) != ABSENT)
		return ABSENT;
	if ((r = memo_get(form, 25)) != ABSENT)
		return r;
	spec = car(CDR(form));
	if (!CONSP(spec) || list_length(spec) != 2 || !SYMBOLP(CAR(spec)))
		return ABSENT;
	i = CAR(spec);
	n = car(CDR(spec));
	if (tree_has(n, i))
		return ABSENT;
	body = parse_body(CDR(CDR(form)), &decls, NULL);
	if (decls != NIL || !CONSP(body))
		return ABSENT;
	if (CDR(body) == NIL && CONSP(CAR(body)) &&
	    (sym_is(CAR(CAR(body)), NV(LET)) || sym_is(CAR(CAR(body)), NV(LET_star)))) {
		L lf = CAR(body), binds = car(CDR(lf)), ldecls = NIL, lbody, init;
		if (!CONSP(binds) || CDR(binds) != NIL || !CONSP(CAR(binds)) || list_length(CAR(binds)) != 2 ||
		    !SYMBOLP(CAR(CAR(binds))))
			return ABSENT;
		b = CAR(CAR(binds));
		if (b == i)
			return ABSENT;
		init = car(CDR(CAR(binds)));
		for (k = 0; CONSP(init) && !sym_is(CAR(init), NV(HOST_MEM_READ8)) && k < 8; k++)
			init = mexpand(init, c->fenv);
		if (!guest_byte_at(c, init, NV(HOST_MEM_READ8), i, &e) || list_length(init) != 2 || e == b)
			return ABSENT;
		mem_op = CAR(init);
		lbody = parse_body(CDR(CDR(lf)), &ldecls, NULL);
		if (!fiss_collect_setf_b(lbody, b, places, &nsinks))
			return ABSENT;
	} else {
		L f0 = CAR(body), p0, v0, rest;
		if (!binop(f0, NV(SETF), &p0, &v0))
			return ABSENT;
		for (k = 0; CONSP(v0) && !sym_is(CAR(v0), NV(HOST_MEM_READ8)) && k < 8; k++)
			v0 = mexpand(v0, c->fenv);
		if (!guest_byte_at(c, v0, NV(HOST_MEM_READ8), i, &e) || list_length(v0) != 2)
			return ABSENT;
		mem_op = CAR(v0);
		places[nsinks++] = p0;
		for (rest = CDR(body); CONSP(rest); rest = CDR(rest)) {
			L pk, vk;
			if (!binop(CAR(rest), NV(SETF), &pk, &vk) || !equal(vk, p0) || nsinks >= FISS_MAX_SINKS)
				return ABSENT;
			places[nsinks++] = pk;
		}
		if (nsinks < 2)
			return ABSENT;
	}
	for (k = 0; k < nsinks; k++) {
		if (!byte_array_place(c, places[k], i, &bp[k]))
			return ABSENT;
		if (b != NIL && (tree_has(bp[k].arr, b) || bp[k].base == b))
			return ABSENT;
	}
	for (j = 0; j < nsinks; j++)
		for (k = j + 1; k < nsinks; k++)
			if (!arrays_disjoint(c, bp[j].arr, bp[k].arr))
				return ABSENT;
	{
		L nn = make_symbol("N"), ee = make_symbol("E");
		L asyms[FISS_MAX_SINKS], bsyms[FISS_MAX_SINKS];
		L binds = NIL, guards = NIL, loops = NIL;
		L read0, loop0, mem_call, fast;
		binds = cons(list2(nn, n), binds);
		binds = cons(list2(ee, e), binds);
		for (k = 0; k < nsinks; k++) {
			L b_init = bp[k].wrapped ? list3(cl_sym("LOGAND"), bp[k].base, bp[k].mask_f) : bp[k].base;
			asyms[k] = make_symbol("A");
			bsyms[k] = make_symbol("B");
			binds = cons(list2(asyms[k], bp[k].arr), binds);
			binds = cons(list2(bsyms[k], b_init), binds);
		}
		binds = nreverse(binds);
		/* primary sink 0: must not wrap onto itself and must be in bounds */
		guards = cons(range_guard(nn, bsyms[0], bp[0].size, bp[0].wrapped), guards);
		for (k = 1; k < nsinks; k++)
			if (!bp[k].wrapped)
				guards = cons(range_guard(nn, bsyms[k], bp[k].size, 0), guards);
		guards = nreverse(guards);
		guards = CDR(guards) == NIL ? CAR(guards) : cons(cl_sym("AND"), guards);
		/* loop 0: contiguous guest memory read into sink 0 -> triggers byte_copy_rewrite */
		mem_call = list2(mem_op, list3(cl_sym("LDB"), list3(cl_sym("BYTE"), mk_int64(32), mk_int64(0)),
					       list3(cl_sym("+"), ee, i)));
		loop0 = copy_loc(list3(cl_sym("DOTIMES"), list2(i, nn),
				       copy_loc(list3(cl_sym("SETF"), bp_aref_expr(&bp[0], asyms[0], bsyms[0], i),
						      mem_call),
						form)),
				 form);
		memo_put(loop0, 24, T); /* skip unswitch, allow byte_copy_rewrite */
		loops = cons(loop0, loops);
		read0 = bp_aref_expr(&bp[0], asyms[0], bsyms[0], i);
		for (k = 1; k < nsinks; k++) {
			L lk = copy_loc(list3(cl_sym("DOTIMES"), list2(i, nn),
					      copy_loc(list3(cl_sym("SETF"),
							     bp_aref_expr(&bp[k], asyms[k], bsyms[k], i),
							     copy_tree_loc(read0)),
						       form)),
					form);
			memo_put(lk, 5, T);
			memo_put(lk, 24, T);
			loops = cons(lk, loops);
		}
		fast = copy_loc(cons(cl_sym("PROGN"), nreverse(loops)), form);
		fallback = copy_loc(cons(cl_sym("DOTIMES"), cons(list2(i, nn), copy_tree_loc(body))), form);
		memo_put(fallback, 5, T);
		memo_put(fallback, 24, T);
		r = copy_loc(list3(cl_sym("LET*"), binds, list4(cl_sym("IF"), guards, fast, fallback)), form);
		memo_put(form, 25, r);
		return r;
	}
}

/* ---- loop widening: byte-wise array vs guest-memory compare -> 64-bit word loads --------------------
 *
 * A pure read-only counted loop comparing contiguous bytes of a byte array against guest memory with
 * early return on mismatch (as an SPU lock-line reservation check is written):
 *   (dotimes (i n res) (unless (= (aref a (+ b i)) (mem-read 8 (+ e i))) (return mis)))
 * widens into a 64-bit word loop (%be-word64 vs host-mem-read64) plus a byte tail loop (folded away
 * when N is a constant multiple of 8), guarded to fall back to the original byte loop when N < 8 or
 * the array range wraps / goes out of bounds. */

static int widen_parse_exit(L exit_f, L i, L *blk_out, L *mis_out)
{
	if (!CONSP(exit_f) || !SYMBOLP(CAR(exit_f)))
		return 0;
	if (sym_is(CAR(exit_f), NV(RETURN)) && (list_length(exit_f) == 1 || list_length(exit_f) == 2)) {
		*blk_out = NIL;
		*mis_out = list_length(exit_f) == 2 ? car(CDR(exit_f)) : NIL;
		return !tree_has(*mis_out, i);
	}
	if (sym_is(CAR(exit_f), NV(RETURN_FROM)) && (list_length(exit_f) == 2 || list_length(exit_f) == 3) &&
	    SYMBOLP(car(CDR(exit_f)))) {
		*blk_out = car(CDR(exit_f));
		*mis_out = list_length(exit_f) == 3 ? car(CDR(CDR(exit_f))) : NIL;
		return !tree_has(*mis_out, i);
	}
	return 0;
}

L loop_widen_rewrite(fctx *c, L form)
{
	L spec, decls = NIL, body, i, n, res = NIL, f, cond, exit_f, x, y, e = ABSENT;
	L mem_f, arr_f, read8, read64, exit_blk = NIL, mis = NIL, r;
	byte_place bp;
	int k, neg = 0, st;
	if (memo_get(form, 5) != ABSENT)
		return ABSENT;
	if ((r = memo_get(form, 26)) != ABSENT)
		return r;
	spec = car(CDR(form));
	if (!CONSP(spec) || (list_length(spec) != 2 && list_length(spec) != 3) || !SYMBOLP(CAR(spec)))
		return ABSENT;
	i = CAR(spec);
	n = car(CDR(spec));
	if (list_length(spec) == 3)
		res = car(CDR(CDR(spec)));
	if (tree_has(n, i) || tree_has(res, i))
		return ABSENT;
	body = parse_body(CDR(CDR(form)), &decls, NULL);
	if (decls != NIL || !CONSP(body) || CDR(body) != NIL)
		return ABSENT;
	f = CAR(body);
	if (!CONSP(f) || !SYMBOLP(CAR(f)))
		return ABSENT;
	if (sym_is(CAR(f), NV(UNLESS)) && list_length(f) == 3) {
		cond = car(CDR(f));
		exit_f = car(CDR(CDR(f)));
		neg = 0; /* exit when cond is false: expect (= x y) */
	} else if (sym_is(CAR(f), NV(WHEN)) && list_length(f) == 3) {
		cond = car(CDR(f));
		exit_f = car(CDR(CDR(f)));
		neg = 1; /* exit when cond is true: expect (/= x y) */
	} else if (sym_is(CAR(f), NV(IF)) && list_length(f) == 4 && car(CDR(CDR(f))) == NIL) {
		cond = car(CDR(f));
		exit_f = car(CDR(CDR(CDR(f))));
		neg = 0;
	} else if (sym_is(CAR(f), NV(IF)) && (list_length(f) == 3 || (list_length(f) == 4 && car(CDR(CDR(CDR(f)))) == NIL))) {
		cond = car(CDR(f));
		exit_f = car(CDR(CDR(f)));
		neg = 1;
	} else
		return ABSENT;
	if (!binop(cond, neg ? NV(slash_eq) : NV(eq), &x, &y))
		return ABSENT;
	if (!widen_parse_exit(exit_f, i, &exit_blk, &mis))
		return ABSENT;
	/* expand macros on both sides to see AREF and HOST-MEM-READ8 */
	for (k = 0; CONSP(x) && !sym_is(CAR(x), NV(HOST_MEM_READ8)) && !sym_is(CAR(x), NV(AREF)) && k < 8; k++)
		x = mexpand(x, c->fenv);
	for (k = 0; CONSP(y) && !sym_is(CAR(y), NV(HOST_MEM_READ8)) && !sym_is(CAR(y), NV(AREF)) && k < 8; k++)
		y = mexpand(y, c->fenv);
	if (guest_byte_at(c, y, NV(HOST_MEM_READ8), i, &e) && list_length(y) == 2 && byte_array_place(c, x, i, &bp)) {
		mem_f = y;
		arr_f = x;
	} else if (guest_byte_at(c, x, NV(HOST_MEM_READ8), i, &e) && list_length(x) == 2 &&
		   byte_array_place(c, y, i, &bp)) {
		mem_f = x;
		arr_f = y;
	} else
		return ABSENT;
	(void)arr_f;
	read8 = CAR(mem_f);
	if (!SYM_HOME(read8))
		return ABSENT;
	read64 = pkg_find_symbol(SYM_HOME(read8), "HOST-MEM-READ64", 15, &st);
	if (!st || read64 == ABSENT || host_entry(read64) == ABSENT)
		return ABSENT;
	{
		L done = make_symbol("DONE"), nn = make_symbol("N"), aa = make_symbol("A"), bb = make_symbol("B");
		L ee = make_symbol("E"), ww = make_symbol("W"), tt = make_symbol("T"), kk = make_symbol("K");
		L jj = make_symbol("J"), rem = make_symbol("REM"), oo = make_symbol("O"), oo2 = make_symbol("O");
		L b_init = bp.wrapped ? list3(cl_sym("LOGAND"), bp.base, bp.mask_f) : bp.base;
		L guard = list3(cl_sym("AND"), list3(cl_sym(">="), nn, mk_int64(8)),
				range_guard(nn, bb, bp.size, bp.wrapped));
		L exit_w = list3(cl_sym("RETURN-FROM"), exit_blk == NIL ? done : exit_blk, copy_tree_loc(mis));
		L exit_t = list3(cl_sym("RETURN-FROM"), exit_blk == NIL ? done : exit_blk, copy_tree_loc(mis));
		L w_off = list3(cl_sym("ASH"), kk, mk_int64(3));
		L w_arr = copy_loc(list3(cl_sym("%BE-WORD64"), aa, list3(cl_sym("+"), bb, oo)), form);
		L w_mem = list2(read64, list3(cl_sym("LDB"), list3(cl_sym("BYTE"), mk_int64(32), mk_int64(0)),
					      list3(cl_sym("+"), ee, oo)));
		L w_loop = copy_loc(list3(cl_sym("DOTIMES"), list2(kk, ww),
					  list3(cl_sym("LET"), list1(list2(oo, w_off)),
						list3(cl_sym("UNLESS"), list3(cl_sym("="), w_arr, w_mem), exit_w))),
				    form);
		L t_arr = list3(cl_sym("AREF"), aa, list3(cl_sym("+"), bb, oo2));
		L t_mem = list2(read8, list3(cl_sym("LDB"), list3(cl_sym("BYTE"), mk_int64(32), mk_int64(0)),
					     list3(cl_sym("+"), ee, oo2)));
		L t_loop = copy_loc(list3(cl_sym("DOTIMES"), list2(jj, tt),
					  list3(cl_sym("LET"), list1(list2(oo2, list3(cl_sym("+"), rem, jj))),
						list3(cl_sym("UNLESS"), list3(cl_sym("="), t_arr, t_mem), exit_t))),
				    form);
		L tail = list3(cl_sym("WHEN"), list3(cl_sym(">"), tt, mk_int64(0)),
			       list3(cl_sym("LET"), list1(list2(rem, list3(cl_sym("ASH"), ww, mk_int64(3)))), t_loop));
		L fast = list3(cl_sym("LET"),
			       list2(list2(ww, list3(cl_sym("ASH"), nn, mk_int64(-3))),
				     list2(tt, list3(cl_sym("LOGAND"), nn, mk_int64(7)))),
			       list4(cl_sym("PROGN"), w_loop, tail, copy_tree_loc(res)));
		L fb_spec = list_length(spec) == 3 ? list3(i, nn, copy_tree_loc(res)) : list2(i, nn);
		L fallback = copy_loc(list3(cl_sym("DOTIMES"), fb_spec, copy_tree_loc(CAR(body))), form);
		L binds = list4(list2(nn, n), list2(aa, bp.arr), list2(bb, b_init), list2(ee, e));
		memo_put(w_loop, 5, T);
		memo_put(w_loop, 24, T);
		memo_put(t_loop, 5, T);
		memo_put(t_loop, 24, T);
		memo_put(fallback, 5, T);
		memo_put(fallback, 24, T);
		r = copy_loc(list3(cl_sym("BLOCK"), done,
				   list3(cl_sym("LET*"), binds, list4(cl_sym("IF"), guard, fast, fallback))),
			     form);
		memo_put(form, 26, r);
		return r;
	}
}

/* ---- loop unswitching: hoist a loop-invariant pure trap-free branch out of DOTIMES ------------------
 *
 * When a counted loop body within LU_MAX_BODY_CONSES contains a branch (IF/WHEN/UNLESS) whose condition
 * is pure, trap-free, non-constant, and reads only lexical variables, globals or struct slots provably
 * unmodified by the loop body (and every callee for globals/slots), rewrite to:
 *   (let ((#:n count))
 *     (if (> #:n 0)
 *         (if cond (dotimes (i #:n [res]) body_true) (dotimes (i #:n [res]) body_false))
 *         [nil or (dotimes (i 0 res))]))
 * Each specialised loop is marked (tag 24) so unswitching never blows up code size exponentially. */

enum { LU_MAX_BODY_CONSES = 256 };

static int lu_has_slot(const lu_reads *rd, L root, int idx)
{
	L r = rd->slot_roots, id = rd->slot_idxs;
	for (; CONSP(r) && CONSP(id); r = CDR(r), id = CDR(id))
		if (CAR(r) == root && (int)iv_to_i64(INT_IV(CAR(id))) == idx)
			return 1;
	return 0;
}

static void lu_add_slot(lu_reads *rd, L root, int idx)
{
	if (!lu_has_slot(rd, root, idx)) {
		rd->slot_roots = cons(root, rd->slot_roots);
		rd->slot_idxs = cons(mk_int64(idx), rd->slot_idxs);
		rd->has_slot = 1;
	}
}

/* whether EXPR is already a compile-time constant (partial evaluation folds it without duplicating) */
static int lu_is_static_const(fctx *c, L form, L fenv, L local_vars, int depth)
{
	iv k;
	if (depth > 32)
		return 0;
	if (form == NIL || form == T || INTP(form) || KIND(form) == K_FLT || is_keyword(form))
		return 1;
	if (SYMBOLP(form)) {
		if (vf_memq(form, local_vars))
			return 0;
		return const_int(c, form, &k) || const_kw(c, form, &k);
	}
	if (!CONSP(form) || !SYMBOLP(CAR(form)))
		return 0;
	if (CAR(form) == S_QUOTE)
		return 1;
	if (const_int(c, form, &k) || const_kw(c, form, &k))
		return 1;
	{
		L op = CAR(form), a = CDR(form), m;
		if (!(SYM_FLAGS(op) & SF_SPECOP)) {
			m = mexpand1(form, fenv);
			if (m != form)
				return lu_is_static_const(c, m, fenv, local_vars, depth + 1);
		}
		if (sym_is(op, NV(LET)) || sym_is(op, NV(LET_star)))
			return 0;
		for (; CONSP(a); a = CDR(a))
			if (!lu_is_static_const(c, CAR(a), fenv, local_vars, depth + 1))
				return 0;
		return 1;
	}
}

/* whether COND is pure, trap-free, reads no variable in SHADOWED, and records all free reads in RD */
static int lu_cond_ok(fctx *c, L form, L fenv, L shadowed, L local_vars, lu_reads *rd, int depth)
{
	L op, a, m;
	nview nv;
	if (depth > 64)
		return 0;
	if (form == NIL || form == T || INTP(form) || KIND(form) == K_FLT || is_keyword(form))
		return 1;
	if (SYMBOLP(form)) {
		if (vf_memq(form, local_vars))
			return 1;
		if (vf_memq(form, shadowed))
			return 0;
		if (SYM_FLAGS(form) & SF_CONST)
			return 1;
		if (find_var(c, form)) {
			if (!vf_memq(form, rd->vars))
				rd->vars = cons(form, rd->vars);
			return 1;
		}
		if ((SYM_FLAGS(form) & SF_SPECIAL) && (SYM_FLAGS(form) & SF_BOUND)) {
			if (!vf_memq(form, rd->vars))
				rd->vars = cons(form, rd->vars);
			rd->has_global = 1;
			return 1;
		}
		return 0;
	}
	if (!CONSP(form) || !SYMBOLP(CAR(form)))
		return 0;
	op = CAR(form);
	a = CDR(form);
	nv = SYM_NV(op);
	if (op == S_QUOTE)
		return 1;
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (NV_EQ(nv, NV(IF)) && (list_length(a) == 2 || list_length(a) == 3)) {
			for (; CONSP(a); a = CDR(a))
				if (!lu_cond_ok(c, CAR(a), fenv, shadowed, local_vars, rd, depth + 1))
					return 0;
			return 1;
		}
		if (NV_EQ(nv, NV(PROGN))) {
			for (; CONSP(a); a = CDR(a))
				if (!lu_cond_ok(c, CAR(a), fenv, shadowed, local_vars, rd, depth + 1))
					return 0;
			return 1;
		}
		if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
			L b, lv = local_vars, body;
			for (b = car(a); CONSP(b); b = CDR(b)) {
				L x = CAR(b), sym = CONSP(x) ? CAR(x) : x;
				if (!SYMBOLP(sym))
					return 0;
				if (CONSP(x) &&
				    !lu_cond_ok(c, car(CDR(x)), fenv, shadowed, NV_EQ(nv, NV(LET_star)) ? lv : local_vars, rd,
						depth + 1))
					return 0;
				lv = cons(sym, lv);
			}
			for (body = parse_body(cdr(a), NULL, NULL); CONSP(body); body = CDR(body))
				if (!lu_cond_ok(c, CAR(body), fenv, shadowed, lv, rd, depth + 1))
					return 0;
			return 1;
		}
		if (NV_EQ(nv, NV(MACROLET))) {
			L nf = fenv_add_macrolet(car(a), fenv), body;
			for (body = parse_body(cdr(a), NULL, NULL); CONSP(body); body = CDR(body))
				if (!lu_cond_ok(c, CAR(body), nf, shadowed, local_vars, rd, depth + 1))
					return 0;
			return 1;
		}
		return 0;
	}
	if (NV_EQ(nv, NV(LOGBITP)) && list_length(a) == 2) {
		int bit;
		if (!const_small(c, car(a), &bit) || bit < 0)
			return 0;
		return lu_cond_ok(c, car(CDR(a)), fenv, shadowed, local_vars, rd, depth + 1);
	}
	if (NV_EQ(nv, NV(LDB)) && list_length(a) == 2) {
		L bs = car(a);
		int s, p;
		if (!CONSP(bs) || !sym_is(CAR(bs), NV(BYTE)) || list_length(bs) != 3 ||
		    !const_small(c, car(CDR(bs)), &s) || !const_small(c, car(CDR(CDR(bs))), &p) || s < 0 || s > 64 ||
		    p < 0)
			return 0;
		return lu_cond_ok(c, car(CDR(a)), fenv, shadowed, local_vars, rd, depth + 1);
	}
	if (NV_EQ(nv, NV(pct_STRUCT_REF)) && list_length(a) == 3) {
		L obj = car(a), qtype = car(CDR(a)), idxf = car(CDR(CDR(a)));
		int idx;
		if (!CONSP(qtype) || CAR(qtype) != S_QUOTE || !SYMBOLP(car(CDR(qtype))) || !INTP(idxf))
			return 0;
		idx = (int)iv_to_i64(INT_IV(idxf));
		if (idx < 0 || !lu_cond_ok(c, obj, fenv, shadowed, local_vars, rd, depth + 1))
			return 0;
		lu_add_slot(rd, struct_slot_root(car(CDR(qtype)), idx), idx);
		return 1;
	}
	/* pure trap-free comparisons and bitwise ops */
	if (NV_EQ(nv, NV(eq)) || NV_EQ(nv, NV(slash_eq)) || NV_EQ(nv, NV(lt)) || NV_EQ(nv, NV(lt_eq)) ||
	    NV_EQ(nv, NV(gt)) || NV_EQ(nv, NV(gt_eq)) || NV_EQ(nv, NV(EQ)) || NV_EQ(nv, NV(EQL)) ||
	    NV_EQ(nv, NV(NOT)) || NV_EQ(nv, NV(NULL)) || NV_EQ(nv, NV(ZEROP)) || NV_EQ(nv, NV(PLUSP)) ||
	    NV_EQ(nv, NV(MINUSP)) || NV_EQ(nv, NV(EVENP)) || NV_EQ(nv, NV(ODDP)) || NV_EQ(nv, NV(LOGAND)) ||
	    NV_EQ(nv, NV(LOGIOR)) || NV_EQ(nv, NV(LOGXOR)) || NV_EQ(nv, NV(LOGNOT)) || NV_EQ(nv, NV(LOGTEST)) ||
	    NV_EQ(nv, NV(LOGCOUNT)) || NV_EQ(nv, NV(INTEGER_LENGTH))) {
		for (; CONSP(a); a = CDR(a))
			if (!lu_cond_ok(c, CAR(a), fenv, shadowed, local_vars, rd, depth + 1))
				return 0;
		return 1;
	}
	/* macros such as AND, OR */
	m = mexpand1(form, fenv);
	if (m != form)
		return lu_cond_ok(c, m, fenv, shadowed, local_vars, rd, depth + 1);
	/* defstruct slot accessor */
	{
		L root;
		int idx;
		if (list_length(a) == 1 && struct_accessor_info(op, &root, &idx)) {
			if (!lu_cond_ok(c, car(a), fenv, shadowed, local_vars, rd, depth + 1))
				return 0;
			lu_add_slot(rd, root, idx);
			return 1;
		}
	}
	return 0;
}

static int lu_host_safe_for_state(L op)
{
	const char *n = SYM_NAME(op);
	if (vf_memq(op, core_value("*CTIL-STORELESS-HOSTS*")))
		return 1;
	return !strncmp(n, "HOST-MEM-READ", 13) || !strncmp(n, "HOST-MEM-WRITE", 14) ||
	       !strncmp(n, "HOST-WMEM-READ", 14) || !strncmp(n, "HOST-WMEM-WRITE", 15);
}

static int lu_body_safe_list(L forms, L fenv, L bound, const lu_reads *rd, L visited, int depth)
{
	for (; CONSP(forms); forms = CDR(forms))
		if (!lu_body_safe(CAR(forms), fenv, bound, rd, visited, depth))
			return 0;
	return 1;
}

/* prove FORM does not assign any var in rd->vars nor mutate any struct slot in rd */
int lu_body_safe(L form, L fenv, L bound, const lu_reads *rd, L visited, int depth)
{
	L op, a, m;
	nview nv;
	if (!CONSP(form))
		return 1;
	if (depth > 1500)
		return 0;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op))
		return 0;
	nv = SYM_NV(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE || NV_EQ(nv, NV(GO)))
		return 1;
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (NV_EQ(nv, NV(SETQ))) {
			for (; CONSP(a) && CONSP(CDR(a)); a = CDR(CDR(a))) {
				if (!vf_memq(CAR(a), bound) && vf_memq(CAR(a), rd->vars))
					return 0;
				if (!lu_body_safe(CAR(CDR(a)), fenv, bound, rd, visited, depth + 1))
					return 0;
			}
			return 1;
		}
		if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
			L b, nb = bound;
			for (b = car(a); CONSP(b); b = CDR(b)) {
				L x = CAR(b);
				if (CONSP(x) &&
				    !lu_body_safe(car(CDR(x)), fenv, NV_EQ(nv, NV(LET_star)) ? nb : bound, rd, visited,
						  depth + 1))
					return 0;
				nb = cons(CONSP(x) ? CAR(x) : x, nb);
			}
			return lu_body_safe_list(cdr(a), fenv, nb, rd, visited, depth + 1);
		}
		if (NV_EQ(nv, NV(MULTIPLE_VALUE_BIND)))
			return lu_body_safe(car(CDR(a)), fenv, bound, rd, visited, depth + 1) &&
			       lu_body_safe_list(CDR(CDR(a)), fenv, vf_bind_ll(car(a), bound), rd, visited, depth + 1);
		if (NV_EQ(nv, NV(MACROLET)))
			return lu_body_safe_list(cdr(a), fenv_add_macrolet(car(a), fenv), bound, rd, visited, depth + 1);
		if (NV_EQ(nv, NV(BLOCK)) || NV_EQ(nv, NV(RETURN_FROM)) || NV_EQ(nv, NV(THE)) ||
		    NV_EQ(nv, NV(EVAL_WHEN)))
			return lu_body_safe_list(cdr(a), fenv, bound, rd, visited, depth + 1);
		if (NV_EQ(nv, NV(IF)) || NV_EQ(nv, NV(PROGN)) || NV_EQ(nv, NV(LOCALLY)) || NV_EQ(nv, NV(TAGBODY)) ||
		    NV_EQ(nv, NV(MULTIPLE_VALUE_PROG1)) || NV_EQ(nv, NV(VALUES)))
			return lu_body_safe_list(a, fenv, bound, rd, visited, depth + 1);
		return 0;
	}
	m = mexpand1(form, fenv);
	if (m != form)
		return lu_body_safe(m, fenv, bound, rd, visited, depth + 1);
	if (NV_EQ(nv, NV(pct_STRUCT_SET))) {
		if (!lu_body_safe_list(a, fenv, bound, rd, visited, depth + 1))
			return 0;
		if (rd->has_slot) {
			L qtype = car(CDR(a)), idxf = car(CDR(CDR(a)));
			int idx;
			if (!CONSP(qtype) || CAR(qtype) != S_QUOTE || !SYMBOLP(car(CDR(qtype))) || !INTP(idxf))
				return 0;
			idx = (int)iv_to_i64(INT_IV(idxf));
			if (lu_has_slot(rd, struct_slot_root(car(CDR(qtype)), idx), idx))
				return 0;
		}
		return 1;
	}
	if (NV_EQ(nv, NV(FUNCALL))) {
		L f = car(a), name = ABSENT;
		if (CONSP(f) && (CAR(f) == S_FUNCTION || CAR(f) == S_QUOTE))
			name = fn_name_sym(car(CDR(f)));
		if (name == ABSENT)
			return 0;
		if (NV_EQ(SYM_NV(name), NV(setf_AREF)) || NV_EQ(SYM_NV(name), NV(setf_SVREF)) ||
		    NV_EQ(SYM_NV(name), NV(setf_ELT)))
			return lu_body_safe_list(CDR(a), fenv, bound, rd, visited, depth + 1);
		op = name;
		nv = SYM_NV(op);
		a = CDR(a);
	}
	if (!lu_body_safe_list(a, fenv, bound, rd, visited, depth + 1))
		return 0;
	if (!rd->has_global && !rd->has_slot)
		return 1; /* lexical locals cannot be mutated by any host or callee function */
	if (host_entry(op) != ABSENT)
		return lu_host_safe_for_state(op);
	if (!(SYM_FLAGS(op) & SF_FBOUND))
		return 0;
	if (KIND(SYM_FN(op)) == K_PRIM) {
		const char *pn = PRIM_NAME(SYM_FN(op));
		if (!strcmp(pn, "SET") || !strcmp(pn, "FUNCALL") || !strcmp(pn, "APPLY") || !strcmp(pn, "EVAL"))
			return 0;
		return 1;
	}
	if (KIND(SYM_FN(op)) == K_FN) {
		if (vf_memq(op, visited))
			return 1;
		return lu_body_safe_list(parse_body(FN_BODY(SYM_FN(op)), NULL, NULL), FN_FENV(SYM_FN(op)),
					 vf_bind_ll(FN_PARAMS(SYM_FN(op)), NIL), rd, cons(op, visited), depth + 1);
	}
	return 0;
}

/* reject raw tagbody labels or GO inside a loop body before unswitching */
int lu_has_tagbody(L forms)
{
	for (; CONSP(forms); forms = CDR(forms)) {
		L f = CAR(forms);
		if (!CONSP(f))
			return 1; /* raw tagbody label */
		if (SYMBOLP(CAR(f)) && (sym_is(CAR(f), NV(TAGBODY)) || sym_is(CAR(f), NV(GO))))
			return 1;
	}
	return 0;
}

static L lu_find_branch(fctx *c, L form, L fenv, L shadowed, L full_body, L *cond_out)
{
	L op, a, cand = ABSENT;
	nview nv;
	if (!CONSP(form) || !SYMBOLP(CAR(form)))
		return ABSENT;
	op = CAR(form);
	a = CDR(form);
	nv = SYM_NV(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE || NV_EQ(nv, NV(DOTIMES)) ||
	    NV_EQ(nv, NV(TAGBODY)) || NV_EQ(nv, NV(FLET)) || NV_EQ(nv, NV(LABELS)) || NV_EQ(nv, NV(MACROLET)))
		return ABSENT;
	if ((NV_EQ(nv, NV(IF)) && (list_length(a) == 2 || list_length(a) == 3)) ||
	    ((NV_EQ(nv, NV(WHEN)) || NV_EQ(nv, NV(UNLESS))) && CONSP(a))) {
		L cond = CAR(a);
		lu_reads rd;
		rd.vars = NIL;
		rd.slot_roots = NIL;
		rd.slot_idxs = NIL;
		rd.has_global = 0;
		rd.has_slot = 0;
		if (!lu_is_static_const(c, cond, fenv, NIL, 0) &&
		    lu_cond_ok(c, cond, fenv, shadowed, NIL, &rd, 0) &&
		    lu_body_safe_list(full_body, fenv, NIL, &rd, NIL, 0)) {
			*cond_out = cond;
			return form;
		}
		/* search inside branches of a variant IF/WHEN/UNLESS */
		for (a = CDR(a); CONSP(a); a = CDR(a))
			if ((cand = lu_find_branch(c, CAR(a), fenv, shadowed, full_body, cond_out)) != ABSENT)
				return cand;
		return ABSENT;
	}
	if (NV_EQ(nv, NV(PROGN))) {
		for (; CONSP(a); a = CDR(a))
			if ((cand = lu_find_branch(c, CAR(a), fenv, shadowed, full_body, cond_out)) != ABSENT)
				return cand;
		return ABSENT;
	}
	if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
		L b, ns = shadowed, lb;
		for (b = car(a); CONSP(b); b = CDR(b)) {
			L x = CAR(b), sym = CONSP(x) ? CAR(x) : x;
			if (SYMBOLP(sym))
				ns = cons(sym, ns);
		}
		for (lb = parse_body(cdr(a), NULL, NULL); CONSP(lb); lb = CDR(lb))
			if ((cand = lu_find_branch(c, CAR(lb), fenv, ns, full_body, cond_out)) != ABSENT)
				return cand;
		return ABSENT;
	}
	return ABSENT;
}

static L lu_branch_rep(L br, int take_true)
{
	L op = CAR(br), a = CDR(br);
	if (sym_is(op, NV(IF))) {
		if (take_true)
			return copy_tree_loc(car(CDR(a)));
		return list_length(a) == 3 ? copy_tree_loc(car(CDR(CDR(a)))) : NIL;
	}
	if (sym_is(op, NV(WHEN))) {
		L body = CDR(a);
		if (!take_true || body == NIL)
			return NIL;
		return CDR(body) == NIL ? copy_tree_loc(CAR(body))
					: copy_loc(cons(cl_sym("PROGN"), copy_tree_loc(body)), br);
	}
	/* UNLESS */
	{
		L body = CDR(a);
		if (take_true || body == NIL)
			return NIL;
		return CDR(body) == NIL ? copy_tree_loc(CAR(body))
					: copy_loc(cons(cl_sym("PROGN"), copy_tree_loc(body)), br);
	}
}

/* deep-copy X preserving file/line, replacing the exact cons cell TARGET with REP */
static L lu_subst_target(L x, L target, L rep)
{
	if (x == target)
		return rep;
	if (!CONSP(x))
		return x;
	return copy_loc(cons(lu_subst_target(CAR(x), target, rep), lu_subst_target(CDR(x), target, rep)), x);
}

static int lu_body_all_nil(L forms)
{
	for (; CONSP(forms); forms = CDR(forms))
		if (CAR(forms) != NIL)
			return 0;
	return 1;
}

L loop_unswitch_rewrite(fctx *c, L form)
{
	L spec, decls = NIL, forms, i, n, res = NIL, br = ABSENT, cond = ABSENT, f, r;
	int has_res;
	iv nc;
	if (memo_get(form, 5) != ABSENT || memo_get(form, 24) != ABSENT)
		return ABSENT;
	if ((r = memo_get(form, 23)) != ABSENT)
		return r;
	spec = car(CDR(form));
	if (!CONSP(spec) || (list_length(spec) != 2 && list_length(spec) != 3) || !SYMBOLP(CAR(spec)))
		return ABSENT;
	i = CAR(spec);
	n = car(CDR(spec));
	has_res = list_length(spec) == 3;
	if (has_res)
		res = car(CDR(CDR(spec)));
	if (tree_has(n, i))
		return ABSENT;
	/* skip loops statically known to run at most once */
	if (const_int(c, n, &nc) && (!iv_fits_u64(nc) || iv_negp(nc) || iv_lo(nc) <= 1))
		return ABSENT;
	forms = parse_body(CDR(CDR(form)), &decls, NULL);
	if (!CONSP(forms) || vf_size(forms) > LU_MAX_BODY_CONSES || lu_has_tagbody(forms))
		return ABSENT;
	for (f = forms; CONSP(f); f = CDR(f))
		if ((br = lu_find_branch(c, CAR(f), c->fenv, list1(i), forms, &cond)) != ABSENT)
			break;
	if (br == ABSENT)
		return ABSENT;
	{
		L nn = make_symbol("N");
		L bt = lu_subst_target(forms, br, lu_branch_rep(br, 1));
		L bf = lu_subst_target(forms, br, lu_branch_rep(br, 0));
		L lt_spec = has_res ? list3(i, nn, copy_tree_loc(res)) : list2(i, nn);
		L lf_spec = has_res ? list3(i, nn, copy_tree_loc(res)) : list2(i, nn);
		L loop_t, loop_f, zero_branch;
		if (!has_res && lu_body_all_nil(bt))
			loop_t = NIL;
		else {
			loop_t = copy_loc(cons(cl_sym("DOTIMES"),
					       cons(lt_spec, append2(copy_tree_loc(decls), bt))),
					  form);
			memo_put(loop_t, 24, T);
		}
		if (!has_res && lu_body_all_nil(bf))
			loop_f = NIL;
		else {
			loop_f = copy_loc(cons(cl_sym("DOTIMES"),
					       cons(lf_spec, append2(copy_tree_loc(decls), bf))),
					  form);
			memo_put(loop_f, 24, T);
		}
		if (has_res) {
			zero_branch = copy_loc(cons(cl_sym("DOTIMES"),
						    cons(list3(i, mk_int64(0), copy_tree_loc(res)),
							 copy_tree_loc(decls))),
					       form);
			memo_put(zero_branch, 5, T);
			memo_put(zero_branch, 24, T);
		} else {
			zero_branch = NIL;
		}
		r = copy_loc(list3(cl_sym("LET"), list1(list2(nn, n)),
				   list4(cl_sym("IF"), list3(cl_sym(">"), nn, mk_int64(0)),
					 list4(cl_sym("IF"), copy_tree_loc(cond), loop_t, loop_f), zero_branch)),
			     form);
		memo_put(form, 23, r);
		return r;
	}
}

/* what the rewritings of loops make: %be-gather, %be-scatter, %be-word64, %mem-get, %mem-put */
cv lw_loop_prim(fctx *c, L form, int *handled)
{
	L op = CAR(form), a = CDR(form);
	const char *n = SYM_NAME(op);
	nview nv = SYM_NV(op);
	if (NV_EQ(nv, NV(pct_BE_GATHER))) { /* (%be-gather w v a b n): be_gather_rewrite's */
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
	if (NV_EQ(nv, NV(pct_BE_SCATTER))) { /* (%be-scatter a b n v): be_scatter_rewrite's */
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
	if (NV_EQ(nv, NV(pct_BE_WORD64))) { /* (%be-word64 a b): loop_widen_rewrite's */
		cv arr = lw(c, car(a), 1), b = need_int(lw(c, car(CDR(a)), 1), form);
		if (arr.t->k != LT_ARRAY || arr.t->elem->k != LT_INT || arr.t->elem->bits != 8 || arr.t->elem->sgn)
			ctil_error(form, "%%BE-WORD64 of %s, not a byte array", lt_str(arr.t));
		return CV(fmt(PFX "be_word64((const uint8_t *)(%s), %s, %s, %s)", arr.e, arr_bound(arr.t),
			      to_dom(b, 0, form), where(form)),
			  lt_int(0, 64));
	}
	if (NV_EQ(nv, NV(pct_MEM_GET)) || NV_EQ(nv, NV(pct_MEM_PUT))) { /* (%mem-get a b e n): byte_copy_rewrite's */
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
