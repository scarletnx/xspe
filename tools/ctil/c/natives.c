/* The natives of the evaluator: C versions of prelude functions (%NATIVE-EVAL), and engine entries run as C.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "lisp.h"
#include "engine.h"
#include "value.h"
#include "builtin.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>

/* ---- natives: C versions of prelude functions, for the evaluator -----------------------------
 * The prelude defines MEMBER, ASSOC, GETF, ENDP, FIND-IF, SOME, EVERY, MAPCAR, STRING= and SEARCH in Lisp: that
 * is what the lowering
 * compiles and what ECL compares. Interpreted, each element of a list costs them a Lisp call or
 * two and their keyword arguments a parse, and they are most of the transpile time (MEMBER alone
 * makes a third of every allocation while the PPU plans are searched). (%NATIVE-EVAL 'NAME) after
 * a definition makes the evaluator run its C version here instead, while NAME still names that
 * definition. Each gives what the Lisp gives; a case it does not take itself (an unknown keyword,
 * an odd keyword list, a dotted list, a vector, :START, :END, :FROM-END) runs the Lisp definition,
 * which signals or computes as before; a list that ends in an atom signals through ENDP, as the
 * prelude's loops do. */

/* (key . value) pairs of the keyword arguments ARGS, each of NAMES or else not taken: 0 when
 * the list is odd or names another keyword; the first of a repeated keyword counts */
static int native_keys_syms(L args, const L *kws, L *vals, int n)
{
	int i;
	char seen[8] = {0};
	for (i = 0; i < n; i++)
		vals[i] = NIL;
	for (; CONSP(args); args = CDR(CDR(args))) {
		L k = CAR(args);
		if (!CONSP(CDR(args)))
			return 0;
		for (i = 0; i < n; i++)
			if (k == kws[i])
				break;
		if (i == n)
			return 0;
		if (!seen[i]) {
			seen[i] = 1;
			vals[i] = CAR(CDR(args));
		}
	}
	return args == NIL;
}

enum { NT_EQL = 0, NT_EQ = 1, NT_EQUAL = 2, NT_GENERAL = 3 };

static inline int native_eq_val(L a, L b)
{
	return a == b || (INTP(a) && INTP(b) && iv_eq(INT_IV(a), INT_IV(b))) ||
	       (KIND(a) == K_CHR && KIND(b) == K_CHR && CHR_CODE(a) == CHR_CODE(b));
}

static inline int native_test_kind(L test, L test_not)
{
	L tf;
	if (test_not != NIL)
		return NT_GENERAL;
	if (test == NIL)
		return NT_EQL;
	tf = test;
	if (SYMBOLP(tf) && (SYM_FLAGS(tf) & SF_FBOUND) && !(SYM_FLAGS(tf) & SF_MACRO))
		tf = SYM_FN(tf);
	if (KIND(tf) == K_PRIM) {
		if (PRIM_FN(tf) == p_eql)
			return NT_EQL;
		if (PRIM_FN(tf) == p_eq)
			return NT_EQ;
		if (PRIM_FN(tf) == p_equal)
			return NT_EQUAL;
	}
	return NT_GENERAL;
}

static inline int native_is_id_key(L key)
{
	L kf;
	if (key == NIL)
		return 1;
	kf = key;
	if (SYMBOLP(kf) && (SYM_FLAGS(kf) & SF_FBOUND) && !(SYM_FLAGS(kf) & SF_MACRO))
		kf = SYM_FN(kf);
	return KIND(kf) == K_PRIM && PRIM_FN(kf) == p_identity;
}

/* the test of TEST and TEST-NOT (the prelude's %TEST-FN) applied to A and B */
static int native_test(L test, L test_not, L a, L b)
{
	switch (native_test_kind(test, test_not)) {
	case NT_EQL:
		return eql(a, b);
	case NT_EQ:
		return native_eq_val(a, b);
	case NT_EQUAL:
		return equal(a, b);
	default:
		if (test_not != NIL)
			return call2(test_not, a, b) == NIL;
		return call2(test, a, b) != NIL;
	}
}

/* KEY (the prelude's %KEY-FN) applied to X */
static L native_key(L key, L x)
{
	if (native_is_id_key(key))
		return x;
	return call1(key, x);
}

/* X, the atom a list ended in: the error the prelude's ENDP gives for it */
static L native_not_list(L x)
{
	return apply_lisp(SYM_FN(S_ENDP_SYM), list1(x));
}

static L native_endp(L fn, L args, L form)
{
	L x = car(args);
	(void)form;
	if (!LISTP(x) || CDR(args) != NIL)
		return apply_lisp(fn, args);
	return BOOL(x == NIL);
}

static L native_member(L fn, L args, L form)
{
	L kws[3] = {S_KW_KEY, S_KW_TEST, S_KW_TEST_NOT};
	L kv[3], item, l;
	(void)form;
	if (!CONSP(args) || !CONSP(CDR(args)))
		return apply_lisp(fn, args);
	if (CDR(CDR(args)) == NIL) {
		item = CAR(args);
		for (l = CAR(CDR(args)); CONSP(l); l = CDR(l))
			if (eql(item, CAR(l)))
				return l;
		return l == NIL ? NIL : native_not_list(l);
	}
	if (!native_keys_syms(CDR(CDR(args)), kws, kv, 3))
		return apply_lisp(fn, args);
	item = CAR(args);
	{
		int tk = native_test_kind(kv[1], kv[2]);
		int no_key = native_is_id_key(kv[0]);
		if (no_key && tk != NT_GENERAL) {
			for (l = CAR(CDR(args)); CONSP(l); l = CDR(l)) {
				L el = CAR(l);
				if ((tk == NT_EQL && eql(item, el)) || (tk == NT_EQ && native_eq_val(item, el)) || (tk == NT_EQUAL && equal(item, el)))
					return l;
			}
			return l == NIL ? NIL : native_not_list(l);
		}
		for (l = CAR(CDR(args)); CONSP(l); l = CDR(l))
			if (native_test(kv[1], kv[2], item, native_key(kv[0], CAR(l))))
				return l;
	}
	return l == NIL ? NIL : native_not_list(l);
}

static L native_assoc(L fn, L args, L form)
{
	L kws[3] = {S_KW_KEY, S_KW_TEST, S_KW_TEST_NOT};
	L kv[3], item, l;
	(void)form;
	if (!CONSP(args) || !CONSP(CDR(args)))
		return apply_lisp(fn, args);
	if (CDR(CDR(args)) == NIL) {
		item = CAR(args);
		for (l = CAR(CDR(args)); CONSP(l); l = CDR(l)) {
			L p = CAR(l);
			if (p == NIL)
				continue;
			if (eql(item, (CONSP(p) ? CAR(p) : car(p))))
				return p;
		}
		return l == NIL ? NIL : native_not_list(l);
	}
	if (!native_keys_syms(CDR(CDR(args)), kws, kv, 3))
		return apply_lisp(fn, args);
	item = CAR(args);
	{
		int tk = native_test_kind(kv[1], kv[2]);
		int no_key = native_is_id_key(kv[0]);
		if (no_key && tk != NT_GENERAL) {
			for (l = CAR(CDR(args)); CONSP(l); l = CDR(l)) {
				L p = CAR(l);
				if (p == NIL)
					continue;
				{
					L el = CONSP(p) ? CAR(p) : car(p);
					if ((tk == NT_EQL && eql(item, el)) || (tk == NT_EQ && native_eq_val(item, el)) || (tk == NT_EQUAL && equal(item, el)))
						return p;
				}
			}
			return l == NIL ? NIL : native_not_list(l);
		}
		for (l = CAR(CDR(args)); CONSP(l); l = CDR(l)) {
			L p = CAR(l);
			if (p == NIL)
				continue;
			if (native_test(kv[1], kv[2], item, native_key(kv[0], car(p))))
				return p;
		}
	}
	return l == NIL ? NIL : native_not_list(l);
}

static L native_getf(L fn, L args, L form)
{
	L p, ind;
	(void)form;
	if (!CONSP(args) || !CONSP(CDR(args)) || (CDR(CDR(args)) != NIL && CDR(CDR(CDR(args))) != NIL))
		return apply_lisp(fn, args);
	ind = CAR(CDR(args));
	for (p = CAR(args); CONSP(p); p = CDR(CDR(p))) {
		if (CAR(p) == ind)
			return CONSP(CDR(p)) ? CAR(CDR(p)) : CDR(p) == NIL ? NIL : apply_lisp(fn, args);
		if (!LISTP(CDR(p)))
			return apply_lisp(fn, args);
	}
	return p == NIL ? car(CDR(CDR(args))) : apply_lisp(fn, args);
}

static L native_find_if(L fn, L args, L form)
{
	L kws[4] = {S_KW_KEY, S_KW_START, S_KW_END, S_KW_FROM_END};
	L kv[4], pred, l;
	(void)form;
	if (!CONSP(args) || !CONSP(CDR(args)) || !LISTP(CAR(CDR(args))) ||
	    !native_keys_syms(CDR(CDR(args)), kws, kv, 4) ||
	    (kv[1] != NIL && !(INTP(kv[1]) && (IMMP(kv[1]) ? kv[1] == ctil_imm_encode(0) : iv_sign(INT_IV(kv[1])) == 0))) ||
	    kv[2] != NIL || kv[3] != NIL)
		return apply_lisp(fn, args);
	pred = CAR(args);
	for (l = CAR(CDR(args)); CONSP(l); l = CDR(l))
		if (call1(pred, native_key(kv[0], CAR(l))) != NIL)
			return CAR(l);
	return l == NIL ? NIL : native_not_list(l);
}

/* a string's or a vector's length, and its element I (a string's as a character, as %SEQ-LIST gives it) */
static size_t native_seq_n(L x) { return STRP(x) ? STR_N(x) : arr_n(x); }
static L native_seq_ref(L x, size_t i) { return STRP(x) ? mk_chr((unsigned char)STR_P(x)[i]) : arr_ref(x, i); }

/* (some pred seq1 [seq2]), one or two sequences: PRED of each element in order */
static L native_some(L fn, L args, L form)
{
	L pred, l;
	(void)form;
	if (!CONSP(args) || !CONSP(CDR(args)))
		return apply_lisp(fn, args);
	pred = CAR(args);
	l = CAR(CDR(args));
	if (CDR(CDR(args)) != NIL) {
		L l2;
		if (!CONSP(CDR(CDR(args))) || CDR(CDR(CDR(args))) != NIL)
			return apply_lisp(fn, args);
		l2 = CAR(CDR(CDR(args)));
		if (LISTP(l) && LISTP(l2)) {
			for (; CONSP(l) && CONSP(l2); l = CDR(l), l2 = CDR(l2)) {
				L v = call2(pred, CAR(l), CAR(l2));
				if (v != NIL)
					return v;
			}
			if (l != NIL && !CONSP(l))
				return native_not_list(l);
			if (l2 != NIL && !CONSP(l2))
				return native_not_list(l2);
			return NIL;
		}
		return apply_lisp(fn, args);
	}
	if (STRP(l) || arrp(l)) {
		size_t i;
		for (i = 0; i < native_seq_n(l); i++) {
			L v = call1(pred, native_seq_ref(l, i));
			if (v != NIL)
				return v;
		}
		return NIL;
	}
	for (; CONSP(l); l = CDR(l)) {
		L v = call1(pred, CAR(l));
		if (v != NIL)
			return v;
	}
	return l == NIL ? NIL : native_not_list(l);
}

static L native_every(L fn, L args, L form)
{
	L pred, l;
	(void)form;
	if (!CONSP(args) || !CONSP(CDR(args)))
		return apply_lisp(fn, args);
	pred = CAR(args);
	l = CAR(CDR(args));
	if (CDR(CDR(args)) != NIL) {
		L l2;
		if (!CONSP(CDR(CDR(args))) || CDR(CDR(CDR(args))) != NIL)
			return apply_lisp(fn, args);
		l2 = CAR(CDR(CDR(args)));
		if (LISTP(l) && LISTP(l2)) {
			for (; CONSP(l) && CONSP(l2); l = CDR(l), l2 = CDR(l2))
				if (call2(pred, CAR(l), CAR(l2)) == NIL)
					return NIL;
			if (l != NIL && !CONSP(l))
				return native_not_list(l);
			if (l2 != NIL && !CONSP(l2))
				return native_not_list(l2);
			return T;
		}
		return apply_lisp(fn, args);
	}
	if (STRP(l) || arrp(l)) {
		size_t i;
		for (i = 0; i < native_seq_n(l); i++)
			if (call1(pred, native_seq_ref(l, i)) == NIL)
				return NIL;
		return T;
	}
	for (; CONSP(l); l = CDR(l))
		if (call1(pred, CAR(l)) == NIL)
			return NIL;
	return l == NIL ? T : native_not_list(l);
}

/* (mapcar fn list [list2]), one or two lists: FN of each element in order */
static L native_mapcar(L fn, L args, L form)
{
	L f, l, head = NIL, tail = NIL;
	(void)form;
	if (!CONSP(args) || !CONSP(CDR(args)))
		return apply_lisp(fn, args);
	f = CAR(args);
	l = CAR(CDR(args));
	if (CDR(CDR(args)) != NIL) {
		L l2;
		if (!CONSP(CDR(CDR(args))) || CDR(CDR(CDR(args))) != NIL)
			return apply_lisp(fn, args);
		l2 = CAR(CDR(CDR(args)));
		for (; CONSP(l) && CONSP(l2); l = CDR(l), l2 = CDR(l2)) {
			L c = cons(call2(f, CAR(l), CAR(l2)), NIL);
			if (tail == NIL)
				head = c;
			else
				CDR(tail) = c;
			tail = c;
		}
		if (l != NIL && !CONSP(l))
			return native_not_list(l);
		if (l2 != NIL && !CONSP(l2))
			return native_not_list(l2);
		return head;
	}
	for (; CONSP(l); l = CDR(l)) {
		L c = cons(call1(f, CAR(l)), NIL);
		if (tail == NIL)
			head = c;
		else
			CDR(tail) = c;
		tail = c;
	}
	return l == NIL ? head : native_not_list(l);
}

static L native_remove_if_gen(L fn, L args, int invert)
{
	L kws[1] = {S_KW_KEY};
	L kv[1], pred, l, head = NIL, tail = NIL;
	if (!CONSP(args) || !CONSP(CDR(args)) || !LISTP(CAR(CDR(args))))
		return apply_lisp(fn, args);
	if (CDR(CDR(args)) != NIL) {
		if (!native_keys_syms(CDR(CDR(args)), kws, kv, 1))
			return apply_lisp(fn, args);
	} else {
		kv[0] = NIL;
	}
	pred = CAR(args);
	for (l = CAR(CDR(args)); CONSP(l); l = CDR(l)) {
		L x = CAR(l);
		int hit = call1(pred, native_key(kv[0], x)) != NIL;
		if (invert ? hit : !hit) {
			L c = cons(x, NIL);
			if (tail == NIL)
				head = c;
			else
				CDR(tail) = c;
			tail = c;
		}
	}
	return l == NIL ? head : native_not_list(l);
}

static L native_remove_if(L fn, L args, L form)
{
	(void)form;
	return native_remove_if_gen(fn, args, 0);
}

static L native_remove_if_not(L fn, L args, L form)
{
	(void)form;
	return native_remove_if_gen(fn, args, 1);
}

static L native_position_if(L fn, L args, L form)
{
	L kws[4] = {S_KW_KEY, S_KW_START, S_KW_END, S_KW_FROM_END};
	L kv[4], pred, seq;
	(void)form;
	if (!CONSP(args) || !CONSP(CDR(args)))
		return apply_lisp(fn, args);
	if (CDR(CDR(args)) != NIL) {
		if (!native_keys_syms(CDR(CDR(args)), kws, kv, 4) ||
		    (kv[1] != NIL && !(INTP(kv[1]) && (IMMP(kv[1]) ? kv[1] == ctil_imm_encode(0) : iv_sign(INT_IV(kv[1])) == 0))) ||
		    kv[2] != NIL || kv[3] != NIL)
			return apply_lisp(fn, args);
	} else {
		kv[0] = NIL;
	}
	pred = CAR(args);
	seq = CAR(CDR(args));
	if (STRP(seq) || arrp(seq)) {
		size_t i, n = native_seq_n(seq);
		for (i = 0; i < n; i++)
			if (call1(pred, native_key(kv[0], native_seq_ref(seq, i))) != NIL)
				return mk_int64((int64_t)i);
		return NIL;
	}
	if (LISTP(seq)) {
		size_t i = 0;
		for (; CONSP(seq); seq = CDR(seq), i++)
			if (call1(pred, native_key(kv[0], CAR(seq))) != NIL)
				return mk_int64((int64_t)i);
		return seq == NIL ? NIL : native_not_list(seq);
	}
	return apply_lisp(fn, args);
}

static L native_position(L fn, L args, L form)
{
	L kws[3] = {S_KW_KEY, S_KW_TEST, S_KW_TEST_NOT};
	L kv[3], item, seq;
	(void)form;
	if (!CONSP(args) || !CONSP(CDR(args)))
		return apply_lisp(fn, args);
	if (CDR(CDR(args)) != NIL) {
		if (!native_keys_syms(CDR(CDR(args)), kws, kv, 3))
			return apply_lisp(fn, args);
	} else {
		kv[0] = kv[1] = kv[2] = NIL;
	}
	item = CAR(args);
	seq = CAR(CDR(args));
	if (STRP(seq) || arrp(seq)) {
		size_t i, n = native_seq_n(seq);
		for (i = 0; i < n; i++)
			if (native_test(kv[1], kv[2], item, native_key(kv[0], native_seq_ref(seq, i))))
				return mk_int64((int64_t)i);
		return NIL;
	}
	if (LISTP(seq)) {
		size_t i = 0;
		{
			int tk = native_test_kind(kv[1], kv[2]);
			int no_key = native_is_id_key(kv[0]);
			if (no_key && tk != NT_GENERAL) {
				for (; CONSP(seq); seq = CDR(seq), i++) {
					L el = CAR(seq);
					if ((tk == NT_EQL && eql(item, el)) || (tk == NT_EQ && native_eq_val(item, el)) || (tk == NT_EQUAL && equal(item, el)))
						return mk_int64((int64_t)i);
				}
				return seq == NIL ? NIL : native_not_list(seq);
			}
			for (; CONSP(seq); seq = CDR(seq), i++)
				if (native_test(kv[1], kv[2], item, native_key(kv[0], CAR(seq))))
					return mk_int64((int64_t)i);
		}
		return seq == NIL ? NIL : native_not_list(seq);
	}
	return apply_lisp(fn, args);
}

static L native_find(L fn, L args, L form)
{
	L kws[3] = {S_KW_KEY, S_KW_TEST, S_KW_TEST_NOT};
	L kv[3], item, seq;
	(void)form;
	if (!CONSP(args) || !CONSP(CDR(args)))
		return apply_lisp(fn, args);
	if (CDR(CDR(args)) != NIL) {
		if (!native_keys_syms(CDR(CDR(args)), kws, kv, 3))
			return apply_lisp(fn, args);
	} else {
		kv[0] = kv[1] = kv[2] = NIL;
	}
	item = CAR(args);
	seq = CAR(CDR(args));
	if (STRP(seq) || arrp(seq)) {
		size_t i, n = native_seq_n(seq);
		for (i = 0; i < n; i++) {
			L el = native_seq_ref(seq, i);
			if (native_test(kv[1], kv[2], item, native_key(kv[0], el)))
				return el;
		}
		return NIL;
	}
	if (LISTP(seq)) {
		{
			int tk = native_test_kind(kv[1], kv[2]);
			int no_key = native_is_id_key(kv[0]);
			if (no_key && tk != NT_GENERAL) {
				for (; CONSP(seq); seq = CDR(seq)) {
					L el = CAR(seq);
					if ((tk == NT_EQL && eql(item, el)) || (tk == NT_EQ && native_eq_val(item, el)) || (tk == NT_EQUAL && equal(item, el)))
						return el;
				}
				return seq == NIL ? NIL : native_not_list(seq);
			}
			for (; CONSP(seq); seq = CDR(seq)) {
				L el = CAR(seq);
				if (native_test(kv[1], kv[2], item, native_key(kv[0], el)))
					return el;
			}
		}
		return seq == NIL ? NIL : native_not_list(seq);
	}
	return apply_lisp(fn, args);
}

static L native_make_hash_table(L fn, L args, L form)
{
	if (args == NIL)
		return mk_hash(1);
	if (CONSP(args) && CONSP(CDR(args)) && CDR(CDR(args)) == NIL && CAR(args) == S_KW_TEST)
		return btil_make_hash_test(CAR(CDR(args)), form);
	return apply_lisp(fn, args);
}

/* (string= a b), no bounds, each a string or a symbol: %STRING='s compare; bounds, or another designator (whose
 * error the Lisp gives), run the Lisp definition */
static L native_string_eq(L fn, L args, L form)
{
	L a, b;
	if (!CONSP(args) || !CONSP(CDR(args)) || CDR(CDR(args)) != NIL)
		return apply_lisp(fn, args);
	a = CAR(args);
	b = CAR(CDR(args));
	if (!(STRP(a) || SYMBOLP(a)) || !(STRP(b) || SYMBOLP(b)))
		return apply_lisp(fn, args);
	return btil_string_eq(a, b, form);
}

/* (search needle haystack), two strings and no keyword: the index of NEEDLE's first place in HAYSTACK, or NIL, its
 * characters compared as EQL compares them (their codes); anything else runs the Lisp definition */
static L native_search(L fn, L args, L form)
{
	L a, b;
	size_t n, h, i;
	(void)form;
	if (!CONSP(args) || !CONSP(CDR(args)) || CDR(CDR(args)) != NIL)
		return apply_lisp(fn, args);
	a = CAR(args);
	b = CAR(CDR(args));
	if (!STRP(a) || !STRP(b))
		return apply_lisp(fn, args);
	n = STR_N(a);
	h = STR_N(b);
	for (i = 0; i + n <= h; i++)
		if (memcmp(STR_P(b) + i, STR_P(a), n) == 0)
			return mk_int64((int64_t)i);
	return NIL;
}

static L native_fill(L fn, L args, L form)
{
	static L kws[2];
	L vals[2], seq, item;
	size_t n, start = 0, end;
	if (!CONSP(args) || !CONSP(CDR(args)))
		return apply_lisp(fn, args);
	seq = CAR(args);
	item = CAR(CDR(args));
	if (KIND(seq) != K_PVEC && KIND(seq) != K_VEC)
		return apply_lisp(fn, args);
	if (!kws[0]) {
		kws[0] = intern(":START");
		kws[1] = intern(":END");
	}
	if (!native_keys_syms(CDR(CDR(args)), kws, vals, 2))
		return apply_lisp(fn, args);
	n = arr_n(seq);
	end = n;
	if (vals[0] != NIL) {
		if (!IMMP(vals[0]))
			return apply_lisp(fn, args);
		start = (size_t)ctil_imm_decode(vals[0]);
	}
	if (vals[1] != NIL) {
		if (!IMMP(vals[1]))
			return apply_lisp(fn, args);
		end = (size_t)ctil_imm_decode(vals[1]);
	}
	if (start > end || end > n)
		return apply_lisp(fn, args);
	if (KIND(seq) == K_PVEC) {
		size_t i;
		if (start == 0 && end == n) {
			pv_set_uniform(seq, item, form);
			return seq;
		}
		if (start < end && !pv_fits(PVEC_TYPE(seq), item))
			return apply_lisp(fn, args);
		for (i = start; i < end; i++)
			pv_put(seq, i, item);
		return seq;
	}
	{
		size_t i;
		for (i = start; i < end; i++)
			VEC_P(seq)[i] = item;
		return seq;
	}
}

static struct native {
	const char *name;
	native_fn fn;
	int values; /* it sets its values itself (else it returns one) */
	L def;      /* the Lisp definition it stands for: a later definition of the name is run as written */
} natives[] = {{"ENDP", native_endp, 0, ABSENT},
	       {"FILL", native_fill, 0, ABSENT},
	       {"MEMBER", native_member, 0, ABSENT},
	       {"ASSOC", native_assoc, 0, ABSENT},
	       {"GETF", native_getf, 0, ABSENT},
	       {"FIND-IF", native_find_if, 0, ABSENT},
	       {"SOME", native_some, 0, ABSENT},
	       {"EVERY", native_every, 0, ABSENT},
	       {"MAPCAR", native_mapcar, 0, ABSENT},
	       {"REMOVE-IF", native_remove_if, 0, ABSENT},
	       {"REMOVE-IF-NOT", native_remove_if_not, 0, ABSENT},
	       {"POSITION-IF", native_position_if, 0, ABSENT},
	       {"POSITION", native_position, 0, ABSENT},
	       {"FIND", native_find, 0, ABSENT},
	       {"MAKE-HASH-TABLE", native_make_hash_table, 0, ABSENT},
	       {"STRING=", native_string_eq, 0, ABSENT},
	       {"SEARCH", native_search, 0, ABSENT}};

int btil_natives_on = 1;

/* O(1) cache for native_of(fn): avoids linear scan of engine_native() + natives[] on every SF_NATIVE call */
#define NATIVE_HT_SZ 1024u
static struct {
	L key; /* ABSENT = empty */
	native_fn fn;
	int values;
} native_ht[NATIVE_HT_SZ];
static int native_ht_inited;

void native_ht_clear(void)
{
	size_t i;
	for (i = 0; i < NATIVE_HT_SZ; i++)
		native_ht[i].key = ABSENT;
	native_ht_inited = 1;
}

native_fn native_of(L fn, int *values)
{
	size_t i, s;
	native_fn nf;
	if (!btil_natives_on)
		return NULL;
	if (!native_ht_inited)
		native_ht_clear();
	s = (size_t)(((uint32_t)fn * 2654435761u) >> 22) & (NATIVE_HT_SZ - 1u);
	if (native_ht[s].key == fn) {
		*values = native_ht[s].values;
		return native_ht[s].fn;
	}
	nf = engine_native(fn); /* an engine's entry run as its C (engine.c, sets engine's `found` slot) */
	if (nf) {
		*values = 0;
		return nf;
	}
	for (i = 0; i < sizeof natives / sizeof natives[0]; i++)
		if (natives[i].def == fn) {
			*values = natives[i].values;
			native_ht[s].key = fn;
			native_ht[s].fn = natives[i].fn;
			native_ht[s].values = natives[i].values;
			return natives[i].fn;
		}
	return NULL;
}

/* (%native-eval 'name): the evaluator runs NAME's native from now on, while NAME names the Lisp
 * definition it has now */
DEF(p_native_eval)
{
	L sym = A0;
	size_t i;
	if (!SYMBOLP(sym) || !(SYM_FLAGS(sym) & SF_FBOUND) || KIND(SYM_FN(sym)) != K_FN)
		ctil_error(form, "%%NATIVE-EVAL: %s is not a Lisp function", print_to_string(sym, 1));
	for (i = 0; i < sizeof natives / sizeof natives[0]; i++)
		if (!strcmp(natives[i].name, SYM_NAME(sym))) {
			if (natives[i].def == ABSENT)
				gc_root(&natives[i].def); /* kept, so that its address names no other function */
			natives[i].def = SYM_FN(sym);
			SYM_FLAGS(sym) |= SF_NATIVE;
			native_ht_clear();
			return sym;
		}
	ctil_error(form, "%%NATIVE-EVAL: no native for %s (builtin.c's natives[] names them)", SYM_NAME(sym));
	return NIL;
}

/* (%natives flag): whether the evaluator runs the natives (on at the start); -> whether it did. Tests run one
 * computation both ways and compare (tests/isel/egnative.lisp) */
DEF(p_natives)
{
	L was = BOOL(btil_natives_on);
	int want = A0 != NIL;
	if (btil_natives_on != want) {
		btil_natives_on = want;
		g_eval_epoch++;
	}
	return was;
}

/* (%apply-lisp 'name args...): NAME's Lisp definition on ARGS, past its native (tests/eval/native.lisp) */
DEF(p_apply_lisp)
{
	L sym = A0;
	if (!SYMBOLP(sym) || !(SYM_FLAGS(sym) & SF_FBOUND))
		ctil_error(form, "%%APPLY-LISP: %s is not a function", print_to_string(sym, 1));
	return apply_lisp(SYM_FN(sym), cdr(args));
}

void builtin_natives_init(void)
{
	defprim("%NATIVE-EVAL", p_native_eval, 1, 1);
	defprim("%APPLY-LISP", p_apply_lisp, 1, -1);
	defprim("%NATIVES", p_natives, 1, 1);
}
