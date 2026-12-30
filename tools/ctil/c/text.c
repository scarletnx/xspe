/* text.c - the console's text (docs/ctil.md, "Text")
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "passes.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>


/* ---- the console's text (docs/ctil.md, "Text") ----------------------------------------------------------
 * A run of output forms in a body (FORMAT T with a constant control string, WRITE-STRING, WRITE-LINE,
 * WRITE-CHAR, PRINC, TERPRI, FRESH-LINE, and the calls of the hosts that core's TEXT-HOSTS names, by their
 * reference bodies) becomes one form: a byte buffer on the stack, sized here from the constant text and the most
 * bytes that each directive can write; the constant text joined here and copied in once; each integer directive
 * the form that core's %TEXT-DIRECTIVE gives for it (its meaning, or what the solver found for it); and one
 * HOST-WRITE-BUF at the end. A run of constant text alone is one HOST-WRITE-BUF of a literal. What the lowering
 * cannot write is refused with the directive's name. */

#define TEXT_SEG 4096 /* the most bytes of a buffer: past them the buffer is written, and used again */

typedef struct {
	L buf, at;   /* the buffer's and the index's variables */
	L stmts;     /* the statements, reversed */
	sbuf k;      /* constant text not yet put in */
	long seg;    /* the bytes this segment of the buffer may hold */
	long bound;  /* the buffer's size: the largest segment */
	int any;     /* a piece that is not constant: the buffer is needed */
	L frames;    /* the scopes of tb_args, innermost first: (bindings . statements before) */
	L form;      /* for messages */
} tbuild;

static L text_sym(const char *name)
{
	L s = intern_n(name, strlen(name));
	return s;
}

static void tb_stmt(tbuild *b, L s) { b->stmts = cons(s, b->stmts); }

/* the bytes of the next piece: a segment that would pass TEXT_SEG is written first */
static void tb_room(tbuild *b, long need)
{
	if (b->seg + need > TEXT_SEG && b->seg > 0) {
		tb_stmt(b, list3(text_sym("%TEXT-WRITE"), b->buf, b->at));
		tb_stmt(b, list3(text_sym("SETQ"), b->at, mk_int64(0)));
		b->seg = 0;
	}
	b->seg += need;
	if (b->seg > b->bound)
		b->bound = b->seg;
}

/* the constant text gathered so far: into the buffer, or, with no piece that needs one, kept for a literal */
static void tb_put_const(tbuild *b)
{
	L s;
	if (b->k.n == 0)
		return;
	s = mk_str(b->k.p, b->k.n);
	if ((long)b->k.n > TEXT_SEG / 2) {
		/* long text: written from its literal, after what the buffer holds */
		if (b->seg > 0) {
			tb_stmt(b, list3(text_sym("%TEXT-WRITE"), b->buf, b->at));
			tb_stmt(b, list3(text_sym("SETQ"), b->at, mk_int64(0)));
			b->seg = 0;
		}
		tb_stmt(b, list2(text_sym("%TEXT-LIT"), s));
	} else {
		tb_room(b, (long)b->k.n);
		tb_stmt(b, list3(text_sym("SETQ"), b->at, list4(text_sym("%TEXT-CONST"), b->buf, b->at, s)));
	}
	b->k.n = 0;
}

static void tb_var(tbuild *b, long need)
{
	b->any = 1;
	tb_put_const(b);
	tb_room(b, need);
}

/* the most bytes of an integer in BASE: its digits of 64 bits and a sign, and 8 that a word form may write past
   them */
static long text_digits(int base)
{
	long d = 0;
	uint64_t m = UINT64_MAX;
	while (m) {
		d++;
		m /= (uint64_t)base;
	}
	return d + 1 + 8;
}

/* ---- an argument that may print: the run's text before it is written first, so that the order stays */

static L text_quiet_memo = ABSENT; /* function symbol -> T (never prints) or NIL (may print) */

static int text_quiet_list(L forms, L fenv, L *seen, int depth)
{
	for (; CONSP(forms); forms = CDR(forms))
		if (!text_quiet(CAR(forms), fenv, seen, depth))
			return 0;
	return 1;
}

int text_quiet(L form, L fenv, L *seen, int depth)
{
	static const char *const out[] = {"WRITE-STRING", "WRITE-LINE", "WRITE-CHAR", "TERPRI", "FRESH-LINE", "PRINC",
	                                  "PRIN1", "PRINT", "PPRINT", "WRITE", "FORMAT", "WRITE-BYTE", "WRITE-SEQUENCE",
	                                  "FINISH-OUTPUT", "FORCE-OUTPUT", NULL};
	static nview out_nv[sizeof out / sizeof *out];
	L op, a, m;
	nview nv = NV_NONE;
	int found;
	if (!CONSP(form))
		return 1;
	if (depth > 2000)
		return 0;
	op = CAR(form);
	a = CDR(form);
	if (!SYMBOLP(op))
		return text_quiet_list(form, fenv, seen, depth + 1);
	nv = SYM_NV(op);
	if (op == S_QUOTE || op == S_FUNCTION || op == S_DECLARE || NV_EQ(nv, NV(GO)))
		return 1;
	if (SYM_HOME(op) == pkg_cl && nv_member(nv, out, out_nv))
		return 0;
	if (text_host_p(op))
		return 0;
	if (SYM_FLAGS(op) & SF_SPECOP) {
		if (NV_EQ(nv, NV(LET)) || NV_EQ(nv, NV(LET_star))) {
			L bl;
			for (bl = car(a); CONSP(bl); bl = CDR(bl))
				if (CONSP(CAR(bl)) && !text_quiet(car(CDR(CAR(bl))), fenv, seen, depth + 1))
					return 0;
			return text_quiet_list(cdr(a), fenv, seen, depth + 1);
		}
		if (NV_EQ(nv, NV(MACROLET)))
			return text_quiet_list(cdr(a), fenv_add_macrolet(car(a), fenv), seen, depth + 1);
		if (NV_EQ(nv, NV(BLOCK)) || NV_EQ(nv, NV(RETURN_FROM)) || NV_EQ(nv, NV(THE)) || NV_EQ(nv, NV(EVAL_WHEN)))
			return text_quiet_list(cdr(a), fenv, seen, depth + 1);
		return text_quiet_list(a, fenv, seen, depth + 1);
	}
	m = mexpand(form, fenv);
	if (m != form)
		return text_quiet(m, fenv, seen, depth + 1);
	/* a function or a host's reference body: walked once; a cycle counts as quiet, as the whole walk decides */
	if ((SYM_FLAGS(op) & SF_FBOUND) && KIND(SYM_FN(op)) == K_FN) {
		L v = hash_get(text_quiet_memo, op, &found);
		if (found && v == NIL)
			return 0;
		if (!found && !vf_memq(op, *seen)) {
			L fn = SYM_FN(op);
			*seen = cons(op, *seen);
			if (!text_quiet_list(parse_body(FN_BODY(fn), NULL, NULL), FN_FENV(fn), seen, depth + 1))
				return 0;
		}
	}
	return text_quiet_list(a, fenv, seen, depth + 1);
}

/* FORM cannot print: each function that the walk went into is then quiet too */
static int text_arg_quiet(L form)
{
	L seen = NIL, p;
	int q;
	if (!CONSP(form))
		return 1;
	if (text_quiet_memo == ABSENT) {
		gc_root(&text_quiet_memo);
		text_quiet_memo = mk_hash(0);
	}
	q = text_quiet(form, NIL, &seen, 0);
	for (p = seen; CONSP(p); p = CDR(p))
		if (q)
			hash_put(text_quiet_memo, CAR(p), T);
	if (!q && CONSP(form) && SYMBOLP(CAR(form)))
		hash_put(text_quiet_memo, CAR(form), NIL);
	return q;
}

/* a form whose arguments ARGS may print: what the run holds is written, then each argument that is not a literal
   is bound to a temporary in its order (as the call evaluates them all before it prints); the rest of the run is
   in the binding's scope. The arguments to use, or ARGS when each is quiet. */
static L tb_args(tbuild *b, L args)
{
	L p, out = NIL, binds = NIL;
	for (p = args; CONSP(p); p = CDR(p))
		if (!text_arg_quiet(CAR(p)))
			break;
	if (!CONSP(p))
		return args;
	b->any = 1;
	tb_put_const(b);
	if (b->seg > 0) {
		tb_stmt(b, list3(text_sym("%TEXT-WRITE"), b->buf, b->at));
		tb_stmt(b, list3(text_sym("SETQ"), b->at, mk_int64(0)));
		b->seg = 0;
	}
	for (p = args; CONSP(p); p = CDR(p)) {
		L x = CAR(p), t;
		if (!CONSP(x) && !SYMBOLP(x)) {
			out = cons(x, out);
			continue;
		}
		if (SYMBOLP(x) && (x == NIL || x == T || (SYM_FLAGS(x) & SF_CONST))) {
			out = cons(x, out);
			continue;
		}
		t = make_symbol("TEXT-ARG");
		if (CONSP(x) && sym_is(CAR(x), NV(CODE_CHAR)) && CONSP(CDR(x))) {
			binds = cons(list2(t, car(CDR(x))), binds);
			out = cons(list2(CAR(x), t), out);
		} else {
			binds = cons(list2(t, x), binds);
			out = cons(t, out);
		}
	}
	b->frames = cons(cons(nreverse(binds), b->stmts), b->frames);
	b->stmts = NIL;
	return nreverse(out);
}

/* the scopes that tb_args opened, closed around the statements */
static void tb_close(tbuild *b)
{
	for (; CONSP(b->frames); b->frames = CDR(b->frames)) {
		L fr = CAR(b->frames);
		b->stmts = cons(cons(text_sym("LET"), cons(CAR(fr), nreverse(b->stmts))), CDR(fr));
	}
}

static void tb_int(tbuild *b, L x, int base, L mincol, long mincol_max, int pad)
{
	L f, kind;
	long need = text_digits(base);
	if (mincol_max > need - 8)
		need = mincol_max + 8;
	tb_var(b, need);
	kind = intern(base == 10 ? ":D" : base == 16 ? ":X" : base == 8 ? ":O" : base == 2 ? ":B" : ":R");
	{
		L hs = sym_in("CORE", "%TEXT-DIRECTIVE");
		if (hs == ABSENT || !(SYM_FLAGS(hs) & SF_FBOUND))
			ctil_error(b->form, "text at run time needs core's %%TEXT-DIRECTIVE (src/core/console.lisp)");
		f = apply_fn(SYM_FN(hs), cons(kind, cons(x, cons(mk_int64(base), cons(mincol, cons(mk_int64(pad),
		                                                                         list2(b->buf, b->at)))))));
	}
	tb_stmt(b, list3(text_sym("SETQ"), b->at, f));
}

static void tb_char(tbuild *b, L cf)
{
	if (KIND(cf) == K_CHR) {
		char ch = (char)(CHR_CODE(cf) & 0xFF);
		sb_addn(&b->k, &ch, 1);
		return;
	}
	if (CONSP(cf) && sym_is(CAR(cf), NV(CODE_CHAR)) && CONSP(CDR(cf)))
		cf = car(CDR(cf));
	else
		ctil_error(b->form, "a character at run time is a literal or (code-char N): %s", print_to_string(cf, 1));
	tb_var(b, 1);
	tb_stmt(b, list3(text_sym("SETQ"), b->at, list4(text_sym("%TEXT-BYTE"), b->buf, b->at, cf)));
}

/* ~A, PRINC, WRITE-STRING of a form: a literal string is constant text; else %TEXT-A decides by its type (a
   string: what the buffer holds written, then the string; an integer: its decimal digits) */
static void tb_a(tbuild *b, L x)
{
	if (KIND(x) == K_STR) {
		sb_addn(&b->k, STR_P(x), STR_N(x));
		return;
	}
	if (KIND(x) == K_CHR) {
		tb_char(b, x);
		return;
	}
	tb_var(b, text_digits(10));
	tb_stmt(b, list3(text_sym("SETQ"), b->at, list4(text_sym("%TEXT-A"), b->buf, b->at, x)));
}

static void tb_fresh(tbuild *b)
{
	tb_var(b, 1);
	tb_stmt(b, list3(text_sym("SETQ"), b->at, list3(text_sym("%TEXT-FRESH"), b->buf, b->at)));
}

/* a FORMAT parameter: an integer, 'c, V (the next argument), or none (DFLT) */
static L text_param(tbuild *b, const char **pp, L *args, long dflt, long *maxv, int *isv)
{
	const char *p = *pp;
	*isv = 0;
	if (*p == 'v' || *p == 'V') {
		if (!CONSP(*args))
			ctil_error(b->form, "FORMAT: ~V with no argument left");
		*pp = p + 1;
		*isv = 1;
		*maxv = 255;
		{
			L a = CAR(*args);
			*args = CDR(*args);
			return list3(text_sym("%TEXT-WIDTH"), a, mk_int64(255));
		}
	}
	if (*p == '\'') {
		if (!p[1])
			ctil_error(b->form, "FORMAT: ' at the end of the control string");
		*pp = p + 2;
		*maxv = (unsigned char)p[1];
		return mk_int64((unsigned char)p[1]);
	}
	if ((*p >= '0' && *p <= '9') || *p == '-' || *p == '+') {
		long v = strtol(p, (char **)pp, 10);
		if (v < 0)
			ctil_error(b->form, "FORMAT: a negative parameter at run time");
		*maxv = v;
		return mk_int64(v);
	}
	*maxv = dflt;
	return mk_int64(dflt);
}

static void tb_format(tbuild *b, L ctrl, L args)
{
	const char *p = STR_P(ctrl), *end = p + STR_N(ctrl);
	while (p < end) {
		L prm[3];
		long mx[3] = {0, 0, 0};
		int isv[3] = {0, 0, 0}, np = 0, colon = 0, at = 0;
		char d;
		if (*p != '~') {
			const char *q = p;
			while (q < end && *q != '~')
				q++;
			sb_addn(&b->k, p, (size_t)(q - p));
			p = q;
			continue;
		}
		p++;
		/* parameters: up to three, comma separated */
		for (;;) {
			if (np < 3 && (*p == 'v' || *p == 'V' || *p == '\'' || (*p >= '0' && *p <= '9') || *p == '-' || *p == '+'))
				prm[np] = text_param(b, &p, &args, 0, &mx[np], &isv[np]), np++;
			else if (np < 3 && *p == ',')
				prm[np] = ABSENT, np++;
			if (*p == ',') {
				p++;
				if (np == 0)
					prm[np++] = ABSENT;
				continue;
			}
			break;
		}
		while (*p == ':' || *p == '@') {
			if (*p == ':')
				colon = 1;
			else
				at = 1;
			p++;
		}
		if (p >= end)
			ctil_error(b->form, "FORMAT: the control string ends in a directive");
		d = (char)toupper((unsigned char)*p++);
		if (colon || at)
			ctil_error(b->form, "FORMAT: ~%s%s%c is not lowered at run time", colon ? ":" : "", at ? "@" : "", d);
		switch (d) {
		case '~':
			sb_add(&b->k, "~");
			break;
		case '%':
			sb_add(&b->k, "\n");
			break;
		case '&':
			tb_fresh(b);
			break;
		case '\n':
			while (p < end && (*p == ' ' || *p == '\t'))
				p++;
			break;
		case 'A':
			if (np)
				ctil_error(b->form, "FORMAT: ~A with parameters is not lowered at run time");
			if (!CONSP(args))
				ctil_error(b->form, "FORMAT: ~A with no argument left");
			tb_a(b, CAR(args));
			args = CDR(args);
			break;
		case 'C':
			if (!CONSP(args))
				ctil_error(b->form, "FORMAT: ~C with no argument left");
			tb_char(b, CAR(args));
			args = CDR(args);
			break;
		case 'D': case 'X': case 'O': case 'B': case 'R': {
			int base = d == 'D' ? 10 : d == 'X' ? 16 : d == 'O' ? 8 : d == 'B' ? 2 : 0, k = 0;
			L mincol, padc;
			long mmax, pad;
			if (d == 'R') {
				if (np < 1 || prm[0] == ABSENT || isv[0] || mx[0] < 2 || mx[0] > 36)
					ctil_error(b->form, "FORMAT: ~R at run time needs a constant base of 2 to 36");
				base = (int)mx[0];
				k = 1;
			}
			mincol = np > k && prm[k] != ABSENT ? prm[k] : mk_int64(0);
			mmax = np > k && prm[k] != ABSENT ? mx[k] : 0;
			padc = np > k + 1 && prm[k + 1] != ABSENT ? prm[k + 1] : ABSENT;
			if (padc != ABSENT && isv[k + 1])
				ctil_error(b->form, "FORMAT: a ~V pad character is not lowered at run time");
			pad = padc != ABSENT ? mx[k + 1] : ' ';
			if (np > k + 2)
				ctil_error(b->form, "FORMAT: ~%c's comma parameters are not lowered at run time", d);
			if (!CONSP(args))
				ctil_error(b->form, "FORMAT: ~%c with no argument left", d);
			tb_int(b, CAR(args), base, mincol, mmax, (int)pad);
			args = CDR(args);
			break;
		}
		default:
			ctil_error(b->form, "FORMAT: ~%c is not lowered at run time", d);
		}
	}
	if (args != NIL)
		ctil_error(b->form, "FORMAT: more arguments than the control string takes");
}

/* T for the standard output: no stream given, T, or *STANDARD-OUTPUT* */
static int text_stdout(L s) { return s == ABSENT || s == T || sym_is(s, NV(star_STANDARD_OUTPUT_star)); }

static int text_cl(L op, nview name) { return SYMBOLP(op) && NV_EQ(SYM_NV(op), name) && SYM_HOME(op) == pkg_cl; }

static L *text_host_tab;
static size_t text_host_cap;
L text_host_sym = ABSENT, text_host_head = ABSENT;
static int text_host_rooted;

static void text_host_mark(void)
{
	size_t i;
	gc_mark(text_host_sym);
	gc_mark(text_host_head);
	for (i = 0; i < text_host_cap; i++)
		if (text_host_tab[i] != ABSENT)
			gc_mark(text_host_tab[i]);
}

int text_host_p(L op)
{
	L head, l;
	size_t mask, s;
	if (!SYMBOLP(op))
		return 0;
	if (text_host_sym == ABSENT) {
		text_host_sym = sym_in("CORE", "*CTIL-TEXT-HOSTS*");
		if (text_host_sym == ABSENT)
			return 0;
	}
	if (!(SYM_FLAGS(text_host_sym) & SF_BOUND))
		return 0;
	head = SYM_VALUE(text_host_sym);
	if (!CONSP(head))
		return 0;
	if (head != text_host_head) {
		size_t n = 0, cap = 32, i;
		for (l = head; CONSP(l); l = CDR(l))
			n++;
		while (cap < n * 2 + 8)
			cap *= 2;
		if (cap > text_host_cap) {
			free(text_host_tab);
			text_host_tab = malloc(cap * sizeof *text_host_tab);
			if (!text_host_tab) {
				fputs("ctil: out of memory\n", stderr);
				exit(2);
			}
			text_host_cap = cap;
		}
		for (i = 0; i < text_host_cap; i++)
			text_host_tab[i] = ABSENT;
		mask = text_host_cap - 1;
		for (l = head; CONSP(l); l = CDR(l)) {
			L k = CAR(l);
			s = sym_hash_l(k) & mask;
			while (text_host_tab[s] != ABSENT && text_host_tab[s] != k)
				s = (s + 1) & mask;
			text_host_tab[s] = k;
		}
		text_host_head = head;
		if (!text_host_rooted) {
			text_host_rooted = 1;
			gc_root_fn(text_host_mark);
		}
	}
	mask = text_host_cap - 1;
	s = sym_hash_l(op) & mask;
	for (;;) {
		L k = text_host_tab[s];
		if (k == ABSENT)
			return 0;
		if (k == op)
			return 1;
		s = (s + 1) & mask;
	}
}

/* an output form that a run takes: 1 */
int text_form_p(L f)
{
	L op;
	if (!CONSP(f) || !SYMBOLP(CAR(f)))
		return 0;
	op = CAR(f);
	if (text_cl(op, NV(FORMAT)))
		return car(CDR(f)) == T && CONSP(CDR(f)) && CONSP(CDR(CDR(f))) && KIND(car(CDR(CDR(f)))) == K_STR;
	if (text_cl(op, NV(WRITE_STRING)) || text_cl(op, NV(WRITE_LINE)) || text_cl(op, NV(WRITE_CHAR)) ||
	    text_cl(op, NV(PRINC)))
		return CONSP(CDR(f)) && (CDR(CDR(f)) == NIL || (text_stdout(car(CDR(CDR(f)))) && CDR(CDR(CDR(f))) == NIL));
	if (text_cl(op, NV(TERPRI)) || text_cl(op, NV(FRESH_LINE)))
		return CDR(f) == NIL || (text_stdout(car(CDR(f))) && CDR(CDR(f)) == NIL);
	return text_host_p(op);
}

/* TREE with each symbol that ALIST names replaced by its value (a fresh copy where it changes) */
static L sublis_simple(L alist, L tree)
{
	L a;
	if (SYMBOLP(tree)) {
		for (a = alist; CONSP(a); a = CDR(a))
			if (CAR(CAR(a)) == tree)
				return CDR(CAR(a));
		return tree;
	}
	if (!CONSP(tree))
		return tree;
	if (CAR(tree) == S_QUOTE)
		return tree;
	{
		L h = sublis_simple(alist, CAR(tree)), d = sublis_simple(alist, CDR(tree));
		return h == CAR(tree) && d == CDR(tree) ? tree : cons(h, d);
	}
}

/* a text host's call as its reference body: the body's first form, each parameter by its argument (each
   parameter is read once in such a body) */
static L text_host_body(L f)
{
	L fn = SYM_FN(CAR(f)), body = FN_BODY(fn), ps = FN_PARAMS(fn), as = CDR(f), alist = NIL;
	for (; CONSP(ps) && CONSP(as); ps = CDR(ps), as = CDR(as))
		alist = cons(cons(CAR(ps), CAR(as)), alist);
	if (CONSP(ps) || CONSP(as))
		ctil_error(f, "host function %s takes %d arguments", SYM_NAME(CAR(f)), list_length(FN_PARAMS(fn)));
	for (;;) {
		while (CONSP(body) && CONSP(CAR(body)) && sym_is(CAR(CAR(body)), NV(DECLARE)))
			body = CDR(body);
		/* the function's own BLOCKs, around its body */
		if (CONSP(body) && CONSP(CAR(body)) && sym_is(CAR(CAR(body)), NV(BLOCK)) && car(CDR(CAR(body))) == CAR(f))
			body = CDR(CDR(CAR(body)));
		else
			break;
	}
	if (!text_form_p(car(body)))
		ctil_error(f, "a text host's reference body starts with an output form: %s", print_to_string(car(body), 1));
	return sublis_simple(alist, car(body));
}

static void tb_form(tbuild *b, L f)
{
	L op = CAR(f), a = CDR(f);
	b->form = f;
	if (text_host_p(op)) {
		tb_form(b, text_host_body(f));
		return;
	}
	if (text_cl(op, NV(FORMAT)))
		tb_format(b, car(CDR(a)), tb_args(b, CDR(CDR(a))));
	else if (text_cl(op, NV(WRITE_STRING)) || text_cl(op, NV(PRINC)))
		tb_a(b, car(tb_args(b, list1(car(a)))));
	else if (text_cl(op, NV(WRITE_LINE))) {
		tb_a(b, car(tb_args(b, list1(car(a)))));
		sb_add(&b->k, "\n");
	} else if (text_cl(op, NV(WRITE_CHAR)))
		tb_char(b, car(tb_args(b, list1(car(a)))));
	else if (text_cl(op, NV(TERPRI)))
		sb_add(&b->k, "\n");
	else if (text_cl(op, NV(FRESH_LINE)))
		tb_fresh(b);
	else
		ctil_error(f, "not an output form");
}

/* the form of a run of output forms FORMS */
L text_rewrite(L forms)
{
	tbuild b;
	L f, body;
	memset(&b, 0, sizeof b);
	b.buf = make_symbol("TEXT-BUF");
	b.at = make_symbol("TEXT-AT");
	for (f = forms; CONSP(f); f = CDR(f))
		tb_form(&b, CAR(f));
	if (!b.any) {
		/* constant text alone: its literals */
		if (b.k.n)
			tb_stmt(&b, list2(text_sym("%TEXT-LIT"), mk_str(b.k.p, b.k.n)));
		free(b.k.p);
		tb_close(&b);
		return cons(text_sym("PROGN"), nreverse(b.stmts));
	}
	tb_put_const(&b);
	free(b.k.p);
	/* the buffer's size, one of 4 classes: each function that a directive's form calls with the buffer is then
	   specialised for 4 sizes at most, not for each run's own */
	{
		static const long cls[] = {64, 256, 1024, TEXT_SEG};
		int i;
		for (i = 0; i < 4; i++)
			if (b.bound <= cls[i]) {
				b.bound = cls[i];
				break;
			}
	}
	tb_stmt(&b, list3(text_sym("%TEXT-WRITE"), b.buf, b.at));
	tb_close(&b);
	body = nreverse(b.stmts);
	return cons(text_sym("LET"),
	            cons(list2(list2(b.buf, list2(text_sym("%TEXT-BUFFER"), mk_int64(b.bound > 0 ? b.bound : 1))),
	                       list2(b.at, mk_int64(0))),
	                 cons(list2(text_sym("DECLARE"),
	                            list3(text_sym("TYPE"), list2(text_sym("UNSIGNED-BYTE"), mk_int64(32)), b.at)),
	                      body)));
}

/* the primitives of a run's form (text_rewrite) */
static char *text_host_c(const char *name) { return mangle(PFX "host_", make_symbol(name)); }

cv lw_text_prim(fctx *c, L form, const char *n, nview nv, int *handled)
{
	L a = CDR(form);
	*handled = 1;
	if (NV_EQ(nv, NV(pct_TEXT_BUFFER))) {
		int k;
		lt *t;
		char *name;
		if (!const_small(c, car(a), &k) || k < 1)
			ctil_error(form, "%%TEXT-BUFFER needs a constant size");
		t = lt_new(LT_ARRAY);
		t->elem = lt_int(0, 8);
		t->n = k;
		t->local = 1;
		name = newtmp(c, "tb");
		emit(c, "uint8_t %s[%d];", name, k);
		return CV(name, t);
	}
	if (NV_EQ(nv, NV(pct_TEXT_LIT))) {
		L s = car(a);
		emit(c, "%s(%s, %zu);", text_host_c("WRITE-BUF"), c_string(s), (size_t)STR_N(s));
		return CV(NULL, lt_k(LT_NONE));
	}
	if (NV_EQ(nv, NV(pct_TEXT_WRITE))) {
		/* an empty buffer is not written: a run whose pieces were all strings written from their own storage */
		cv b = lw(c, car(a), 1), at = lw(c, car(CDR(a)), 1);
		emit(c, "if (%s) %s((const char *)(%s), (uint32_t)(%s));", at.e, text_host_c("WRITE-BUF"), b.e, at.e);
		return CV(NULL, lt_k(LT_NONE));
	}
	if (NV_EQ(nv, NV(pct_TEXT_CONST))) {
		cv b = lw(c, car(a), 1), at = lw(c, car(CDR(a)), 1);
		L s = car(CDR(CDR(a)));
		emit(c, "memcpy((%s) + (%s), %s, %zu);", b.e, at.e, c_string(s), (size_t)STR_N(s));
		return CV(fmt("((uint32_t)(%s + %zu))", at.e, (size_t)STR_N(s)), lt_int(0, 32));
	}
	if (NV_EQ(nv, NV(pct_TEXT_BYTE))) {
		cv b = lw(c, car(a), 1), at = lw(c, car(CDR(a)), 1), x = lw(c, car(CDR(CDR(a))), 1);
		need_int(x, form);
		emit(c, "(%s)[%s] = CTIL_EXEC_BYTE(%s);", b.e, at.e, to_dom(x, 0, form));
		return CV(fmt("((uint32_t)(%s + 1))", at.e), lt_int(0, 32));
	}
	if (NV_EQ(nv, NV(pct_TEXT_CODE))) {
		/* an ASCII byte as the kit's own text has it: a value, which an ordinary store writes at an index it checks */
		cv x = lw(c, car(a), 1);
		need_int(x, form);
		if (x.t->k != LT_INT || x.t->sgn || x.t->bits > 8)
			ctil_error(form, "%%TEXT-CODE needs an unsigned byte");
		return CV(fmt("CTIL_EXEC_BYTE(%s)", x.e), lt_int(0, 8));
	}
	if (NV_EQ(nv, NV(pct_TEXT_FRESH))) {
		cv b = lw(c, car(a), 1), at = lw(c, car(CDR(a)), 1);
		char *r = newtmp(c, "ta");
		emit(c, "uint32_t %s = %s;", r, at.e);
		emit(c, "if (%s == 0) %s(); else if ((%s)[%s - 1] != (uint8_t)'\\n') (%s)[%s++] = (uint8_t)'\\n';", r,
		     text_host_c("FRESH-LINE"), b.e, r, b.e, r);
		return CV(r, lt_int(0, 32));
	}
	if (NV_EQ(nv, NV(pct_TEXT_WIDTH))) {
		cv v = materialise(c, lw(c, car(a), 1));
		int mx;
		need_int(v, form);
		if (!const_small(c, car(CDR(a)), &mx))
			ctil_error(form, "%%TEXT-WIDTH needs a constant bound");
		/* a width whose type cannot pass the bound needs no check */
		if (v.t->k != LT_INT || v.t->sgn || v.t->bits > 63 || ((uint64_t)1 << v.t->bits) - 1 > (uint64_t)mx)
			emit(c, "if ((uint64_t)(%s) > %d) " PFX "trap(\"format: a ~V width above %d\", %s);", to_dom(v, 0, form),
			     mx, mx, where(form));
		return CV(fmt("((uint32_t)(%s))", to_dom(v, 0, form)), lt_int(0, 32));
	}
	if (NV_EQ(nv, NV(pct_TEXT_A))) {
		cv b = lw(c, car(a), 1), at = lw(c, car(CDR(a)), 1), x = lw(c, car(CDR(CDR(a))), 1);
		if (x.t->k == LT_STR) {
			emit(c, "if (%s) %s((const char *)(%s), (uint32_t)(%s));", at.e, text_host_c("WRITE-BUF"), b.e, at.e);
			emit(c, "%s(%s);", text_host_c("WRITE-STRING"), x.e);
			return CV("0", lt_int(0, 32));
		}
		if (x.t->k == LT_INT || x.t->k == LT_BOOL) {
			/* the hook's form, the same object on each pass (the fixpoint keys types by form identity) */
			L hs = sym_in("CORE", "%TEXT-DIRECTIVE"), m = memo_get(form, 22), tmp, f;
			var *saved = c->vars, *v;
			cv r;
			if (m == ABSENT) {
				tmp = make_symbol("TEXT-X");
				f = apply_fn(SYM_FN(hs), cons(intern(":D"), cons(tmp, cons(mk_int64(10), cons(mk_int64(0),
				                                                       cons(mk_int64(' '), list2(car(a), car(CDR(a)))))))));
				m = cons(tmp, f);
				memo_put(form, 22, m);
			}
			tmp = CAR(m);
			f = CDR(m);
			x = materialise(c, x);
			v = bind_local(c, tmp, x.t, 1, ABSENT);
			emit(c, "%s %s = %s;", lt_ctype(x.t), v->c, x.e);
			r = lw(c, f, 1);
			c->vars = saved;
			return r;
		}
		ctil_error(form, "~A or PRINC at run time of %s: a string or an integer is lowered", lt_str(x.t));
	}
	*handled = 0;
	return CV(NULL, NULL);
}
