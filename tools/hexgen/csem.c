/* SPDX-License-Identifier: GPL-3.0-or-later */
/* csem.c - hexgen's reader of the idef SEMANTICS text: C statements and
   expressions as S-expressions for src/isa/hexagon/gen.

   The semantics of an instruction in QEMU's imported idef files is a C
   compound statement over the operands (RdV RsV PuN siV ...), the f-macros
   of macros.def (fSAT, fLOAD, fBRANCH ...) and locals. This file reads that
   text and nothing else: it gives its syntax as a tree, and decides no
   meaning. The meaning (C's types and conversions, each macro's effect) is
   src/isa/hexagon/csem.lisp's and macros.lisp's.

   The tree, printed as Lisp:

     (progn S...)                a block
     (:decl TYPE NAME [INIT])    a declaration, TYPE a keyword (:s32 :u64 ...)
     (:if C S [S])  (:for INIT C STEP S)  (:while C S)  (:do S C)
     (:break) (:continue) (:return [E])  (:nop)  an empty statement
     (:macro-stmt CALL S)        a call followed by a statement (fVFOREACH)
     (:= L R)                    assignment; L op= R is (:= L (:op L R))
     (:preinc L) (:predec L) (:postinc L) (:postdec L)
     (:add a b) (:sub a b) (:mul a b) (:div a b) (:mod a b) (:shl a b) (:shr a b)
     (:and a b) (:or a b) (:xor a b) (:land a b) (:lor a b)
     (:eq a b) (:ne a b) (:lt a b) (:gt a b) (:le a b) (:ge a b)
     (:neg a) (:plus a) (:not a) (:lnot a) (:addr a) (:deref a)
     (:cond c a b)  (:comma a b)  (:cast TYPE a)
     (:member a FIELD)  (:index a i)
     (NAME args...)              a call (a macro of macros.def, mostly)
     NAME                        an identifier
     N  (:lit N TYPE)            an integer constant: N alone is an int
     (:flit "text")              a floating constant

   An identifier keeps its case (the Lisp reader folds it); t and nil,
   which would read as CL's, are written c-t and c-nil. */
#define _POSIX_C_SOURCE 200809L   /* strdup, strtok_r under c99 */
#include <ctype.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "hexgen.h"

/* ---- tokens ----------------------------------------------------------------- */

enum { T_END, T_ID, T_NUM, T_FNUM, T_STR, T_PUNCT };

struct tok {
	int kind;
	char text[256];
	unsigned long long val;
	const char *type;      /* an integer constant's C type: "int" "uint" "ll" "ull" */
};

static const char *src, *pos;
static struct tok tk;
static jmp_buf *fail_jmp;
static char fail_msg[256];

static void fail(const char *fmt, ...)
{
	va_list ap;
	va_start(ap, fmt);
	vsnprintf(fail_msg, sizeof fail_msg, fmt, ap);
	va_end(ap);
	longjmp(*fail_jmp, 1);
}

static const char *puncts[] = {
	"<<=", ">>=", "...", "->", "++", "--", "<<", ">>", "<=", ">=", "==", "!=", "&&", "||",
	"+=", "-=", "*=", "/=", "%=", "&=", "|=", "^=",
	"(", ")", "{", "}", "[", "]", ";", ",", "=", "<", ">", "+", "-", "*", "/", "%",
	"&", "|", "^", "!", "~", "?", ":", ".", NULL
};

/* C99 6.4.4.1: the type of an integer constant, from its value, its radix
   and its suffix. long is taken as 64 bits (an LP64 host, as QEMU builds
   the semantics). */
static const char *int_type(unsigned long long v, int dec, int u, int l)
{
	if (!u && !l) {
		if (v <= 0x7fffffffULL) return "int";
		if (!dec && v <= 0xffffffffULL) return "uint";
		if (v <= 0x7fffffffffffffffULL) return "ll";
		if (!dec) return "ull";
		fail("decimal constant %llu does not fit", v);
	}
	if (u && !l) return v <= 0xffffffffULL ? "uint" : "ull";
	if (!u && l) {
		if (v <= 0x7fffffffffffffffULL) return "ll";
		if (!dec) return "ull";
		fail("constant %llu does not fit", v);
	}
	return "ull";
}

static void next(void)
{
	while (*pos && isspace((unsigned char)*pos)) pos++;
	tk.text[0] = 0;
	if (!*pos) { tk.kind = T_END; return; }
	if (isalpha((unsigned char)*pos) || *pos == '_') {
		size_t n = 0;
		while (isalnum((unsigned char)pos[n]) || pos[n] == '_') n++;
		if (n >= sizeof tk.text) fail("identifier too long");
		memcpy(tk.text, pos, n);
		tk.text[n] = 0;
		pos += n;
		tk.kind = T_ID;
		return;
	}
	if (*pos == '"') {
		const char *s = pos + 1;
		size_t n;
		while (*s && *s != '"') s += *s == '\\' && s[1] ? 2 : 1;
		if (!*s) fail("unterminated string");
		n = (size_t)(s + 1 - pos);
		if (n >= sizeof tk.text) fail("string too long");
		memcpy(tk.text, pos, n);
		tk.text[n] = 0;
		pos = s + 1;
		tk.kind = T_STR;
		return;
	}
	if (isdigit((unsigned char)*pos)) {
		/* an atom of digits and _ (fBIDIR_ASHIFTR's 4_8): a name */
		size_t n = 0;
		while (isalnum((unsigned char)pos[n]) || pos[n] == '_') n++;
		if (memchr(pos, '_', n)) {
			if (n + 1 >= sizeof tk.text) fail("atom too long");
			tk.text[0] = 'n';
			memcpy(tk.text + 1, pos, n);
			tk.text[n + 1] = 0;
			pos += n;
			tk.kind = T_ID;
			return;
		}
	}
	if (pos[0] == '0' && (pos[1] == 'x' || pos[1] == 'X')) {
		/* a hexadecimal floating constant (0x1.0p52) */
		const char *s = pos + 2;
		while (isxdigit((unsigned char)*s)) s++;
		if (*s == '.' || *s == 'p' || *s == 'P') {
			size_t n;
			if (*s == '.') { s++; while (isxdigit((unsigned char)*s)) s++; }
			if (*s == 'p' || *s == 'P') {
				s++;
				if (*s == '+' || *s == '-') s++;
				while (isdigit((unsigned char)*s)) s++;
			}
			if (*s == 'f' || *s == 'F') s++;
			n = (size_t)(s - pos);
			memcpy(tk.text, pos, n);
			tk.text[n] = 0;
			pos = s;
			tk.kind = T_FNUM;
			return;
		}
	}
	if (isdigit((unsigned char)*pos) || (*pos == '.' && isdigit((unsigned char)pos[1]))) {
		const char *s = pos;
		int dec = 1, u = 0, l = 0, fl = 0;
		if (s[0] == '0' && (s[1] == 'x' || s[1] == 'X')) {
			dec = 0;
			s += 2;
			while (isxdigit((unsigned char)*s)) s++;
		} else {
			while (isdigit((unsigned char)*s)) s++;
			if (*s == '.' || *s == 'e' || *s == 'E') {
				fl = 1;
				if (*s == '.') { s++; while (isdigit((unsigned char)*s)) s++; }
				if (*s == 'e' || *s == 'E') {
					s++;
					if (*s == '+' || *s == '-') s++;
					while (isdigit((unsigned char)*s)) s++;
				}
				if (*s == 'f' || *s == 'F') s++;
			}
		}
		if (fl) {
			size_t n = (size_t)(s - pos);
			memcpy(tk.text, pos, n);
			tk.text[n] = 0;
			pos = s;
			tk.kind = T_FNUM;
			return;
		}
		if (dec && pos[0] == '0' && s - pos > 1) dec = 0;      /* octal */
		tk.val = strtoull(pos, NULL, dec ? 10 : 0);
		for (;;) {
			if (*s == 'u' || *s == 'U') { u = 1; s++; }
			else if (*s == 'l' || *s == 'L') { l = 1; s++; }
			else break;
		}
		{
			size_t n = (size_t)(s - pos);
			memcpy(tk.text, pos, n);
			tk.text[n] = 0;
		}
		tk.type = int_type(tk.val, dec, u, l);
		tk.kind = T_NUM;
		pos = s;
		return;
	}
	for (int i = 0; puncts[i]; i++) {
		size_t n = strlen(puncts[i]);
		if (!strncmp(pos, puncts[i], n)) {
			strcpy(tk.text, puncts[i]);
			pos += n;
			tk.kind = T_PUNCT;
			return;
		}
	}
	fail("unexpected character '%c'", *pos);
}

static int is(const char *p) { return tk.kind == T_PUNCT && !strcmp(tk.text, p); }
static int is_id(const char *p) { return tk.kind == T_ID && !strcmp(tk.text, p); }

static void expect(const char *p)
{
	if (!is(p)) fail("expected '%s' at '%s'", p, tk.text[0] ? tk.text : "end");
	next();
}

/* ---- nodes ------------------------------------------------------------------ */

static node *mk(int kind, const char *text)
{
	node *n = calloc(1, sizeof *n);
	if (!n) { perror("hexgen"); exit(1); }
	n->kind = kind;
	n->text = text ? strdup(text) : NULL;
	return n;
}

static node *add(node *list, node *x)
{
	if (list->nkids == list->cap) {
		list->cap = list->cap ? list->cap * 2 : 4;
		list->kids = realloc(list->kids, (size_t)list->cap * sizeof *list->kids);
		if (!list->kids) { perror("hexgen"); exit(1); }
	}
	list->kids[list->nkids++] = x;
	return list;
}

/* (head kids...) */
static node *form(const char *head, int n, ...)
{
	node *f = mk(N_LIST, NULL);
	va_list ap;
	add(f, mk(N_SYM, head));
	va_start(ap, n);
	for (int i = 0; i < n; i++) add(f, va_arg(ap, node *));
	va_end(ap);
	return f;
}

/* ---- types ------------------------------------------------------------------ */

/* the C type names of the semantics, as the keyword of their type */
static const struct { const char *c; const char *k; } ctypes[] = {
	{"size1s_t", ":s8"}, {"size1u_t", ":u8"}, {"size2s_t", ":s16"}, {"size2u_t", ":u16"},
	{"size4s_t", ":s32"}, {"size4u_t", ":u32"}, {"size8s_t", ":s64"}, {"size8u_t", ":u64"},
	{"size16s_t", ":s128"}, {"size16u_t", ":u128"},
	{"int8_t", ":s8"}, {"uint8_t", ":u8"}, {"int16_t", ":s16"}, {"uint16_t", ":u16"},
	{"int32_t", ":s32"}, {"uint32_t", ":u32"}, {"int64_t", ":s64"}, {"uint64_t", ":u64"},
	{"float", ":f32"}, {"double", ":f64"}, {"bool", ":u8"},
	{"unfloat", ":unfloat"}, {"mmvector_t", ":hvx-vec"}, {"mmqreg_t", ":hvx-pred"}, {"mmvector_pair_t", ":hvx-pair"},
	{NULL, NULL}
};

static int is_type_start(void)
{
	if (tk.kind != T_ID) return 0;
	for (int i = 0; ctypes[i].c; i++)
		if (!strcmp(tk.text, ctypes[i].c)) return 1;
	return !strcmp(tk.text, "int") || !strcmp(tk.text, "unsigned") || !strcmp(tk.text, "signed") ||
	       !strcmp(tk.text, "long") || !strcmp(tk.text, "short") || !strcmp(tk.text, "char") ||
	       !strcmp(tk.text, "const") || !strcmp(tk.text, "volatile");
}

/* a type name -> its keyword */
static const char *parse_type(void)
{
	int un = 0, sg = 0, lng = 0, sh = 0, ch = 0, in = 0;
	for (int i = 0; ctypes[i].c; i++)
		if (is_id(ctypes[i].c)) { next(); return ctypes[i].k; }
	while (tk.kind == T_ID) {
		if (is_id("unsigned")) un = 1;
		else if (is_id("signed")) sg = 1;
		else if (is_id("long")) lng++;
		else if (is_id("short")) sh = 1;
		else if (is_id("char")) ch = 1;
		else if (is_id("int")) in = 1;
		else if (is_id("const") || is_id("volatile")) ;
		else break;
		next();
	}
	(void)sg; (void)in;
	if (ch) return un ? ":u8" : ":s8";
	if (sh) return un ? ":u16" : ":s16";
	if (lng) return un ? ":u64" : ":s64";
	return un ? ":u32" : ":s32";
}

/* ---- expressions (C99 6.5, by precedence) ----------------------------------- */

static node *expr(void);
static node *assign(void);
node *csem_unary(void);

static node *ident(const char *s)
{
	if (!strcmp(s, "t") || !strcmp(s, "T")) return mk(N_SYM, "c-t");
	if (!strcmp(s, "nil") || !strcmp(s, "NIL")) return mk(N_SYM, "c-nil");
	/* the second immediate's value: XiV with X upper case is XjV (hexgen.c's header) */
	if (strlen(s) == 3 && strchr("RSUM", s[0]) && s[1] == 'i' && s[2] == 'V') {
		char b[4] = { s[0], 'j', 'V', 0 };
		return mk(N_SYM, b);
	}
	return mk(N_SYM, s);
}

static node *primary(void)
{
	node *n;
	if (tk.kind == T_NUM) {
		char buf[64];
		if (tk.val >= 256 && (tk.text[1] == 'x' || tk.text[1] == 'X'))
			snprintf(buf, sizeof buf, "#x%llX", tk.val);
		else
			snprintf(buf, sizeof buf, "%llu", tk.val);
		n = mk(N_SYM, buf);
		if (strcmp(tk.type, "int")) {
			char t[16];
			snprintf(t, sizeof t, ":%s", tk.type);
			n = form(":lit", 2, n, mk(N_SYM, t));
		}
		next();
		return n;
	}
	if (tk.kind == T_STR) {
		n = form(":str", 1, mk(N_SYM, tk.text));
		next();
		return n;
	}
	if (tk.kind == T_FNUM) {
		char buf[300];
		snprintf(buf, sizeof buf, "\"%s\"", tk.text);
		n = form(":flit", 1, mk(N_SYM, buf));
		next();
		return n;
	}
	if (tk.kind == T_ID) {
		n = ident(tk.text);
		next();
		if (is("(")) {          /* a call */
			node *c = mk(N_LIST, NULL);
			add(c, n);
			next();
			if (!is(")")) {
				for (;;) {
					/* a macro's argument may be a type name (fCAST) or empty */
					if (is(",")) { add(c, mk(N_SYM, ":none")); next(); continue; }
					if (is_type_start()) add(c, mk(N_SYM, parse_type()));
					else add(c, assign());
					if (is(",")) { next(); if (is(")")) { add(c, mk(N_SYM, ":none")); break; } continue; }
					break;
				}
			}
			expect(")");
			return c;
		}
		return n;
	}
	if (is("(")) {
		next();
		if (is_type_start()) {                      /* a cast */
			const char *t = parse_type();
			expect(")");
			return form(":cast", 2, mk(N_SYM, t), csem_unary());
		}
		n = expr();
		expect(")");
		return n;
	}
	fail("unexpected '%s'", tk.text[0] ? tk.text : "end");
	return NULL;
}

static node *postfix(void)
{
	node *n = primary();
	for (;;) {
		if (is("[")) {
			next();
			n = form(":index", 2, n, expr());
			expect("]");
		} else if (is(".") || is("->")) {
			next();
			if (tk.kind != T_ID) fail("member name expected");
			n = form(":member", 2, n, ident(tk.text));
			next();
		} else if (is("++")) {
			next();
			n = form(":postinc", 1, n);
		} else if (is("--")) {
			next();
			n = form(":postdec", 1, n);
		} else {
			return n;
		}
	}
}

node *csem_unary(void)
{
	static const struct { const char *p, *h; } un[] = {
		{"-", ":neg"}, {"+", ":plus"}, {"~", ":not"}, {"!", ":lnot"}, {"&", ":addr"}, {"*", ":deref"},
		{"++", ":preinc"}, {"--", ":predec"}, {NULL, NULL}
	};
	for (int i = 0; un[i].p; i++)
		if (is(un[i].p)) {
			next();
			return form(un[i].h, 1, csem_unary());
		}
	return postfix();
}

/* binary levels, tightest first */
static const struct { int level; const char *p, *h; } binops[] = {
	{1, "*", ":mul"}, {1, "/", ":div"}, {1, "%", ":mod"},
	{2, "+", ":add"}, {2, "-", ":sub"},
	{3, "<<", ":shl"}, {3, ">>", ":shr"},
	{4, "<", ":lt"}, {4, ">", ":gt"}, {4, "<=", ":le"}, {4, ">=", ":ge"},
	{5, "==", ":eq"}, {5, "!=", ":ne"},
	{6, "&", ":and"}, {7, "^", ":xor"}, {8, "|", ":or"},
	{9, "&&", ":land"}, {10, "||", ":lor"},
	{0, NULL, NULL}
};

static node *binary(int level)
{
	node *n = level == 1 ? csem_unary() : binary(level - 1);
	for (;;) {
		int hit = -1;
		if (tk.kind == T_PUNCT)
			for (int i = 0; binops[i].p; i++)
				if (binops[i].level == level && !strcmp(tk.text, binops[i].p)) { hit = i; break; }
		if (hit < 0) return n;
		next();
		n = form(binops[hit].h, 2, n, level == 1 ? csem_unary() : binary(level - 1));
	}
}

static node *conditional(void)
{
	node *c = binary(10);
	if (is("?")) {
		node *a, *b;
		next();
		a = expr();
		expect(":");
		b = conditional();
		return form(":cond", 3, c, a, b);
	}
	return c;
}

static node *assign(void)
{
	static const struct { const char *p, *h; } ops[] = {
		{"+=", ":add"}, {"-=", ":sub"}, {"*=", ":mul"}, {"/=", ":div"}, {"%=", ":mod"},
		{"<<=", ":shl"}, {">>=", ":shr"}, {"&=", ":and"}, {"|=", ":or"}, {"^=", ":xor"}, {NULL, NULL}
	};
	node *l = conditional();
	if (is("=")) {
		next();
		return form(":=", 2, l, assign());
	}
	for (int i = 0; ops[i].p; i++)
		if (is(ops[i].p)) {
			next();
			return form(":=", 2, l, form(ops[i].h, 2, l, assign()));
		}
	return l;
}

static node *expr(void)
{
	node *n = assign();
	while (is(",")) {
		next();
		n = form(":comma", 2, n, assign());
	}
	return n;
}

/* ---- statements (C99 6.8) --------------------------------------------------- */

static node *statement(void);

/* a declaration: TYPE a [= init], b ... ; -> one (:decl ...) each, in a progn when more */
static node *declaration(void)
{
	const char *t = parse_type();
	node *p = form("progn", 0);
	for (;;) {
		node *d;
		if (tk.kind != T_ID) fail("declarator expected at '%s'", tk.text);
		d = form(":decl", 2, mk(N_SYM, t), ident(tk.text));
		next();
		if (is("[")) {                         /* an array: (:decl (:array TYPE n) name) */
			node *n;
			next();
			n = expr();
			expect("]");
			d->kids[1] = form(":array", 2, mk(N_SYM, t), n);
		}
		if (is("=")) {
			next();
			add(d, assign());
		}
		add(p, d);
		if (is(",")) { next(); continue; }
		break;
	}
	expect(";");
	return p->nkids == 2 ? p->kids[1] : p;
}

static node *block(void)
{
	node *b = form("progn", 0);
	expect("{");
	while (!is("}")) {
		if (tk.kind == T_END) fail("unterminated block");
		add(b, statement());
	}
	next();
	return b;
}

static node *statement(void)
{
	if (is("{")) return block();
	if (is(";")) { next(); return form(":nop", 0); }
	if (is_type_start()) return declaration();
	if (is_id("if")) {
		node *c, *t;
		next();
		expect("(");
		c = expr();
		expect(")");
		t = statement();
		if (is_id("else")) {
			next();
			return form(":if", 3, c, t, statement());
		}
		return form(":if", 2, c, t);
	}
	if (is_id("for")) {
		node *i, *c, *s;
		next();
		expect("(");
		if (is_type_start()) {
			i = declaration();
		} else {
			i = is(";") ? form(":nop", 0) : expr();
			expect(";");
		}
		c = is(";") ? mk(N_SYM, "1") : expr();
		expect(";");
		s = is(")") ? form(":nop", 0) : expr();
		expect(")");
		return form(":for", 4, i, c, s, statement());
	}
	if (is_id("while")) {
		node *c;
		next();
		expect("(");
		c = expr();
		expect(")");
		return form(":while", 2, c, statement());
	}
	if (is_id("do")) {
		node *b, *c;
		next();
		b = statement();
		if (!is_id("while")) fail("do without while");
		next();
		expect("(");
		c = expr();
		expect(")");
		expect(";");
		return form(":do", 2, b, c);
	}
	if (is_id("switch")) {
		/* (:switch E (:case V) S ... (:default) S ...): the labels in the body's order */
		node *sw, *e;
		next();
		expect("(");
		e = expr();
		expect(")");
		sw = form(":switch", 1, e);
		expect("{");
		while (!is("}")) {
			if (tk.kind == T_END) fail("unterminated switch");
			if (is_id("case")) {
				next();
				add(sw, form(":case", 1, conditional()));
				expect(":");
			} else if (is_id("default")) {
				next();
				expect(":");
				add(sw, form(":default", 0));
			} else {
				add(sw, statement());
			}
		}
		next();
		return sw;
	}
	if (is_id("break")) { next(); expect(";"); return form(":break", 0); }
	if (is_id("continue")) { next(); expect(";"); return form(":continue", 0); }
	if (is_id("return")) {
		next();
		if (is(";")) { next(); return form(":return", 0); }
		{
			node *e = expr();
			expect(";");
			return form(":return", 1, e);
		}
	}
	{
		node *e = expr();
		int call = e->kind == N_LIST && e->kids[0]->kind == N_SYM && e->kids[0]->text[0] != ':';
		/* a loop macro, which a statement follows (fVFOREACH(32, i) { ... }) */
		if (call && strstr(e->kids[0]->text, "FOREACH"))
			return form(":macro-stmt", 2, e, statement());
		if (is(";")) { next(); return e; }
		/* a macro that is a statement by itself, with no ';' after it
		   (fPART1(...), fGET10BIT(...), CANCEL before a '}') */
		if (call || is("}") || (e->kind == N_SYM && tk.kind == T_ID)) return e;
		expect(";");
		return e;
	}
}

/* drop fHIDE( ... ): fHIDE(X) is X, and the idef files put pieces of
   statements in it (fHIDE(int i;), fHIDE(if (..) {} else)) */
static char *unhide(const char *s)
{
	size_t n = strlen(s);
	char *out = malloc(n + 1), *o = out;
	if (!out) { perror("hexgen"); exit(1); }
	while (*s) {
		if (!strncmp(s, "fHIDE", 5) && !isalnum((unsigned char)s[5]) && s[5] != '_') {
			const char *p = s + 5;
			int depth = 0;
			while (*p == ' ') p++;
			if (*p == '(') {
				const char *q = p;
				for (; *q; q++) {
					if (*q == '(') depth++;
					else if (*q == ')' && --depth == 0) break;
				}
				if (!*q) { *o++ = *s++; continue; }
				memcpy(o, p + 1, (size_t)(q - p - 1));
				o += q - p - 1;
				*o++ = ' ';
				s = q + 1;
				continue;
			}
		}
		*o++ = *s++;
	}
	*o = 0;
	return out;
}

node *csem_parse(const char *text, char *err, size_t errlen)
{
	jmp_buf jb;
	node *b;
	char *t = unhide(text);
	fail_jmp = &jb;
	if (setjmp(jb)) {
		snprintf(err, errlen, "%s", fail_msg);
		free(t);
		return NULL;
	}
	src = pos = t;
	next();
	b = form("progn", 0);
	while (tk.kind != T_END) add(b, statement());
	(void)src;
	/* a body that is one block: that block */
	if (b->nkids == 2 && b->kids[1]->kind == N_LIST && b->kids[1]->kids[0]->kind == N_SYM &&
	    !strcmp(b->kids[1]->kids[0]->text, "progn"))
		b = b->kids[1];
	return b;
}

/* ---- printing --------------------------------------------------------------- */

static size_t flat_len(const node *n)
{
	size_t l;
	if (n->kind == N_SYM) return strlen(n->text);
	l = 2;
	for (int i = 0; i < n->nkids; i++) l += flat_len(n->kids[i]) + (i ? 1 : 0);
	return l;
}

static void print_flat(FILE *f, const node *n)
{
	if (n->kind == N_SYM) { fputs(n->text, f); return; }
	fputc('(', f);
	for (int i = 0; i < n->nkids; i++) {
		if (i) fputc(' ', f);
		print_flat(f, n->kids[i]);
	}
	fputc(')', f);
}

/* N at column COL: flat when it fits in WIDTH, else its head and first
   argument on the line and each other kid below, indented by 2 */
void csem_print(FILE *f, const node *n, int col, int width)
{
	if (n->kind == N_SYM || col + (int)flat_len(n) <= width || n->nkids < 2) {
		print_flat(f, n);
		return;
	}
	fputc('(', f);
	print_flat(f, n->kids[0]);
	{
		int c = col + 1 + (int)flat_len(n->kids[0]);
		int start = 1;
		/* a head that takes a short first argument keeps it on its line */
		if (n->nkids > 2 && n->kids[1]->kind == N_SYM && strcmp(n->kids[0]->text, "progn")) {
			fputc(' ', f);
			print_flat(f, n->kids[1]);
			c += 1 + (int)flat_len(n->kids[1]);
			start = 2;
		}
		(void)c;
		for (int i = start; i < n->nkids; i++) {
			fprintf(f, "\n%*s", col + 2, "");
			csem_print(f, n->kids[i], col + 2, width);
		}
	}
	fputc(')', f);
}
