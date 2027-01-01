/* cbchost.c - the engine cbccore's side of C: a lowered program as an image of C bitcode (ctil --emit-cbc)
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The engine (tools/ctil/src/cbccore.lisp) has the tree of each function, its words and the image. It takes the program
 * in pieces, one function after the other: what stands before them, then each one, released once it is made.
 * BY HAND (#6851): the pieces are the lowering's text. Wanted: its trees (cbctree.lisp), which the lowering builds.
 */
#include "passes.h"
#include "engine.h"

#include <stdlib.h>
#include <string.h>

static sbuf piece;	/* the text the engine reads */
static uint64_t *words; /* the code so far */
static size_t nwords, awords;
static FILE *image;

uint8_t cbcc_host_cb_src(uint64_t at) { return (uint8_t)piece.p[at]; }
uint8_t cbcc_host_cb_prefix(uint32_t i)
{
	size_t n = strlen(ctil_prefix);
	return i < n ? (uint8_t)ctil_prefix[i] : i == n ? '_' : 0;
}
uint64_t cbcc_host_cb_code_get(uint64_t i) { return words[i]; }
void cbcc_host_cb_code_put(uint64_t w)
{
	if (nwords == awords) {
		awords = awords ? 2 * awords : 1 << 16;
		words = realloc(words, awords * sizeof *words);
		if (!words)
			ctil_error(ABSENT, "--emit-cbc: no memory for %zu words of code", awords);
	}
	words[nwords++] = w;
}
void cbcc_host_cb_out_word(uint64_t w)
{
	unsigned char b[8];
	int i;
	for (i = 0; i < 8; i++)
		b[i] = (unsigned char)(w >> (8 * i));
	fwrite(b, 1, 8, image);
}

static uint64_t run(const char *name, uint64_t arg)
{
	uint64_t a[CTIL_ENGINE_ARGS] = {arg};
	const struct ctil_engine_entry *e = engine_entry("CBCCORE", name);
	if (!e)
		ctil_error(ABSENT, "--emit-cbc: this ctil has no engine cbccore (the first stages have none)");
	return e->call(a);
}

/* the bytes that the engine's entry NAME gives one by one */
static char *said(const char *name)
{
	sbuf b = {0, 0, 0};
	uint32_t i;
	char c[2] = {0, 0};
	for (i = 0; (c[0] = (char)run(name, i)) != 0; i++)
		sb_add(&b, c);
	return sb_take(&b);
}

/* the engine's answer WHY of a call: an error of the program when it is not 0 */
static void made(uint64_t why)
{
	char *fn, *name, *text;
	if (!why)
		return;
	fn = said("CBC-FAIL-FN");
	name = said("CBC-FAIL-NAME");
	text = said("CBC-FAIL-TEXT");
	ctil_error(ABSENT, "--emit-cbc: %s%s%s (%u) in %s, line %u of its text", text, *name ? " " : "", name,
		   (unsigned)run("CBC-SAYS", 0), *fn ? fn : "the declarations", (unsigned)run("CBC-SAYS", 1));
}

static void feed(const char *s)
{
	if (!s)
		return;
	piece.p = (char *)s;
	made(run("CBC-TEXT", strlen(s)));
}

/* S, whole functions, which are released */
static void feed_free(sbuf *s)
{
	feed(s->p);
	free(s->p);
	s->p = NULL;
	s->n = s->cap = 0;
}

/* the host's functions, each with its type (DEFHOST) */
static void declare_hosts(sbuf *b)
{
	L sym = sym_in("CORE", "*CTIL-HOSTS*"), h, p;
	if (sym == ABSENT || !(SYM_FLAGS(sym) & SF_BOUND))
		return;
	for (h = SYM_VALUE(sym); CONSP(h); h = CDR(h)) {
		L e = CAR(h), params = car(CDR(e)), rt = car(CDR(CDR(e)));
		const char *name = SYM_NAME(CAR(e));
		if (host_entry(CAR(e)) != e)
			continue; /* declared again after this */
		sb_printf(b, "extern %s %s(", rt == NIL ? "void" : lt_ctype(lt_parse(rt, e)),
			  mangle(PFX "host_", !strncmp(name, "HOST-", 5) ? make_symbol(name + 5) : CAR(e)));
		for (p = params; CONSP(p); p = CDR(p))
			sb_printf(b, "%s%s", p == params ? "" : ", ", lt_ctype(lt_parse(car(CDR(CAR(p))), e)));
		sb_add(b, params == NIL ? "void);\n" : ");\n");
	}
}

/* the program P, whose entries are made, as an image into OUT; EXTERNS: the system's functions that it calls */
void cbc_program(FILE *out, lowered *p, const char *externs)
{
	sbuf b = {0, 0, 0};
	FILE *tmp = ctil_tmpfile();
	spec *s;
	size_t n;
	char buf[65536];
	if (!tmp)
		ctil_error(ABSENT, "cannot make a temporary file");
	image = out;
	nwords = 0;
	made(run("CBC-START", 0));
	/* the structs first: a host's function can take one */
	emit_declarations(tmp, p, 0);
	if (fflush(tmp) != 0 || ferror(tmp))
		ctil_error(ABSENT, "cannot write a temporary file (full disk or quota; TMPDIR chooses its place)");
	rewind(tmp);
	while ((n = fread(buf, 1, sizeof buf - 1, tmp)) > 0) {
		buf[n] = 0;
		sb_add(&b, buf);
	}
	fclose(tmp);
	feed_free(&b);
	if (externs)
		sb_add(&b, externs);
	declare_hosts(&b);
	feed_free(&b);
	for (s = specs; s; s = s->next) {
		if (s->has_par) {
			spec_append_par(s, &b);
			feed_free(&b);
		}
		sb_printf(&b, "%s\n{\n", s->proto);
		spec_append_code(s, &b);
		sb_add(&b, "}\n");
		s->code = s->par = NULL;
		feed_free(&b);
	}
	feed_free(&p->wrappers);
	feed_free(&p->protos);
	made(run("CBC-END", 0));
	free(words);
	words = NULL;
	awords = nwords = 0;
	if (ctil_time_on)
		fprintf(stderr, "ctil: --emit-cbc: %u functions, %u words, %u bytes of data\n", (unsigned)run("CBC-SAYS", 2),
			(unsigned)run("CBC-SAYS", 4), (unsigned)run("CBC-SAYS", 5));
}
