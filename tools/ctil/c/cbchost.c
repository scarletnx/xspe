/* cbchost.c - the engine cbccore's side of C: a lowered program as an image of C bitcode (ctil --emit-cbc)
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The engine (tools/ctil/src/cbccore.lisp) has the tree of each function, its words and the image. It takes the program
 * in pieces, one function after the other: what stands before them, then each one, released once it is made.
 * BY HAND (#6851): the pieces are the lowering's text. Wanted: its trees (cbctree.lisp), which the lowering builds.
 */
#include "passes.h"
#include "engine.h"

#include <ctype.h>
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
	const char *line = piece.p;
	uint32_t n;
	if (!why)
		return;
	for (n = (uint32_t)run("CBC-SAYS", 1); n > 1 && strchr(line, '\n'); n--)
		line = strchr(line, '\n') + 1;
	fn = said("CBC-FAIL-FN");
	name = said("CBC-FAIL-NAME");
	text = said("CBC-FAIL-TEXT");
	ctil_error(ABSENT, "--emit-cbc: %s%s%s (%u) in %s, line %u of its text: %.*s", text, *name ? " " : "", name,
		   (unsigned)run("CBC-SAYS", 0), *fn ? fn : "the declarations", (unsigned)run("CBC-SAYS", 1),
		   (int)(strcspn(line, "\n") > 200 ? 200 : strcspn(line, "\n")), line);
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

/* what a program's text takes from the runtime's headers: the types, the C library's functions that the lowering itself
 * writes (lower_form), and the workers of independent loops */
static void declare_known(sbuf *b)
{
	static const char *const one[] = {"exp", "sin", "cos", "tan", "asin", "acos", "atan", "log", "log2", "log10", "sqrt",
					 "floor", "ceil", "trunc", "fabs"};
	static const char *const two[] = {"atan2", "pow"};
	static const char *const runtime[] = {
#define T_V(T) #T
#define T_W(T) PFX #T
#define RV(R, N, P) "extern " #R " " PFX #N #P ";\n",
#define RW1(K, R, N, KA, TA) "extern " T_##K(R) " " PFX #N "(" T_##KA(TA) ");\n",
#define RW2(K, R, N, KA, TA, KB, TB) "extern " T_##K(R) " " PFX #N "(" T_##KA(TA) ", " T_##KB(TB) ");\n",
#define RW3(K, R, N, KA, TA, KB, TB, KC, TC)                                                                            \
	"extern " T_##K(R) " " PFX #N "(" T_##KA(TA) ", " T_##KB(TB) ", " T_##KC(TC) ");\n",
#define RW4(K, R, N, KA, TA, KB, TB, KC, TC, KD, TD)                                                                    \
	"extern " T_##K(R) " " PFX #N "(" T_##KA(TA) ", " T_##KB(TB) ", " T_##KC(TC) ", " T_##KD(TD) ");\n",
#define RW5(K, R, N, KA, TA, KB, TB, KC, TC, KD, TD, KE, TE)                                                            \
	"extern " T_##K(R) " " PFX #N "(" T_##KA(TA) ", " T_##KB(TB) ", " T_##KC(TC) ", " T_##KD(TD) ", "               \
		  T_##KE(TE) ");\n",
#define RW6(K, R, N, KA, TA, KB, TB, KC, TC, KD, TD, KE, TE, KF, TF)                                                    \
	"extern " T_##K(R) " " PFX #N "(" T_##KA(TA) ", " T_##KB(TB) ", " T_##KC(TC) ", " T_##KD(TD) ", "               \
		  T_##KE(TE) ", " T_##KF(TF) ");\n",
#define RW7(K, R, N, KA, TA, KB, TB, KC, TC, KD, TD, KE, TE, KF, TF, KG, TG)                                            \
	"extern " T_##K(R) " " PFX #N "(" T_##KA(TA) ", " T_##KB(TB) ", " T_##KC(TC) ", " T_##KD(TD) ", "               \
		  T_##KE(TE) ", " T_##KF(TF) ", " T_##KG(TG) ");\n",
#define RW8(K, R, N, KA, TA, KB, TB, KC, TC, KD, TD, KE, TE, KF, TF, KG, TG, KH, TH)                                    \
	"extern " T_##K(R) " " PFX #N "(" T_##KA(TA) ", " T_##KB(TB) ", " T_##KC(TC) ", " T_##KD(TD) ", "               \
		  T_##KE(TE) ", " T_##KF(TF) ", " T_##KG(TG) ", " T_##KH(TH) ");\n",
#include "../resolute/common/rtcalls.def"
	};
	size_t i;
	sb_add(b, "struct ctil_state_var { const char *name; void *addr; size_t size; };\n"
		  "typedef struct { " PFX "u128 lo, hi; } " PFX "u256;\n"
		  "typedef struct { " PFX "u256 lo, hi; } " PFX "u512;\n"
		  "extern void abort(void);\nextern size_t strlen(const char *s);\n"
		  "extern void *" PFX "valloc(size_t bytes);\n"
		  "extern void " PFX "host_mem_get(uint8_t *dst, uint32_t ea, uint32_t n);\n"
		  "extern void " PFX "host_mem_put(const uint8_t *src, uint32_t ea, uint32_t n);\n");
	for (i = 0; i < sizeof runtime / sizeof *runtime; i++)
		sb_add(b, runtime[i]);
	for (i = 0; i < sizeof one / sizeof *one; i++)
		sb_printf(b, "extern double %s(double);\nextern float %sf(float);\n", one[i], one[i]);
	for (i = 0; i < sizeof two / sizeof *two; i++)
		sb_printf(b, "extern double %s(double, double);\nextern float %sf(float, float);\n", two[i], two[i]);
	sb_add(b, "extern void " PFX "host_par_for(void *fn, void *ctx, uint32_t n);\n"
		  "extern uint32_t " PFX "host_par_worker(void);\n"
		  "#define CTIL_PAR_FOR " PFX "host_par_for\n"
		  "#define CTIL_PAR_WORKER " PFX "host_par_worker\n"
		  "#define CTIL_MEMO_LOAD *\n"
		  "extern const char *" PFX "about(int what);\n"
		  "extern uint64_t " PFX "host_universal_time(void);\n"
		  "extern const char *" PFX "host_homedir(void);\n"
		  "#define CTIL_LISP_IMPL_TYPE " PFX "about(0)\n"
		  "#define CTIL_LISP_IMPL_VERSION " PFX "about(1)\n"
		  "#define CTIL_SOFTWARE_TYPE " PFX "about(2)\n"
		  "#define CTIL_SOFTWARE_VERSION " PFX "about(3)\n"
		  "#define CTIL_MACHINE_TYPE " PFX "about(4)\n"
		  "#define CTIL_MACHINE_VERSION " PFX "about(5)\n");
}

/* the host's functions, each with its type (DEFHOST) */
static void declare_hosts(sbuf *b)
{
	L sym = sym_in("CORE", "*CTIL-HOSTS*"), h, p;
	if (sym == ABSENT || !(SYM_FLAGS(sym) & SF_BOUND))
		return;
	for (h = SYM_VALUE(sym); CONSP(h); h = CDR(h)) {
		L e = CAR(h);
		host_sig s;
		if (host_entry(CAR(e)) != e)
			continue; /* declared again after this */
		if (CONSP(CDR(CDR(CDR(e)))) && os_plist_get(car(CDR(CDR(CDR(e)))), ":EXTERN") != NIL)
			continue; /* a function of the system by its own name (os_externs_out) */
		host_signature(e, &s);
		sb_printf(b, "extern %s %s(", s.result == NIL ? "void" : lt_ctype(host_type_parse(s.result, s.word_bits, e)), s.name);
		for (p = s.params; CONSP(p); p = CDR(p))
			sb_printf(b, "%s%s", p == s.params ? "" : ", ", lt_ctype(host_param_type(&s, CAR(p), e)));
		sb_add(b, s.params == NIL ? "void);\n" : ");\n");
	}
}

/* the program's functions, N of them, each after those that it calls: a small one is put where it is called
 * (tools/ctil/src/cbcinline.lisp), and for that it comes first. A circle of calls is cut where it is met */
static spec **called_first(uint32_t *n)
{
	struct at { spec *s; uint32_t next; } *way;
	spec *s, **by_id, **out;
	uint32_t top = 0, count = 0, depth = 0;
	uint8_t *seen;
	for (s = specs; s; s = s->next) {
		count++;
		if (s->id > top)
			top = s->id;
	}
	by_id = calloc((size_t)top + 1, sizeof *by_id);
	seen = calloc((size_t)top + 1, 1);
	out = malloc(((size_t)count + 1) * sizeof *out);
	way = malloc(((size_t)count + 1) * sizeof *way);
	if (!by_id || !seen || !out || !way)
		ctil_error(ABSENT, "--emit-cbc: no memory for the order of %u functions", count);
	for (s = specs; s; s = s->next)
		by_id[s->id] = s;
	*n = 0;
	for (s = specs; s; s = s->next) {
		if (seen[s->id])
			continue;
		seen[s->id] = 1;
		way[depth++] = (struct at){s, 0};
		while (depth) {
			struct at *w = &way[depth - 1];
			if (w->next == w->s->cg_n) {
				out[(*n)++] = w->s;
				depth--;
			} else {
				uint32_t id = w->s->cg_callees[w->next++];
				if (id && id <= top && by_id[id] && !seen[id]) {
					seen[id] = 1;
					way[depth++] = (struct at){by_id[id], 0};
				}
			}
		}
	}
	free(by_id);
	free(seen);
	free(way);
	return out;
}

/* the functions that the text T calls and nothing declares, each one once, into MISSING */
static void find_unknown(const char *t, sbuf *missing)
{
	while (t && *t) {
		size_t n = 0;
		if (*t == '"' || *t == '\'') { /* the letters of a string are no call */
			const char q = *t++;
			while (*t && *t != q)
				t += *t == '\\' && t[1] ? 2 : 1;
			t += *t != 0;
			continue;
		}
		if (*t != PFX[0] && *t != '_' && !isalnum((unsigned char)*t)) {
			t++;
			continue;
		}
		do
			n++;
		while (t[n] == '_' || isalnum((unsigned char)t[n]));
		if (t[n] == '(' && !isdigit((unsigned char)*t)) {
			piece.p = (char *)t;
			if (run("CBC-KNOWS", n))
				sb_printf(missing, " %s%.*s", *t == PFX[0] ? "(prefix)_" : "", (int)(n - (*t == PFX[0])), t + (*t == PFX[0]));
		}
		t += n;
	}
}

/* every function that is missing is said before the first one is made: a kit's run is long, and one name at a time would
 * take as many of them */
static void refuse_unknown(const lowered *p)
{
	sbuf missing = {0, 0, 0};
	const spec *s;
	for (s = specs; s; s = s->next) {
		find_unknown(s->par, &missing);
		find_unknown(s->code, &missing);
	}
	find_unknown(p->wrappers.p, &missing);
	if (missing.n)
		ctil_error(ABSENT, "--emit-cbc: the lowering calls what no declaration of cbchost.c and no PRIM of cbcprim.lisp has:%s",
			   missing.p);
}

/* the program P, whose entries are made, as an image into OUT */
void cbc_program(FILE *out, lowered *p)
{
	sbuf b = {0, 0, 0};
	FILE *tmp = ctil_tmpfile();
	spec *s, **order;
	uint32_t i, count;
	size_t n;
	char buf[65536];
	if (!tmp)
		ctil_error(ABSENT, "cannot make a temporary file");
	image = out;
	nwords = 0;
	made(run("CBC-START", 0));
	declare_known(&b);
	if (os_externs_out.p)
		sb_add(&b, os_externs_out.p);
	/* the structs first: a host's function can take one */
	emit_declarations(tmp, p);
	if (fflush(tmp) != 0 || ferror(tmp))
		ctil_error(ABSENT, "cannot write a temporary file (full disk or quota; TMPDIR chooses its place)");
	rewind(tmp);
	while ((n = fread(buf, 1, sizeof buf - 1, tmp)) > 0) {
		buf[n] = 0;
		sb_add(&b, buf);
	}
	fclose(tmp);
	feed_free(&b);
	declare_hosts(&b);
	feed_free(&b);
	refuse_unknown(p);
	order = called_first(&count);
	for (i = 0; i < count; i++) {
		s = order[i];
		if (s->par)
			feed(s->par);
		sb_printf(&b, "%s\n{\n%s}\n", s->proto, s->code);
		s->code = s->par = NULL;
		feed_free(&b);
	}
	free(order);
	feed_free(&p->wrappers);
	free(p->protos.p); /* among the declarations */
	p->protos.p = NULL;
	made(run("CBC-END", 0));
	free(words);
	words = NULL;
	awords = nwords = 0;
	if (ctil_time_on)
		fprintf(stderr, "ctil: --emit-cbc: %u functions, %u words, %u bytes of data\n", (unsigned)run("CBC-SAYS", 2),
			(unsigned)run("CBC-SAYS", 4), (unsigned)run("CBC-SAYS", 5));
}
