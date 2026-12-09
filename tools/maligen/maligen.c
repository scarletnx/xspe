/* SPDX-License-Identifier: GPL-3.0-or-later */
/* maligen: the Arm Mali GPU description's tables (src/isa/mali/gen) from Mesa's panfrost XML.

     maligen --mesa DIR --version VERSION --sha512 HEX -o OUTDIR

   DIR is a Mesa source tree, the release tarball cpmfile.json pins (entry "mesa"; VERSION and its SHA-512 are
   named in the output's headers). Reads

     src/panfrost/genxml/common.xml, v4.xml to v14.xml (meson.build's packers): every enumeration, struct
       (a descriptor, a job's or a command stream instruction's words) and aggregate (structs at byte offsets)
       of each architecture
     src/panfrost/compiler/kraid/isa-v9-v14.xml (Arm's description of the Valhall and 5th-generation shader
       ISA, the one Mesa's kraid compiler is generated from): every enumeration and every instruction
       variant, flattened: its fields, its reserved bits, its syntax, the architectures it exists on
     src/panfrost/compiler/bifrost/bifrost/ISA.xml (Mesa's description of the Bifrost ISA, v6 and v7): every
       instruction, as bifrost_isa.py normalizes it for gen_disasm.py, one state per encoding

   and writes

     OUTDIR/genxml.lisp   DEFMALI-ENUM, DEFMALI-STRUCT, DEFMALI-AGGREGATE, each with the architectures where it
                          reads the same (:archs; 0 is common.xml)
     OUTDIR/valhall.lisp  DEFVA-ENUM and DEFVA-INS, an instruction with its fixed bits per architecture (:enc)
     OUTDIR/bifrost.lisp  DEFBI-INS: sources, modifiers, immediates, swaps, states with their conditions as data

   Data only: names, numbers, bit positions, type names, the expressions as data. Every element and attribute
   the formats have is known here; one it does not know stops it with the file, the line and the name. It
   checks that a field lies in its struct's words, that a field's type is a builtin, an enum or a struct of
   the same file, that an instruction's fields and reserved bits cover its 64 bits once each, and that an
   exact value names a value of its type's enumeration on each architecture of the instruction. The output
   depends only on the input: a rerun gives identical bytes. */
#define _POSIX_C_SOURCE 200809L   /* strdup, strtok_r under c99 */
#include <ctype.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "xmlr.h"

/* ---- errors, memory, files --------------------------------------------------------------------------- */

static void die(const char *fmt, ...)
{
	va_list ap;
	va_start(ap, fmt);
	fprintf(stderr, "maligen: ");
	vfprintf(stderr, fmt, ap);
	fprintf(stderr, "\n");
	va_end(ap);
	exit(1);
}

static void *xmalloc(size_t n)
{
	void *q = malloc(n ? n : 1);
	if (!q)
		die("out of memory");
	return q;
}

static void *xrealloc(void *q, size_t n)
{
	q = realloc(q, n ? n : 1);
	if (!q)
		die("out of memory");
	return q;
}


static char *cat3(const char *a, const char *b, const char *c)
{
	size_t na = strlen(a), nb = strlen(b), nc = strlen(c);
	char *q = xmalloc(na + nb + nc + 1);
	memcpy(q, a, na);
	memcpy(q + na, b, nb);
	memcpy(q + na + nb, c, nc + 1);
	return q;
}

static char *read_file(const char *path, size_t *n)
{
	FILE *f = fopen(path, "rb");
	char *buf;
	long len = 0;
	if (!f)
		die("cannot read %s", path);
	if (fseek(f, 0, SEEK_END) || (len = ftell(f)) < 0 || fseek(f, 0, SEEK_SET))
		die("cannot read %s", path);
	buf = xmalloc((size_t)len + 1);
	if (fread(buf, 1, (size_t)len, f) != (size_t)len)
		die("cannot read %s", path);
	buf[len] = 0;
	fclose(f);
	*n = (size_t)len;
	return buf;
}

typedef struct {
	char *p;
	size_t n, cap;
} Buf;

static void bput(Buf *b, const char *fmt, ...)
{
	va_list ap;
	int k;
	for (;;) {
		va_start(ap, fmt);
		k = vsnprintf(b->p ? b->p + b->n : NULL, b->p ? b->cap - b->n : 0, fmt, ap);
		va_end(ap);
		if (k < 0)
			die("cannot format output");
		if (b->p && b->n + (size_t)k < b->cap)
			break;
		b->cap = (b->cap + (size_t)k + 1) * 2;
		b->p = xrealloc(b->p, b->cap);
	}
	b->n += (size_t)k;
}

static void bstr(Buf *b, const char *s)
{
	bput(b, "\"");
	for (; *s; s++) {
		if (*s == '"' || *s == '\\')
			bput(b, "\\");
		bput(b, "%c", *s);
	}
	bput(b, "\"");
}

static const char *mesa_dir, *outdir, *version, *sha512;
static const char *cur_file;

static void known_attrs(const X *x, const char *const *allowed)
{
	size_t i, k;
	for (i = 0; i + 1 < x->nattr; i += 2) {
		for (k = 0; allowed[k]; k++)
			if (!strcmp(x->attr[i], allowed[k]))
				break;
		if (!allowed[k])
			die("%s line %d: <%s> has the attribute %s=\"%s\", which maligen does not read", cur_file, x->line,
			    x->tag, x->attr[i], x->attr[i + 1]);
	}
}

static void known_kids(const X *x, const char *const *tags)
{
	size_t i, k;
	const char *s;
	for (i = 0; i < x->nkid; i++) {
		const X *c = x->kid[i];
		if (!c->tag) {
			for (s = c->text; *s; s++)
				if (!isspace((unsigned char)*s))
					die("%s line %d: <%s> holds text, which maligen does not read", cur_file, c->line, x->tag);
			continue;
		}
		for (k = 0; tags[k]; k++)
			if (!strcmp(c->tag, tags[k]))
				break;
		if (!tags[k])
			die("%s line %d: <%s> holds a <%s>, which maligen does not read", cur_file, c->line, x->tag, c->tag);
	}
}

static const char *need(const X *x, const char *name)
{
	const char *v = attr(x, name);
	if (!v)
		die("%s line %d: <%s> has no %s", cur_file, x->line, x->tag, name);
	return v;
}

static long long number(const X *x, const char *name, const char *v)
{
	char *end;
	long long n;
	if (!v || !*v)
		die("%s line %d: <%s> %s is empty", cur_file, x->line, x->tag, name);
	n = strtoll(v, &end, 0);
	if (*end)
		die("%s line %d: <%s> %s=\"%s\" is not a number", cur_file, x->line, x->tag, name, v);
	return n;
}

static int is_number(const char *v)
{
	char *end;
	if (!v || !*v)
		return 0;
	strtoll(v, &end, 0);
	return *end == 0;
}

static const X *load(const char *rel)
{
	size_t n;
	char *text = read_file(cat3(mesa_dir, "/", rel), &n);
	return parse_xml(text, n, cat3("maligen: ", rel, ""));
}

static FILE *out;

static void open_out(const char *name, const char *line1)
{
	char *path = cat3(outdir, "/", name);
	out = fopen(path, "wb");
	if (!out)
		die("cannot write %s", path);
	fprintf(out, ";;;; %s - %s (generated by tools/maligen, do not edit).\n", name, line1);
	fprintf(out, ";;;; SPDX-License-Identifier: GPL-3.0-or-later\n;;;;\n");
}

static void close_out(void)
{
	if (fclose(out))
		die("cannot write the output");
}

/* ---- genxml ---------------------------------------------------------------------------------------------- */

/* the files meson.build's packers list, with the architecture each is (0: common.xml) */
static const struct {
	const char *file;
	int arch;
} archs[] = {{"common.xml", 0}, {"v4.xml", 4},	 {"v5.xml", 5},	  {"v6.xml", 6},   {"v7.xml", 7},  {"v9.xml", 9},
	     {"v10.xml", 10},	{"v11.xml", 11}, {"v12.xml", 12}, {"v13.xml", 13}, {"v14.xml", 14}};
#define NARCHS (sizeof archs / sizeof archs[0])

typedef struct {
	const char *tag, *name;
	char *text;
	int in[NARCHS];
	int first;
} Form;

static Form *forms;
static size_t nforms;
static const X *cur_doc;

static const X *find_item(const X *doc, const char *tag, const char *name)
{
	size_t i;
	for (i = 0; i < doc->nkid; i++)
		if (doc->kid[i]->tag && !strcmp(doc->kid[i]->tag, tag) && attr(doc->kid[i], "name") &&
		    !strcmp(attr(doc->kid[i], "name"), name))
			return doc->kid[i];
	return NULL;
}

/* gen_pack.py's own types; any other must be an enum or a struct of the file */
static void check_type(const X *f, const char *t)
{
	static const char *const builtin[] = {"address", "bool",    "float",	   "ulod",	   "slod",
					      "uint",	 "hex",	    "int",	   "uint/float",   "padded",
					      "Pixel Format", "Component Swizzle", NULL};
	size_t k;
	for (k = 0; builtin[k]; k++)
		if (!strcmp(t, builtin[k]))
			return;
	if (find_item(cur_doc, "enum", t) || find_item(cur_doc, "struct", t))
		return;
	die("%s line %d: the field %s has the type %s, no builtin, enum or struct of the file", cur_file, f->line,
	    need(f, "name"), t);
}

/* gen_pack.py's parse_modifier: shr(n), minus(n), align(n) (a power of two), log2 */
static void put_modifier(Buf *b, const X *f, const char *m)
{
	static const char *const mods[] = {"shr", "minus", "align", "log2", NULL};
	size_t k, n;
	for (k = 0; mods[k]; k++) {
		n = strlen(mods[k]);
		if (strncmp(m, mods[k], n))
			continue;
		if (!strcmp(mods[k], "log2")) {
			if (m[n])
				die("%s line %d: modifier \"%s\"", cur_file, f->line, m);
			bput(b, " :modifier (:log2)");
			return;
		}
		if (m[n] == '(' && m[strlen(m) - 1] == ')') {
			char *end;
			long long v = strtoll(m + n + 1, &end, 10);
			if (end != m + strlen(m) - 1)
				die("%s line %d: modifier \"%s\"", cur_file, f->line, m);
			if (!strcmp(mods[k], "align") && (v <= 0 || (v & (v - 1))))
				die("%s line %d: align(%lld) is no power of two", cur_file, f->line, v);
			bput(b, " :modifier (:%s %lld)", mods[k], v);
			return;
		}
	}
	die("%s line %d: an unknown modifier \"%s\"", cur_file, f->line, m);
}

static char *write_struct(const X *x)
{
	static const char *const struct_attrs[] = {"name", "size", "align", "no-direct-packing", NULL};
	/* a <value> of a struct is a constant gen_pack.py defines beside it (v9.xml's Shader Environment) */
	static const char *const struct_kids[] = {"field", "value", NULL};
	/* "defaut" is v9.xml's misspelt default (YUV Transform): gen_pack.py ignores it, and so is it kept apart */
	static const char *const field_attrs[] = {"name", "size", "start", "type", "default", "defaut", "modifier",
						  "prefix", "element", "count", NULL};
	static const char *const field_kids[] = {"value", NULL};
	static const char *const value_attrs[] = {"name", "value", NULL};
	static const char *const none[] = {NULL};
	Buf b = {0};
	size_t i, k;
	long long words = 0;
	known_attrs(x, struct_attrs);
	known_kids(x, struct_kids);
	bput(&b, "(defmali-struct ");
	bstr(&b, need(x, "name"));
	if (attr(x, "size")) {
		words = number(x, "size", attr(x, "size"));
		bput(&b, " :size %lld", words);
	}
	if (attr(x, "align"))
		bput(&b, " :align %lld", number(x, "align", attr(x, "align")));
	if (attr(x, "no-direct-packing")) {
		if (strcmp(attr(x, "no-direct-packing"), "true"))
			die("%s line %d: no-direct-packing=\"%s\"", cur_file, x->line, attr(x, "no-direct-packing"));
		bput(&b, " :no-direct-packing t");
	}
	bput(&b, " :archs \001");
	for (i = 0; i < x->nkid; i++) {
		const X *f = x->kid[i];
		const char *s;
		long long lo, w;
		if (!f->tag)
			continue;
		if (!strcmp(f->tag, "value")) {
			known_attrs(f, value_attrs);
			known_kids(f, none);
			bput(&b, "\n  (:constant ");
			bstr(&b, need(f, "name"));
			bput(&b, " %lld)", number(f, "value", need(f, "value")));
			continue;
		}
		known_attrs(f, field_attrs);
		known_kids(f, field_kids);
		s = need(f, "start");
		if (strchr(s, ':')) {
			char *end;
			long long word = strtoll(s, &end, 10), bit;
			if (*end != ':')
				die("%s line %d: start=\"%s\"", cur_file, f->line, s);
			bit = strtoll(end + 1, &end, 10);
			if (*end || bit < 0 || bit > 31)
				die("%s line %d: start=\"%s\"", cur_file, f->line, s);
			lo = 32 * word + bit;
		} else {
			lo = number(f, "start", s);
		}
		w = number(f, "size", need(f, "size"));
		if (lo < 0 || w <= 0)
			die("%s line %d: the field %s at bit %lld of %lld bits", cur_file, f->line, need(f, "name"), lo, w);
		if (words && lo + w > 32 * words)
			die("%s line %d: the field %s (bits %lld..%lld) lies past %s's %lld words", cur_file, f->line,
			    need(f, "name"), lo, lo + w - 1, need(x, "name"), words);
		check_type(f, need(f, "type"));
		if (!strcmp(need(f, "type"), "bool") && w != 1)
			die("%s line %d: the bool %s is %lld bits", cur_file, f->line, need(f, "name"), w);
		bput(&b, "\n  (");
		bstr(&b, need(f, "name"));
		bput(&b, " %lld %lld ", lo, lo + w - 1);
		bstr(&b, need(f, "type"));
		if (attr(f, "default")) {
			bput(&b, " :default ");
			bstr(&b, attr(f, "default"));
		}
		if (attr(f, "defaut")) {
			bput(&b, " :misspelt-default ");
			bstr(&b, attr(f, "defaut"));
		}
		if (attr(f, "modifier"))
			put_modifier(&b, f, attr(f, "modifier"));
		if (attr(f, "prefix")) {
			bput(&b, " :prefix ");
			bstr(&b, attr(f, "prefix"));
		}
		if (attr(f, "element"))
			bput(&b, " :element %lld", number(f, "element", attr(f, "element")));
		if (attr(f, "count")) {
			bput(&b, " :count ");
			bstr(&b, attr(f, "count"));
		}
		{
			int any = 0;
			for (k = 0; k < f->nkid; k++) {
				const X *v = f->kid[k];
				if (!v->tag)
					continue;
				known_attrs(v, value_attrs);
				known_kids(v, none);
				bput(&b, any ? " (" : " :values ((");
				bstr(&b, need(v, "name"));
				bput(&b, " %lld)", number(v, "value", need(v, "value")));
				any = 1;
			}
			if (any)
				bput(&b, ")");
		}
		bput(&b, ")");
	}
	bput(&b, ")\n");
	return b.p;
}

static char *write_enum(const X *x)
{
	static const char *const enum_attrs[] = {"name", NULL};
	static const char *const enum_kids[] = {"value", NULL};
	static const char *const value_attrs[] = {"name", "value", NULL};
	static const char *const none[] = {NULL};
	Buf b = {0};
	size_t k;
	known_attrs(x, enum_attrs);
	known_kids(x, enum_kids);
	bput(&b, "(defmali-enum ");
	bstr(&b, need(x, "name"));
	bput(&b, " :archs \001");
	for (k = 0; k < x->nkid; k++) {
		const X *v = x->kid[k];
		if (!v->tag)
			continue;
		known_attrs(v, value_attrs);
		known_kids(v, none);
		bput(&b, "\n  (");
		bstr(&b, need(v, "name"));
		bput(&b, " %lld)", number(v, "value", need(v, "value")));
	}
	bput(&b, ")\n");
	return b.p;
}

static char *write_aggregate(const X *x)
{
	static const char *const agg_attrs[] = {"name", "size", "align", NULL};
	static const char *const agg_kids[] = {"section", NULL};
	static const char *const sec_attrs[] = {"name", "offset", "type", NULL};
	static const char *const none[] = {NULL};
	Buf b = {0};
	size_t k;
	known_attrs(x, agg_attrs);
	known_kids(x, agg_kids);
	bput(&b, "(defmali-aggregate ");
	bstr(&b, need(x, "name"));
	if (attr(x, "size"))
		bput(&b, " :size %lld", number(x, "size", attr(x, "size")));
	if (attr(x, "align"))
		bput(&b, " :align %lld", number(x, "align", attr(x, "align")));
	bput(&b, " :archs \001");
	for (k = 0; k < x->nkid; k++) {
		const X *s = x->kid[k];
		long long off;
		if (!s->tag)
			continue;
		known_attrs(s, sec_attrs);
		known_kids(s, none);
		off = number(s, "offset", need(s, "offset"));
		if (off % 4)
			die("%s line %d: a section at byte %lld, not a word's", cur_file, s->line, off);
		if (!find_item(cur_doc, "struct", need(s, "type")))
			die("%s line %d: the section %s is of type %s, no struct of the file", cur_file, s->line,
			    need(s, "name"), need(s, "type"));
		bput(&b, "\n  (");
		bstr(&b, need(s, "name"));
		bput(&b, " %lld ", off);
		bstr(&b, need(s, "type"));
		bput(&b, ")");
	}
	bput(&b, ")\n");
	return b.p;
}

static int form_cmp(const void *a, const void *b)
{
	const Form *x = a, *y = b;
	int c = strcmp(x->name, y->name);
	return c ? c : x->first - y->first;
}

static void read_genxml(void)
{
	static const char *const root_kids[] = {"enum", "struct", "aggregate", NULL};
	static const char *const root_attrs[] = {"arch", NULL};
	size_t a, i, f;
	for (a = 0; a < NARCHS; a++) {
		char *rel = cat3("src/panfrost/genxml/", archs[a].file, "");
		const X *doc = load(rel);
		cur_file = rel;
		cur_doc = doc;
		if (!is(doc, "panxml"))
			die("%s: the document element is <%s>, not <panxml>", rel, doc->tag);
		known_attrs(doc, root_attrs);
		known_kids(doc, root_kids);
		if (archs[a].arch ? !attr(doc, "arch") || number(doc, "arch", attr(doc, "arch")) != archs[a].arch
				  : attr(doc, "arch") != NULL)
			die("%s: arch=\"%s\", not the %d maligen gives it", rel, attr(doc, "arch") ? attr(doc, "arch") : "",
			    archs[a].arch);
		for (i = 0; i < doc->nkid; i++) {
			const X *c = doc->kid[i];
			char *text;
			if (!c->tag)
				continue;
			if (find_item(doc, c->tag, need(c, "name")) != c)
				die("%s line %d: a second <%s> %s", rel, c->line, c->tag, need(c, "name"));
			text = !strcmp(c->tag, "enum")	   ? write_enum(c)
			       : !strcmp(c->tag, "struct") ? write_struct(c)
							   : write_aggregate(c);
			for (f = 0; f < nforms; f++)
				if (!strcmp(forms[f].tag, c->tag) && !strcmp(forms[f].name, need(c, "name")) &&
				    !strcmp(forms[f].text, text))
					break;
			if (f == nforms) {
				forms = xrealloc(forms, (nforms + 1) * sizeof *forms);
				memset(&forms[nforms], 0, sizeof forms[nforms]);
				forms[nforms].tag = c->tag;
				forms[nforms].name = need(c, "name");
				forms[nforms].text = text;
				forms[nforms].first = (int)a;
				nforms++;
			} else {
				free(text);
			}
			forms[f].in[a] = 1;
		}
	}
	qsort(forms, nforms, sizeof *forms, form_cmp);
}

static void write_forms(const char *tag)
{
	size_t f, a, n = 0;
	for (f = 0; f < nforms; f++) {
		const char *p;
		if (strcmp(forms[f].tag, tag))
			continue;
		fprintf(out, "\n");
		for (p = forms[f].text; *p; p++) {
			if (*p == '\001') {
				int any = 0;
				fprintf(out, "(");
				for (a = 0; a < NARCHS; a++)
					if (forms[f].in[a]) {
						fprintf(out, "%s%d", any ? " " : "", archs[a].arch);
						any = 1;
					}
				fprintf(out, ")");
			} else {
				fputc(*p, out);
			}
		}
		n++;
	}
	fprintf(out, "\n;;; %zu forms of <%s>", n, tag);
	for (a = 0; a < NARCHS; a++) {
		size_t c = 0;
		for (f = 0; f < nforms; f++)
			c += !strcmp(forms[f].tag, tag) && forms[f].in[a];
		fprintf(out, "%s %s: %zu", a ? "," : ";", archs[a].file, c);
	}
	fprintf(out, "\n");
}

static void write_genxml(void)
{
	size_t a;
	open_out("genxml.lisp", "the Mali GPUs' descriptors, jobs and command stream instructions, from Mesa's genxml");
	fprintf(out, ";;;; From Mesa %s's panfrost genxml ([MESAPAN], MIT): every <enum>, <struct> and <aggregate> of\n;;;;",
		version);
	for (a = 0; a < NARCHS; a++)
		fprintf(out, " %s%s", archs[a].file, a + 1 < NARCHS ? "," : "");
	fprintf(out, "\n;;;; under src/panfrost/genxml/. The release tarball's SHA-512 is\n;;;; %s.\n", sha512);
	fprintf(out, ";;;; :archs are the architectures (the files' arch; 0 is common.xml) where the form reads as written.\n");
	fprintf(out, ";;;; A field is (name low high type . plist), its bits from the struct's bit 0 (word * 32 + bit).\n\n");
	fprintf(out, "(in-package :isa.mali)\n");
	write_forms("enum");
	write_forms("struct");
	write_forms("aggregate");
	close_out();
}

/* ---- the Valhall ISA (kraid's isa-v9-v14.xml) -------------------------------------------------------------- */

#define ISA_REL "src/panfrost/compiler/kraid/isa-v9-v14.xml"
#define VA_LO 9
#define VA_HI 14

static const X *isa;
static long long isa_since(const X *x) { return number(x, "since", need(x, "since")); }
static long long isa_until(const X *x) { return number(x, "until", need(x, "until")); }

/* the value of enum TYPE's NAME on ARCH; -1 when TYPE has no form on ARCH, -2 when the form has no NAME */
static long long enum_value(const char *type, const char *name, int arch)
{
	size_t i, k;
	for (i = 0; i < isa->nkid; i++) {
		const X *e = isa->kid[i];
		if (!e->tag || strcmp(e->tag, "enum") || strcmp(need(e, "name"), type))
			continue;
		if (arch < isa_since(e) || arch > isa_until(e))
			continue;
		for (k = 0; k < e->nkid; k++)
			if (e->kid[k]->tag && !strcmp(need(e->kid[k], "name"), name))
				return number(e->kid[k], "value", need(e->kid[k], "value"));
		return -2;
	}
	return -1;
}

static void write_expr(Buf *b, const X *x)
{
	static const char *const ex_attrs[] = {"operator", "identifier", "literal", "enum", "type", NULL};
	static const char *const ex_kids[] = {"expression", NULL};
	size_t k;
	known_attrs(x, ex_attrs);
	known_kids(x, ex_kids);
	if (attr(x, "operator")) {
		bput(b, "(:%s", need(x, "operator"));
		for (k = 0; k < x->nkid; k++)
			if (x->kid[k]->tag) {
				bput(b, " ");
				write_expr(b, x->kid[k]);
			}
		bput(b, ")");
	} else if (attr(x, "identifier")) {
		bput(b, "(:id ");
		bstr(b, attr(x, "identifier"));
		bput(b, ")");
	} else if (attr(x, "literal")) {
		bput(b, "(:lit ");
		if (attr(x, "enum")) {
			bstr(b, attr(x, "literal"));
			bput(b, " ");
			bstr(b, attr(x, "enum"));
		} else {
			bput(b, "%lld ", number(x, "literal", attr(x, "literal")));
			bstr(b, need(x, "type"));
		}
		bput(b, ")");
	} else {
		die("%s line %d: an <expression> with no operator, identifier or literal", cur_file, x->line);
	}
}

/* the expression child of X (a field or a virtual), or nothing */
static void put_expr(Buf *b, const X *x)
{
	size_t k;
	int n = 0;
	for (k = 0; k < x->nkid; k++)
		if (x->kid[k]->tag) {
			if (n++)
				die("%s line %d: <%s> %s holds two expressions", cur_file, x->line, x->tag, need(x, "name"));
			bput(b, " :expr ");
			write_expr(b, x->kid[k]);
		}
}

static void put_names(Buf *b, const char *key, const char *list)
{
	const char *p = list;
	bput(b, " %s (", key);
	while (*p) {
		const char *e = p;
		Buf w = {0};
		while (*e && *e != ' ')
			e++;
		bput(&w, "%.*s", (int)(e - p), p);
		bstr(b, w.p);
		free(w.p);
		p = e;
		while (*p == ' ')
			p++;
		if (*p)
			bput(b, " ");
	}
	bput(b, ")");
}

static void write_syntax(Buf *b, const X *s)
{
	static const char *const syn_kids[] = {"name", "dest", "src", "staging", "uint", "int", "float",
					       "pc_rel_label_signed", "pc_rel_label_unsigned", NULL};
	static const char *const op_attrs[] = {"name", "direction", NULL};
	static const char *const op_kids[] = {"modifier", NULL};
	static const char *const mod_attrs[] = {"name", NULL};
	static const char *const none[] = {NULL};
	size_t i, k;
	int n = 0;
	known_kids(s, syn_kids);
	bput(b, "\n  :syntax (");
	for (i = 0; i < s->nkid; i++) {
		const X *o = s->kid[i];
		if (!o->tag)
			continue;
		known_attrs(o, op_attrs);
		known_kids(o, op_kids);
		bput(b, "%s(:%s ", n++ ? " " : "", o->tag);
		if (attr(o, "name"))
			bstr(b, attr(o, "name"));
		else
			bput(b, "nil");
		if (attr(o, "direction"))
			bput(b, " :%s", attr(o, "direction"));
		for (k = 0; k < o->nkid; k++)
			if (o->kid[k]->tag) {
				known_attrs(o->kid[k], mod_attrs);
				known_kids(o->kid[k], none);
				bput(b, " ");
				bstr(b, need(o->kid[k], "name"));
			}
		bput(b, ")");
	}
	bput(b, ")");
}

static size_t nins, nalias, nsplit;
static size_t pairs[VA_HI + 1];
static Buf pair_text;

typedef struct {
	const char *name, *variant;
	int alias;
	int line;
	unsigned long long fixed[VA_HI + 1], match[VA_HI + 1];
	int on[VA_HI + 1];
} Ins;
static Ins *inss;

static void write_ins(Buf *b, const X *x, Ins *in)
{
	static const char *const ins_attrs[] = {"name", "variant", "alias", "alias_variant", "exec_unit", "exec_time",
						"since", "until", NULL};
	static const char *const ins_kids[] = {"syntax", "field", "reserved", "virtual", NULL};
	static const char *const field_attrs[] = {"name", "pos", "width", "type", "exact", "default", "restrict",
						  "modifier", "min", "max", NULL};
	static const char *const res_attrs[] = {"pos", "width", "type", NULL};
	static const char *const virt_attrs[] = {"name", "type", "exact", "default", "restrict", NULL};
	static const char *const ex_kids[] = {"expression", NULL};
	static const char *const none[] = {NULL};
	long long since = isa_since(x), until = isa_until(x);
	unsigned long long cover = 0;
	size_t i;
	int a, any;
	known_attrs(x, ins_attrs);
	known_kids(x, ins_kids);
	if (since < VA_LO || until > VA_HI || since > until)
		die("%s line %d: %s since %lld until %lld", cur_file, x->line, need(x, "name"), since, until);
	memset(in, 0, sizeof *in);
	in->name = need(x, "name");
	in->variant = attr(x, "variant");
	in->alias = attr(x, "alias") != NULL;
	in->line = x->line;
	bput(b, "\n(defva-ins ");
	bstr(b, in->name);
	bput(b, " ");
	if (in->variant)
		bstr(b, in->variant);
	else
		bput(b, "nil");
	bput(b, " :unit ");
	bstr(b, need(x, "exec_unit"));
	bput(b, " :since %lld :until %lld", since, until);
	if (attr(x, "alias")) {
		bput(b, " :alias (");
		bstr(b, attr(x, "alias"));
		bput(b, " ");
		if (attr(x, "alias_variant"))
			bstr(b, attr(x, "alias_variant"));
		else
			bput(b, "nil");
		bput(b, ")");
	}
	if (attr(x, "exec_time")) {
		bput(b, " :exec-time ");
		bstr(b, attr(x, "exec_time"));
	}
	/* the fixed bits on each architecture: the exact fields (through their enum on that architecture) and the
	   reserved zero bits */
	for (a = (int)since; a <= (int)until; a++) {
		in->on[a] = 1;
		for (i = 0; i < x->nkid; i++) {
			const X *f = x->kid[i];
			long long pos, w, v;
			unsigned long long m;
			if (!f->tag || (strcmp(f->tag, "field") && strcmp(f->tag, "reserved")))
				continue;
			pos = number(f, "pos", need(f, "pos"));
			w = number(f, "width", need(f, "width"));
			if (pos < 0 || w <= 0 || pos + w > 64)
				die("%s line %d: bits %lld..%lld of a 64-bit word", cur_file, f->line, pos, pos + w - 1);
			m = (w == 64 ? ~0ull : ((1ull << w) - 1)) << pos;
			if (!strcmp(f->tag, "reserved")) {
				if (!strcmp(need(f, "type"), "zero")) {
					in->fixed[a] |= m;
				} else if (strcmp(need(f, "type"), "ignore")) {
					die("%s line %d: a reserved field of type %s", cur_file, f->line, need(f, "type"));
				}
				continue;
			}
			if (!attr(f, "exact"))
				continue;
			if (is_number(attr(f, "exact"))) {
				v = number(f, "exact", attr(f, "exact"));
			} else {
				if (!attr(f, "type"))
					die("%s line %d: %s exact=\"%s\" names a value of no type", cur_file, f->line,
					    need(f, "name"), attr(f, "exact"));
				v = enum_value(need(f, "type"), attr(f, "exact"), a);
				if (v < 0)
					die("%s line %d: %s.%s exact=\"%s\": the enum %s has %s on v%d", cur_file, f->line,
					    in->name, need(f, "name"), attr(f, "exact"), need(f, "type"),
					    v == -1 ? "no form" : "no such value", a);
			}
			if (v < 0 || (w < 64 && (unsigned long long)v >> w))
				die("%s line %d: %s exact %lld does not fit %lld bits", cur_file, f->line, need(f, "name"), v, w);
			in->fixed[a] |= m;
			in->match[a] |= (unsigned long long)v << pos;
		}
	}
	/* one entry for each run of architectures with the same fixed bits */
	bput(b, "\n  :enc (");
	any = 0;
	for (a = (int)since; a <= (int)until;) {
		int e = a;
		while (e + 1 <= (int)until && in->fixed[e + 1] == in->fixed[a] && in->match[e + 1] == in->match[a])
			e++;
		bput(b, "%s(%d %d #x%llX #x%llX)", any ? " " : "", a, e, in->fixed[a], in->match[a]);
		if (any)
			nsplit++;
		any = 1;
		a = e + 1;
	}
	bput(b, ")");
	for (i = 0; i < x->nkid; i++)
		if (x->kid[i]->tag && !strcmp(x->kid[i]->tag, "syntax"))
			write_syntax(b, x->kid[i]);
	bput(b, "\n  :fields (");
	any = 0;
	for (i = 0; i < x->nkid; i++) {
		const X *f = x->kid[i];
		long long pos, w;
		unsigned long long m;
		if (!f->tag || strcmp(f->tag, "field"))
			continue;
		known_attrs(f, field_attrs);
		known_kids(f, ex_kids);
		pos = number(f, "pos", need(f, "pos"));
		w = number(f, "width", need(f, "width"));
		m = (w == 64 ? ~0ull : ((1ull << w) - 1)) << pos;
		if (cover & m)
			die("%s line %d: %s.%s overlaps another field", cur_file, f->line, in->name, need(f, "name"));
		cover |= m;
		bput(b, "%s(", any ? "\n           " : "");
		bstr(b, need(f, "name"));
		bput(b, " %lld %lld ", pos, w);
		if (attr(f, "type"))
			bstr(b, attr(f, "type"));
		else
			bput(b, "nil");
		if (attr(f, "exact")) {
			bput(b, " :exact ");
			if (is_number(attr(f, "exact")))
				bput(b, "%lld", number(f, "exact", attr(f, "exact")));
			else
				bstr(b, attr(f, "exact"));
		}
		if (attr(f, "default")) {
			bput(b, " :default ");
			bstr(b, attr(f, "default"));
		}
		if (attr(f, "restrict"))
			put_names(b, ":restrict", attr(f, "restrict"));
		if (attr(f, "modifier")) {
			bput(b, " :modifier ");
			bstr(b, attr(f, "modifier"));
		}
		if (attr(f, "min"))
			bput(b, " :min %lld", number(f, "min", attr(f, "min")));
		if (attr(f, "max"))
			bput(b, " :max %lld", number(f, "max", attr(f, "max")));
		put_expr(b, f);
		bput(b, ")");
		any = 1;
	}
	bput(b, ")");
	bput(b, "\n  :reserved (");
	any = 0;
	for (i = 0; i < x->nkid; i++) {
		const X *f = x->kid[i];
		long long pos, w;
		unsigned long long m;
		if (!f->tag || strcmp(f->tag, "reserved"))
			continue;
		known_attrs(f, res_attrs);
		known_kids(f, none);
		pos = number(f, "pos", need(f, "pos"));
		w = number(f, "width", need(f, "width"));
		m = (w == 64 ? ~0ull : ((1ull << w) - 1)) << pos;
		if (cover & m)
			die("%s line %d: %s's reserved bits %lld..%lld overlap a field", cur_file, f->line, in->name, pos,
			    pos + w - 1);
		cover |= m;
		bput(b, "%s(%lld %lld :%s)", any ? " " : "", pos, w, need(f, "type"));
		any = 1;
	}
	bput(b, ")");
	if (cover != ~0ull)
		die("%s line %d: %s's fields and reserved bits leave bits %llX uncovered", cur_file, x->line, in->name,
		    ~cover);
	any = 0;
	for (i = 0; i < x->nkid; i++) {
		const X *v = x->kid[i];
		if (!v->tag || strcmp(v->tag, "virtual"))
			continue;
		known_attrs(v, virt_attrs);
		known_kids(v, ex_kids);
		bput(b, any ? "\n            (" : "\n  :virtual ((");
		bstr(b, need(v, "name"));
		bput(b, " ");
		bstr(b, need(v, "type"));
		if (attr(v, "exact")) {
			bput(b, " :exact ");
			bstr(b, attr(v, "exact"));
		}
		if (attr(v, "default")) {
			bput(b, " :default ");
			bstr(b, attr(v, "default"));
		}
		if (attr(v, "restrict"))
			put_names(b, ":restrict", attr(v, "restrict"));
		put_expr(b, v);
		bput(b, ")");
		any = 1;
	}
	if (any)
		bput(b, ")");
	bput(b, ")\n");
}

static void write_va_enum(Buf *b, const X *e)
{
	static const char *const enum_attrs[] = {"name", "since", "until", NULL};
	static const char *const enum_kids[] = {"value", NULL};
	static const char *const value_attrs[] = {"name", "canonical", "value", "bit_pattern", NULL};
	static const char *const none[] = {NULL};
	size_t k;
	known_attrs(e, enum_attrs);
	known_kids(e, enum_kids);
	bput(b, "\n(defva-enum ");
	bstr(b, need(e, "name"));
	bput(b, " :since %lld :until %lld", isa_since(e), isa_until(e));
	for (k = 0; k < e->nkid; k++) {
		const X *v = e->kid[k];
		const char *c;
		if (!v->tag)
			continue;
		known_attrs(v, value_attrs);
		known_kids(v, none);
		bput(b, "\n  (");
		bstr(b, need(v, "name"));
		bput(b, " %lld", number(v, "value", need(v, "value")));
		c = need(v, "canonical");
		if (!strcmp(c, "0"))
			bput(b, " :alias t");
		else if (strcmp(c, "1"))
			die("%s line %d: canonical=\"%s\"", cur_file, v->line, c);
		if (attr(v, "bit_pattern"))
			bput(b, " :bits #x%llX", (unsigned long long)number(v, "bit_pattern", attr(v, "bit_pattern")));
		bput(b, ")");
	}
	bput(b, ")\n");
}

static void read_isa(void)
{
	static const char *const root_attrs[] = {"major", "minor", "patch", NULL};
	static const char *const root_kids[] = {"instruction", "enum", NULL};
	Buf enums = {0}, insb = {0};
	size_t i, j, n = 0;
	int a;
	cur_file = ISA_REL;
	isa = load(ISA_REL);
	if (!is(isa, "mali-isa"))
		die("%s: the document element is <%s>, not <mali-isa>", ISA_REL, isa->tag);
	known_attrs(isa, root_attrs);
	known_kids(isa, root_kids);
	for (i = 0; i < isa->nkid; i++)
		if (isa->kid[i]->tag && !strcmp(isa->kid[i]->tag, "enum"))
			write_va_enum(&enums, isa->kid[i]);
	for (i = 0; i < isa->nkid; i++)
		if (isa->kid[i]->tag && !strcmp(isa->kid[i]->tag, "instruction"))
			n++;
	inss = xmalloc(n * sizeof *inss);
	for (i = 0; i < isa->nkid; i++)
		if (isa->kid[i]->tag && !strcmp(isa->kid[i]->tag, "instruction")) {
			write_ins(&insb, isa->kid[i], &inss[nins]);
			nalias += inss[nins].alias;
			nins++;
		}
	/* the pairs of instructions (aliases aside) that one word can be on an architecture: both fixed patterns
	   agree on the bits both fix */
	for (a = VA_LO; a <= VA_HI; a++)
		for (i = 0; i < nins; i++)
			for (j = i + 1; j < nins; j++) {
				Ins *p = &inss[i], *q = &inss[j];
				unsigned long long both;
				if (p->alias || q->alias || !p->on[a] || !q->on[a])
					continue;
				both = p->fixed[a] & q->fixed[a];
				if ((p->match[a] & both) != (q->match[a] & both))
					continue;
				if (pairs[a]++ < 400 && a == 11)
					bput(&pair_text, "\n;;;   %s%s%s and %s%s%s", p->name, p->variant ? "." : "",
					     p->variant ? p->variant : "", q->name, q->variant ? "." : "", q->variant ? q->variant : "");
			}
	open_out("valhall.lisp", "the Valhall and 5th-generation Mali shader ISA, from Arm's XML in Mesa");
	fprintf(out, ";;;; From Mesa %s's %s ([MESAPAN]; Copyright Arm Ltd., MIT): every\n", version, ISA_REL);
	fprintf(out, ";;;; enumeration and every instruction variant (mali-isa %s.%s.%s). The release tarball's SHA-512 is\n",
		need(isa, "major"), need(isa, "minor"), need(isa, "patch"));
	fprintf(out, ";;;; %s.\n", sha512);
	fprintf(out, ";;;; An instruction is one 64-bit word; a field is (name pos width type . plist), its bits pos to\n");
	fprintf(out, ";;;; pos + width - 1. :enc is ((first-arch last-arch fixed match) ...): the bits its exact fields\n");
	fprintf(out, ";;;; (through their enum on those architectures) and its zero reserved bits fix, and their values.\n");
	fprintf(out, ";;;; %zu instructions (%zu of them aliases of another), %zu with fixed bits that change between\n", nins,
		nalias, nsplit);
	fprintf(out, ";;;; architectures. The pairs of instructions, aliases aside, whose fixed bits one word can satisfy:");
	for (a = VA_LO; a <= VA_HI; a++)
		fprintf(out, "%s v%d %zu", a == VA_LO ? "" : ",", a, pairs[a]);
	fprintf(out, ".\n;;;; On v11 (the restrict lists or the expressions tell them apart):%s\n\n", pair_text.p ? pair_text.p : " none");
	fprintf(out, "(in-package :isa.mali)\n");
	fputs(enums.p, out);
	fputs(insb.p, out);
	close_out();
}

/* ---- Bifrost ------------------------------------------------------------------------------------------- */

/* Mesa's own description of the Bifrost ISA (Collabora, MIT), read as bifrost_isa.py's parse_instructions reads
   it for gen_disasm.py (include_unused = True, include_pseudo = False): a pseudo instruction, source, modifier or
   immediate is left out; a modifier's options are padded with "reserved" to 1 << size and get the default
   parse_modifiers gives; an instruction with <encoding>s is one state per encoding (expand_states), each with its
   mask, exact bits, condition, deriveds and the modifier positions its <copy>s move. */
#define BI_REL "src/panfrost/compiler/bifrost/bifrost/ISA.xml"

static int flag(const X *x, const char *name)
{
	const char *v = attr(x, name);
	if (!v)
		return 0;
	if (strcmp(v, "true"))
		die("%s line %d: <%s> %s=\"%s\" (only \"true\" is read)", cur_file, x->line, x->tag, name, v);
	return 1;
}

static int is_cond(const X *x)
{
	return x->tag && (!strcmp(x->tag, "or") || !strcmp(x->tag, "and") || !strcmp(x->tag, "eq") ||
			  !strcmp(x->tag, "neq"));
}

/* parse_cond: nil for <reserved/>, (:alias C) for alias="true", (:eq "left" "right"), (:or C ...) */
static void write_cond(Buf *b, const X *x, int aliased)
{
	static const char *const leaf_attrs[] = {"left", "right", "alias", NULL};
	static const char *const node_attrs[] = {"alias", NULL};
	static const char *const node_kids[] = {"or", "and", "eq", "neq", NULL};
	static const char *const none[] = {NULL};
	size_t i;
	if (!strcmp(x->tag, "reserved")) {
		known_attrs(x, none);
		known_kids(x, none);
		bput(b, "nil");
		return;
	}
	if (!is_cond(x))
		die("%s line %d: <%s> where a condition belongs", cur_file, x->line, x->tag);
	if (flag(x, "alias") && !aliased) {
		bput(b, "(:alias ");
		write_cond(b, x, 1);
		bput(b, ")");
		return;
	}
	if (attr(x, "left")) {
		known_attrs(x, leaf_attrs);
		known_kids(x, none);
		bput(b, "(:%s ", x->tag);
		bstr(b, attr(x, "left"));
		bput(b, " ");
		bstr(b, need(x, "right"));
		bput(b, ")");
		return;
	}
	known_attrs(x, node_attrs);
	known_kids(x, node_kids);
	bput(b, "(:%s", x->tag);
	for (i = 0; i < x->nkid; i++)
		if (x->kid[i]->tag) {
			bput(b, " ");
			write_cond(b, x->kid[i], 0);
		}
	bput(b, ")");
}

/* parse_derived: (start size (C ...)), the conditions padded with nil (reserved) to 1 << size */
static void write_derived(Buf *b, const X *d, unsigned long long word, int first)
{
	static const char *const d_attrs[] = {"start", "size", NULL};
	static const char *const d_kids[] = {"or", "and", "eq", "neq", "reserved", NULL};
	long long start, size, n = 0, k;
	size_t i;
	known_attrs(d, d_attrs);
	known_kids(d, d_kids);
	start = number(d, "start", need(d, "start"));
	size = number(d, "size", need(d, "size"));
	if (start < 0 || size < 1 || size > 8 || ((1ull << (start + size)) - 1) > word)
		die("%s line %d: a derived of %lld bits at %lld leaves the word", cur_file, d->line, size, start);
	bput(b, "%s(%lld %lld (", first ? "" : " ", start, size);
	for (i = 0; i < d->nkid; i++)
		if (d->kid[i]->tag) {
			if (n++ >= (1ll << size))
				die("%s line %d: more than %lld derived values", cur_file, d->line, 1ll << size);
			if (n > 1)
				bput(b, " ");
			write_cond(b, d->kid[i], 0);
		}
	for (k = n; k < (1ll << size); k++)
		bput(b, "%snil", k ? " " : "");
	bput(b, "))");
}

typedef struct {
	char *name; /* tagged: '*' FMA, '+' ADD */
	int fma;
	size_t nstates;
} BiIns;

static size_t bi_nins, bi_nstates, bi_unit_states[2];

static void write_bi_ins(Buf *b, const X *x, BiIns *in)
{
	static const char *const ins_attrs[] = {"name", "unit", "mask", "exact", "staging", "dests", "message", "last",
						"table", "unused", "pseudo", "variable_dests", "variable_srcs", NULL};
	static const char *const ins_kids[] = {"src", "mod", "immediate", "encoding", "derived", "swap", NULL};
	static const char *const src_attrs[] = {"start", "mask", "pseudo", NULL};
	static const char *const mod_attrs[] = {"name", "start", "size", "default", "opt", "pseudo", NULL};
	static const char *const mod_kids[] = {"opt", "reserved", NULL};
	static const char *const opt_attrs[] = {"pseudo", NULL}; /* parse_modifiers reads the text only */
	static const char *const imm_attrs[] = {"name", "start", "size", "pseudo", NULL};
	static const char *const enc_attrs[] = {"mask", "exact", NULL};
	static const char *const enc_kids[] = {"or", "and", "eq", "neq", "derived", "copy", NULL};
	static const char *const copy_attrs[] = {"name", "start", NULL};
	static const char *const swap_attrs[] = {"left", "right", NULL};
	static const char *const swap_kids[] = {"or", "and", "eq", "neq", "rewrite", NULL};
	static const char *const rw_attrs[] = {"name", NULL};
	static const char *const rw_kids[] = {"map", NULL};
	static const char *const map_attrs[] = {"from", "to", NULL};
	static const char *const none[] = {NULL};
	const char *unit = need(x, "unit"), *st = attr(x, "staging"), *msg = attr(x, "message"), *dests;
	unsigned long long word;
	char *mods[64];
	size_t nmods = 0, i, j, k, nsrc = 0, nenc = 0;
	known_attrs(x, ins_attrs);
	known_kids(x, ins_kids);
	if (strcmp(unit, "fma") && strcmp(unit, "add"))
		die("%s line %d: unit=\"%s\"", cur_file, x->line, unit);
	in->fma = !strcmp(unit, "fma");
	in->name = cat3(in->fma ? "*" : "+", need(x, "name"), "");
	word = in->fma ? 0x7fffff : 0xfffff;
	bput(b, "\n(defbi-ins ");
	bstr(b, in->name);
	bput(b, " :unit %s", in->fma ? ":fma" : ":add");
	if (flag(x, "unused"))
		bput(b, " :unused t");
	if (flag(x, "last"))
		bput(b, " :last t");
	if (flag(x, "table"))
		bput(b, " :table t");
	if (flag(x, "variable_dests"))
		bput(b, " :variable-dests t");
	if (flag(x, "variable_srcs"))
		bput(b, " :variable-srcs t");
	dests = attr(x, "dests");
	if (dests && number(x, "dests", dests) != 1)
		bput(b, " :dests %lld", number(x, "dests", dests));
	if (st) {
		const char *eq = strchr(st, '=');
		if (!eq)
			die("%s line %d: staging=\"%s\" has no '='", cur_file, x->line, st);
		bput(b, " :staging \"%.*s\" :staging-count \"%s\"", (int)(eq - st), st, eq + 1);
	}
	if (msg && strcmp(msg, "none"))
		bput(b, " :message \"%s\"", msg);
	/* sources: (start mask), start 3 * the source's number when it has none */
	bput(b, "\n  :srcs (");
	for (i = 0; i < x->nkid; i++) {
		const X *s = x->kid[i];
		if (!s->tag || strcmp(s->tag, "src"))
			continue;
		known_attrs(s, src_attrs);
		known_kids(s, none);
		if (flag(s, "pseudo"))
			continue;
		bput(b, "%s(%lld #x%llX)", nsrc ? " " : "",
		     attr(s, "start") ? number(s, "start", attr(s, "start")) : (long long)nsrc * 3,
		     attr(s, "mask") ? (unsigned long long)number(s, "mask", attr(s, "mask")) : 0xffull);
		nsrc++;
	}
	bput(b, ")");
	/* modifiers: (name start size default (option ...)) */
	bput(b, "\n  :mods (");
	for (i = 0; i < x->nkid; i++) {
		const X *m = x->kid[i];
		long long size, n = 0, start = -1, nopt;
		const char *def;
		int has_none = 0;
		if (!m->tag || strcmp(m->tag, "mod"))
			continue;
		known_attrs(m, mod_attrs);
		known_kids(m, mod_kids);
		if (flag(m, "pseudo"))
			continue;
		size = number(m, "size", need(m, "size"));
		if (size < 1 || size > 8)
			die("%s line %d: a modifier of %lld bits", cur_file, m->line, size);
		if (attr(m, "start")) {
			start = number(m, "start", attr(m, "start"));
			if (((1ull << (start + size)) - 1) > word)
				die("%s line %d: modifier %s leaves the word", cur_file, m->line, need(m, "name"));
		}
		if (nmods == 64)
			die("%s line %d: too many modifiers", cur_file, m->line);
		mods[nmods++] = (char *)need(m, "name");
		for (j = 0; j < m->nkid; j++)
			if (m->kid[j]->tag && !strcmp(m->kid[j]->tag, "opt") && m->kid[j]->nkid == 1 &&
			    !m->kid[j]->kid[0]->tag && !strcmp(m->kid[j]->kid[0]->text, "none"))
				has_none = 1;
		for (j = 0; j < m->nkid; j++)
			if (m->kid[j]->tag)
				n++;
		nopt = n;
		if (!nopt && attr(m, "opt"))
			has_none = 1;
		def = attr(m, "default");
		bput(b, "%s(", nmods > 1 ? "\n         " : "");
		bstr(b, need(m, "name"));
		if (start >= 0)
			bput(b, " %lld", start);
		else
			bput(b, " nil");
		bput(b, " %lld ", size);
		if (def)
			bstr(b, def);
		else if (has_none)
			bput(b, "\"none\"");
		else
			bput(b, "nil");
		bput(b, " (");
		n = 0;
		if (!nopt && attr(m, "opt")) {
			bput(b, "\"none\" ");
			bstr(b, attr(m, "opt"));
			n = 2;
		}
		for (j = 0; j < m->nkid; j++) {
			const X *o = m->kid[j];
			if (!o->tag)
				continue;
			if (n >= (1ll << size))
				die("%s line %d: more than %lld options", cur_file, o->line, 1ll << size);
			if (!strcmp(o->tag, "reserved")) {
				known_attrs(o, none);
				known_kids(o, none);
				bput(b, "%s\"reserved\"", n ? " " : "");
			} else {
				known_attrs(o, opt_attrs);
				if (o->nkid != 1 || o->kid[0]->tag)
					die("%s line %d: an <opt> without its text", cur_file, o->line);
				bput(b, "%s", n ? " " : "");
				bstr(b, o->kid[0]->text);
			}
			n++;
		}
		for (; n < (1ll << size); n++)
			bput(b, "%s\"reserved\"", n ? " " : "");
		bput(b, "))");
	}
	bput(b, ")");
	/* immediates: (name start size), start nil when a derived or the packer places it */
	for (i = j = 0; i < x->nkid; i++) {
		const X *m = x->kid[i];
		if (!m->tag || strcmp(m->tag, "immediate"))
			continue;
		known_attrs(m, imm_attrs);
		known_kids(m, none);
		if (flag(m, "pseudo"))
			continue;
		bput(b, "%s", j++ ? " " : "\n  :imms (");
		bput(b, "(");
		bstr(b, need(m, "name"));
		if (attr(m, "start"))
			bput(b, " %lld", number(m, "start", attr(m, "start")));
		else
			bput(b, " nil");
		bput(b, " %lld)", number(m, "size", need(m, "size")));
	}
	if (j)
		bput(b, ")");
	/* swaps: ((left right) condition ((modifier (from to) ...) ...)) */
	for (i = j = 0; i < x->nkid; i++) {
		const X *s = x->kid[i];
		const X *c = NULL;
		if (!s->tag || strcmp(s->tag, "swap"))
			continue;
		known_attrs(s, swap_attrs);
		known_kids(s, swap_kids);
		bput(b, "%s", j++ ? "\n          " : "\n  :swaps (");
		bput(b, "((%lld %lld) ", number(s, "left", need(s, "left")), number(s, "right", need(s, "right")));
		for (k = 0; k < s->nkid && !c; k++)
			if (s->kid[k]->tag)
				c = s->kid[k];
		if (!c || !is_cond(c))
			die("%s line %d: a <swap> whose first element is no condition", cur_file, s->line);
		write_cond(b, c, 0);
		bput(b, " (");
		for (k = 0; k < s->nkid; k++) {
			const X *r = s->kid[k];
			size_t q;
			if (!r->tag || strcmp(r->tag, "rewrite"))
				continue;
			known_attrs(r, rw_attrs);
			known_kids(r, rw_kids);
			bput(b, "(");
			bstr(b, need(r, "name"));
			for (q = 0; q < r->nkid; q++)
				if (r->kid[q]->tag) {
					known_attrs(r->kid[q], map_attrs);
					known_kids(r->kid[q], none);
					bput(b, " (");
					bstr(b, need(r->kid[q], "from"));
					bput(b, " ");
					bstr(b, need(r->kid[q], "to"));
					bput(b, ")");
				}
			bput(b, ")");
		}
		bput(b, "))");
	}
	if (j)
		bput(b, ")");
	/* states: (:mask m :exact e [:test C] [:derived (...)] [:copy ((modifier start) ...)]) */
	bput(b, "\n  :states (");
	for (i = 0; i < x->nkid; i++)
		if (x->kid[i]->tag && !strcmp(x->kid[i]->tag, "encoding"))
			nenc++;
	if (!nenc) {
		long long mask = number(x, "mask", need(x, "mask")), exact = number(x, "exact", need(x, "exact"));
		if ((unsigned long long)mask > word || (exact & ~mask))
			die("%s line %d: mask %llx, exact %llx", cur_file, x->line, mask, exact);
		bput(b, "(:mask #x%llX :exact #x%llX", mask, exact);
		for (j = k = 0; j < x->nkid; j++)
			if (x->kid[j]->tag && !strcmp(x->kid[j]->tag, "derived")) {
				bput(b, "%s", k ? "" : "\n           :derived (");
				write_derived(b, x->kid[j], word, !k++);
			}
		bput(b, "%s)", k ? ")" : "");
		in->nstates = 1;
	} else {
		if (attr(x, "mask") || attr(x, "exact"))
			die("%s line %d: an instruction with <encoding>s and its own mask", cur_file, x->line);
		for (i = 0; i < x->nkid; i++) {
			const X *e = x->kid[i];
			const X *c = NULL;
			long long mask, exact;
			if (!e->tag)
				continue;
			if (!strcmp(e->tag, "derived"))
				die("%s line %d: a <derived> beside <encoding>s", cur_file, e->line);
			if (strcmp(e->tag, "encoding"))
				continue;
			known_attrs(e, enc_attrs);
			known_kids(e, enc_kids);
			mask = number(e, "mask", need(e, "mask"));
			exact = number(e, "exact", need(e, "exact"));
			if ((unsigned long long)mask > word || (exact & ~mask))
				die("%s line %d: mask %llx, exact %llx", cur_file, e->line, mask, exact);
			for (k = 0; k < e->nkid && !c; k++)
				if (e->kid[k]->tag)
					c = e->kid[k];
			if (!c || !is_cond(c))
				die("%s line %d: an <encoding> whose first element is no condition", cur_file, e->line);
			bput(b, "%s(:mask #x%llX :exact #x%llX\n           :test ", in->nstates ? "\n          " : "", mask,
			     exact);
			write_cond(b, c, 0);
			for (j = k = 0; j < e->nkid; j++)
				if (e->kid[j]->tag && !strcmp(e->kid[j]->tag, "derived")) {
					bput(b, "%s", k ? "" : "\n           :derived (");
					write_derived(b, e->kid[j], word, !k++);
				}
			if (k)
				bput(b, ")");
			for (j = k = 0; j < e->nkid; j++) {
				const X *cp = e->kid[j];
				size_t q;
				if (!cp->tag || strcmp(cp->tag, "copy"))
					continue;
				known_attrs(cp, copy_attrs);
				known_kids(cp, none);
				for (q = 0; q < nmods; q++)
					if (!strcmp(mods[q], need(cp, "name")))
						break;
				if (q == nmods)
					die("%s line %d: <copy> of %s, which is no modifier", cur_file, cp->line, need(cp, "name"));
				bput(b, "%s", k++ ? " " : "\n           :copy (");
				bput(b, "(");
				bstr(b, need(cp, "name"));
				bput(b, " %lld)", number(cp, "start", need(cp, "start")));
			}
			if (k)
				bput(b, ")");
			bput(b, ")");
			in->nstates++;
		}
	}
	bput(b, "))\n");
}

static void read_bifrost(void)
{
	static const char *const root_kids[] = {"ins", NULL};
	static const char *const none[] = {NULL};
	const X *doc;
	Buf insb = {0};
	BiIns *ins;
	size_t i, j, n = 0, nunused = 0, npseudo = 0;
	cur_file = BI_REL;
	doc = load(BI_REL);
	if (!is(doc, "bifrost"))
		die("%s: the document element is <%s>, not <bifrost>", BI_REL, doc->tag);
	known_attrs(doc, none);
	known_kids(doc, root_kids);
	for (i = 0; i < doc->nkid; i++)
		n += doc->kid[i]->tag != NULL;
	ins = xmalloc(n * sizeof *ins);
	for (i = 0; i < doc->nkid; i++) {
		const X *x = doc->kid[i];
		if (!x->tag)
			continue;
		if (flag(x, "pseudo")) {
			npseudo++;
			continue;
		}
		nunused += flag(x, "unused");
		memset(&ins[bi_nins], 0, sizeof *ins);
		write_bi_ins(&insb, x, &ins[bi_nins]);
		for (j = 0; j < bi_nins; j++)
			if (!strcmp(ins[j].name, ins[bi_nins].name))
				die("%s line %d: %s twice", cur_file, x->line, ins[j].name);
		bi_nstates += ins[bi_nins].nstates;
		bi_unit_states[ins[bi_nins].fma] += ins[bi_nins].nstates;
		bi_nins++;
	}
	open_out("bifrost.lisp", "the Bifrost shader ISA (Mali v6, v7), from Mesa's bifrost/ISA.xml");
	fprintf(out, ";;;; From Mesa %s's %s ([MESABI]; Copyright Collabora Ltd., MIT), read as\n", version, BI_REL);
	fprintf(out, ";;;; bifrost_isa.py's parse_instructions reads it for gen_disasm.py (unused instructions kept, pseudo ones,\n");
	fprintf(out, ";;;; and pseudo sources, modifiers and immediates, left out). The release tarball's SHA-512 is\n");
	fprintf(out, ";;;; %s.\n", sha512);
	fprintf(out, ";;;; An instruction is named with its unit's tag (\"*\" FMA, a 23-bit word; \"+\" ADD, a 20-bit word). :srcs\n");
	fprintf(out, ";;;; ((start allowed-mask) ...), 3-bit source fields; :mods ((name start size default (option ...)) ...),\n");
	fprintf(out, ";;;; the options padded with \"reserved\" to 1 << size, start nil when the deriveds give it; :imms ((name\n");
	fprintf(out, ";;;; start size) ...); :swaps (((left right) condition ((modifier (from to) ...) ...)) ...). :states is\n");
	fprintf(out, ";;;; one per <encoding> (one when there is none): :mask, :exact, :test (a condition), :derived ((start\n");
	fprintf(out, ";;;; size (condition ...)) ...) and :copy ((modifier start) ...). A condition is (:eq \"a\" \"#b\"), (:neq ...),\n");
	fprintf(out, ";;;; (:and C ...), (:or C ...), (:alias C) (encodes, never decodes), nil (reserved).\n");
	fprintf(out, ";;;; %zu instructions (%zu unused, %zu pseudo ones left out), %zu states: %zu FMA, %zu ADD.\n\n", bi_nins,
		nunused, npseudo, bi_nstates, bi_unit_states[1], bi_unit_states[0]);
	fprintf(out, "(in-package :isa.mali)\n");
	fputs(insb.p, out);
	close_out();
}

/* ---- pixel formats ------------------------------------------------------------------------------------- */

/* lib/pan_format.c's two tables (pan_blendable_formats, pan_pipe_format), each entry kept as its macro and
   arguments with the architectures it is on (Mesa compiles the file once per architecture, v5 to v14: its
   #if PAN_ARCH lines are evaluated here for each), with the defines the macros read (MALI_BLEND_*, MALI_*_SWIZZLE,
   FLAGS_*; pan_format.h's MALI_V6_* and the RGB_COMPONENT_ORDER aliases), and util/format/u_format.yaml's
   entry of each Gallium format the tables name (little-endian). A preprocessor line other than #if/#elif on
   PAN_ARCH, #else, #endif, #ifdef/#ifndef stops it. */
#define FMT_C "src/panfrost/lib/pan_format.c"
#define FMT_H "src/panfrost/lib/pan_format.h"
#define UFMT "src/util/format/u_format.yaml"
static const int fmt_archs[] = {5, 6, 7, 9, 10, 11, 12, 13, 14}; /* meson.build's pixel_format_versions; v4 takes v5's */
#define NFA (sizeof fmt_archs / sizeof fmt_archs[0])

typedef struct {
	char *text; /* the Lisp form, without :archs */
	int in[NFA];
	char *pipe[2];
} FEnt;
static FEnt *fents;
static size_t nfents;
static char **pipes;
static size_t npipes;

static int arch_expr(const char *e, int a, int line, const char *file)
{
	/* PAN_ARCH op N, joined by || or && (no parentheses, && before ||) */
	int any = 0, all = 1;
	char op[3];
	int n, k;
	for (;;) {
		while (*e == ' ')
			e++;
		if (sscanf(e, "PAN_ARCH %2[<>=!] %d%n", op, &n, &k) != 2)
			die("%s line %d: #if %s: only PAN_ARCH comparisons are read", file, line, e);
		e += k;
		all = all && (!strcmp(op, "==") ? a == n : !strcmp(op, "<=") ? a <= n : !strcmp(op, ">=") ? a >= n :
			      !strcmp(op, "<") ? a < n : !strcmp(op, ">") ? a > n : !strcmp(op, "!=") ? a != n :
			      (die("%s line %d: operator %s", file, line, op), 0));
		while (*e == ' ')
			e++;
		if (!strncmp(e, "&&", 2)) {
			e += 2;
			continue;
		}
		any = any || all;
		all = 1;
		if (!strncmp(e, "||", 2)) {
			e += 2;
			continue;
		}
		if (*e && *e != '\n' && strncmp(e, "/*", 2))
			die("%s line %d: #if ... %s", file, line, e);
		return any;
	}
}

static void fent_add(const char *text, int ai, const char *p0, const char *p1)
{
	size_t i;
	for (i = 0; i < nfents; i++)
		if (!strcmp(fents[i].text, text)) {
			fents[i].in[ai] = 1;
			return;
		}
	fents = xrealloc(fents, (nfents + 1) * sizeof *fents);
	memset(&fents[nfents], 0, sizeof *fents);
	fents[nfents].text = cat3(text, "", "");
	fents[nfents].in[ai] = 1;
	fents[nfents].pipe[0] = p0 ? cat3(p0, "", "") : NULL;
	fents[nfents].pipe[1] = p1 ? cat3(p1, "", "") : NULL;
	nfents++;
}

static void need_pipe(const char *p)
{
	size_t i;
	for (i = 0; i < npipes; i++)
		if (!strcmp(pipes[i], p))
			return;
	pipes = xrealloc(pipes, (npipes + 1) * sizeof *pipes);
	pipes[npipes++] = cat3(p, "", "");
}

static char *trim(char *s)
{
	char *e;
	while (isspace((unsigned char)*s))
		s++;
	e = s + strlen(s);
	while (e > s && isspace((unsigned char)e[-1]))
		*--e = 0;
	return s;
}

/* one architecture's pass over FILE: the table entries and the defines that hold on it */
static void fmt_pass(const char *rel, int ai)
{
	size_t n, i;
	char *text = read_file(cat3(mesa_dir, "/", rel), &n), *p = text, *nl;
	int stack_on[16], stack_taken[16], depth = 0, on = 1, line = 0, table = 0, in_comment = 0;
	Buf b = {0};
	while (*p) {
		char ln[512], *s;
		nl = strchr(p, '\n');
		n = nl ? (size_t)(nl - p) : strlen(p);
		if (n >= sizeof ln)
			die("%s line %d: too long", rel, line + 1);
		memcpy(ln, p, n);
		ln[n] = 0;
		p += n + (nl != NULL);
		line++;
		s = trim(ln);
		/* comments: a line inside one, or the part of a line after an unclosed one, is dropped */
		if (in_comment) {
			char *c = strstr(s, "*/");
			if (!c)
				continue;
			in_comment = 0;
			s = trim(c + 2);
		}
		{
			char *c = strstr(s, "/*");
			if (c && !strstr(c, "*/")) {
				in_comment = 1;
				*c = 0;
				s = trim(s);
			}
		}
		if (s[0] == '#') {
			s = trim(s + 1);
			if (!strncmp(s, "ifdef", 5) || !strncmp(s, "ifndef", 6) || (!strncmp(s, "if ", 3))) {
				int v = strncmp(s, "if ", 3) ? 1 : arch_expr(s + 3, fmt_archs[ai], line, rel);
				if (depth == 16)
					die("%s line %d: #if nested too deep", rel, line);
				stack_on[depth] = on;
				stack_taken[depth++] = v;
				on = on && v;
			} else if (!strncmp(s, "elif ", 5)) {
				int v = arch_expr(s + 5, fmt_archs[ai], line, rel);
				if (!depth)
					die("%s line %d: #elif outside #if", rel, line);
				on = stack_on[depth - 1] && !stack_taken[depth - 1] && v;
				stack_taken[depth - 1] = stack_taken[depth - 1] || v;
			} else if (!strncmp(s, "else", 4)) {
				if (!depth)
					die("%s line %d: #else outside #if", rel, line);
				on = stack_on[depth - 1] && !stack_taken[depth - 1];
				stack_taken[depth - 1] = 1;
			} else if (!strncmp(s, "endif", 5)) {
				if (!depth)
					die("%s line %d: #endif outside #if", rel, line);
				on = stack_on[--depth];
			} else if (on && !strncmp(s, "define ", 7)) {
				char name[128], a[64], c[64], d[64], e[64], x[64];
				int k = 0;
				if (sscanf(s + 7, "MALI_BLEND_%127s (MALI_%63[A-Z0-9_] << 12) | MALI_%63[A-Z0-9]_SWIZZLE%n", name, a,
					   c, &k) == 3 && k) {
					b.n = 0;
					bput(&b, "(defmali-format-define :blend \"%s\" (\"%s\" \"%s\"))", name, a, c);
					fent_add(b.p, ai, NULL, NULL);
				} else if (sscanf(s + 7, "MALI_%63[A-Z0-9]_SWIZZLE PAN_V6_SWIZZLE(%63[A-Z0-9], %63[A-Z0-9], %63[A-Z0-9], "
							 "%63[A-Z0-9])", name, a, c, d, e) == 5 ||
					   sscanf(s + 7, "MALI_V6_%63[A-Z0-9] PAN_V6_SWIZZLE(%63[A-Z0-9], %63[A-Z0-9], %63[A-Z0-9], "
							 "%63[A-Z0-9])", name, a, c, d, e) == 5) {
					b.n = 0;
					bput(&b, "(defmali-format-define :%s \"%s\" (\"%s\" \"%s\" \"%s\" \"%s\"))",
					     strncmp(s + 7, "MALI_V6_", 8) ? "swizzle-v6" : "v6", name, a, c, d, e);
					fent_add(b.p, ai, NULL, NULL);
				} else if (sscanf(s + 7, "MALI_%63[A-Z0-9]_SWIZZLE MALI_RGB_COMPONENT_ORDER_%63[A-Z0-9]", name, a) == 2 ||
					   sscanf(s + 7, "MALI_RGB_COMPONENT_ORDER_%63[A-Z0-9] MALI_RGB_COMPONENT_ORDER_%63[A-Z0-9]", name,
						  a) == 2) {
					b.n = 0;
					bput(&b, "(defmali-format-define :%s \"%s\" \"%s\")",
					     strncmp(s + 7, "MALI_RGB_", 9) ? "swizzle" : "order-alias", name, a);
					fent_add(b.p, ai, NULL, NULL);
				} else if (sscanf(s + 7, "PAN_BIND_%63[A-Z_] BITFIELD_BIT(%63[0-9])", name, x) == 2) {
					b.n = 0;
					bput(&b, "(defmali-format-define :bind \"%s\" %s)", name, x);
					fent_add(b.p, ai, NULL, NULL);
				} else if (sscanf(s + 7, "_%1[A-Z] PAN_BIND_%63[A-Z_]", name, x) == 2) {
					b.n = 0;
					bput(&b, "(defmali-format-define :bind-letter \"_%s\" \"%s\")", name, x);
					fent_add(b.p, ai, NULL, NULL);
				} else if (sscanf(s + 7, "MALI_YUV_CR_SITING_%63[A-Z0-9_] (MALI_YUV_CR_SITING_%63[A-Z0-9_])", name, x) ==
					   2) {
					b.n = 0;
					bput(&b, "(defmali-format-define :siting-alias \"%s\" \"%s\")", name, x);
					fent_add(b.p, ai, NULL, NULL);
				} else if (sscanf(s + 7, "YUV_%63[A-Z_] (%63[0-9])", name, x) == 2) {
					b.n = 0;
					bput(&b, "(defmali-format-define :yuv-swap \"%s\" %s)", name, x);
					fent_add(b.p, ai, NULL, NULL);
				} else if (sscanf(s + 7, "MALI_SRGB_%63[A-Z] (%63[0-9])", name, x) == 2) {
					b.n = 0;
					bput(&b, "(defmali-format-define :srgb \"%s\" %s)", name, x);
					fent_add(b.p, ai, NULL, NULL);
				} else if (sscanf(s + 7, "FLAGS_%63[A-Z_] (%63[^)])", name, x) == 2) {
					char *t, *save = NULL;
					b.n = 0;
					bput(&b, "(defmali-format-define :flags \"%s\" (", name);
					for (t = strtok_r(x, " |", &save), k = 0; t; t = strtok_r(NULL, " |", &save), k++)
						bput(&b, "%s\"%s\"", k ? " " : "", t);
					bput(&b, "))");
					fent_add(b.p, ai, NULL, NULL);
				}
			} else if (on && strncmp(s, "define", 6) && strncmp(s, "include", 7) && strncmp(s, "undef", 5))
				die("%s line %d: #%s is not read", rel, line, s);
			continue;
		}
		if (!on)
			continue;
		if (!strcmp(rel, FMT_C) && (strstr(s, "GENX(pan_blendable_formats)") || strstr(s, "GENX(pan_pipe_format)"))) {
			table = 1;
			continue;
		}
		if (table && !strncmp(s, "};", 2)) {
			table = 0;
			continue;
		}
		if (table && (s[0] == 'F' || s[0] == 'B')) {
			char mac[32], *args, *e2, *t, *f[8];
			size_t nf = 0;
			args = strchr(s, '(');
			e2 = strrchr(s, ')');
			if (!args || !e2 || (size_t)(args - s) >= sizeof mac)
				die("%s line %d: an entry that is no MACRO(...): %s", rel, line, s);
			memcpy(mac, s, (size_t)(args - s));
			mac[args - s] = 0;
			*e2 = 0;
			for (t = strtok(args + 1, ","); t; t = strtok(NULL, ","))
				if (nf < 8)
					f[nf++] = trim(t);
			if (strcmp(mac, "FMT") && strcmp(mac, "FMTC") && strcmp(mac, "FMT_YUV") && strcmp(mac, "BFMT") &&
			    strcmp(mac, "BFMT2") && strcmp(mac, "BFMT_SRGB") && strcmp(mac, "BFMT_FLOAT"))
				die("%s line %d: the macro %s is not read", rel, line, mac);
			b.n = 0;
			bput(&b, "(defmali-format \"%s\" (", mac);
			for (i = 0; i < nf; i++)
				bput(&b, "%s\"%s\"", i ? " " : "", f[i]);
			bput(&b, "))");
			if (!strcmp(mac, "BFMT_SRGB")) {
				fent_add(b.p, ai, cat3(f[0], "_UNORM", ""), cat3(f[0], "_SRGB", ""));
			} else
				fent_add(b.p, ai, f[0], NULL);
		} else if (table && *s && strncmp(s, "/*", 2))
			die("%s line %d: %s in a table", rel, line, s);
	}
	if (depth)
		die("%s: an #if without #endif", rel);
}

/* u_format.yaml: the entries of PIPES, little-endian: (defpipe-format name :layout :colorspace :block :channels
   :swizzles [:alias-of]), :alias-of the entry's own name when NAME is its alias (u_format_gen.h's enum gives
   the alias the entry's number) */
static void write_ufmt(FILE *o)
{
	size_t n, i;
	char *text = read_file(cat3(mesa_dir, "/", UFMT), &n), *p;
	for (i = 0; i < npipes; i++) {
		char key[160], *e, *ln;
		char layout[32] = "", cs[32] = "", block[64] = "", ch[256] = "", sw[128] = "";
		int in_be = 0;
		char canon[128] = "";
		snprintf(key, sizeof key, "\n- name: %s\n", pipes[i]);
		p = strstr(text, key);
		if (p)
			p += strlen(key);
		else {
			/* a name given as another entry's alias: that entry */
			snprintf(key, sizeof key, "\n  alias: %s\n", pipes[i]);
			p = strstr(text, key);
			if (!p)
				die("%s: no format %s (pan_format.c names it)", UFMT, pipes[i]);
			{
				char *q = p;
				while (q > text && strncmp(q, "\n- name: ", 9))
					q--;
				if (sscanf(q, "\n- name: %127s", canon) != 1)
					die("%s: the entry %s is an alias of", UFMT, pipes[i]);
			}
		}
		e = strstr(p, "\n- name: ");
		if (!e)
			e = p + strlen(p);
		for (ln = p; ln < e;) {
			char *end = memchr(ln, '\n', (size_t)(e - ln)), l[512];
			size_t m = end ? (size_t)(end - ln) : (size_t)(e - ln);
			if (m >= sizeof l)
				m = sizeof l - 1;
			memcpy(l, ln, m);
			l[m] = 0;
			ln += m + 1;
			if (!strncmp(l, "  big_endian:", 13))
				in_be = 1;
			else if (!strncmp(l, "  little_endian:", 16) || (l[0] == ' ' && l[1] == ' ' && l[2] != ' '))
				in_be = 0;
			if (in_be)
				continue;
			sscanf(l, " layout: %31s", layout);
			sscanf(l, " colorspace: %31s", cs);
			sscanf(l, " block: {%63[^}]}", block);
			sscanf(l, " channels: [%255[^]]]", ch);
			sscanf(l, " swizzles: [%127[^]]]", sw);
		}
		if (!*layout || !*cs || !*block || !*sw)
			die("%s: %s lacks a layout, colorspace, block or swizzles", UFMT, pipes[i]);
		{
			int w, h, d;
			char *t;
			int k = 0;
			if (sscanf(block, "width: %d, height: %d, depth: %d", &w, &h, &d) != 3)
				die("%s: %s's block {%s}", UFMT, pipes[i], block);
			fprintf(o, "\n(defpipe-format \"%s\" :layout \"%s\" :colorspace \"%s\" :block (%d %d %d)\n  :channels (",
				pipes[i], layout, cs, w, h, d);
			for (t = strtok(ch, ", "); t; t = strtok(NULL, ", "))
				fprintf(o, "%s\"%s\"", k++ ? " " : "", t);
			fprintf(o, ") :swizzles (");
			for (t = strtok(sw, ", "), k = 0; t; t = strtok(NULL, ", "))
				fprintf(o, "%s\"%s\"", k++ ? " " : "", t);
			if (*canon)
				fprintf(o, ")\n  :alias-of \"%s\")\n", canon);
			else
				fprintf(o, "))\n");
		}
	}
}

static void read_formats(void)
{
	size_t ai, i, k;
	for (ai = 0; ai < NFA; ai++) {
		fmt_pass(FMT_H, (int)ai);
		fmt_pass(FMT_C, (int)ai);
	}
	for (i = 0; i < nfents; i++)
		for (k = 0; k < 2; k++)
			if (fents[i].pipe[k])
				need_pipe(fents[i].pipe[k]);
	open_out("formats.lisp", "Mali pixel formats: Mesa's pan_format.c tables and u_format.yaml's layouts");
	fprintf(out, ";;;; From Mesa %s ([MESAPAN]): %s's pan_blendable_formats and pan_pipe_format, each entry as its\n", version,
		FMT_C);
	fprintf(out, ";;;; macro and arguments with the architectures it is on (:archs; the file evaluated per architecture),\n");
	fprintf(out, ";;;; the defines the macros read (%s's too), and %s's entry of each of\n", FMT_H, UFMT);
	fprintf(out, ";;;; the %zu Gallium formats the tables name (little-endian). The release tarball's SHA-512 is\n;;;; %s.\n\n",
		npipes, sha512);
	fprintf(out, "(in-package :isa.mali)\n\n");
	for (i = 0; i < nfents; i++) {
		int first = 1;
		fprintf(out, "%.*s :archs (", (int)strlen(fents[i].text) - 1, fents[i].text);
		for (ai = 0; ai < NFA; ai++)
			if (fents[i].in[ai]) {
				fprintf(out, "%s%d", first ? "" : " ", fmt_archs[ai]);
				first = 0;
			}
		fprintf(out, "))\n");
	}
	write_ufmt(out);
	close_out();
}

int main(int argc, char **argv)
{
	int a;
	for (a = 1; a < argc; a++) {
		if (!strcmp(argv[a], "--mesa") && a + 1 < argc)
			mesa_dir = argv[++a];
		else if (!strcmp(argv[a], "--version") && a + 1 < argc)
			version = argv[++a];
		else if (!strcmp(argv[a], "--sha512") && a + 1 < argc)
			sha512 = argv[++a];
		else if (!strcmp(argv[a], "-o") && a + 1 < argc)
			outdir = argv[++a];
		else
			die("unknown argument %s (usage: maligen --mesa DIR --version VERSION --sha512 HEX -o OUTDIR)",
			    argv[a]);
	}
	if (!mesa_dir || !version || !sha512 || !outdir)
		die("usage: maligen --mesa DIR --version VERSION --sha512 HEX -o OUTDIR");
	read_genxml();
	write_genxml();
	read_isa();
	read_bifrost();
	read_formats();
	return 0;
}
