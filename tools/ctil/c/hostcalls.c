/* hostcalls.c - the calls and the globals of the host: DEFOS-CALL, DEFHOST-ABI, DEFINE-HOST-VAR
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "passes.h"

#include <ctype.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>


int host_word_bits_now(void)
{
	L ws;
	if (ctil_opt.host_word_bits >= 8 && ctil_opt.host_word_bits <= 64)
		return ctil_opt.host_word_bits;
	ws = sym_in("CORE", "*CTIL-HOST-WORD-BITS*");
	if (ws != ABSENT && (SYM_FLAGS(ws) & SF_BOUND) && INTP(SYM_VALUE(ws)) && iv_fits_i64(INT_IV(SYM_VALUE(ws)))) {
		int64_t n = iv_to_i64(INT_IV(SYM_VALUE(ws)));
		if (n >= 8 && n <= 64)
			return (int)n;
	}
	return 64;
}

static lt *host_type_parse(L spec, int wb, L form)
{
	if (spec == NIL)
		return NULL;
	if (is_keyword(spec)) {
		const char *kn = SYM_NAME(spec);
		if (!strcmp(kn, ":UWORD") || !strcmp(kn, ":ADDR") || !strcmp(kn, ":COUNT") || !strcmp(kn, ":TIME"))
			return lt_int(0, wb);
		if (!strcmp(kn, ":SWORD") || !strcmp(kn, ":SCOUNT"))
			return lt_int(1, wb);
	}
	if (SYMBOLP(spec) && SYM_HOME(spec) && NV_EQ(SYM_HOME(spec)->nv, NV(CORE))) {
		const char *sn = SYM_NAME(spec);
		if (!strcmp(sn, "UWORD"))
			return lt_int(0, wb);
		if (!strcmp(sn, "SWORD"))
			return lt_int(1, wb);
	}
	return lt_parse(spec, form);
}

L host_vars_sym = ABSENT;
int host_vars_known;

L host_vars_list(void)
{
	L vs = host_vars_known ? host_vars_sym : sym_in("CORE", "*CTIL-HOST-VARS*");
	if (vs == ABSENT || !(SYM_FLAGS(vs) & SF_BOUND))
		return NIL;
	return SYM_VALUE(vs);
}

static int host_var_spec(L sym, const char **cname_out, int *tls_out, int *vol_out)
{
	L l = host_vars_list();
	for (; CONSP(l); l = CDR(l)) {
		L e = CAR(l);
		if (CONSP(e) && CAR(e) == sym) {
			L r = CDR(e);
			if (cname_out)
				*cname_out = CONSP(r) && STRP(CAR(r)) ? STR_P(CAR(r)) : NULL;
			if (tls_out)
				*tls_out = CONSP(r) && CONSP(CDR(r)) && CAR(CDR(r)) != NIL;
			if (vol_out)
				*vol_out = CONSP(r) && CONSP(CDR(r)) && CONSP(CDR(CDR(r))) && CAR(CDR(CDR(r))) != NIL;
			return 1;
		}
	}
	return 0;
}

static const char *host_struct_raw_cname(L sname)
{
	L l = host_vars_list();
	for (; CONSP(l); l = CDR(l)) {
		L e = CAR(l);
		L sym, ty;
		if (!CONSP(e) || !SYMBOLP(CAR(e)) || !CONSP(CDR(e)) || !STRP(CAR(CDR(e))))
			continue;
		sym = CAR(e);
		ty = getprop_sym(sym, S_P_TYPE);
		if (ty == sname)
			return STR_P(CAR(CDR(e)));
		if (CONSP(ty) && CONSP(CDR(ty)) && CAR(CDR(ty)) == sname)
			return STR_P(CAR(CDR(e)));
		if ((SYM_FLAGS(sym) & SF_BOUND) && KIND(SYM_VALUE(sym)) == K_STRUCT &&
		    STRUCT_TYPE(SYM_VALUE(sym)) == sname)
			return STR_P(CAR(CDR(e)));
	}
	return NULL;
}
sbuf host_structs_out;

sbuf os_externs_out = {0, 0, 0};
static char **os_externs_seen = NULL;
static char **os_externs_proto = NULL;
static size_t os_externs_n = 0, os_externs_cap = 0;
int used_os_errno = 0;

void os_externs_reset(void)
{
	size_t i;
	free(os_externs_out.p);
	os_externs_out.p = NULL;
	os_externs_out.n = 0;
	os_externs_out.cap = 0;
	for (i = 0; i < os_externs_n; i++) {
		free(os_externs_seen[i]);
		free(os_externs_proto[i]);
	}
	free(os_externs_seen);
	free(os_externs_proto);
	os_externs_seen = NULL;
	os_externs_proto = NULL;
	os_externs_n = 0;
	os_externs_cap = 0;
	used_os_errno = 0;
}

static L os_plist_get(L plist, const char *kw)
{
	for (; CONSP(plist) && CONSP(CDR(plist)); plist = CDR(CDR(plist)))
		if (is_keyword(CAR(plist)) && !strcmp(SYM_NAME(CAR(plist)), kw))
			return car(CDR(plist));
	return NIL;
}

static int os_type_tag(L spec)
{
	if (!is_keyword(spec))
		return 0;
	if (!strcmp(SYM_NAME(spec), ":PTR")) return 1;
	if (!strcmp(SYM_NAME(spec), ":SIZE")) return 2;
	if (!strcmp(SYM_NAME(spec), ":SSIZE")) return 3;
	if (!strcmp(SYM_NAME(spec), ":LONG")) return 4;
	if (!strcmp(SYM_NAME(spec), ":ULONG")) return 5;
	if (!strcmp(SYM_NAME(spec), ":CPTR")) return 6;
	return 0;
}

static const char *os_type_ctype(L spec, L form)
{
	if (spec == NIL)
		return "void";
	switch (os_type_tag(spec)) {
	case 1: return "void *";
	case 2: return "size_t";
	case 3: return "intptr_t";
	case 4: return "long";
	case 5: return "unsigned long";
	case 6: return "const void *";
	default: return lt_ctype(host_type_parse(spec, host_word_bits_now(), form));
	}
}

static void os_extern_register(const char *cname, L params, L rt, int stdcall, int variadic_n, L form)
{
	size_t i;
	L p;
	sbuf decl = {0, 0, 0};
	sb_printf(&decl, "extern %s %s%s(", os_type_ctype(rt, form),
		  stdcall ? "CTIL_OS_STDCALL " : "", cname);
	if (params == NIL) {
		sb_add(&decl, "void");
	} else if (variadic_n > 0) {
		int k = 0;
		for (p = params; CONSP(p) && k < variadic_n; p = CDR(p), k++) {
			if (k)
				sb_add(&decl, ", ");
			sb_add(&decl, os_type_ctype(car(CDR(CAR(p))), form));
		}
		sb_add(&decl, ", ...");
	} else {
		int first = 1;
		for (p = params; CONSP(p); p = CDR(p)) {
			if (!first)
				sb_add(&decl, ", ");
			first = 0;
			sb_add(&decl, os_type_ctype(car(CDR(CAR(p))), form));
		}
	}
	sb_add(&decl, ");");
	for (i = 0; i < os_externs_n; i++) {
		if (!strcmp(os_externs_seen[i], cname)) {
			if (!strcmp(os_externs_proto[i], decl.p)) {
				free(decl.p);
				return;
			}
			{
				char *got = decl.p;
				const char *prev = os_externs_proto[i];
				ctil_error(form, "DEFOS-CALL extern %s declared with conflicting prototypes: %s vs %s",
					   cname, prev, got);
			}
		}
	}
	if (os_externs_n == os_externs_cap) {
		size_t nc = os_externs_cap ? os_externs_cap * 2 : 16;
		os_externs_seen = realloc(os_externs_seen, nc * sizeof *os_externs_seen);
		os_externs_proto = realloc(os_externs_proto, nc * sizeof *os_externs_proto);
		os_externs_cap = nc;
	}
	{
		size_t n = strlen(cname) + 1;
		char *copy = malloc(n);
		memcpy(copy, cname, n);
		os_externs_seen[os_externs_n] = copy;
		os_externs_proto[os_externs_n] = decl.p;
		os_externs_n++;
	}
	sb_add(&os_externs_out, os_externs_proto[os_externs_n - 1]);
	sb_add(&os_externs_out, "\n");
}

static host_ent *host_abi_tab;
static size_t host_abi_cap;
L host_abi_sym = ABSENT, host_abi_head = ABSENT;
static int host_abi_rooted;

static void host_abi_mark(void)
{
	size_t i;
	gc_mark(host_abi_sym);
	gc_mark(host_abi_head);
	for (i = 0; i < host_abi_cap; i++)
		if (host_abi_tab[i].sym != ABSENT) {
			gc_mark(host_abi_tab[i].sym);
			gc_mark(host_abi_tab[i].entry);
		}
}

static L host_abi_entry(L sym)
{
	L head, h;
	size_t mask, s;
	if (!SYMBOLP(sym))
		return ABSENT;
	if (host_abi_sym == ABSENT) {
		host_abi_sym = sym_in("CORE", "*CTIL-HOST-ABI*");
		if (host_abi_sym == ABSENT)
			return ABSENT;
	}
	if (!(SYM_FLAGS(host_abi_sym) & SF_BOUND))
		return ABSENT;
	head = SYM_VALUE(host_abi_sym);
	if (!CONSP(head))
		return ABSENT;
	if (head != host_abi_head) {
		size_t n = 0, cap = 32, i;
		for (h = head; CONSP(h); h = CDR(h))
			n++;
		while (cap < n * 2 + 8)
			cap *= 2;
		if (cap > host_abi_cap) {
			free(host_abi_tab);
			host_abi_tab = malloc(cap * sizeof *host_abi_tab);
			if (!host_abi_tab) {
				fputs("ctil: out of memory\n", stderr);
				exit(2);
			}
			host_abi_cap = cap;
		}
		for (i = 0; i < host_abi_cap; i++) {
			host_abi_tab[i].sym = ABSENT;
			host_abi_tab[i].entry = ABSENT;
		}
		mask = host_abi_cap - 1;
		for (h = head; CONSP(h); h = CDR(h)) {
			L k = car(CAR(h));
			s = sym_hash_l(k) & mask;
			while (host_abi_tab[s].sym != ABSENT && host_abi_tab[s].sym != k)
				s = (s + 1) & mask;
			if (host_abi_tab[s].sym == ABSENT) {
				host_abi_tab[s].sym = k;
				host_abi_tab[s].entry = CAR(h);
			}
		}
		host_abi_head = head;
		if (!host_abi_rooted) {
			host_abi_rooted = 1;
			gc_root_fn(host_abi_mark);
		}
	}
	mask = host_abi_cap - 1;
	s = sym_hash_l(sym) & mask;
	for (;;) {
		L k = host_abi_tab[s].sym;
		if (k == ABSENT)
			return ABSENT;
		if (k == sym)
			return host_abi_tab[s].entry;
		s = (s + 1) & mask;
	}
}

/* ---- globals and data ------------------------------------------------------------- */

lt *type_of_value(L v, L form)
{
	if (KIND(v) == K_STRUCT) {
		lt *t = lt_new(LT_STRUCT);
		t->sname = STRUCT_TYPE(v);
		return t;
	}
	if (KIND(v) == K_FLT)
		return lt_k(FLT_DBL(v) ? LT_F64 : LT_F32);
	if (v == T || v == NIL)
		return lt_k(LT_BOOL);
	if (INTP(v))
		return iv_negp(INT_IV(v)) ? lt_int(1, 64) : lt_int(0, 64);
	if (SYMBOLP(v) && is_keyword(v))
		return lt_k(LT_KW);
	if (KIND(v) == K_PVEC && PVEC_N(v) > 0) {
		/* a packed vector: its element type */
		lt *t = lt_new(LT_ARRAY);
		int ty = PVEC_TYPE(v);
		t->elem = ty == PV_SINGLE ? lt_k(LT_F32) : ty == PV_DOUBLE ? lt_k(LT_F64) : lt_int(ty < 0, ty < 0 ? -ty : ty);
		t->n = (long)PVEC_N(v);
		return t;
	}
	if (KIND(v) == K_VEC && VEC_N(v) > 0) {
		/* a simple-vector: its elements' one type (structs of one name, or integers, as wide as
		 * every element needs; a struct element is stored in the array, as a struct slot is) */
		lt *t = lt_new(LT_ARRAY), *e = NULL;
		size_t i, j;
		for (i = 0; i < VEC_N(v); i++) {
			L x = VEC_P(v)[i];
			lt *xt;
			if (KIND(x) == K_STRUCT) {
				/* stored in the array: one struct twice would become two */
				for (j = 0; j < i; j++)
					if (VEC_P(v)[j] == x)
						ctil_error(form, "the vector of this global holds one struct at elements %zu and %zu: an array element is a struct's storage, not a reference", j, i);
				xt = lt_new(LT_STRUCT);
				xt->sname = STRUCT_TYPE(x);
			} else if (INTP(x))
				xt = iv_negp(INT_IV(x)) ? lt_int(1, len_of_iv(INT_IV(x)) + 1) : lt_int(0, len_of_iv(INT_IV(x)) ? len_of_iv(INT_IV(x)) : 1);
			else
				ctil_error(form, "declaim the type of this global: element %zu of its vector has no default runtime type", i);
			if (!e)
				e = xt;
			else if (e->k == LT_STRUCT || xt->k == LT_STRUCT) {
				if (e->k != xt->k || e->sname != xt->sname)
					ctil_error(form, "declaim the type of this global: its vector's elements differ in type (%s, %s)",
						   lt_str(e), lt_str(xt));
			} else
				e = lt_join(e, xt);
		}
		if (e->k == LT_INT)
			e = e->sgn ? lt_int(1, 64) : lt_int(0, 64);
		t->elem = e;
		t->n = (long)VEC_N(v);
		return t;
	}
	ctil_error(form, "declaim the type of this global: its value has no default runtime type");
}

/* the call of the host function H (its *CTIL-HOSTS* entry) with the values V: an operating system's own
 * (DEFOS-CALL), one with a described ABI (DEFHOST-ABI), or a resolute's */
int pass_host_call(fctx *c, L h, L form, cv *v, int n, cv *out)
{
	L params = car(CDR(h)), rt = car(CDR(CDR(h))), p;
	L meta = CONSP(CDR(CDR(CDR(h)))) ? car(CDR(CDR(CDR(h)))) : NIL;
	L ext_sym = meta != NIL ? os_plist_get(meta, ":EXTERN") : NIL;
	int i;
	sbuf b = {0, 0, 0};
	if (ext_sym != NIL && KIND(ext_sym) == K_STR) {
		const char *cname = STR_P(ext_sym);
		int wb = host_word_bits_now();
		int stdcall = is_keyword(os_plist_get(meta, ":CONV")) &&
			      !strcmp(SYM_NAME(os_plist_get(meta, ":CONV")), ":STDCALL");
		L var_v = os_plist_get(meta, ":VARIADIC");
		int variadic_n = 0;
		if (INTP(var_v)) {
			int64_t vn = iv_to_i64(INT_IV(var_v));
			if (vn > 0)
				variadic_n = (int)vn;
		} else if (var_v != NIL) {
			variadic_n = 1;
		}
		os_extern_register(cname, params, rt, stdcall, variadic_n, form);
		sb_printf(&b, "%s(", cname);
		for (i = 0, p = params; i < n; i++, p = CDR(p)) {
			L tspec = car(CDR(CAR(p)));
			int tag = os_type_tag(tspec);
			if (i)
				sb_add(&b, ", ");
			if (tag == 1)
				sb_printf(&b, "(void *)(uintptr_t)(%s)", conv(c, v[i], lt_int(0, wb), form));
			else if (tag == 6)
				sb_printf(&b, "(const void *)(uintptr_t)(%s)", conv(c, v[i], lt_int(0, wb), form));
			else if (tag == 2)
				sb_printf(&b, "(size_t)(%s)", conv(c, v[i], lt_int(0, wb), form));
			else if (tag == 3)
				sb_printf(&b, "(intptr_t)(%s)", conv(c, v[i], lt_int(1, wb), form));
			else if (tag == 4)
				sb_printf(&b, "(long)(%s)", conv(c, v[i], lt_int(1, wb), form));
			else if (tag == 5)
				sb_printf(&b, "(unsigned long)(%s)", conv(c, v[i], lt_int(0, wb), form));
			else {
				lt *t = host_type_parse(tspec, wb, form);
				if (!t)
					ctil_error(form, "OS call parameter without a type");
				sb_add(&b, conv(c, v[i], t, form));
			}
		}
		sb_add(&b, ")");
		if (rt == NIL) {
			emit(c, "%s;", sb_take(&b));
			*out = CV(NULL, lt_k(LT_NONE));
			return 1;
		}
		{
			char *call = sb_take(&b);
			int rtag = os_type_tag(rt);
			if (rtag == 1) {
				lt *urt = lt_int(0, wb);
				*out = CV(fmt("((%s)(uintptr_t)(%s))", lt_ctype(urt), call), urt);
				return 1;
			}
			if (rtag == 2 || rtag == 5) {
				lt *urt = lt_int(0, wb);
				*out = CV(fmt("((%s)(%s))", lt_ctype(urt), call), urt);
				return 1;
			}
			if (rtag == 3 || rtag == 4) {
				lt *srt = lt_int(1, wb);
				*out = CV(fmt("((%s)(%s))", lt_ctype(srt), call), srt);
				return 1;
			}
			*out = CV(call, host_type_parse(rt, wb, form));
			return 1;
		}
	}
	if (c->sp && (text_host_p(CAR(h)) || !strcmp(SYM_NAME(CAR(h)), "HOST-WRITE-BUF")))
		c->sp->has_text_host = 1;
	{
		L abi = host_abi_entry(CAR(h));
		L abi_pl = abi != ABSENT ? CDR(abi) : NIL;
		L abi_params = abi_pl != NIL ? os_plist_get(abi_pl, ":PARAMS") : NIL;
		L abi_cname = abi_pl != NIL ? os_plist_get(abi_pl, ":C-NAME") : NIL;
		L abi_wb_v = abi_pl != NIL ? os_plist_get(abi_pl, ":WORD-BITS") : NIL;
		L meta_w_v = meta != NIL ? os_plist_get(meta, ":WIDTH") : NIL;
		L eff_rt_spec = rt;
		int eff_wb = host_word_bits_now();
		if (INTP(meta_w_v) && iv_fits_i64(INT_IV(meta_w_v))) {
			int64_t mw = iv_to_i64(INT_IV(meta_w_v));
			if (mw >= 8 && mw <= 64)
				eff_wb = (int)mw;
		}
		if (INTP(abi_wb_v) && iv_fits_i64(INT_IV(abi_wb_v))) {
			int64_t aw = iv_to_i64(INT_IV(abi_wb_v));
			if (aw >= 8 && aw <= 64)
				eff_wb = (int)aw;
		}
		if (abi_pl != NIL && os_plist_get(abi_pl, ":HAS-RESULT") != NIL)
			eff_rt_spec = os_plist_get(abi_pl, ":RESULT");
		if (abi_cname != NIL && KIND(abi_cname) == K_STR) {
			sb_printf(&b, PFX "%s(", STR_P(abi_cname));
		} else {
			const char *hn = SYM_NAME(CAR(h));
			if (!strncmp(hn, "HOST-", 5))
				sb_printf(&b, "%s(", mangle(PFX "host_", make_symbol(hn + 5)));
			else
				sb_printf(&b, "%s(", mangle(PFX "host_", CAR(h)));
		}
		if (abi_params != NIL) {
			L ap;
			if (list_length(abi_params) != n)
				ctil_error(form, "DEFHOST-ABI %s has %d parameters, expected %d", SYM_NAME(CAR(h)),
					   list_length(abi_params), n);
			for (i = 0, ap = abi_params; i < n; i++, ap = CDR(ap)) {
				lt *t = host_type_parse(CAR(ap), eff_wb, form);
				if (i)
					sb_add(&b, ", ");
				if (!t)
					ctil_error(form, "host ABI parameter without a type");
				sb_add(&b, conv(c, v[i], t, form));
			}
		} else {
			for (i = 0, p = params; i < n; i++, p = CDR(p)) {
				lt *t = host_type_parse(car(CDR(CAR(p))), eff_wb, form);
				if (i)
					sb_add(&b, ", ");
				if (!t)
					ctil_error(form, "host parameter without a type");
				sb_add(&b, conv(c, v[i], t, form));
			}
		}
		sb_add(&b, ")");
		if (eff_rt_spec == NIL) {
			emit(c, "%s;", sb_take(&b));
			*out = CV(NULL, lt_k(LT_NONE));
			return 1;
		}
		*out = CV(sb_take(&b), host_type_parse(eff_rt_spec, eff_wb, form));
		return 1;
	}
}

/* UWORD and SWORD: the host's word */
lt *pass_type(L spec)
{
	const char *n;
	if (!SYMBOLP(spec) || !SYM_HOME(spec) || !NV_EQ(SYM_HOME(spec)->nv, NV(CORE)))
		return NULL;
	n = SYM_NAME(spec);
	return !strcmp(n, "UWORD") ? lt_int(0, host_word_bits_now()) : !strcmp(n, "SWORD") ? lt_int(1, host_word_bits_now()) : NULL;
}

/* the structures and globals the resolutes share (DEFINE-HOST-VAR): their C names are the host's */
const char *pass_struct_cname(L sname) { return host_struct_raw_cname(sname); }
char *pass_field_cname(L sname, L slot) { return host_struct_raw_cname(sname) ? c_ident_case(SYM_NAME(slot), 0) : NULL; }
int pass_struct(L name, const char *def)
{
	const char *hc = host_struct_raw_cname(name);
	char *guard, *text;
	if (!hc)
		return 0;
	guard = c_ident_case(hc, 1);
	text = fmt("#ifndef CTIL_HOST_STRUCT_%s\n#define CTIL_HOST_STRUCT_%s\n%s#endif\n\n", guard, guard, def);
	sb_add(&structs_out, text);
	sb_add(&host_structs_out, text);
	return 1;
}

int pass_gvar_name(gvar *g)
{
	const char *hcname = NULL;
	int htls = 0, hvol = 0;
	if (host_var_spec(g->sym, &hcname, &htls, &hvol) && hcname) {
		g->is_host_var = 1;
		g->host_cname = hcname;
		g->cname = fmt(PFX "%s", hcname);
		g->is_tls = htls;
		g->is_volatile = hvol;
		g->expr = g->cname;
		return 1;
	}
	if (!core_list_has("*CTIL-TLS-GLOBALS*", g->sym))
		return 0;
	g->cname = mangle("g_", g->sym);
	g->is_tls = 1;
	g->expr = fmt("ctil_tls.%s", g->cname);
	return 1;
}

/* the type of a global that declares none (TY is NIL), or a SIMPLE-VECTOR (its elements of type T): its value's */
lt *pass_gvar_type(gvar *g, L ty, L form)
{
	lt *t;
	if (ty == NIL)
		return type_of_value(SYM_VALUE(g->sym), form);
	if (!CONSP(ty) || !sym_is(CAR(ty), NV(SIMPLE_VECTOR)))
		return NULL;
	t = type_of_value(SYM_VALUE(g->sym), form);
	if (t->k != LT_ARRAY || (CONSP(CDR(ty)) && INTP(CAR(CDR(ty))) && iv_to_i64(INT_IV(CAR(CDR(ty)))) != t->n))
		ctil_error(form, "the value of this global is not a %s", print_to_string(ty, 1));
	return t;
}

void pass_includes(FILE *out)
{
	if (used_os_errno)
		fprintf(out, "#include <errno.h>\n");
}
