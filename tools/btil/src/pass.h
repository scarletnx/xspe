/* pass.h - where a lowering adds to the plain one (lower.c)
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * lower.c lowers each form of the static subset the plain way. Before it does, and at the few places below where
 * a better lowering needs to know or to change something, it calls a function of this file. btil has them in
 * none.c, where they do nothing: its C is plain and serial. ctil has them in tools/ctil/c, by subject, and in
 * tools/ctil/src, in Lisp (tools/ctil/c/README.md says which are which). The functions are bound when the program
 * is linked: lower.c is the same object in both.
 */
#ifndef CTIL_PASS_H
#define CTIL_PASS_H

#include "lowint.h"

/* ---- forms ------------------------------------------------------------------------------------------- */

/* FORM lowered by a pass, its value in *OUT: 1. Else 0, and the core lowers it */
int pass_form(fctx *c, L form, int want, cv *out);
/* the forms to lower for the body BODY: BODY, or others that do the same */
L pass_body(fctx *c, L body);
/* the C struct of the multiple values T */
const char *pass_mv_struct(const lt *t);
lt *pass_mv_join(lt *a, lt *b);
char *pass_mv_conv(fctx *c, cv v, lt *t, L form);

/* a function is called: the FORMS of its arguments (FSYM is ABSENT for a host's); the call of S, whose value T
 * gets, is emitted by the pass when it gives 1 */
void pass_args(fctx *c, L fsym, L forms);
int pass_call(fctx *c, spec *s, cv *v, lt **plt, int n, char *t, L form);
int pass_host_call(fctx *c, L h, L form, cv *v, int n, cv *out);

/* an element LV of the array AF (a form): a variable with its value, or NULL; its store, 1 when emitted by the
 * pass (ELEM: E is to be cast to it); then PASS_STORED. PASS_BIND: V is bound to INIT's value */
char *pass_load(fctx *c, L af, const char *lv, lt *elem);
int pass_store(fctx *c, L af, const char *lv, const char *e, lt *elem);
void pass_stored(fctx *c, L af);
void pass_bind(fctx *c, var *v, L init);

/* ---- functions --------------------------------------------------------------------------------------- */

/* the lowering of S's body: before its first pass, before each one, after the last, and at the end (a function it
 * calls is lowered between them, with calls of its own). PASS_SPEC_DONE: S's types are final */
void pass_fn_begin(spec *s);
void pass_fn_pass(spec *s);
void pass_fn_done(spec *s);
void pass_fn_end(void);
void pass_spec_done(spec *s);
int pass_spec_no_gpu_kern(const spec *s);

/* The facts of a body: what it does, counted as it is lowered, for a pass that plans a loop. A place is where a
 * count would go: in how many loops */
typedef struct {
	int depth;
	uint32_t mult;
} pf_at;
void pf_mem(lt *t, int store);
void pf_mod(L form, int n);		     /* FORM, computed modulo 2^N */
void pf_form(L form, int handled, lt *t);    /* FORM, a primitive when HANDLED, of type T */
void pf_host(void);
void pf_call(const spec *s);
void pass_cg_call(spec *caller, spec *callee, int has_const_arg);
pf_at pf_loop(uint64_t count);		     /* a loop of COUNT passes (0: not known), until PF_LEAVE */
pf_at pf_tagbody(int ntags);
void pf_next_loop(uint64_t count);	     /* the next TAGBODY's count */
void pf_leave(pf_at at);
struct pfacts *pf_save(void);		     /* for a lowering that may be given up */
void pf_restore(struct pfacts *f);

/* ---- types and globals ------------------------------------------------------------------------------- */

lt *pass_type(L spec);				  /* the type a name of the pass's own stands for, or NULL */
const char *pass_struct_cname(L sname);		  /* a structure's C name and its slots', or NULL for the core's */
char *pass_field_cname(L sname, L slot);
int pass_struct(L name, const char *def);	  /* DEF, the C definition of NAME, is written by the pass: 1 */
int pass_gvar_name(gvar *g);			  /* G's C name and place are set: 1 */
lt *pass_gvar_type(gvar *g, L ty, L form);	  /* the type of a global declared as TY, when that says none */
int pass_in_state(const gvar *g);		  /* G is saved with the program's state */

/* ---- the program ------------------------------------------------------------------------------------- */

L pass_entries(void);				  /* the entries, when no engine is named */
void pass_program_begin(void);
void pass_program_pre_lower(lowered *p);	  /* whole-program AST checks before lowering releases bodies */
int pass_program(FILE *out, lowered *p);	  /* P is lowered; 1 when the pass writes it */
void pass_mark(void);				  /* for the collector: the Lisp objects the passes hold */

/* the C text of its parts */
const char *pass_entry_abi(const lowered *p, int k);
const char *pass_spec_attr(const spec *s);
const char *pass_gvar_align(const gvar *g, char *buf, size_t n);
void pass_includes(FILE *out);
void pass_preamble(FILE *out);
int pass_gvar(FILE *out, sbuf *ginit, const gvar *g, const char *storage); /* G is defined by the pass: 1 */
void pass_tls(FILE *out);
int pass_zeroed(sbuf *ginit, const gvar *g);	  /* G is defined as zeros, GINIT's statements set the rest: 1 */
void pass_constructor(FILE *out, sbuf *ginit);
int pass_engine_loops(FILE *out);		  /* the table of an engine's loops, and how many it has */

#endif
