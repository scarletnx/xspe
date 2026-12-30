/* builtin.h - what the files of builtin functions share.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef CTIL_BUILTIN_H
#define CTIL_BUILTIN_H

#include "lisp.h"

#define A0 car(args)
#define A1 car(cdr(args))
#define A2 car(cdr(cdr(args)))
#define A3 car(cdr(cdr(cdr(args))))
#define DEF(name) static L name(L args, L form)

#if defined(__GNUC__)
__attribute__((noreturn))
#endif
L type_err(L x, const char *want, L form);
iv int_arg(L x, L form);
extern L S_KW_KEY, S_KW_TEST, S_KW_TEST_NOT, S_KW_START, S_KW_END, S_KW_FROM_END;
extern L S_PCT_STRUCT_INCLUDE, S_STAR_STDOUT, S_ENDP_SYM, S_CHAR_SYM;
int small_int(L x, L form);
const char *str_arg(L x, L form);
int eql(L a, L b);
int equal(L a, L b);
L p_eq(L args, L form);
L p_eql(L args, L form);
L p_equal(L args, L form);
L p_identity(L args, L form);
L call1(L fn, L a);
L call2(L fn, L a, L b);
L btil_string_eq(L a, L b, L form);
L mk_hash(int test);
L btil_make_hash_test(L t, L form);

#endif
