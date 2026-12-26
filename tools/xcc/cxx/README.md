# The C++ front end: lexer, grammar, tree, checker

C++26 [N4950](../../../docs/refs.md) with GNU extensions. There is a parser,
a semantic checker and lowering through the shared IR (`toir.lisp`,
`../src/cxfront.lisp`); `xcc -o`, `-c` and `--exe` take `.cpp`, `.cc`, `.cxx`,
`.C` or `.ii` files beside C files. Everything is in the static
subset ([docs/lisp.md](../../../docs/lisp.md#the-static-subset)). `cxxparse
[--tree] FILE` writes `ok`, the tree, or the place and the reason (exit 0, 1
refused or a syntax error, 2 the file or the preprocessor).

The preprocessor is xcc's (`src/pp.lisp`, `src/ppdir.lisp`). With `(pp cxx)`
set it also reads raw strings, literal suffixes, `::`, `.*`, `->*` and `<=>`.
`cxx-preprocess` defines `__cplusplus` as `202400L` and C++26 feature-test
macros.

| File | What it does |
| --- | --- |
| `package.lisp` | The package `xcc.cxx` |
| `lex.lisp` | Preprocessing tokens to the grammar's tokens, and the reasons of the refusals |
| `tree.lisp` | The tree (a structure of arrays) |
| `names.lisp` | The scoped name table |
| `sema.lisp` | The grammar's predicates and actions, checkpoints, the operator stack |
| `gram.lisp` | The grammar, for [the generator](../ebnf/README.md), LL(1) with predicates |
| `parse.lisp` | Held-back member bodies, `cxx-parse`, the report and the dump |
| `main.lisp`, `cxx.cmake` | The program `cxxparse` |
| `sem.lisp`, `types.lisp`, `decl.lisp` | The checker's reasons, types, entities, scopes and name lookup |
| `sir.lisp` | The checked tree, with each conversion explicit, and constant evaluation |
| `conv.lisp`, `over.lisp` | Implicit conversion sequences, overload resolution, access, argument-dependent lookup |
| `expr.lisp`, `init.lisp`, `stmt.lisp` | Expressions, initializers, statements |
| `declare.lisp`, `class.lisp` | Declarators and declarations; enumerations and classes |
| `tmpl.lisp`, `check.lisp` | Class, alias, variable, function and concept templates, specializations and instances; the translation unit |
| `mangle.lisp` | C++ symbol mangling: Itanium (`_Z...`), MSVC (`?name@@...`) and Embarcadero/Borland (`@name$q...`) ABIs |
| `toir.lisp`, `../src/cxfront.lisp` | Checked C++ tree to the shared IR, linked beside C units |
| `ckmain.lisp` | The program `cxxcheck` |

## Name knowledge

The grammar of C++ needs to know what a name is. `names.lisp` keeps, for each
scope (namespace, class, template parameters, parameters, block,
enumeration), the bits of each name: type, template, namespace, object,
concept, dependent. A scope also searches its base classes, its using
directives and its inline namespaces. Predicates ask it (`starts-type`,
`qn-scan`, `template-here`); actions declare names. There is no typing and no
overload resolution.

A name in a dependent scope is a type only after `typename`, or where
[temp.res.general] lets `typename` be left out. A qualified name that the table
does not find, before another name or on the right of `using X =`, is taken as
a type of a base that is not searched.

## Trials

These places use an ordered choice (`/`) or a predicate that parses and then
rewinds: a statement that may be a declaration or an expression
([stmt.ambig]), a condition, a template argument (type-id or expression), a
cast or a parenthesised expression, `sizeof`, `alignof`, `typeid` and
`typeof`, a `new` placement or a parenthesised type, and a parameter list or an
initializer ([dcl.ambig.res]). A checkpoint holds the token, the tree, the
contexts, the names and the scopes.

A member function's body is skipped, and parsed when the outermost class is
complete ([class.mem]).

## The operator stack

Binary operators use a precedence stack (`sema.lisp`), not the generator's
`{ @left }`. `@left` picks an operator by its token kind only. In C++ the kind
is not enough: `>` closes a template argument list in one place and is `>`,
`>>` or `>=` in another, and `&&` before `...` belongs to a fold.

## What is refused

Each refusal names its place. Modules and module declarations, a fold operand
without parentheses, a declaration without a type, unbalanced brackets, a
character that starts no token, an unterminated literal, and a full capacity
have their own reasons. Anything else is `no rule takes`.

## Known limits

- After `x.` or `x->`, the parser takes `<` as a template argument list from
  the names that were declared as member templates anywhere.
- Default arguments and default member initialisers are not held back to the
  end of the class.
- Dependent base classes are not searched.
- A partial specialisation's members are searched through the template's name.
- The preprocessor has no digraphs, no alternative tokens in `#if`, no
  `__has_cpp_attribute` and no non-ASCII identifiers. A raw string that
  crosses a streamed chunk can be refused. A line marker inside a macro's
  arguments (some `g++ -E` output) is refused.
- There are no C++ standard headers: `#include <...>` finds only xcc's C
  built-ins.
- Semantic rules are not checked. The parser accepts some ill-formed programs
  that need typing to refuse.

## The checker

`cxxcheck FILE` writes `ok`, or one place with `error:` (the program breaks a
rule) or `not checked:` (the checker refuses it). The exit status is 0 only for
`ok`. It stops at the first finding. `ok` says that each construct in the file
was checked: a construct that the checker does not know is `not checked`.

Checked:

- Namespaces (including inline and unnamed namespaces) and aliases, using
  declarations and directives, block and class scopes, unqualified and
  qualified lookup, argument-dependent lookup.
- `void`, `nullptr_t`, integer, character, `__int128` and floating types
  (including `long double`), pointers, references, arrays, function types,
  enumerations, `const`, `volatile`, `decltype`/`typeof`, `auto` in
  variables, references and return types, and compiler type traits and
  transforms (`__underlying_type`, `__decay`, `__remove_*`, `__add_*`,
  `__type_pack_element`, etc.).
- Variables, functions, overloads, default arguments, `static_assert`,
  `constexpr` variables and functions.
- Expressions with the built-in operators, the standard conversions, the usual
  arithmetic conversions, the named casts and C casts, `sizeof`, `alignof`,
  `noexcept`, `new`/`delete`, lambdas, and `throw`.
- Overload resolution with ranked conversion sequences, converting
  constructors, conversion functions, and member, non-member and reversed `==`
  operators.
- Classes, structs and unions: bases, data members, bit-fields, member
  functions, virtual/abstract/final, static members, friends, access,
  constructors, destructors, mem-initializers, default member initializers,
  and aggregate initialization.
- `if`, `if constexpr`, `switch`, `for`, `while`, `do`, range-`for` over
  arrays, `break`, `continue`, `return`, `goto`, `try`/`catch`.
- Class, alias, variable, function, member, operator and concept templates:
  type, non-type, template-template, default and pack parameters; explicit and
  partial specializations; SFINAE-safe deduction and memoized instantiation.

Refused by the checker, by name: incomparable function-template partial ordering,
block-scope linkage specifications, coroutines, the standard library.

## Programs

`xcc -o`, `-c` and `--exe` take `.cpp`, `.cc`, `.cxx`, `.C` or `.ii` files
beside C files: the unit is preprocessed, parsed and checked, and what `main`
(or all TU functions and `.init_array` constructors in `-c` standalone object
mode via `cbcaot --tu-obj`) and static initializers reach is lowered through
the shared IR (`../ir.md`) on 32-bit and 64-bit targets. Lowering supports
IEEE `float`/`double`, target-derived 16-byte `long double` (x87 `f80` on x86,
IEEE `f128` elsewhere), endian-aware `__int128`, Itanium C++ ABI symbol
export and pointer-to-member-functions, lambdas with captures, guarded
dynamic initializers of static locals, variadic functions (`__xcc_va_area`),
`goto`, `new`/`delete`/`try`/`catch`/`throw` in host mode, GNU builtins
(`__builtin_bswap*`, `__builtin_rotate*`, carry/overflow/atomic builtins),
and selected inline `asm` forms (`nop`, `.p2align`, `pause`, `trap`, `rdtsc`,
`cpuid`, `xgetbv`). Global `extern "C"` and external C++ function
declarations resolve against C units, the built-in C library, or host calls
with ELF relocations. Extended floating types, `_Complex`, `dynamic_cast`,
other inline `asm`, unimplemented builtins, `<=>`, non-host `new`/`delete`/
`throw`, external calls returning a register-class aggregate with more than
8 arguments, and undefined non-host functions are refused by name during
lowering.

## Test

`ctest -R '^xcc_cxx_'` (`tests/xcc/cxx/`): the parser's trees in
`xcc_cxx_tree` and refusals in `xcc_cxx_refuse`; the checker's accepted units in
`xcc_cxx_accept`, errors in `xcc_cxx_reject` and refusals in
`xcc_cxx_unchecked`; `xcc_cxx_mangle` checks Itanium, MSVC and Embarcadero/Borland
symbol mangling (`cxxcheck --mangle=itanium|msvc|msvc32|borland` and
`--mangle-selftest`); `xcc_cxx_run` compiles and runs `.cpp` programs through
`xcc -o`, compares passing ones with the host C++ compiler (`-std=c++23`),
and checks refusals. `ok.cpp`, `bad.cpp` and `unchk.cpp` hold one unit after
each `//--` line.
