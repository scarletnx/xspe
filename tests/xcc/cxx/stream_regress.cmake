# SPDX-License-Identifier: GPL-3.0-or-later
# stream_regress.cmake: regression tests for C++26 stream lexing, parse-time folding/pruning,
# lazy body AST reclamation, extended float mangling, and lowering refusals.
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}")

function(check_cxx name expect_rc match_re src)
    set(f "${OUT}/${name}.cpp")
    file(WRITE "${f}" "${src}\n")
    execute_process(COMMAND "${CXXCHECK}" -t x86_64-sysv "${f}"
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
    set(all "${out}${err}")
    if(expect_rc STREQUAL "0")
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "xcc_cxx_stream_regress(${name}): expected rc=0, got ${rc}:\n${all}")
        endif()
    else()
        if(rc EQUAL 0)
            message(FATAL_ERROR "xcc_cxx_stream_regress(${name}): expected nonzero rc, got 0:\n${all}")
        endif()
    endif()
    if(NOT match_re STREQUAL "" AND NOT all MATCHES "${match_re}")
        message(FATAL_ERROR "xcc_cxx_stream_regress(${name}): output did not match '${match_re}':\n${all}")
    endif()
endfunction()

function(check_xcc_run name expect_status src)
    set(f "${OUT}/${name}.cpp")
    set(bin "${OUT}/${name}")
    file(WRITE "${f}" "${src}\n")
    execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -o "${bin}" "${f}"
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc_cxx_stream_regress(${name}): xcc failed (${rc}):\n${out}${err}")
    endif()
    execute_process(COMMAND "${bin}" RESULT_VARIABLE st OUTPUT_VARIABLE ro ERROR_VARIABLE re TIMEOUT 60)
    if(NOT st EQUAL expect_status)
        message(FATAL_ERROR "xcc_cxx_stream_regress(${name}): expected exit ${expect_status}, got ${st}:\n${ro}${re}")
    endif()
endfunction()

function(check_xcc_refuse name match_re src)
    set(f "${OUT}/${name}.cpp")
    set(bin "${OUT}/${name}")
    file(WRITE "${f}" "${src}\n")
    execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -o "${bin}" "${f}"
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
    set(all "${out}${err}")
    if(rc EQUAL 0)
        message(FATAL_ERROR "xcc_cxx_stream_regress(${name}): expected xcc refusal, got rc=0:\n${all}")
    endif()
    if(NOT all MATCHES "${match_re}")
        message(FATAL_ERROR "xcc_cxx_stream_regress(${name}): refusal did not match '${match_re}':\n${all}")
    endif()
endfunction()

# 1. Local class with member function inside lazy-parsed body (cxxcheck + xcc run)
set(src_local_cls "
int f(int v) {
    struct Local {
        int x;
        int get() const { return x + 2; }
    };
    Local a{v};
    return a.get();
}
int main() { return f(40); }
")
check_cxx(local_cls 0 "" "${src_local_cls}")

# 2. const class prvalue lowering + deleted copy ctor rejection on lvalue
set(src_const_prval "
struct S { int a; int b; };
const S make(int x) { S s{x, x + 1}; return s; }
int main() { S r = make(16); return r.b; }
")
check_cxx(const_prval 0 "" "${src_const_prval}")
check_cxx(deleted_copy 1 "deleted" "
struct NoCopy {
    int x;
    NoCopy() : x(1) {}
    NoCopy(const NoCopy&) = delete;
};
NoCopy g(NoCopy& a) { return a; }
")

# 3. constexpr NTTP (+x-var+ in eval-const)
check_cxx(constexpr_nttp 0 "" "
constexpr int K = 7;
template<int N> struct Box { static constexpr int v = N; };
static_assert(Box<K>::v == 7);
")

# 4. -1LL < 1UL usual arithmetic conversion in parse-time constant folding
check_cxx(ll_ul_fold 0 "" "
static_assert(!(-1LL < 1UL));
static_assert((-1LL + 1UL) == 0ULL);
")

# 5. Folded expression 1 - 1 must not be accepted as a null pointer constant
check_cxx(null_ptr_ok 0 "" "int *p = 0;")
check_cxx(null_ptr_fold_bad 1 "no conversion" "int *p = 1 - 1;")
check_cxx(null_ptr_unary_bad 1 "no conversion" "int *p = +0;")

# 6. Compacted raw-braced list (>64 tokens = 36 numbers) target & element type checks
set(nums "1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36")
check_cxx(raw_braced_ok 0 "" "int a[40] = {${nums}};")
check_cxx(raw_braced_scalar_bad 1 "error:" "int x = {${nums}};")
check_cxx(raw_braced_ptr_bad 1 "error:" "int *p[40] = {${nums}};")
check_cxx(raw_braced_struct_bad 1 "error:" "struct Small { int a; }; Small s = {${nums}};")

# 7. Extended floating type Itanium mangling (no fallback to 'i')
set(f_mng "${OUT}/ext_float_mangle.cpp")
file(WRITE "${f_mng}" "void ef(_Float16, __bf16, _Float32, _Float64, _Float32x, _Float64x, __float128);\n")
execute_process(COMMAND "${CXXCHECK}" -t x86_64-sysv --mangle=itanium "${f_mng}"
    OUTPUT_VARIABLE mout ERROR_VARIABLE merr RESULT_VARIABLE mrc TIMEOUT 60)
if(NOT mrc EQUAL 0 OR NOT "${mout}${merr}" MATCHES "_Z2efDF16_DF16bDF32_DF64_DF32xDF64xg")
    message(FATAL_ERROR "xcc_cxx_stream_regress(ext_float_mangle): rc=${mrc}, got:\n${mout}${merr}")
endif()

# 8. Unparenthesised folded binary expr inside fold-expression refused
check_cxx(fold_expr_bad 1 "fold" "int f(int a) { return (a + ... + 1 + 2); }")

# 8b. Issue #5164: C++20 constraints on class, alias, and variable templates (+ partial specs, deduction, __is_constructible)
check_cxx(i5164_class_tparam_ok 0 "" "
template<class T> concept Integral = __is_integral(T);
template<Integral T> struct Box { T x; };
template<class T> requires (__is_integral(T)) struct ReqBox { T x; };
template<Integral T> using IntPtr = T*;
template<class T> requires (__is_integral(T)) using ReqPtr = T*;
template<Integral T> constexpr int ivar = sizeof(T);
Box<int> b{1};
ReqBox<long> rb{2};
IntPtr<int> ip = 0;
ReqPtr<short> rp = 0;
static_assert(ivar<int> == sizeof(int));
static_assert(requires { typename Box<int>; });
static_assert(!requires { typename Box<double>; });
static_assert(requires { typename ReqBox<int>; });
static_assert(!requires { typename ReqBox<double>; });
static_assert(requires { typename IntPtr<int>; });
static_assert(!requires { typename IntPtr<double>; });
static_assert(requires { typename ReqPtr<int>; });
static_assert(!requires { typename ReqPtr<double>; });
")
check_cxx(i5164_class_tparam_bad 1 "template argument that does not fit" "
template<class T> concept Integral = __is_integral(T);
template<Integral T> struct Box { T x; };
Box<double> b;
")
check_cxx(i5164_class_tparam_ptr_bad 1 "template argument that does not fit" "
template<class T> concept Integral = __is_integral(T);
template<Integral T> struct Box { T x; };
Box<double> *p = 0;
")
check_cxx(i5164_class_requires_bad 1 "template argument that does not fit" "
template<class T> requires (__is_integral(T)) struct ReqBox { T x; };
ReqBox<double> rb;
")
check_cxx(i5164_alias_tparam_bad 1 "template argument that does not fit" "
template<class T> concept Integral = __is_integral(T);
template<Integral T> using IntPtr = T*;
IntPtr<double> p = 0;
")
check_cxx(i5164_alias_requires_bad 1 "template argument that does not fit" "
template<class T> requires (__is_integral(T)) using ReqPtr = T*;
ReqPtr<double> p = 0;
")
check_cxx(i5164_var_tparam_bad 1 "template argument that does not fit" "
template<class T> concept Integral = __is_integral(T);
template<Integral T> constexpr int ivar = 1;
int k = ivar<double>;
")
check_cxx(i5164_partial_deduct_traits 0 "" "
template<class T> struct Box { T v; };
template<class T> struct Match { static constexpr int k = 0; };
template<class T> struct Match<Box<T>> { static constexpr int k = 1; };
template<class R, class A> struct Match<R(A)> { static constexpr int k = 2; };
template<class T, unsigned long N> struct Match<T[N]> { static constexpr int k = 3; };
static_assert(Match<int>::k == 0 && Match<Box<int>>::k == 1 && Match<int(double)>::k == 2 && Match<int[5]>::k == 3);
template<class...> using void_t = void;
template<class T, class = void> struct HasType { static constexpr int v = 0; };
template<class T> struct HasType<T, void_t<typename T::type>> { static constexpr int v = 1; };
struct WithT { using type = int; };
struct NoT {};
static_assert(HasType<WithT>::v == 1 && HasType<NoT>::v == 0);
template<class T> constexpr int dbox(Box<T>) { return 1; }
template<class T> constexpr int dbox(T) { return 0; }
template<class R, class A> constexpr int dfn(R (*)(A)) { return 1; }
template<class T> constexpr int dfn(T) { return 0; }
template<class T, unsigned long N> constexpr int darr(T (&)[N]) { return (int)N; }
template<class T> constexpr int darr(T&) { return 0; }
int sample_fn(double);
int sample_arr[6];
static_assert(dbox(Box<int>{1}) == 1 && dfn(&sample_fn) == 1 && darr(sample_arr) == 6);
struct C3 { C3(int); C3(int, int, int); };
static_assert(__is_constructible(C3, int) && !__is_constructible(C3, int, int) && __is_constructible(C3, int, int, int));
static_assert(!__is_constructible(C3));
")

# 9. xcc execution & lowering refusals (when XCC and CBCAOT are provided)
if(XCC AND CBCAOT)
    check_xcc_run(run_local_cls 42 "${src_local_cls}")
    check_xcc_run(run_const_prval 17 "${src_const_prval}")
    check_xcc_refuse(refuse_dyncast "dynamic_cast" "
struct B { virtual ~B() {} };
struct D : B {};
int main() { B b; D *d = dynamic_cast<D*>(&b); return d != 0; }
")
    check_xcc_refuse(refuse_extfloat "128-bit integer or long double" "
int main() { _Float16 x = 0; return (int)x; }
")
    check_xcc_refuse(refuse_complex "128-bit integer or long double" "
int main() { _Complex double z = 0; return 0; }
")
    check_xcc_refuse(refuse_asm "inline asm" "
int main() { asm(\"wrmsr\"); return 0; }
")
    check_xcc_run(run_make_int_seq 6 "
template<class T, T... Is> struct iseq { static constexpr T sum = (0 + ... + Is); };
using S = __make_integer_seq<iseq, int, 4>;
int main() { asm(\"nop\"); asm(\".p2align 4\"); return S::sum; }
")
    check_xcc_run(run_braced_idx 42 "
struct Pair { int a; int b; };
struct Map { int v; int &operator[](Pair p) { v = p.a + p.b; return v; } };
int main() { Map m{0}; ++m[{20, 21}]; return m.v; }
")
    check_xcc_run(run_rotl_tt 42 "
template<class T> struct Box { static constexpr int val = 40; };
template<template<class> class H, class C> int pick(C) { return H<C>::val; }
int main() {
  unsigned long long x = __builtin_rotateleft64(1ULL, 1);
  return pick<Box>(0) + (int)x;
}
")
    check_xcc_run(run_pmf_call 42 "
struct S {
  int base;
  int a(int x) { return base + x; }
  int b(int x) { return base - x; }
};
int main() {
  S s{40};
  int (S::*fn)(int) = (s.base > 0) ? &S::a : &S::b;
  if (!fn) return 1;
  return (s.*fn)(2);
}
")
    check_xcc_run(run_defarg_subobj 42 "
struct Sub { int v; Sub(int x = 42) : v(x) {} };
struct Outer { Sub s; };
int main() { Outer o; return o.s.v; }
")
    check_xcc_run(run_ldouble 42 "
struct U { template<class D = int> U() : v(20) {} int v; };
struct W { U u; };
int main() {
  W w;
  long double a = -20.0L;
  if (!__builtin_signbit(a)) return 1;
  a = -a;
  if (__builtin_isnan(a) || !__builtin_isfinite(a)) return 2;
  unsigned long long c1 = 0, b1 = 0;
  unsigned long long s = __builtin_addcll(~0ULL, 1ULL, 0ULL, &c1);
  unsigned long long d = __builtin_subcll(0ULL, 1ULL, 0ULL, &b1);
  if (s != 0ULL || c1 != 1ULL || d != ~0ULL || b1 != 1ULL) return 3;
  return w.u.v + (int)a + (int)c1 + (int)b1;
}
")
    # 10. Direct 9-arg hcall returning 16B register-pair aggregate (passes args 8+ via va area so r8 holds result ptr)
    set(f_hagg9 "${OUT}/run_hcall_agg9.cpp")
    set(o_hagg9 "${OUT}/run_hcall_agg9.o")
    file(WRITE "${f_hagg9}" "
struct Pair16 { long a; long b; };
extern \"C\" Pair16 ext9(int, int, int, int, int, int, int, int, int);
int main() { Pair16 s = ext9(1, 2, 3, 4, 5, 6, 7, 8, 9); return (int)(s.a - s.b); }
")
    execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c "${f_hagg9}" -o "${o_hagg9}"
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc_cxx_stream_regress(run_hcall_agg9): compile failed (${rc}):\n${out}${err}")
    endif()
    if(CC)
        set(f_hagg9_c "${OUT}/run_hcall_agg9_ext.c")
        set(b_hagg9 "${OUT}/run_hcall_agg9")
        file(WRITE "${f_hagg9_c}" "
struct Pair16 { long a; long b; };
struct Pair16 ext9(int a1, int a2, int a3, int a4, int a5, int a6, int a7, int a8, int a9) {
  struct Pair16 r;
  r.a = a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + 10;
  r.b = a9 + 4;
  return r;
}
")
        execute_process(COMMAND "${CC}" -no-pie "${o_hagg9}" "${f_hagg9_c}" -o "${b_hagg9}"
            COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${b_hagg9}" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "xcc_cxx_stream_regress(run_hcall_agg9): expected 42, got ${st}")
        endif()
    endif()
    # 11. Pre-preprocessed .ii C++ input
    set(f_ii "${OUT}/ii_input.ii")
    set(bin_ii "${OUT}/ii_input")
    file(WRITE "${f_ii}" "int main() { return 42; }\n")
    execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -o "${bin_ii}" "${f_ii}"
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc_cxx_stream_regress(ii_input): xcc failed (${rc}):\n${out}${err}")
    endif()
    execute_process(COMMAND "${bin_ii}" RESULT_VARIABLE st OUTPUT_VARIABLE ro ERROR_VARIABLE re TIMEOUT 60)
    if(NOT st EQUAL 42)
        message(FATAL_ERROR "xcc_cxx_stream_regress(ii_input): expected exit 42, got ${st}:\n${ro}${re}")
    endif()
    # 12. --tu-obj (-c) memcpy of 8 bytes from static global & string literal must preserve CBCREL01 relocations
    if(CC)
        set(f_tu "${OUT}/tu_memcpy.cpp")
        set(o_tu "${OUT}/tu_memcpy.o")
        set(f_drv "${OUT}/tu_memcpy_drv.c")
        set(bin_tu "${OUT}/tu_memcpy")
        file(WRITE "${f_tu}" "
extern \"C\" void *memcpy(void *, const void *, unsigned long);
static const char g_src[8] = {'X','S','P','E','5','5','3','8'};
extern \"C\" void copy_global(char *dst) { memcpy(dst, g_src, 8); }
extern \"C\" void copy_lit(char *dst) { memcpy(dst, \"ABCDEFGH\", 8); }
")
        file(WRITE "${f_drv}" "
#include <string.h>
extern void copy_global(char *dst);
extern void copy_lit(char *dst);
int main(void) {
    char a[8] = {0}, b[8] = {0};
    copy_global(a);
    copy_lit(b);
    if (memcmp(a, \"XSPE5538\", 8) != 0) return 1;
    if (memcmp(b, \"ABCDEFGH\", 8) != 0) return 2;
    return 0;
}
")
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c "${f_tu}" -o "${o_tu}"
            OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "xcc_cxx_stream_regress(tu_memcpy): xcc -c failed (${rc}):\n${out}${err}")
        endif()
        execute_process(COMMAND "${CC}" "${f_drv}" "${o_tu}" -o "${bin_tu}"
            OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "xcc_cxx_stream_regress(tu_memcpy): link failed (${rc}):\n${out}${err}")
        endif()
        execute_process(COMMAND "${bin_tu}" RESULT_VARIABLE st OUTPUT_VARIABLE ro ERROR_VARIABLE re TIMEOUT 60)
        if(NOT st EQUAL 0)
            message(FATAL_ERROR "xcc_cxx_stream_regress(tu_memcpy): expected exit 0, got ${st}:\n${ro}${re}")
        endif()
    endif()
    check_xcc_run(run_default_copy_div 42 "
struct Inner {
  int x;
  Inner(int v = 0) : x(v) {}
  Inner(const Inner &o) : x(o.x + 1) {}
  Inner &operator=(const Inner &o) { x = o.x + 2; return *this; }
};
struct Box {
  Inner in;
  Box(int v) : in(v) {}
  Box(const Box &) = default;
  Box &operator=(const Box &) = default;
  ~Box() = default;
};
int main() {
  Box a(39);
  Box b(a);
  Box c(0);
  c = b;
  return c.in.x;
}
")
    check_xcc_run(run_virtual_vtable 42 "
extern \"C\" void __cxa_pure_virtual() {}
struct Base {
  int k;
  Base(int v) : k(v) {}
  virtual ~Base() = default;
  virtual int pure(int x) const = 0;
  virtual int add(int x) const { return k + x; }
};
struct Derived : Base {
  int m;
  Derived(int v, int w) : Base(v), m(w) {}
  int pure(int x) const override { return k + m + x; }
  int add(int x) const override { return k + m * x; }
};
int invoke(const Base &b) {
  return b.pure(2) + b.Base::add(0);
}
int main() {
  if (sizeof(Base) < sizeof(void*) + sizeof(int)) return 1;
  Derived d(10, 20);
  return invoke(d);
}
")
    check_xcc_run(run_lambda_fnptr_explspec 42 "
template<class T> struct Meta { static int get(); };
template<> inline int Meta<int>::get() { return 30; }
int apply(int (*fn)(int), int v) { return fn(v); }
int main() {
  int (*fp)(int) = [](int x) { return x + 2; };
  return Meta<int>::get() + apply(fp, 10);
}
")
    check_xcc_run(run_multi_inherit_ebo 42 "
struct Empty1 {};
struct Empty2 {};
struct Header { long a; long b; Header(long x, long y) : a(x), b(y) {} };
struct Impl : Empty1, Empty2, Header {
  Impl(long x, long y) : Empty1(), Empty2(), Header(x, y) {}
};
struct A { long x; A(long v) : x(v) {} };
struct B { long y; B(long v) : y(v) {} };
struct C : A, B { long z; C(long a, long b, long c) : A(a), B(b), z(c) {} };
long read_b(const B *p) { return p ? p->y : -1; }
int main() {
  if (sizeof(Impl) != 16 || alignof(Impl) != 8) return 1;
  Impl im(10, 12);
  if (im.a != 10 || im.b != 12) return 2;
  C c(5, 15, 22);
  const B *bp = &c;
  const C *cp = static_cast<const C*>(bp);
  const B *null_b = static_cast<const B*>(static_cast<const C*>(nullptr));
  if (read_b(null_b) != -1) return 3;
  return (int)(im.a + im.b + read_b(bp) + cp->x);
}
")
    check_xcc_run(run_ebo_union_move 42 "
struct EmptyTag {};
struct OptBase {
  union Storage {
    EmptyTag empty;
    unsigned long long val;
    Storage() : empty{} {}
    Storage(unsigned long long v) : val(v) {}
  } storage;
  bool engaged;
  OptBase(unsigned long long v) : storage(v), engaged(true) {}
};
struct Opt : OptBase, EmptyTag {
  Opt(unsigned long long v) : OptBase(v), EmptyTag() {}
};
struct Noisy {
  int st;
  Noisy() : st(1) {}
  Noisy(Noisy &&o) : st(2) { o.st = 10; }
  Noisy(const Noisy &) : st(3) {}
};
int main() {
  Opt o(0x3fffULL);
  if (o.storage.val != 0x3fffULL || !o.engaged) return 1;
  Noisy n;
  auto fn = [m = static_cast<Noisy&&>(n)]() { return m.st; };
  if (n.st != 10 || fn() != 2) return 2;
  return 42;
}
")
    check_xcc_run(run_nua_and_implicit_vdtor 42 "
struct Del {};
struct HeadDel { [[__no_unique_address__]] Del d; };
struct TupleTail : private HeadDel {};
struct HeadPtr { void *p; };
struct TuplePair : public TupleTail, private HeadPtr {
  TuplePair(void *v) { p = v; }
  void *get() const { return p; }
};
struct Counter {
  int *out;
  Counter(int *o) : out(o) {}
  ~Counter() { *out += 42; }
};
struct Base {
  virtual ~Base() = default;
};
struct Derived : Base {
  Counter c;
  Derived(int *o) : c(o) {}
};
struct NodeBase { NodeBase *r; };
template<typename T> struct Node : NodeBase { T v; };
template<typename T> struct Tree {
  static Node<T>* right(NodeBase *p) { return static_cast<Node<T>*>(p->r); }
  static const Node<T>* right(const NodeBase *p) { return static_cast<const Node<T>*>(p->r); }
  static Node<T>* step(Node<T> *n) { return right(n); }
};
template<typename T> struct Box {
  Counter c;
  Box(int *o) : c(o) {}
  ~Box();
};
template<typename T> Box<T>::~Box() = default;
namespace ns_fn {
  int helper();
  inline int call_helper() {
    int helper();
    return helper();
  }
  int helper() { return 5; }
}
int main() {
  if (sizeof(TuplePair) != sizeof(void*)) return 1;
  int x = 7;
  TuplePair tp(&x);
  TuplePair tp2(nullptr);
  if (tp.get() != &x) return 2;
  if (*(void**)&tp != &x) return 3;
  // Empty base assignment must not clobber byte 0 of sibling pointer at offset 0
  static_cast<TupleTail&>(tp) = static_cast<TupleTail&>(tp2);
  if (tp.get() != &x) return 4;
  Node<int> n{};
  if (Tree<int>::step(&n) != nullptr) return 5;
  int destroyed = 0;
  {
    Derived d(&destroyed);
    Box<int> b(&destroyed);
    Base *bp = &d;
    (void)bp;
  }
  if (destroyed != 84) return 6;
  return ns_fn::call_helper() + 37;
}
")
    check_xcc_run(run_move_assign_ctad_eq_pack 42 "
struct Impl {
  int *p;
  Impl(int *v = nullptr) : p(v) {}
  Impl& operator=(Impl &&o) { p = o.p; o.p = nullptr; return *this; }
};
struct Data : Impl {
  using Impl::Impl;
  Data& operator=(Data &&) = default;
};
struct Ptr {
  Data d;
  Ptr(int *v = nullptr) : d(v) {}
  Ptr& operator=(Ptr &&) = default;
};
struct DefComp { int operator()() const { return 10; } };
template<typename F = DefComp>
struct Barrier {
  int n;
  F f;
  Barrier(int expected, F comp = F()) : n(expected), f(comp) {}
  int run() const { return n + f(); }
};
struct Id {
  unsigned int v;
  constexpr auto operator<=>(const Id &) const noexcept = default;
};
struct Allocator {
  template<typename... Ts>
  int alloc(Ts&&... xs) { return (int)sizeof...(xs); }
};
template<typename... Ts>
int fwd_alloc(Allocator &a, Ts&&... xs) {
  return a.alloc<Ts...>(static_cast<Ts&&>(xs)...);
}
struct Sv {
  unsigned long len;
  const char *s;
  constexpr Sv(const char *p) : len(__builtin_strlen(p)), s(p) {}
  constexpr Sv(const Sv &) = default;
  constexpr char operator[](unsigned long i) const { return s[i]; }
};
constexpr int tag_sum(Sv sv) { return (int)sv.len + (sv[0] == 'T' ? 10 : 0); }
static_assert(tag_sum(\"TSTA\") == 14);
int main() {
  int x = 1;
  Ptr p, q(&x);
  p = static_cast<Ptr&&>(q);
  if (p.d.p != &x || q.d.p != nullptr) return 1;
  Barrier b(3);
  if (b.run() != 13) return 2;
  Id a{7}, c{7}, d{8};
  if (!(a == c) || (a == d)) return 3;
  Allocator al;
  int v = 5;
  if (fwd_alloc(al, v) != 1) return 4;
  return 42;
}
")
    check_xcc_run(run_bitfield_vbase_align_inline 42 "
struct Bf {
  unsigned long long marked : 1;
  unsigned long long type   : 2;
  unsigned long long block  : 9;
  unsigned long long page   : 45;
  unsigned long long block2 : 7;
  Bf(bool m, unsigned int t, unsigned short b, unsigned long long p)
    : marked((unsigned long long)m & 1ULL),
      type((unsigned long long)t & 3ULL),
      block((unsigned long long)b & 0x1FFULL),
      page((p >> 12) & ((1ULL << 45) - 1)),
      block2(((unsigned long long)b >> 9) & 0x7FULL) {}
};
struct Dur {
  long long r;
  constexpr Dur(long long v = 0) : r(v) {}
  Dur(const Dur &) = default;
  ~Dur() = default;
};
static_assert(__is_trivially_destructible(Dur));
static_assert(__is_trivially_copyable(Dur));
struct VBase {
  long long magic;
  VBase() : magic(1234) {}
  explicit operator bool() const { return magic == 1234; }
};
struct Mid : virtual public VBase {
  long long pad;
  Mid() : pad(7) {}
};
static unsigned long long dyn_seed() { return 4096ULL; }
constexpr unsigned long long ctz_val(unsigned long long x) {
  unsigned long long n = 0;
  while (x && ((x & 1ULL) == 0ULL)) { x >>= 1; ++n; }
  return n;
}
inline const unsigned long long g_page = dyn_seed();
inline const unsigned long long g_bits = ctz_val(g_page);
const unsigned long long g_entries = g_page / 8;
int main() {
  Bf bf(false, 1, 0x305, 0x12345000ULL);
  if (bf.marked != 0 || bf.type != 1 || bf.block != 0x105 || bf.block2 != 1 || bf.page != 0x12345ULL) return 1;
  bf.type = 2;
  if (bf.type != 2 || bf.block != 0x105) return 2;
  alignas(16) unsigned long long aligned_buf[2] = {1, 2};
  if (((unsigned long long)&aligned_buf & 15ULL) != 0ULL) return 3;
  Mid m;
  if (!m) return 4;
  VBase *vb = &m;
  if (vb->magic != 1234) return 5;
  if (g_page != 4096ULL || g_bits != 12ULL || g_entries != 512ULL) return 6;
  return 42;
}
")
    check_xcc_run(run_hidden_friend_decl 42 "
namespace adl_only { void pick() = delete; }
namespace ns {
  enum class Code { ok = 42 };
  int pick(Code c) { return (int)c; }
  struct Tag {
    int v;
    friend bool operator==(const Tag &a, const Tag &b);
    friend bool operator!=(const Tag &a, const Tag &b) { return !(a == b); }
  };
  bool operator==(const Tag &a, const Tag &b) { return a.v == b.v; }
}
int main() {
  ns::Tag x{7}, y{8}, z{7};
  if (x != z) return 1;
  if (!(x != y)) return 2;
  using adl_only::pick;
  return pick(ns::Code::ok);
}
")
    check_xcc_run(run_inherited_vbase_layout 42 "
static int g_vb_ctor = 0, g_vb_dtor = 0;
struct VBase {
  long magic;
  long pad[3];
  VBase() : magic(1234) { ++g_vb_ctor; }
  ~VBase() { ++g_vb_dtor; }
};
struct Stream : virtual public VBase {
  long gcount;
  Stream() : gcount(77) { this->magic += 10; }
  ~Stream() { gcount = 0; }
};
struct FileStream : public Stream {
  long buf[4];
  FileStream() : Stream() { buf[0] = 99; this->magic += 100; }
  ~FileStream() { buf[0] = 0; }
};
int main() {
  {
    FileStream f;
    Stream *sp = &f;
    VBase *vp = sp;
    if (sp->gcount != 77) return 1;
    if (f.buf[0] != 99) return 2;
    if (vp->magic != 1344) return 3;
    if ((char *)&f.gcount - (char *)&f != (long)sizeof(void *)) return 4;
    if ((char *)&f.buf[0] - (char *)&f != (long)(2 * sizeof(void *))) return 5;
    if ((char *)vp - (char *)&f != (long)(6 * sizeof(void *))) return 6;
    if (g_vb_ctor != 1) return 7;
  }
  if (g_vb_dtor != 1) return 8;
  return 42;
}
")
    check_xcc_run(run_vbase_secondary_vtable 42 "
struct Basic {
  int val;
  Basic(int v) : val(v) {}
  virtual ~Basic() = default;
  virtual bool switchable() const { return false; }
  virtual int read_val(int bonus) const { return val + bonus; }
};
struct Switch : virtual public Basic {
  bool use_global;
  int custom;
  Switch(int g, int c) : Basic(g), use_global(false), custom(c) {}
  bool switchable() const override final { return true; }
  int read_val(int bonus) const override final { return (use_global ? val : custom) + bonus; }
};
int main() {
  Switch s(10, 35);
  Basic *bp = &s;
  if (!bp->switchable()) return 1;
  if (bp->read_val(7) != 42) return 2;
  s.use_global = true;
  if (bp->read_val(5) != 15) return 3;
  return bp->read_val(32);
}
")
    check_xcc_run(run_batch13_cxx_features 42 "
namespace std {
  template<class T> struct tuple_size;
  template<class T, T v> struct integral_constant { static constexpr T value = v; };
}
template<class T> struct Box { T v; };
template<class T>
struct Proxy {
private:
  int packed;
public:
  Proxy(int a, int b) : packed(a * 100 + b) {}
  template<unsigned long N> int get() const { return N == 0 ? packed / 100 : packed % 100; }
};
namespace std {
  template<class T> struct tuple_size<Proxy<T>> : integral_constant<unsigned long, 2> {};
}
namespace myns {
  template<class T> struct Pair {
  private:
    int packed;
  public:
    Pair(int x, int y) : packed(x * 100 + y) {}
    int get_raw() const { return packed; }
  };
  template<unsigned long N, class T> int get(const Pair<T> &p) {
    return N == 0 ? p.get_raw() / 100 : p.get_raw() % 100;
  }
}
namespace std {
  template<class T> struct tuple_size<myns::Pair<T>> : integral_constant<unsigned long, 2> {};
}
struct Holder {
  enum class Axis : unsigned char;
  int dummy;
  alignas(64) void (*cb)(void *);
  int mid;
  alignas(64) Box<long> aligned_box;
  unsigned long get_sz() const { return sizeof(Proxy<int>); }
};
enum class Holder::Axis : unsigned char { X = 1, Y = 2 };
struct Packed { unsigned char a, b, c, d; };
static_assert(__has_unique_object_representations(Packed));
static_assert(__builtin_offsetof(Holder, cb) % 64 == 0);
static_assert(__builtin_offsetof(Holder, aligned_box) % 64 == 0);
struct Vec2 {
  int x, y;
  Vec2 &operator+=(Vec2 o) { x += o.x; y += o.y; return *this; }
};
struct BitWrap {
  unsigned char v;
  operator unsigned char() const { return v; }
};
struct DetectOverload {
  static int fn(int);
  static int fn(double);
};
template<int (*)(int)> struct MatchFn {};
template<class U> constexpr int pick(MatchFn<&U::fn> *, int) { return 1; }
template<class U> constexpr int pick(...) { return 0; }
static_assert(pick<DetectOverload>(0, 0) == 1);
template<class T> T&& my_declval();
template<class T> int take_late(T&&) { return 7; }
template<class E> struct LateHolder {
  template<class X> auto call(X x) -> decltype(take_late(my_declval<Late>())) {
    (void)x; return take_late(Late{});
  }
private:
  struct Late {};
};
template<class T> struct StrLike {
  int len;
  int size() const { return len; }
  int find_it() const;
};
template<class T> int StrLike<T>::find_it() const { return this->size(); }
struct Caller {
  int k;
  int run() {
    auto lam = [this]() { StrLike<int> s{k}; return s.find_it(); };
    return lam();
  }
};
typedef int v4si __attribute__((vector_size(16)));
typedef char v16qi __attribute__((vector_size(16)));
int main() {
  Proxy<int> p{10, 12};
  const auto [pa, pb] = p;
  myns::Pair<int> q{5, 6};
  const auto [qx, qy] = q;
  Vec2 v{1, 2};
  v += {3, 4};
  v4si va = {1, 2, 3, 4}, vb = {1, 9, 3, 8};
  v4si vc = (va == vb);
  v4si vd = __builtin_shufflevector(va, vb, 0, 5, 2, 7);
  v16qi vm = {-1, 0, -1, 0, 0, 0, 0, 0, -1, 0, 0, 0, 0, 0, 0, -1};
  int mask = __builtin_ia32_pmovmskb128(vm);
  Holder h{};
  BitWrap bw{2};
  int sw = 0;
  switch (bw) { case 2: sw = 1; break; default: sw = 0; }
  LateHolder<int> lh;
  Caller cal{3};
  if (h.get_sz() != sizeof(int)) return 1;
  if ((int)Holder::Axis::Y != 2) return 2;
  if (vc[0] != -1 || vc[1] != 0 || vc[2] != -1 || vc[3] != 0) return 3;
  if (vd[0] != 1 || vd[1] != 9 || vd[2] != 3 || vd[3] != 8) return 4;
  if (mask != (1 | 4 | 256 | 32768)) return 5;
  if (sw != 1) return 6;
  if (lh.call(0) != 7) return 7;
  if (cal.run() != 3) return 8;
  // pa+pb=22, qx+qy=11, v.x+v.y=10 -> 22+11+10-1 = 42
  return pa + pb + qx + qy + v.x + v.y - 1;
}
")
    check_xcc_run(run_batch15_cxx_features 42 "
template<class T> struct BaseAtom { T v; operator T() const { return v; } };
template<class T> struct Atom : BaseAtom<T> { using BaseAtom<T>::operator T; };
struct AlignTest {
  int pad;
  alignas(128) Atom<unsigned long> field;
};
static_assert(__builtin_offsetof(AlignTest, field) == 128);

template<class T, T... Vs> struct int_seq {};
template<unsigned long... Is> using idx_seq = int_seq<unsigned long, Is...>;
template<class A> constexpr int sum_seq(const A&, idx_seq<>) { return 0; }
template<class A, unsigned long I0, unsigned long... Is>
constexpr int sum_seq(const A& a, idx_seq<I0, Is...>) {
  return (int)I0 + sum_seq(a, idx_seq<Is...>{});
}
static_assert(sum_seq(0, idx_seq<1, 2, 3, 4>{}) == 10);

struct AbbrHost {
  bool decl_only(int& x, auto&& cb);
  int add_one(auto x) const { return (int)x + 1; }
};

namespace adlns {
  template<class F> int run_init(F&& f) { return f(); }
  template<class T> struct Outer {
    int go() { return run_init(Inner{}); }
    struct Inner { typedef T val_t; int operator()() const { return 11; } };
  };
}

namespace std {
  template<class T> struct initializer_list {
  private:
    const T* p; unsigned long n;
  public:
    const T* begin() const { return p; }
    const T* end() const { return p + n; }
  };
  template<class T> T my_max(initializer_list<T> il) {
    T best = *il.begin();
    for (const T* q = il.begin(); q != il.end(); ++q) if (*q > best) best = *q;
    return best;
  }
}
struct Tracker {
  int unknown;
  int get_best() const { return (std::my_max)({unknown, 7, 19}); }
};

int fn_try_block(int x) try { return x + 3; } catch (...) { return -1; }

struct ImplNoexceptDtor { ~ImplNoexceptDtor() {} };
struct ExplThrowDtor { ~ExplThrowDtor() noexcept(false) {} };
struct HasThrowMember { ExplThrowDtor m; ~HasThrowMember() {} };
template<class T> T& my_declval() noexcept;
static_assert(noexcept(my_declval<ImplNoexceptDtor>().~ImplNoexceptDtor()));
static_assert(!noexcept(my_declval<ExplThrowDtor>().~ExplThrowDtor()));
static_assert(!noexcept(my_declval<HasThrowMember>().~HasThrowMember()));

typedef short v8hi __attribute__((vector_size(16)));
typedef int v4si __attribute__((vector_size(16)));
typedef unsigned char v16qu __attribute__((vector_size(16)));
int main() {
  AbbrHost ah;
  adlns::Outer<int> o;
  Tracker tr{5};
  v8hi a = {1, 2, 3, 4, -5, 6, 7, 8};
  v8hi b = {10, 20, 30, 40, 2, 3, 1, 1};
  v4si m = __builtin_ia32_pmaddwd128(a, b);
  // m = {50, 250, 8, 15}
  v8hi hi0 = {16384, -16384, 32767, 0, 0, 0, 0, 0};
  v8hi hi1 = {16384, 16384, 2, 0, 0, 0, 0, 0};
  v8hi mh = __builtin_ia32_pmulhw128(hi0, hi1);
  // mh = {4096, -4096, 0, ...}
  v4si s = __builtin_ia32_psradi128(m, 1);
  // s = {25, 125, 4, 7}
  v4si sh = __builtin_ia32_pshufd(s, 0x4e);
  // sh = {4, 7, 25, 125}
  v8hi p0 = {-10, 0, 50, 300, 1, 2, 3, 4};
  v8hi p1 = {5, 6, 7, 8, 9, 10, 11, 260};
  v16qu pk = __builtin_ia32_packuswb128(p0, p1);
  if (m[0] != 50 || m[1] != 250 || m[2] != 8 || m[3] != 15) return 1;
  if (mh[0] != 4096 || mh[1] != -4096 || mh[2] != 0) return 6;
  if (s[0] != 25 || s[1] != 125 || s[2] != 4 || s[3] != 7) return 2;
  if (pk[0] != 0 || pk[2] != 50 || pk[3] != 255 || pk[15] != 255) return 3;
  if (sh[0] != 4 || sh[1] != 7 || sh[2] != 25 || sh[3] != 125) return 4;
  if (tr.get_best() != 19) return 5;
  if (fn_try_block(7) != 10) return 7;
  // ah.add_one(30)=31 + o.go()=11 -> 42
  return ah.add_one(30) + o.go();
}
")
    # 11. -c TU: static function pointer passed to host C caller + constexpr char[] + dynamic new T[n]()
    if(CMAKE_C_COMPILER AND UNIX AND NOT APPLE AND CMAKE_SYSTEM_PROCESSOR MATCHES "x86_64|AMD64")
        set(f_cb "${OUT}/tu_static_cb.cpp")
        set(o_cb "${OUT}/tu_static_cb.o")
        set(c_cb "${OUT}/tu_static_cb_main.c")
        set(bin_cb "${OUT}/tu_static_cb_bin")
        file(WRITE "${f_cb}" "
extern \"C\" void register_cb(int (*fn)(void));
constexpr char kMsg[] = \"hello \" \"world\";
static int run_cb() {
  int cnt = 20;
  unsigned char *p = new unsigned char[cnt]();
  int z = 0;
  for (int i = 0; i < cnt; ++i) { z += p[i]; p[i] = (unsigned char)i; }
  int s2 = 0;
  for (int i = 0; i < cnt; ++i) s2 += p[i];
  delete[] p;
  if (z != 0 || s2 != 190) return -1;
  int sum = 0;
  for (int i = 0; i < (int)(sizeof(kMsg) - 1); ++i) sum += kMsg[i];
  return sum;
}
struct Reg { Reg() { register_cb(&run_cb); } };
static Reg g_reg;
")
        file(WRITE "${c_cb}" "
#include <stdlib.h>
void *_Znam(unsigned long n) { return malloc(n); }
void _ZdaPv(void *p) { free(p); }
static int (*saved_fn)(void);
void register_cb(int (*fn)(void)) { saved_fn = fn; }
int main(void) {
  if (!saved_fn) return 1;
  int got = saved_fn();
  const char *s = \"hello world\";
  int want = 0;
  for (int i = 0; s[i]; ++i) want += s[i];
  return got == want ? 0 : 2;
}
")
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${o_cb}" "${f_cb}"
                        RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err TIMEOUT 60)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "xcc_cxx_stream_regress(tu_static_cb): compile failed (${rc}):\n${out}${err}")
        endif()
        execute_process(COMMAND "${CMAKE_C_COMPILER}" -no-pie "${c_cb}" "${o_cb}" -o "${bin_cb}"
                        RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err TIMEOUT 60)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "xcc_cxx_stream_regress(tu_static_cb): link failed (${rc}):\n${out}${err}")
        endif()
        execute_process(COMMAND "${bin_cb}" RESULT_VARIABLE st OUTPUT_VARIABLE ro ERROR_VARIABLE re TIMEOUT 60)
        if(NOT st EQUAL 0)
            message(FATAL_ERROR "xcc_cxx_stream_regress(tu_static_cb): expected exit 0, got ${st}:\n${ro}${re}")
        endif()
        # 12. Two -c TUs with identically named static functions instantiating virtual templates on local lambdas must not collide
        set(f_l1 "${OUT}/tu_lam1.cpp")
        set(f_l2 "${OUT}/tu_lam2.cpp")
        set(o_l1 "${OUT}/tu_lam1.o")
        set(o_l2 "${OUT}/tu_lam2.o")
        set(bin_ll "${OUT}/tu_lam_bin")
        file(WRITE "${f_l1}" "
struct Base { virtual int run() = 0; virtual ~Base() = default; };
template<class F> struct Box : Base { F fn; Box(F f) : fn(f) {} int run() override { return fn(); } };
static int helper_0() { auto lam = []() { return 19; }; Box<decltype(lam)> b(lam); Base *p = &b; return p->run(); }
extern \"C\" int get_tu1() { return helper_0(); }
")
        file(WRITE "${f_l2}" "
struct Base { virtual int run() = 0; virtual ~Base() = default; };
template<class F> struct Box : Base { F fn; Box(F f) : fn(f) {} int run() override { return fn(); } };
static int helper_0() { auto lam = []() { return 23; }; Box<decltype(lam)> b(lam); Base *p = &b; return p->run(); }
extern \"C\" int get_tu1();
extern \"C\" void __cxa_pure_virtual() {}
int main() { return get_tu1() + helper_0(); }
")
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${o_l1}" "${f_l1}"
                        RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err TIMEOUT 60)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "xcc_cxx_stream_regress(tu_lam1): compile failed (${rc}):\n${out}${err}")
        endif()
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${o_l2}" "${f_l2}"
                        RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err TIMEOUT 60)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "xcc_cxx_stream_regress(tu_lam2): compile failed (${rc}):\n${out}${err}")
        endif()
        execute_process(COMMAND "${CMAKE_C_COMPILER}" -no-pie "${o_l1}" "${o_l2}" -o "${bin_ll}"
                        RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err TIMEOUT 60)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "xcc_cxx_stream_regress(tu_lam): link failed (${rc}):\n${out}${err}")
        endif()
        execute_process(COMMAND "${bin_ll}" RESULT_VARIABLE st OUTPUT_VARIABLE ro ERROR_VARIABLE re TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "xcc_cxx_stream_regress(tu_lam): expected exit 42, got ${st}:\n${ro}${re}")
        endif()
        # 13. Batch 16: enclosing pack expansion in member ftmpl, __builtin_isnormal, byteshift/vec_set, and SysV 1..16B float/mixed agg ABI
        set(f_b16c "${OUT}/tu_fpagg_c.c")
        set(f_b16x "${OUT}/tu_fpagg_x.cpp")
        set(o_b16x "${OUT}/tu_fpagg_x.o")
        set(bin_b16 "${OUT}/tu_fpagg_bin")
        file(WRITE "${f_b16c}" "
#include <stdint.h>
typedef struct { float x; } F1;
typedef struct { float x, y; } F2;
typedef struct { float x, y, z; } Vec3f;
typedef struct { float a, b, c, d; } Vec4f;
typedef struct { int64_t k; float w; } IntFlt;
typedef struct { double d; int64_t k; } DblInt;
typedef struct { int a, b, c; } Int3;
F1 c_f1(F1 a) { F1 r = { a.x + 1.0f }; return r; }
F2 c_f2(F2 a) { F2 r = { a.x + 2.0f, a.y + 3.0f }; return r; }
Vec3f c_v3(Vec3f a, Vec3f b) { Vec3f r = { a.x + b.x, a.y + b.y, a.z + b.z }; return r; }
Vec4f c_v4(Vec4f a) { Vec4f r = { a.a * 2.0f, a.b * 2.0f, a.c * 2.0f, a.d * 2.0f }; return r; }
IntFlt c_if(IntFlt a) { IntFlt r = { a.k + 10, a.w + 0.5f }; return r; }
DblInt c_di(DblInt a) { DblInt r = { a.d + 1.5, a.k + 20 }; return r; }
Int3 c_i3(Int3 a) { Int3 r = { a.a + 1, a.b + 2, a.c + 3 }; return r; }
extern Vec3f cxx_v3(Vec3f a);
extern Vec4f cxx_v4(Vec4f a);
extern IntFlt cxx_if(IntFlt a);
extern DblInt cxx_di(DblInt a);
extern int cxx_check_all(void);
int main(void) {
  Vec3f v3 = cxx_v3((Vec3f){ 1.0f, 2.0f, 3.0f });
  if (v3.x != 11.0f || v3.y != 22.0f || v3.z != 33.0f) return 11;
  Vec4f v4 = cxx_v4((Vec4f){ 1.0f, 2.0f, 3.0f, 4.0f });
  if (v4.a != 2.0f || v4.b != 4.0f || v4.c != 6.0f || v4.d != 8.0f) return 12;
  IntFlt m = cxx_if((IntFlt){ 5, 1.5f });
  if (m.k != 15 || m.w != 2.0f) return 13;
  DblInt d = cxx_di((DblInt){ 2.5, 7 });
  if (d.d != 4.0 || d.k != 27) return 14;
  return cxx_check_all();
}
")
        file(WRITE "${f_b16x}" "
template<class...> struct mp_list {};
template<class T> struct mp_id { using type = T; };
template<template<class...> class L, class... U> struct drop_f {
  template<class... W> static mp_id<L<W...>> f(U*..., mp_id<W>*...);
};
template<class L, class L2> struct drop_impl;
template<template<class...> class L, class... T, template<class...> class L2, class... U>
struct drop_impl<L<T...>, L2<U...>> {
  using R = decltype(drop_f<L, U...>::f(static_cast<mp_id<T>*>(0)...));
  using type = typename R::type;
};
template<class A, class B> struct same { static constexpr bool value = false; };
template<class A> struct same<A, A> { static constexpr bool value = true; };
static_assert(same<typename drop_impl<mp_list<int, char, double, long>, mp_list<void, void>>::type,
                   mp_list<double, long>>::value);
static_assert(same<typename drop_impl<mp_list<int, char>, mp_list<>>::type,
                   mp_list<int, char>>::value);
static_assert(same<typename drop_impl<mp_list<int, char>, mp_list<void, void>>::type,
                   mp_list<>>::value);

template<auto...> struct mp_vlist {};
template<class L, class... T> struct push_front_impl {};
template<template<class...> class L, class... U, class... T>
struct push_front_impl<L<U...>, T...> { using type = L<T..., U...>; };
template<template<auto...> class L, auto... A, class... T>
struct push_front_impl<L<A...>, T...> { using type = L<T::value..., A...>; };
template<int V> struct ic { static constexpr int value = V; };
static_assert(same<typename push_front_impl<mp_list<int, char>, double, long>::type,
                   mp_list<double, long, int, char>>::value);
static_assert(same<typename push_front_impl<mp_list<>, double>::type,
                   mp_list<double>>::value);
static_assert(same<typename push_front_impl<mp_vlist<2, 3>, ic<1>>::type,
                   mp_vlist<1, 2, 3>>::value);

template<class T> struct is_int { static constexpr bool value = false; };
template<> struct is_int<int> { static constexpr bool value = true; };
template<template<class...> class P, class... T> constexpr unsigned long cx_count_if() {
  constexpr bool a[] = { false, static_cast<bool>(P<T>::value)... };
  unsigned long r = 0;
  for (unsigned long i = 0; i < sizeof...(T); ++i) r += a[i + 1];
  return r;
}
static_assert(cx_count_if<is_int, int, char, int, double, int>() == 3);
static_assert(cx_count_if<is_int>() == 0);

template<unsigned long...> struct idx_tuple {};
template<unsigned long I, class T> struct tl_elem;
template<unsigned long I, class H, class... T> struct tl_elem<I, mp_list<H, T...>> { using type = typename tl_elem<I - 1, mp_list<T...>>::type; };
template<class H, class... T> struct tl_elem<0, mp_list<H, T...>> { using type = H; };
template<class T, class I> struct inv_impl;
template<class T, unsigned long... Ints> struct inv_impl<T, idx_tuple<Ints...>> {
  using type = mp_list<typename tl_elem<1 - Ints, T>::type...>;
};
template<class T, unsigned long Int> struct inv_impl<T, idx_tuple<Int>> { using type = T; };
static_assert(same<typename inv_impl<mp_list<int, char>, idx_tuple<0, 1>>::type, mp_list<char, int>>::value);
static_assert(same<typename inv_impl<mp_list<int>, idx_tuple<0>>::type, mp_list<int>>::value);

struct Pusher {
  int sum = 0;
  template<class T> void Push(T v) { sum += (int)v; }
  template<class First, class... Other> void Push(const First& first, const Other&... rest);
};
template<class First, class... Other>
void Pusher::Push(const First& first, const Other&... rest) {
  Push(first);
  Push(rest...);
}

struct F1 { float x; };
struct F2 { float x, y; };
struct Vec3f { float x, y, z; };
struct Vec4f { float a, b, c, d; };
struct IntFlt { long long k; float w; };
struct DblInt { double d; long long k; };
struct Int3 { int a, b, c; };
extern \"C\" {
  F1 c_f1(F1);
  F2 c_f2(F2);
  Vec3f c_v3(Vec3f, Vec3f);
  Vec4f c_v4(Vec4f);
  IntFlt c_if(IntFlt);
  DblInt c_di(DblInt);
  Int3 c_i3(Int3);
  Vec3f cxx_v3(Vec3f a) { return { a.x + 10.0f, a.y + 20.0f, a.z + 30.0f }; }
  Vec4f cxx_v4(Vec4f a) { return c_v4(a); }
  IntFlt cxx_if(IntFlt a) { return c_if(a); }
  DblInt cxx_di(DblInt a) { return c_di(a); }
}
typedef short v8hi __attribute__((vector_size(16)));
typedef long long v2di __attribute__((vector_size(16)));
extern \"C\" int cxx_check_all() {
  if (!__builtin_isnormal(1.5f) || __builtin_isnormal(0.0f) || __builtin_isnormal(1e-40f)) return 1;
  if (!__builtin_isnormal(2.5) || __builtin_isnormal(0.0)) return 2;
  F1 r1 = c_f1({3.0f});
  if (r1.x != 4.0f) return 3;
  F2 r2 = c_f2({1.0f, 2.0f});
  if (r2.x != 3.0f || r2.y != 5.0f) return 4;
  Vec3f r3 = c_v3({1.0f, 2.0f, 3.0f}, {4.0f, 5.0f, 6.0f});
  if (r3.x != 5.0f || r3.y != 7.0f || r3.z != 9.0f) return 5;
  Vec4f r4 = c_v4({1.0f, 2.0f, 3.0f, 4.0f});
  if (r4.a != 2.0f || r4.d != 8.0f) return 6;
  IntFlt rif = c_if({7, 2.0f});
  if (rif.k != 17 || rif.w != 2.5f) return 7;
  DblInt rdi = c_di({3.0, 9});
  if (rdi.d != 4.5 || rdi.k != 29) return 8;
  Int3 ri3 = c_i3({10, 20, 30});
  if (ri3.a != 11 || ri3.b != 22 || ri3.c != 33) return 9;
  v8hi v = {10, 20, 30, 40, 50, 60, 70, 80};
  v8hi vl = (v8hi)__builtin_ia32_pslldqi128_byteshift((v2di)v, 2);
  v8hi vr = (v8hi)__builtin_ia32_psrldqi128_byteshift((v2di)v, 2);
  v8hi vs = __builtin_ia32_vec_set_v8hi(vl, 99, 0);
  if (vl[0] != 0 || vl[1] != 10 || vl[7] != 70) return 10;
  if (vr[0] != 20 || vr[6] != 80 || vr[7] != 0) return 15;
  if (vs[0] != 99 || vs[1] != 10) return 16;
  Pusher ps;
  ps.Push(10);
  ps.Push(12, 20);
  if (ps.sum != 42) return 17;
  return 42;
}
")
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${o_b16x}" "${f_b16x}"
                        RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err TIMEOUT 60)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "xcc_cxx_stream_regress(tu_fpagg): compile failed (${rc}):\n${out}${err}")
        endif()
        execute_process(COMMAND "${CMAKE_C_COMPILER}" -no-pie "${f_b16c}" "${o_b16x}" -o "${bin_b16}"
                        RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err TIMEOUT 60)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "xcc_cxx_stream_regress(tu_fpagg): link failed (${rc}):\n${out}${err}")
        endif()
        execute_process(COMMAND "${bin_b16}" RESULT_VARIABLE st OUTPUT_VARIABLE ro ERROR_VARIABLE re TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "xcc_cxx_stream_regress(tu_fpagg): expected exit 42, got ${st}:\n${ro}${re}")
        endif()
    endif()
    # __has_attribute and __has_cpp_attribute: yes for what the front end keeps, no for what it drops (packed)
    check_xcc_run(has_attribute 42 [=[
#if __has_cpp_attribute(__no_unique_address__) != 201803 || __has_cpp_attribute(likely) != 201803
#error standard attributes
#endif
#if !__has_attribute(aligned) || !__has_attribute(__vector_size__) || !__has_cpp_attribute(gnu::aligned)
#error kept attributes
#endif
#if __has_attribute(packed) || __has_attribute(__assume__) || __has_cpp_attribute(clang::likely)
#error dropped attributes
#endif
#ifndef __has_cpp_attribute
#error not defined
#endif
#define HAS(x) __has_attribute(x)
#if !HAS(aligned) || HAS(musttail)
#error through a macro
#endif
int main() { return 42; }
]=])
    # on Linux a C++ unit says it is GNU C++
    if(CMAKE_HOST_SYSTEM_NAME STREQUAL "Linux")
        check_xcc_run(gnuc_macro 42 [=[
#if !defined(__GNUC__) || __GNUC__ < 10 || __GNUG__ != __GNUC__ || !defined(__GNUC_PATCHLEVEL__)
#error no GNU identity
#endif
int main() { return 42; }
]=])
    endif()
    # #include MACRO, the macro a <header>
    check_xcc_run(include_macro 42 [=[
#define WHERE <stdint.h>
#include WHERE
int main() { uint32_t v = 42; return v; }
]=])
    # the feature-test macros that libstdc++ gates its headers on, for what the front end checks
    check_xcc_run(feature_macros 42 [=[
#if __cpp_concepts < 201907L || __cpp_impl_three_way_comparison < 201907L || __cpp_if_constexpr < 201606L || __cpp_fold_expressions < 201603L
#error missing feature macros
#endif
#if defined(__cpp_impl_coroutine) || defined(__cpp_explicit_this_parameter) || defined(__cpp_aggregate_bases)
#error claims what it refuses
#endif
template<class T> concept Word = sizeof(T) == 4;
template<Word... T> constexpr int sum(T... v) { return (0 + ... + v); }
int main() { return sum(40, 2); }
]=])
    # a unit of more than 4096 files, as C++ libraries with a header for each part make
    set(many "${OUT}/manyinc")
    set(many_src "")
    foreach(k RANGE 4999)
        file(WRITE "${many}/h${k}.h" "#define V${k} ${k}\n")
        string(APPEND many_src "#include \"manyinc/h${k}.h\"\n")
    endforeach()
    check_xcc_run(many_files 42 "${many_src}int main() { return V4999 - 4957; }\n")
    # the type and limit macros of GCC that <stdint.h> and libstdc++ read, in step with <stdint.h>'s types
    check_xcc_run(gcc_predefines 42 [=[
#include <stdint.h>
template<class T, class U> struct same { static constexpr int v = 0; };
template<class T> struct same<T, T> { static constexpr int v = 1; };
static_assert(same<__UINT_LEAST32_TYPE__, uint_least32_t>::v);
static_assert(same<__INT_FAST16_TYPE__, int_fast16_t>::v);
static_assert(same<__UINT_FAST32_TYPE__, uint_fast32_t>::v);
static_assert(same<__INTMAX_TYPE__, intmax_t>::v);
static_assert(__INTMAX_MAX__ > 0x7fffffff && __INT_LEAST8_MAX__ == 127 && __UINT16_MAX__ == 65535);
static_assert(__INT_WIDTH__ == 8 * sizeof(int) && __PTRDIFF_MAX__ > 0 && __SIZEOF_WINT_T__ >= 2);
static_assert(__FLT_HAS_INFINITY__ && __DBL_HAS_QUIET_NAN__ && __DECIMAL_DIG__ >= __DBL_DECIMAL_DIG__);
static_assert(__DBL_NORM_MAX__ == __DBL_MAX__ && __LDBL_DIG__ >= 15 && __SIG_ATOMIC_MAX__ > 0);
int main() { return 42; }
]=])
    # variable templates have their macro, and __has_builtin knows the checker's traits
    check_xcc_run(has_cxx_builtin 42 [=[
#if __cpp_variable_templates < 201304L || !__has_builtin(__is_constructible) || !__has_builtin(__remove_cvref)
#error missing
#endif
#if __has_builtin(__is_invocable) || __has_builtin(__is_assignable) || __has_builtin(__array_extent)
#error approximates
#endif
#if defined(__cpp_aggregate_paren_init) || defined(__cpp_variadic_using)
#error claims what it refuses
#endif
int main() { return 42; }
]=])
    # GNU C++'s own predefines that libstdc++ reads: __int128 as an integer type, new's alignment, atomics
    check_xcc_run(gnu_cxx_predefines 42 [=[
#if !defined(__GLIBCXX_TYPE_INT_N_0) || __GLIBCXX_BITSIZE_INT_N_0 != 128 || __STDCPP_THREADS__ != 1
#error int128 or threads
#endif
#if __STDCPP_DEFAULT_NEW_ALIGNMENT__ < 8 || __GCC_ATOMIC_INT_LOCK_FREE != 2 || __GCC_ATOMIC_TEST_AND_SET_TRUEVAL != 1
#error alignment or atomics
#endif
__GLIBCXX_TYPE_INT_N_0 wide = 1;
static_assert(sizeof(wide) == 16);
int main() { return 42; }
]=])
    # a specialization's member gets its noexcept when it is needed, not when the class is completed: there
    # the derived class of a CRTP base is not yet complete
    check_xcc_run(noexcept_later 42 [=[
template<class D> struct view {
    D& self() { return static_cast<D&>(*this); }
    template<class T> static auto first(T& t) noexcept(noexcept(t.x + 0)) { return t.x; }
    int get() noexcept(noexcept(first(self()))) { return first(self()); }
    int may() noexcept(noexcept(self().may_throw())) { return 0; }
    int gone() noexcept(noexcept(first(self()))) requires (sizeof(D) == 0) { return 0; }
};
struct w : view<w> { int x = 42; int may_throw() { return 0; } };
static_assert(noexcept(((w*)0)->get()) == false);
static_assert(!noexcept(((w*)0)->may()));
template<class T> struct box { T v; T get() noexcept(sizeof(T) == 4) { return v; } };
static_assert(noexcept(((box<int>*)0)->get()) && !noexcept(((box<char>*)0)->get()));
template<class T> struct fp { void (*p)() noexcept(sizeof(T) == 4); };
static_assert(__is_same(decltype(fp<int>::p), void(*)() noexcept));
static_assert(__is_same(decltype(fp<char>::p), void(*)()));
int main() { w a; return a.get(); }
]=])
    # a long double literal converts to double and float in a constant expression (<numbers> gives each
    # constant as _Tp(x.yL))
    check_xcc_run(ldouble_literal 42 [=[
template<class T> inline constexpr T k = T(2.5L);
static_assert(k<double> == 2.5 && k<float> == 2.5f && static_cast<int>(2 * k<double>) == 5);
constexpr double twice = 2.5L * 2;
int main() { return twice == 5.0 ? 42 : 1; }
]=])
    # libstdc++ declares std::construct_at under __cpp_constexpr_dynamic_alloc (a constant evaluation of
    # new is still refused by name); on Linux, g++ defines _GNU_SOURCE
    check_xcc_run(construct_at_macro 42 [=[
#if __cpp_constexpr_dynamic_alloc < 201907L
#error no construct_at
#endif
#if defined(__linux__) && !defined(_GNU_SOURCE)
#error no _GNU_SOURCE
#endif
int main() { return 42; }
]=])
    # a destructor that only the lowering finds is a use: its body is checked, and std::__is_invocable is
    # libstdc++'s own, not the checker's approximation
    check_xcc_run(late_destructor 42 [=[
template<class T> struct box { ~box() {} };
template<class T> struct late { T* p = nullptr; ~late() { static_assert(sizeof(T) > 0); } };
int main() { box<int> a; late<int> b; return 42; }
]=])
    # a reference bound to a temporary (std::optional<T&> asks)
    check_xcc_run(ref_from_temporary 42 [=[
struct b {}; struct d : b {};
static_assert(__reference_constructs_from_temporary(const int&, long));
static_assert(__reference_constructs_from_temporary(int&&, int));
static_assert(__reference_constructs_from_temporary(const b&, d));
static_assert(!__reference_constructs_from_temporary(const int&, int&));
static_assert(!__reference_constructs_from_temporary(b&, d&));
static_assert(!__reference_constructs_from_temporary(int&, long));
static_assert(!__reference_constructs_from_temporary(int, int));
int main() { return 42; }
]=])
    # a macro of 65 parameters and more (BOOST_PP_VARIADIC_SIZE), with push_macro and pop_macro
    set(params "")
    set(args "")
    foreach(i RANGE 127)
        string(APPEND params "e${i},")
        string(APPEND args "${i},")
    endforeach()
    check_xcc_run(many_params 42 "
#define F(${params}size, ...) size
#pragma push_macro(\"F\")
#undef F
#define F(a) a
#pragma pop_macro(\"F\")
int main() { return F(${args}42, 0); }
")
    # a reference parameter binds a variable whose value is no constant, if nothing reads it (std::size of a
    # local array, in <chrono>)
    check_xcc_run(unread_reference 42 [=[
template<class T, decltype(sizeof 0) N> constexpr auto size_of(const T (&)[N]) noexcept { return N; }
int main() {
    const long a[]{1, 2, 3};
    int b[4] = {};
    constexpr long n = size_of(a) * 10 + size_of(b);
    static_assert(n == 34);
    struct num { long v; constexpr num(const long& x) : v(x) {} };
    constexpr num m(size_of(a));
    static_assert(m.v == 3);
    return n + 8;
}
]=])
    # a pasted prefix and literal are one literal (libstdc++'s _GLIBCXX_WIDEN)
    check_xcc_run(pasted_literal 42 [=[
#define WIDE(x) L##x
#define UTF8(x) u8##x
int main() {
    auto w = WIDE("ab"); auto c = WIDE('d'); auto u = UTF8("e");
    return w[1] == L'b' && c == L'd' && u[0] == u8'e' ? 42 : 1;
}
]=])
    # wide string literals keep their code units, at run time and in constant evaluation
    check_xcc_run(wide_strings 42 [=[
static_assert(L"ab"[1] == L'b' && u"a\u20AC"[1] == 0x20AC && U"\U0001F600"[0] == 0x1F600);
static_assert(sizeof(u"\U0001F600") == 6 && sizeof(L"é") == 2 * sizeof(wchar_t) && sizeof("é") == 3);
const wchar_t* g = L"a" L"b"; const char16_t* h = u"ab"; const char32_t* k = U"ab";
int main() {
    wchar_t a[] = L"xy";
    int i = 1;
    return g[i] == L'b' && h[i] == u'b' && k[i] == U'b' && a[i] == L'y' && L"é"[0] == 0xE9 ? 42 : 1;
}
]=])
    # a vector attribute in a type-id (<xmmintrin.h> writes its shuffle masks so)
    check_xcc_run(vector_type_id 42 [=[
using v4 = __attribute__((__vector_size__(16))) int;
static_assert(sizeof(v4) == 16 && sizeof(__attribute__((__vector_size__(16))) int) == 16);
static_assert(sizeof(decltype((__attribute__((__vector_size__(16))) int){1, 2}[0])) == 4);
int main() {
    auto v = (__attribute__((__vector_size__(16))) int){40, 1, 2, 3};
    return v[0] + v[2];
}
]=])
    # a double constant within float's range does not narrow (<avxintrin.h> writes 0.0 for float lanes)
    check_xcc_run(float_in_range 42 [=[
float f{2.0 * 21.0};
int main() { float g[] = {0.1, f}; return static_cast<int>(g[1]); }
]=])
    # a constant pointer of static storage is read from its object: its address is not a constant's value
    check_xcc_run(const_pointer 42 [=[
static const char* const name = "where.h";
static const int k = 7;
static const int* const pk = &k;
static const int* const none = nullptr;
int main() {
    static const char* const local = "ab";
    return name[0] == 'w' && *pk == 7 && local[1] == 'b' && none == nullptr ? 42 : 1;
}
]=])
    # __LINE__ and __FILE__ in a macro that an included file invokes are those of the invocation
    file(WRITE ${OUT}/where.h "#define HERE __LINE__
#define NAME __FILE__
#define CAT(x, y) DO(x, y)
#define DO(x, y) x##y
#define MEMBER int CAT(pad, __LINE__)
struct s {
    MEMBER;
    MEMBER;
};
static const int at = HERE;
static const char* const name = NAME;
")
    check_xcc_run(invocation_line 42 [=[
#include "where.h"
static_assert(at == 10);
int main() {
    s v{};
    const char* p = name;
    while (p[1]) ++p;
    return v.pad7 == 0 && v.pad8 == 0 && p[0] == 'h' ? 42 : 1;
}
]=])
    # Object layout and constant evaluation
    check_xcc_run(primary_offset 42 [=[
struct P {
  int x;
};
struct D : P {
  virtual int f() { return x; }
};
int call(D *p) { return p->f(); }
int main() {
  D d;
  P *p = &d;
  p->x = 42;
  return call(&d);
}
]=])
    check_xcc_run(nested_slot 42 [=[
struct V1 {
  int x;
};
struct V2 : virtual V1 {
  int y;
};
struct W {
  int z;
};
struct D : virtual V2, virtual W {};
int main() {
  D d;
  d.z = 20;
  d.x = 22;
  return d.z + d.x;
}
]=])
    check_xcc_run(diamond_copy 42 [=[
struct V {
  int v = 10;
};
struct A : virtual V {
  int a = 11;
};
struct B : virtual V {
  int b = 12;
};
struct D : A, B {
  int d = 9;
};
int main() {
  D x;
  D y = x;
  D z;
  z = y;
  return z.a + z.b + z.v + z.d;
}
]=])
    check_xcc_run(c2_restore 42 [=[
struct V {
  int v;
};
struct Base {
  Base() {}
  virtual int f() { return 0; }
};
struct Mid : Base, virtual V {
  Mid() { v = 42; }
};
struct Der : Mid {};
int main() {
  Der d;
  return d.v;
}
]=])
    check_xcc_run(fn_nttp 42 [=[
int f(int x) { return x + 1; }
template <int (*F)(int)> int apply(int n) { return F(n); }
int main() { return apply<&f>(41); }
]=])
    check_xcc_run(pmf_nttp 42 [=[
struct C {
  int f() { return 42; }
};
template <int (C::*M)()> int apply(C *c) { return (c->*M)(); }
int main() {
  C c;
  return apply<&C::f>(&c);
}
]=])
    check_xcc_run(vbase_order 42 [=[
int n;
struct V1 {
  V1() { n = n * 10 + 4; }
};
struct V2 : virtual V1 {
  V2() { n = n * 10 + 2; }
};
struct D : virtual V2 {};
int main() {
  D d;
  return n;
}
]=])
    check_xcc_run(vbase_prefix 42 [=[
struct V {
  int x;
};
struct W {
  int y;
};
struct P : virtual V, virtual W {};
struct D : P, virtual W {};
int get(P *p) { return p->x; }
int main() {
  D d;
  d.x = 42;
  d.y = 9;
  return get(&d);
}
]=])
    check_xcc_run(ebo_indirect 42 [=[
struct E {};
struct A : E {};
struct B : E {};
struct D : A, B {};
static_assert(sizeof(D) == 2);
int main() { return 42; }
]=])
    check_xcc_run(nua_align 42 [=[
struct alignas(8) E {};
struct D {
  [[no_unique_address]] E a;
  [[no_unique_address]] E b;
};
static_assert(sizeof(D) == 16);
int main() { return 42; }
]=])
    check_xcc_run(secondary_chain 42 [=[
struct A {
  virtual int a() { return 0; }
};
struct B {
  virtual int f() { return 1; }
};
struct M : A, B {
  int x;
  int f() override { return x; }
};
struct D : M {};
int get(B *p) { return p->f(); }
int main() {
  D d;
  d.x = 42;
  return get(&d);
}
]=])
    check_xcc_run(secondary_override 42 [=[
struct A {
  virtual int a() { return 0; }
};
struct B {
  virtual int f() { return 1; }
};
struct M : B {
  int x;
  int f() override { return x; }
};
struct D : A, M {};
int get(B *p) { return p->f(); }
int main() {
  D d;
  d.x = 42;
  return get(&d);
}
]=])
    check_xcc_run(global_vptr 42 [=[
struct A {
  virtual int f() { return 42; }
};
A a;
int get(A *p) { return p->f(); }
int main() { return get(&a); }
]=])
    check_cxx(new_box 0 "" [=[
template <class T> struct Box {
  int x = 42;
};
int main() {
  auto p = new Box<int[4]>();
  return p->x;
}
]=])
    check_cxx(new_multi 1 "constant expression" [=[
int main() {
  int n = 2;
  auto p = new int[n][4];
  return 0;
}
]=])
    check_cxx(bad_strlen 1 "constant expression" [=[
static_assert(__builtin_strlen("x" + 3) == 0);
int main() { return 0; }
]=])
    check_xcc_run(deduce_get 42 [=[
namespace std {
template <class T> struct tuple_size;
}
struct S {
  int x;
};
namespace std {
template <> struct tuple_size<S> {
  static constexpr unsigned long value = 1;
};
} // namespace std
template <unsigned long I, class T> int get(T s) { return s.x; }
int main() {
  S s{42};
  auto [a] = s;
  return a;
}
]=])
    check_xcc_run(ebo_nonempty 42 [=[
struct E {};
struct A : E {};
struct B : E {
  int b;
};
struct D : A, B {};
static_assert(sizeof(D) == 8);
int main() { return 42; }
]=])
    check_xcc_run(ebo_virtual 42 [=[
struct E {};
struct A : E {};
struct D : A, virtual E {};
static_assert(sizeof(D) == 16);
int main() { return 42; }
]=])
    check_xcc_run(diamond_eq 42 [=[
struct V {
  int v = 10;
  bool operator==(const V &) const = default;
};
struct A : virtual V {
  int a = 11;
  bool operator==(const A &) const = default;
};
struct B : virtual V {
  int b = 12;
  bool operator==(const B &) const = default;
};
struct D : A, B {
  bool operator==(const D &) const = default;
};
int main() {
  D x;
  D y = x;
  if (!(y == x))
    return 1;
  y.v = 0;
  return y == x ? 2 : 42;
}
]=])
    check_xcc_run(sibling_override 42 [=[
struct A {
  virtual int f() { return 1; }
};
struct B {
  virtual int f() { return 42; }
};
struct D : A, B {};
int get(B *p) { return p->f(); }
int main() {
  D d;
  return get(&d);
}
]=])

    if(CC)
        # A nested array type still needs the scalar allocator. Provide only that symbol.
        file(WRITE "${OUT}/scalar.c" "static int value; void *_Znwm(unsigned long n) { return &value; }")
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/box.o"
                        "${OUT}/new_box.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/box.o" "${OUT}/scalar.c"
                        -o "${OUT}/box" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/box" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "new_box expected exit 42, got ${st}")
        endif()

        # The secondary entry must adjust this before calling the other translation unit.
        file(WRITE "${OUT}/derived.cpp" [=[
struct A {
  virtual int a() { return 1; }
};
struct B {
  virtual int f() { return 2; }
};
struct D : A, B {
  int x;
  int f() override;
};
struct E {
  int x;
};
constexpr E e0{21};
E e1 = e0;
int main() {
  D d;
  d.x = 21;
  B *p = &d;
  return p->f() + e1.x;
}
]=])
        file(WRITE "${OUT}/override.cpp" [=[
struct A {
  virtual int a() { return 1; }
};
struct B {
  virtual int f() { return 2; }
};
struct D : A, B {
  int x;
  int f() override;
};
int D::f() { return x; }
]=])
        foreach(unit derived override)
            execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/${unit}.o"
                            "${OUT}/${unit}.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        endforeach()
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/derived.o" "${OUT}/override.o"
                        -o "${OUT}/linked_override" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/linked_override" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "linked_override expected exit 42, got ${st}")
        endif()

        # Batch: raw-braced & >128-arg CTAD, fixed-underlying enum direct-list-init,
        # variadic pack partial ordering, pointer-to-member ==/!=, and predeclared aligned operator new.
        file(WRITE "${OUT}/aligned_new.c" "
#include <stddef.h>
static unsigned char g_buf[128];
static size_t g_last_align = 0;
void *_ZnwmSt11align_val_t(size_t n, size_t a) { (void)n; g_last_align = a; return g_buf; }
void _ZdlPvSt11align_val_t(void *p, size_t a) { (void)p; (void)a; }
size_t get_last_align(void) { return g_last_align; }
")
        file(WRITE "${OUT}/cxx_batch1.cpp" [=[
extern "C" unsigned long get_last_align();

// 1. Fixed-underlying-type scoped enum direct-list-init ([dcl.init.list]/3.8)
enum class MailboxId : unsigned { Zero = 0, One = 1 };

// 2. Variadic pack partial ordering ([temp.func.order])
struct TryTag {};
template <class... Args>
int pick_ctor(int *, Args &&...) { return 1; }
template <class... Args>
int pick_ctor(int *, TryTag, Args &&...) { return 2; }

// 3. Pointer-to-member equality ([expr.eq]/4), both constexpr and runtime
struct Rec {
  int a;
  int b;
  int f() const { return a; }
  int g() const { return b; }
};
constexpr int Rec::*pa = &Rec::a;
constexpr int Rec::*pb = &Rec::b;
constexpr int Rec::*pn = nullptr;
constexpr int num_for(int Rec::*mp) {
  if (mp == &Rec::a) return 10;
  if (mp == &Rec::b) return 20;
  return 0;
}
static_assert(num_for(pa) == 10);
static_assert(num_for(pb) == 20);
static_assert(pa != pb && pa != pn && pn == nullptr);

// 4. Compacted raw-braced (>64 tokens) and >128-arg variadic CTAD
template <class T, unsigned long N>
struct Arr {
  T data[N];
  static constexpr unsigned long size = N;
};
template <class T, class... U>
Arr(T, U...) -> Arr<T, 1 + sizeof...(U)>;
struct Item { int v; };
constexpr Arr raw_arr{
  1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16,
  17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32,
  33, 34, 35, 36, 37, 38, 39, 40
};
static_assert(decltype(raw_arr)::size == 40);
constexpr Arr big_arr{
  Item{0}, Item{1}, Item{2}, Item{3}, Item{4}, Item{5}, Item{6}, Item{7},
  Item{8}, Item{9}, Item{10}, Item{11}, Item{12}, Item{13}, Item{14}, Item{15},
  Item{16}, Item{17}, Item{18}, Item{19}, Item{20}, Item{21}, Item{22}, Item{23},
  Item{24}, Item{25}, Item{26}, Item{27}, Item{28}, Item{29}, Item{30}, Item{31},
  Item{32}, Item{33}, Item{34}, Item{35}, Item{36}, Item{37}, Item{38}, Item{39},
  Item{40}, Item{41}, Item{42}, Item{43}, Item{44}, Item{45}, Item{46}, Item{47},
  Item{48}, Item{49}, Item{50}, Item{51}, Item{52}, Item{53}, Item{54}, Item{55},
  Item{56}, Item{57}, Item{58}, Item{59}, Item{60}, Item{61}, Item{62}, Item{63},
  Item{64}, Item{65}, Item{66}, Item{67}, Item{68}, Item{69}, Item{70}, Item{71},
  Item{72}, Item{73}, Item{74}, Item{75}, Item{76}, Item{77}, Item{78}, Item{79},
  Item{80}, Item{81}, Item{82}, Item{83}, Item{84}, Item{85}, Item{86}, Item{87},
  Item{88}, Item{89}, Item{90}, Item{91}, Item{92}, Item{93}, Item{94}, Item{95},
  Item{96}, Item{97}, Item{98}, Item{99}, Item{100}, Item{101}, Item{102}, Item{103},
  Item{104}, Item{105}, Item{106}, Item{107}, Item{108}, Item{109}, Item{110}, Item{111},
  Item{112}, Item{113}, Item{114}, Item{115}, Item{116}, Item{117}, Item{118}, Item{119},
  Item{120}, Item{121}, Item{122}, Item{123}, Item{124}, Item{125}, Item{126}, Item{127},
  Item{128}, Item{129}, Item{130}, Item{131}, Item{132}, Item{133}, Item{134}, Item{135}
};
static_assert(decltype(big_arr)::size == 136);

int main() {
  MailboxId m{1};
  if (static_cast<unsigned>(m) != 1) return 1;
  int x = 0;
  if (pick_ctor(&x, TryTag{}, 1, 2) != 2) return 2;
  if (pick_ctor(&x, 1, 2, 3) != 1) return 3;
  int Rec::*rt = &Rec::b;
  if (rt == &Rec::a || rt != &Rec::b || rt == nullptr) return 4;
  int (Rec::*mf)() const = &Rec::f;
  if (mf != &Rec::f || mf == &Rec::g || mf == nullptr) return 5;
  // 5. Predeclared ::operator new(size_t, std::align_val_t) without #include <new>
  void *p = ::operator new(64, std::align_val_t{32});
  ::operator delete(p, std::align_val_t{32});
  if (get_last_align() != 32) return 6;
  return 42;
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch1.o"
                        "${OUT}/cxx_batch1.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch1.o" "${OUT}/aligned_new.c"
                        -o "${OUT}/cxx_batch1" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch1" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch1 expected exit 42, got ${st}")
        endif()

        # Batch 2: eager constant fold-expr, multi-pack base + using expansion, &C::template m<...>,
        # GNU -Wpmf-conversions, SSE punpck*128, and >256-element default-init array loop.
        file(WRITE "${OUT}/cxx_batch2.cpp" [=[
typedef short v8hi __attribute__((vector_size(16)));

// 1. Multi-pack base-specifier expansion + C++17 pack-expanded using-declaration
//    and multi-pack partial specialization through a variadic alias template (std::variant pattern)
template <unsigned long I, class T>
struct FunBase {
  static constexpr unsigned long pick(T) { return I; }
};
template <class T, T... Vs> struct IntSeq {};
template <unsigned long... Is> using IdxSeq = IntSeq<unsigned long, Is...>;
template <class... Ts> struct VarLike {};
template <class V, class Idx> struct FunSet;
template <class... Ts, unsigned long... Is>
struct FunSet<VarLike<Ts...>, IdxSeq<Is...>> : FunBase<Is, Ts>... {
  using FunBase<Is, Ts>::pick...;
};
using FS = FunSet<VarLike<int, double, const char *>, IntSeq<unsigned long, 10UL, 20UL, 30UL>>;
static_assert(FS::pick(1) == 10);
static_assert(FS::pick(1.5) == 20);
static_assert(FS::pick("hi") == 30);

// 2. &Class::template ftmpl<args>
struct Svc {
  int base = 5;
  template <bool Flag, int K>
  int reply(int x) { return base + x + (Flag ? K : -K); }
  template <int K>
  static constexpr int (Svc::*D)(int) = &Svc::template reply<true, K>;
};

// 3. GNU -Wpmf-conversions
struct PolyBase {
  virtual int f() { return 1; }
  bool is_base() { return (void *)(this->*(&PolyBase::f)) == (void *)(&PolyBase::f); }
};
struct PolyDer : PolyBase {
  int f() override { return 2; }
};

// 4. >256-element default-initialized array of non-trivial objects
struct Counter {
  static int count;
  int v;
  Counter() : v(++count) {}
};
int Counter::count = 0;
struct BigArrHolder {
  Counter arr[300];
};

// 5. Large (>400 elements) fold expression must not overflow checker depth
template <class... Ts> struct Pack {};
template <class P> struct DoublePack;
template <class... Ts> struct DoublePack<Pack<Ts...>> { using type = Pack<Ts..., Ts...>; };
template <class P> struct AllInt;
template <class... Ts> struct AllInt<Pack<Ts...>> {
  static constexpr bool ok = (__is_same(int, Ts) && ...);
};
using P1 = Pack<int>;
using P2 = DoublePack<P1>::type;
using P4 = DoublePack<P2>::type;
using P8 = DoublePack<P4>::type;
using P16 = DoublePack<P8>::type;
using P32 = DoublePack<P16>::type;
using P64 = DoublePack<P32>::type;
using P128 = DoublePack<P64>::type;
using P256 = DoublePack<P128>::type;
using P512 = DoublePack<P256>::type;
static_assert(AllInt<P512>::ok);

// 6. Lockstep multi-pack fold over requires-expression (std::tuple::operator== pattern)
template <class... Ts> struct Tup2 {};
template <class... Ts, class... Us>
requires (sizeof...(Ts) == sizeof...(Us))
  && (requires (const Ts& t, const Us& u) { t == u; } && ...)
constexpr bool tup2_eq(const Tup2<Ts...>&, const Tup2<Us...>&) { return true; }
static_assert(tup2_eq(Tup2<int, long>{}, Tup2<int, long>{}));

// 7. C++20 P0960R3 parenthesized aggregate initialization + __is_constructible
struct Aggr2 {
  int a;
  long b;
};
static_assert(__is_constructible(Aggr2, int, long));
static_assert(!__is_constructible(Aggr2, int, long, int));

int main() {
  Svc s;
  int (Svc::*fn)(int) = Svc::D<7>;
  if ((s.*fn)(3) != 15) return 1;
  PolyBase pb;
  PolyDer pd;
  if (!pb.is_base() || pd.is_base()) return 2;
  v8hi a = {1, 2, 3, 4, 5, 6, 7, 8};
  v8hi b = {10, 20, 30, 40, 50, 60, 70, 80};
  v8hi lo = __builtin_ia32_punpcklwd128(a, b);
  v8hi hi = __builtin_ia32_punpckhwd128(a, b);
  if (lo[0] != 1 || lo[1] != 10 || lo[6] != 4 || lo[7] != 40) return 3;
  if (hi[0] != 5 || hi[1] != 50 || hi[6] != 8 || hi[7] != 80) return 4;
  BigArrHolder h;
  if (Counter::count != 300 || h.arr[0].v != 1 || h.arr[299].v != 300) return 5;
  Aggr2 ag(11, 31);
  if (ag.a + ag.b != 42) return 6;
  return 42;
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch2.o"
                        "${OUT}/cxx_batch2.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch2.o"
                        -o "${OUT}/cxx_batch2" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch2" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch2 expected exit 42, got ${st}")
        endif()

        # Batch 4: C++20 templated lambdas, braced-init array-ref deduction,
        # functional-cast CTAD, array-ref template deduction, friend requires,
        # nullptr function-pointer NTTP, constexpr switch.
        file(WRITE "${OUT}/cxx_batch4.cpp" [=[
// 1. C++20 templated lambdas with non-type & pack template parameters
template <unsigned long... Is> struct IdxSeq {};
template <unsigned long I> struct IntC {};

int test_templated_lambdas() {
  int a = [&]<unsigned long... Is>(IdxSeq<Is...>) {
    return (int)((Is + ...));
  }(IdxSeq<1, 2, 3, 4>{});
  int b = [&]<unsigned long I>(IntC<I>) {
    return (int)I;
  }(IntC<7>{});
  return a + b;
}

// 2. Braced-init-list deduction to const T (&)[N] in T({a, b}) and pack {xs...}
template <class E> struct TypeId { using type = E; };
template <class E> struct SpanLike {
  const E* ptr;
  unsigned long n;
  template <unsigned long N>
  constexpr SpanLike(typename TypeId<E>::type (&a)[N]) : ptr(a), n(N) {}
};
template <class... Ts>
int span_from_pack(Ts... xs) {
  auto s = SpanLike<const int>({xs...});
  return (int)(s.n + s.ptr[0] + s.ptr[s.n - 1]);
}

// 3. Functional-cast CTAD (auto s = GuideBox(a)) with explicit deduction guide
template <class T, unsigned long N = 0>
struct GuideBox {
  unsigned long n;
  constexpr GuideBox(T (&)[N]) : n(N) {}
};
template <class T, unsigned long N>
GuideBox(T (&)[N]) -> GuideBox<T, N>;

int test_ctad_expr() {
  int arr[5] = {1, 2, 3, 4, 5};
  auto g = GuideBox(arr);
  return (int)g.n;
}

// 4. Array-reference template deduction const HB<T> (&a)[N]
template <class Self>
struct SvcBase {
  template <class T> struct Binding { int id; };
  using H = Binding<Self>;
  unsigned long last_n = 0;
  template <class T = Self, unsigned long N>
  void reg(const Binding<T> (&a)[N]) { last_n = N + (unsigned long)a[0].id; }
};
struct MySvc : SvcBase<MySvc> {
  unsigned long run() {
    static const H tbl[] = {{3}, {4}};
    reg(tbl);
    return last_n;
  }
};

// 5. Friend function trailing requires-clause suppresses redefinition
template <class T>
struct RefW {
  friend bool operator==(RefW, RefW) { return true; }
  friend bool operator==(RefW, RefW<const T>) requires (!__is_same(T, const T)) {
    return true;
  }
};
RefW<const int> g_rw_const;

// 6. nullptr passed to function-pointer NTTP
struct Op { int x; };
using PerformFn = int (*)(Op*);
template <PerformFn Perform>
int run_op(Op* op) {
  if (Perform != nullptr) return Perform(op);
  return op->x;
}

// 7. Constexpr switch with stacked cases, fallthrough and default
constexpr int ce_sw(int x) {
  int r = 0;
  switch (x) {
    case 1:
    case 2:
      r += 10;
    case 3:
      r += 5;
      break;
    default:
      r = 99;
  }
  return r;
}
static_assert(ce_sw(1) == 15 && ce_sw(2) == 15 && ce_sw(3) == 5 && ce_sw(9) == 99);

int main() {
  if (test_templated_lambdas() != 17) return 1;
  auto s1 = SpanLike<const int>({10, 20});
  if (s1.n != 2 || s1.ptr[0] != 10 || s1.ptr[1] != 20) return 2;
  if (span_from_pack(4, 5, 6) != 13) return 3;
  if (test_ctad_expr() != 5) return 4;
  MySvc svc;
  if (svc.run() != 5) return 5;
  Op o{12};
  if (run_op<nullptr>(&o) != 12) return 6;
  return 42;
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch4.o"
                        "${OUT}/cxx_batch4.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch4.o"
                        -o "${OUT}/cxx_batch4" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch4" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch4 expected exit 42, got ${st}")
        endif()

        # Batch 5: derived-to-base PMF static_cast, &Der::base_fn declaring class,
        # PMF pack deduction R (T::*)(A...), lambda enclosing pack params,
        # defaulted operator<=> + explicit operator==, if-cond CTAD, Type{...};
        # expression statement, 250 stacked switch cases, __COUNTER__, \e,
        # __has_builtin(__builtin_source_location), __builtin___clear_cache.
        file(WRITE "${OUT}/cxx_batch5.cpp" [=[
#if !__has_builtin(__builtin_source_location)
#error missing __builtin_source_location
#endif
static constexpr int c0 = __COUNTER__;
static constexpr int c1 = __COUNTER__;
static_assert(c1 == c0 + 1);
static_assert('\e' == 27);

// 1 & 2. Derived-to-base PMF static_cast and &Der::base_fn declaring class
struct PmfBase {
  int v = 10;
  int base_fn(int x) { return v + x; }
};
struct PmfDer : PmfBase {
  int der_fn(int x) { return v + x * 2; }
};
using BasePmf = int (PmfBase::*)(int);

// 3. PMF parameter pack deduction R (T::*)(A...)
template <class T, class... A>
int invoke_pmf_pack(T& t, int (T::*f)(A...), A... args) {
  return (t.*f)(args...);
}

// 4. Lambda with enclosing template parameter pack
template <class... Args>
int lambda_enclosing_pack(Args... vals) {
  int sum = 0;
  auto lam = [&sum](const Args&... xs) { ((sum += xs), ...); };
  lam(vals...);
  return sum;
}

// 5. Defaulted operator<=> with explicit operator==
struct CmpBox {
  int a;
  int b;
  auto operator<=>(const CmpBox&) const noexcept = default;
  bool operator==(const CmpBox& o) const noexcept { return a == o.a; }
};

// 6. CTAD in if-condition declaration
template <class T>
struct Maybe {
  T val;
  bool ok;
  explicit operator bool() const { return ok; }
};
template <class T> Maybe(T, bool) -> Maybe<T>;

int test_if_ctad() {
  if (const Maybe m = Maybe<int>{11, true}) {
    return m.val;
  }
  return 0;
}

// 7. Temporary Type{args...}; expression statement
int g_temp_side = 0;
struct TempRun {
  TempRun(int a, int b) { g_temp_side = a + b; }
};

// 8. 250+ stacked switch case labels
int deep_switch(int x) {
  switch (x) {
#define CASE10(base) \
  case (base)+0: case (base)+1: case (base)+2: case (base)+3: case (base)+4: \
  case (base)+5: case (base)+6: case (base)+7: case (base)+8: case (base)+9:
#define CASE50(base) CASE10(base) CASE10((base)+10) CASE10((base)+20) CASE10((base)+30) CASE10((base)+40)
    CASE50(0) CASE50(50) CASE50(100) CASE50(150) CASE50(200)
      return 1;
    default:
      return 2;
  }
}

// 9. Constexpr array-wrapper range-for + operator[] (no stale ce-arr-p caching)
struct CeStr {
  const char* p;
  unsigned long n;
  constexpr bool empty() const { return n == 0; }
};
struct CeArr {
  CeStr _M_elems[2];
  constexpr const CeStr* data() const noexcept { return static_cast<const CeStr*>(_M_elems); }
  constexpr const CeStr* begin() const noexcept { return data(); }
  constexpr const CeStr* end() const noexcept { return data() + 2; }
  constexpr const CeStr& operator[](unsigned long i) const noexcept { return _M_elems[i]; }
};
inline constexpr CeArr g_ce_arr{{{"ok", 2}, {"hi", 2}}};
static_assert(!g_ce_arr[0].empty());
static_assert([] {
  for (const CeStr s : g_ce_arr) {
    if (s.empty()) return false;
  }
  return true;
}());

int main() {
  PmfDer d;
  BasePmf bp1 = &PmfDer::base_fn;
  BasePmf bp2 = static_cast<BasePmf>(&PmfDer::der_fn);
  if ((d.*bp1)(5) != 15) return 1;
  if ((d.*bp2)(5) != 20) return 2;
  if (invoke_pmf_pack(d, &PmfDer::der_fn, 6) != 22) return 3;
  if (lambda_enclosing_pack(3, 4, 5) != 12) return 4;
  CmpBox x{1, 2}, y{1, 9};
  if (!(x == y)) return 5;
  if (test_if_ctad() != 11) return 6;
  TempRun{13, 14};
  if (g_temp_side != 27) return 7;
  if (deep_switch(249) != 1 || deep_switch(300) != 2) return 8;
  char buf[8] = {};
  __builtin___clear_cache(buf, buf + 8);
  return 42;
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch5.o"
                        "${OUT}/cxx_batch5.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch5.o"
                        -o "${OUT}/cxx_batch5" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch5" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch5 expected exit 42, got ${st}")
        endif()

        # Batch 6: cached macro arg prescan (__COUNTER__), C++ #if alt tokens,
        # decltype(auto), braced pack auto deduction, static member CTAD,
        # dependent-base template param lookup ([temp.dep]/3), templated lambda
        # parameter packs, __builtin_cpu_init and lroundf.
        file(WRITE "${OUT}/cxx_batch6.cpp" [=[
// 1. Macro argument prescan expands __COUNTER__ once across repeated parameter uses
#define B6_CAT1(a, b) a##b
#define B6_CAT(a, b) B6_CAT1(a, b)
#define B6_DECL_USE(c) \
  int B6_CAT(v_, c) = 10; \
  int B6_CAT(w_, c) = B6_CAT(v_, c) + 5;
static int test_counter_macro() {
  B6_DECL_USE(__COUNTER__)
  return B6_CAT(w_, 0) == 15 ? 1 : 0;
}

// 2. C++ alternative operator tokens in #if
#if (not +0) and (1 or 0) and (3 bitand 1) and ((1 bitor 2) == 3) and ((1 xor 2) == 3) and (1 not_eq 2) and (compl 0)
static constexpr int b6_alt_ok = 1;
#else
static constexpr int b6_alt_ok = 0;
#endif
static_assert(b6_alt_ok == 1);

// 3. decltype(auto) return and variable deduction + addressof deleted rvalue overload
template<typename T> T* b6_addressof(T& r) noexcept { return &r; }
template<typename T> const T* b6_addressof(const T&&) = delete;
template<typename U> constexpr auto&& b6_get_n(U&& u) noexcept { return static_cast<U&&>(u).v; }
template<typename V> constexpr decltype(auto) b6_get(V&& v) noexcept { return b6_get_n(static_cast<V&&>(v)); }
struct B6Wrap { int v; };
static int test_decltype_auto() {
  B6Wrap w{19};
  int* p = b6_addressof(b6_get(w));
  *p += 3;
  decltype(auto) r = (w.v);
  r += 1;
  return w.v; // 23
}

// 4. Braced pack expansion in auto initializer_list deduction
namespace std {
  template<class T> class initializer_list {
    const T* p_;
    unsigned long n_;
    constexpr initializer_list(const T* p, unsigned long n) noexcept : p_(p), n_(n) {}
  public:
    constexpr initializer_list() noexcept : p_(nullptr), n_(0) {}
    constexpr const T* begin() const noexcept { return p_; }
    constexpr const T* end() const noexcept { return p_ + n_; }
  };
}
template<typename... O>
static int sum_ptrs(O&... refs) {
  auto objs = {&refs...};
  int s = 0;
  for (auto& o : objs) s += *o;
  return s;
}

// 5. CTAD on static constexpr class data member
template<typename T, unsigned long N> struct B6Arr { T elems[N]; };
template<typename T, typename... U> B6Arr(T, U...) -> B6Arr<T, 1 + sizeof...(U)>;
struct B6Layout {
  static constexpr B6Arr Strides{ 4UL, 8UL, 16UL };
};
static_assert(B6Layout::Strides.elems[0] == 4 && B6Layout::Strides.elems[2] == 16);

// 6. Private specialization base must not shadow enclosing template param ([temp.dep]/3)
struct Hash { int h() const { return 7; } };
template<typename T> class B6Empty : T {};
template<typename T> struct B6Trait { static constexpr int val = 9; };
template<typename Hash>
class B6Table : B6Empty<Hash> {
public:
  static constexpr int k = B6Trait<Hash>::val;
};
static_assert(B6Table<Hash>::k == 9);

// 7. C++20 templated lambda with function parameter pack (0 and N args)
struct B6Target {
  int add3(int& a, int& b, int& c) { a += 1; return a + b + c; }
  int zero() { return 5; }
};
static int test_pack_lambda() {
  B6Target t;
  auto fn3 = [&]<typename... CallArgs>(CallArgs&... args) { return t.add3(args...); };
  auto fn0 = [&]<typename... CallArgs>(CallArgs&... args) { return t.zero(args...); };
  int a = 2, b = 3, c = 4;
  return fn3(a, b, c) + fn0() + a; // (3+3+4) + 5 + 3 = 18
}

int main() {
  if (test_counter_macro() != 1) return 1;
  if (test_decltype_auto() != 23) return 2;
  int x = 10, y = 20, z = 12;
  if (sum_ptrs(x, y, z) != 42) return 3;
  if (test_pack_lambda() != 18) return 4;
  __builtin_cpu_init();
  if (__builtin_lroundf(3.6f) != 4) return 5;
  return 42;
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch6.o"
                        "${OUT}/cxx_batch6.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch6.o" -lm
                        -o "${OUT}/cxx_batch6" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch6" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch6 expected exit 42, got ${st}")
        endif()

        # Batch 7: lazy DMI on class template specializations ([temp.inst]/2),
        # lambda parameter-pack capture, 14-arg external hcall via +r-va+,
        # [over.over] / [temp.deduct.funcaddr], template<auto fn> decltype,
        # and __is_assignable for const-qualified operator= (std::ignore).
        file(WRITE "${OUT}/cxx_batch7_ext.c" [=[
long b7_sum14(long a1, long a2, long a3, long a4, long a5, long a6, long a7,
              long a8, long a9, long a10, long a11, long a12, long a13, long a14) {
  return a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + a10 + a11 + a12 + a13 + a14;
}
]=])
        file(WRITE "${OUT}/cxx_batch7.cpp" [=[
// 1. Lazy DMI instantiation on class template specialization ([temp.inst]/2)
struct NoDef {
  int v;
  NoDef() = delete;
  constexpr explicit NoDef(int x) : v(x) {}
};
template<typename T>
struct LazyBox {
  T inner = T();
  constexpr explicit LazyBox(T x) : inner(x) {}
};
static_assert(LazyBox<NoDef>(NoDef(7)).inner.v == 7);

// 2. Lambda default-capturing enclosing function parameter pack
static int b7_add3(int a, int b, int c) { return a + b + c; }
template<typename... Args>
static int call_via_lambda(Args&&... args) {
  auto fn = [&] { return b7_add3(static_cast<Args&&>(args)...); };
  return fn();
}

// 3. 14-arg external C call (tests >12-arg hcall via +r-va+)
extern "C" long b7_sum14(long, long, long, long, long, long, long,
                         long, long, long, long, long, long, long);

// 4. [over.over] / [temp.deduct.funcaddr]: overload set & function template to fn ptr
struct FakeStream {
  int total = 0;
  FakeStream& operator<<(FakeStream& (*manip)(FakeStream&)) { return manip(*this); }
};
template<typename S>
static S& my_endl(S& s) { s.total += 11; return s; }
static int ovl_fn(int x) { return x + 1; }
static double ovl_fn(double x) { return x + 2.0; }

// 5. template<auto func> decltype(func) -> function pointer type
static int b7_mul(int a, int b) { return a * b; }
template<typename F> struct B7Traits;
template<typename R, typename... A> struct B7Traits<R(*)(A...)> {
  static constexpr int n = sizeof...(A);
};
template<auto fn>
static int b7_invoke(int a, int b) {
  using T = B7Traits<decltype(fn)>;
  static_assert(T::n == 2);
  return fn(a, b);
}

// 6. __is_assignable with const-qualified operator= (like std::ignore)
struct Swallow {
  template<typename T>
  constexpr const Swallow& operator=(const T&) const noexcept { return *this; }
};
static_assert(__is_assignable(const Swallow&, int));

int main() {
  if (call_via_lambda(4, 5, 6) != 15) return 1;
  if (b7_sum14(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14) != 105) return 2;
  FakeStream fs;
  fs << my_endl;
  if (fs.total != 11) return 3;
  int (*fp)(int) = ovl_fn;
  int (*fp2)(int) = &ovl_fn;
  if (fp(9) != 10 || fp2(4) != 5) return 4;
  if (b7_invoke<&b7_mul>(6, 7) != 42) return 5;
  return 42;
}
]=])
        execute_process(COMMAND "${CC}" -c -o "${OUT}/cxx_batch7_ext.o"
                        "${OUT}/cxx_batch7_ext.c" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch7.o"
                        "${OUT}/cxx_batch7.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch7.o" "${OUT}/cxx_batch7_ext.o"
                        -o "${OUT}/cxx_batch7" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch7" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch7 expected exit 42, got ${st}")
        endif()

        # Batch 8: redeclared namespace alias, has_unique_object_representations
        # with anonymous unions, lambda default arguments, __builtin_offsetof
        # with array subscripts, abbreviated constructor templates, and
        # non-trailing template parameter pack deduction (__variant_cast).
        file(WRITE "${OUT}/cxx_batch8.cpp" [=[
// 1. Redeclared namespace alias to same target ([namespace.alias]/2)
namespace B8Real { constexpr int v = 10; }
namespace B8Outer {
  namespace Alias = B8Real;
  namespace Alias = B8Real;
}
static_assert(B8Outer::Alias::v == 10);

// 2. __has_unique_object_representations with anonymous union
struct B8Packed {
  union {
    unsigned int raw;
    struct { unsigned int v; } bf;
  };
  unsigned int tail;
};
static_assert(__has_unique_object_representations(B8Packed));

// 3. Lambda with default argument
static int test_lam_default() {
  auto fn = [](int a, int b = 7) { return a + b; };
  return fn(5) + fn(2, 3); // 12 + 5 = 17
}

// 4. __builtin_offsetof with array subscript and nested member
struct B8Regs {
  unsigned int pad;
  unsigned int falcon[8];
};
static_assert(__builtin_offsetof(B8Regs, falcon[4]) == 20);
static_assert(((unsigned long)&(((B8Regs*)0)->falcon[4])) == 20);

// 5. C++20 abbreviated constructor template (bare and Concept-constrained auto)
template<typename T, typename U> concept B8Conv = true;
struct B8Abbr {
  int val;
  int extra;
  constexpr B8Abbr(auto x, int y) : val(static_cast<int>(x) + y), extra(y) {}
};
template<typename It>
struct B8Subrange {
  It v;
  constexpr B8Subrange(B8Conv<It> auto x) : v(x) {}
};
static_assert(B8Abbr(3L, 4).val == 7);
static_assert(B8Subrange<int>(19).v == 19);

// 7. using namespace ignores non-namespace shadowing declarations
namespace B8Ns { constexpr int magic = 5; }
namespace B8Wrap {
  class B8Ns {};
  using namespace B8Ns;
  static_assert(magic == 5);
}

// 6. Non-trailing template parameter pack with deduced trailing param
template<typename... Ts, typename U>
static int non_trailing_pack(U&& u) {
  return static_cast<int>(sizeof...(Ts)) + static_cast<int>(u);
}

int main() {
  if (test_lam_default() != 17) return 1;
  if (non_trailing_pack<int, double, char>(39) != 42) return 2;
  B8Abbr a(10L, 11);
  if (a.val != 21) return 3;
  return 42;
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch8.o"
                        "${OUT}/cxx_batch8.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch8.o"
                        -o "${OUT}/cxx_batch8" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch8" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch8 expected exit 42, got ${st}")
        endif()

        # Batch 9: 0-arg CTAD with default template args (std::less{} / std::greater{}),
        # inline namespace qualified lookup alongside direct overloads (std::rotate),
        # and __builtin_cpu_supports.
        file(WRITE "${OUT}/cxx_batch9.cpp" [=[
// 1. 0-arg CTAD with default template argument and explicit specialization (std::less{})
template<typename T = void> struct B9Cmp;
template<typename T> struct B9Cmp {
  constexpr bool operator()(const T& a, const T& b) const { return a < b; }
};
template<> struct B9Cmp<void> {
  template<typename A, typename B>
  constexpr bool operator()(const A& a, const B& b) const { return a < b; }
};
static_assert(B9Cmp{}(3, 5));

// 2. Qualified lookup searches inline namespaces even when direct namespace has another overload
namespace B9Std {
  template<typename Policy, typename It>
  int myrot(Policy, It, It, It) { return 1; }
  inline namespace _V2 {
    template<typename It>
    int myrot(It a, It, It) { return *a + 40; }
  }
}

int main() {
  int x = 2;
  if (B9Std::myrot(&x, &x, &x) != 42) return 1;
  auto cmp = B9Cmp{};
  if (!cmp(1, 2) || cmp(5, 2)) return 2;
  if (__builtin_cpu_supports("avx512f") != 0) return 3;
  return 42;
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch9.o"
                        "${OUT}/cxx_batch9.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch9.o"
                        -o "${OUT}/cxx_batch9" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch9" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch9 expected exit 42, got ${st}")
        endif()

        # Batch 10: arity pre-check before SFINAE recursion (Qt6 qHash), void(expr) functional cast,
        # generic lambda default args & C++14 auto... packs, compact >32-elem constexpr array,
        # sizeof...(Pack) inside pack expansion, function-template NTTP address, braced default args,
        # template-template param P<T> inside class templates, and __sync_*_compare_and_swap.
        file(WRITE "${OUT}/cxx_batch10.cpp" [=[
// 1. Arity pre-check prevents recursive SFINAE (Qt6 qHash pattern) + redecl default arg preserved
template<bool B, class T = void> struct b10_enable_if {};
template<class T> struct b10_enable_if<true, T> { using type = T; };
unsigned long b10_hash(int x, unsigned long seed = 0) { return (unsigned long)x + seed; }
template<typename T, typename = void> constexpr bool b10_has_single = false;
template<typename T> constexpr bool b10_has_single<T, decltype((void)b10_hash(*(const T*)0))> = true;
template<typename T, typename... Args,
         typename b10_enable_if<b10_has_single<T> && sizeof...(Args) == 0, bool>::type = true>
unsigned long b10_hash(const T& t, unsigned long seed, Args&&...) { return b10_hash(t) ^ seed; }

template<typename T> int b10_fwd_def(T x, int y = 7);
template<typename T> int b10_fwd_def(T x, int y) { return x + y; }

// 2. Functional cast void(void_expr) (member call avoids most-vexing-parse declaration)
static int g_b10 = 0;
struct B10Runner { void bump() { g_b10 += 10; } };

// 3. Generic lambda with default args + C++14 auto&... parameter pack
static int test_b10_lambdas() {
  auto add = [](auto x, int a = 3, int b = 4) { return (int)x + a + b; };
  int r1 = add(5) + add(5, 1); // (5+3+4) + (5+1+4) = 22
  auto inc_all = [](auto&... xs) { ((xs += 2), ...); };
  int u = 1, v = 2;
  inc_all(u, v); // u=3, v=4
  return r1 + u + v; // 29
}

// 4. Compact >32-element constexpr array wrapped in single-field struct (std::array<int, 40>)
struct B10Arr40 {
  int elems[40];
  constexpr int operator[](unsigned long i) const { return elems[i]; }
};
constexpr B10Arr40 b10_tbl{
  0,1,2,3,4,5,6,7,8,9, 10,11,12,13,14,15,16,17,18,19,
  20,21,22,23,24,25,26,27,28,29, 30,31,32,33,34,35,36,37,38,39
};
static_assert(b10_tbl[0] == 0 && b10_tbl[35] == 35 && b10_tbl[39] == 39);

// 5. sizeof...(I1) inside pack expansion (boost::container::dtl::concat_index_tuple)
template<unsigned long...> struct B10Seq {};
template<class A, class B> struct B10Cat;
template<unsigned long... I1, unsigned long... I2>
struct B10Cat<B10Seq<I1...>, B10Seq<I2...>> { using type = B10Seq<I1..., (sizeof...(I1) + I2)...>; };
template<class A, class B> struct B10Same { static constexpr bool v = false; };
template<class A> struct B10Same<A, A> { static constexpr bool v = true; };
static_assert(B10Same<typename B10Cat<B10Seq<0, 1>, B10Seq<0, 1>>::type, B10Seq<0, 1, 2, 3>>::v);

// 6. Function template specialization pointer as NTTP (&Fn<1, false>)
using B10Fn = int (*)(int);
template<int K, bool Neg> int b10_impl(int x) { return Neg ? -(x + K) : (x + K); }
template<B10Fn H> int b10_dispatch(int x) { return H(x); }

// 7. Template-template parameter P<T> inside class template
template<typename T> struct B10Box { T v; };
template<template<typename> class P, typename T>
struct B10Wrap {
  using Self = P<T>;
  Self s;
};

// 8. Braced default argument in subobject default ctor
struct B10Sub {
  int v;
  B10Sub(int x = {}) : v(x + 3) {}
};
struct B10Outer { B10Sub s; };

int main() {
  if (b10_hash(5, 3) != 8) return 1;
  if (b10_fwd_def(4) != 11) return 2;
  B10Runner b10r;
  void(b10r.bump());
  if (g_b10 != 10) return 3;
  if (test_b10_lambdas() != 29) return 4;
  if (b10_dispatch<&b10_impl<5, false>>(3) != 8) return 5;
  B10Wrap<B10Box, int> w{{11}};
  if (w.s.v != 11) return 6;
  B10Outer o;
  if (o.s.v != 3) return 7;
  int a = 10;
  if (!__sync_bool_compare_and_swap(&a, 10, 20) || a != 20) return 8;
  if (__sync_val_compare_and_swap(&a, 99, 30) != 20 || a != 20) return 9;
  if (__sync_val_compare_and_swap(&a, 20, 42) != 20 || a != 42) return 10;
  return a;
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch10.o"
                        "${OUT}/cxx_batch10.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch10.o"
                        -o "${OUT}/cxx_batch10" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch10" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch10 expected exit 42, got ${st}")
        endif()

        # Batch 11: pointer conversion operator only standard-converts to bool/compatible ptr (Qt6 comparesEqual),
        # implicit operator= hides protected base operator= ([class.copy.assign]/2, Qt6 QFlags),
        # ambiguous converting-ctor during ICS probing does not hard-error (Qt6 QDebug << long),
        # and local class member bodies inside uninstantiated templates are not queued early.
        file(WRITE "${OUT}/cxx_batch11.cpp" [=[
// 1. Pointer conversion operator must not convert to char/int in overload resolution
struct B11View {
  int n;
  constexpr B11View(int k) : n(k) {}
};
struct B11Str {
  int n;
  operator const char*() const { return nullptr; }
  operator B11View() const { return B11View(n); }
};
int b11_cmp(const B11Str&, char) { return 1; }
int b11_cmp(const B11Str& a, const B11View& b) { return a.n + b.n; }

// 2. Derived class implicit public operator= hides protected base operator=
struct B11Base {
  int v;
protected:
  B11Base& operator=(const B11Base&) = default;
};
struct B11Flags : B11Base {};

// 3. Ambiguous converting-ctor on non-matching overload does not poison exact match
struct B11Char {
  int c;
  B11Char(int x) : c(x) {}
  B11Char(unsigned int x) : c((int)x) {}
  B11Char(short x) : c(x) {}
};
struct B11Stream {
  int acc = 0;
  B11Stream& operator<<(B11Char ch) { acc += ch.c + 100; return *this; }
  B11Stream& operator<<(signed long v) { acc += (int)v; return *this; }
};

// 4. Local class inside uninstantiated function template is not checked prematurely
template<typename It>
void b11_unused_tmpl(It* p) {
  struct Guard {
    It* q;
    ~Guard() { if constexpr (sizeof(It) > 0) { (void)*q; } }
  } g{p};
}

int main() {
  B11Str s{10};
  if (b11_cmp(s, s) != 20) return 1;
  B11Flags f1, f2;
  f1.v = 12;
  f2 = f1;
  if (f2.v != 12) return 2;
  B11Stream st;
  signed long v = 30;
  st << v;
  if (st.acc != 30) return 3;
  return f2.v + st.acc; // 12 + 30 = 42
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch11.o"
                        "${OUT}/cxx_batch11.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch11.o"
                        -o "${OUT}/cxx_batch11" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch11" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch11 expected exit 42, got ${st}")
        endif()

        # Batch 12: concept conjunction partial-spec ordering, dependent base classes,
        # nested template-class hidden-friend ADL across +s-param+, strict per-entity
        # hidden-friend ADL, alignas(T*), and constexpr to_array/static operator()/discard.
        file(WRITE "${OUT}/cxx_batch12.cpp" [=[
// 1. Partial specialization requires-clause && conjunct subsumption
template<class T> concept HasVal = requires { typename T::value_type; };
template<class T> concept HasElem = requires { typename T::element_type; };
template<class T, class U> concept SameAs = __is_same(T, U);
template<class T> struct B12Traits {};
template<class T> requires HasVal<T> && HasElem<T> && SameAs<typename T::value_type, typename T::element_type>
struct B12Traits<T> { using type = typename T::value_type; static constexpr int pick = 1; };
template<class T> requires HasVal<T> && HasElem<T>
struct B12Traits<T> { static constexpr int pick = 2; };
struct B12Both { using value_type = int; using element_type = int; };
static_assert(B12Traits<B12Both>::pick == 1);
static_assert(__is_same(B12Traits<B12Both>::type, int));

// 2. Local struct with dependent base class is dependent in template definition
struct B12PropBase { int v; };
template<class T> struct B12PropData : B12PropBase { T* data() { return nullptr; } };
bool b12_wrap(B12PropBase* b, int) { return b != nullptr; }
template<class T>
bool b12_wrap(B12PropBase* b, T*) {
  struct Local : B12PropData<T> {} temp;
  return b12_wrap(&temp, 0) && b != nullptr;
}

// 3. Nested classes of class template specialization find hidden friends via ADL
namespace b12_ns {
  template<class T> struct View {
    struct Iter {
      T x;
      friend constexpr bool operator==(const Iter& a, const Iter& b) { return a.x == b.x; }
    };
    struct Sent {
      T y;
      friend constexpr bool operator==(const Iter& a, const Sent& b) { return a.x == b.y; }
    };
    constexpr Iter begin() const { return {3}; }
    constexpr Sent end() const { return {3}; }
  };
}
static_assert(b12_ns::View<int>{}.begin() == b12_ns::View<int>{}.end());

// 4. Hidden friends of unrelated class C2 do not leak into C1's ADL via parameter type
struct B12ViewA { int n; };
struct B12Arr {
  int n;
  constexpr operator B12ViewA() const { return {n}; }
  friend constexpr bool b12_eq(const B12Arr& a, const B12ViewA& b) { return a.n == b.n; }
};
struct B12OtherView {
  int n;
  constexpr B12OtherView(const B12Arr& a) : n(a.n) {}
  friend constexpr bool b12_eq(const B12OtherView& a, const B12Arr& b) { return a.n == b.n; }
};
static_assert(b12_eq(B12Arr{5}, B12Arr{5}));

// 5. alignas(void *) and alignas(alignof(void *))
struct B12Hdr {
  alignas(void *) char raw[8];
  alignas(alignof(int *)) char raw2[8];
};
static_assert(alignof(B12Hdr) == alignof(void *));

// 6. Constexpr empty CPO, static operator(), (void)++p, default-init array wrapper + defaulted operator=
struct B12Elem {
  int a;
  int b;
  constexpr bool operator<(const B12Elem& o) const { return a < o.a; }
};
template<class T, unsigned long N> struct B12ArrWrap { T elems[N]; };
template<class T, unsigned long N>
constexpr B12ArrWrap<T, N> b12_to_arr(const T (&src)[N]) {
  B12ArrWrap<T, N> dst;
  for (unsigned long i = 0; i < N; ++i) dst.elems[i] = src[i];
  return dst;
}
struct B12Id {
  template<class T> static constexpr T&& operator()(T&& x) { return static_cast<T&&>(x); }
};
struct B12SortedFn {
  template<unsigned long N>
  constexpr bool operator()(const B12ArrWrap<B12Elem, N>& w) const {
    const B12Elem* first = w.elems;
    const B12Elem* last = w.elems + N;
    if (first == last) return true;
    const B12Elem* next = first;
    for (++next; next != last; first = next, (void)++next) {
      if (B12Id{}(*next) < B12Id{}(*first)) return false;
    }
    return true;
  }
};
inline constexpr B12SortedFn b12_is_sorted{};
constexpr auto B12Table = b12_to_arr<B12Elem>({{1, 10}, {2, 20}, {3, 30}});
static_assert(b12_is_sorted(B12Table));
static_assert(B12Table.elems[2].b == 30);

int main() {
  B12PropBase pb{1};
  int x = 0;
  if (!b12_wrap(&pb, &x)) return 1;
  b12_ns::View<int> v;
  if (!(v.begin() == v.end())) return 2;
  if (!b12_eq(B12Arr{7}, B12Arr{7})) return 3;
  return B12Table.elems[2].b + (alignof(B12Hdr) == alignof(void *) ? 12 : 0); // 30 + 12 = 42
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch12.o"
                        "${OUT}/cxx_batch12.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch12.o"
                        -o "${OUT}/cxx_batch12" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch12" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch12 expected exit 42, got ${st}")
        endif()

        # Batch 13: ce-obj compaction in eval-const + 32-field structs, constexpr initializer_list,
        # GCC __PRETTY_FUNCTION__, multi-field ++/--, ref-param writeback, indirect fn-ptr ceval,
        # decltype(bool(dep)) SFINAE, and nested partial spec enclosing-pack non-tail args.
        file(WRITE "${OUT}/cxx_batch13.cpp" [=[
// 1. Persistent constexpr multi-field structs + >16-field struct + indirect fn-ptr ceval
struct B13Field { unsigned offset; unsigned width; };
inline constexpr B13Field F0{5U, 1U};
inline constexpr B13Field F1{8U, 4U};
static_assert(F0.offset == 5U && F1.width == 4U);

struct B13Big {
  int f0, f1, f2, f3, f4, f5, f6, f7, f8, f9;
  int f10, f11, f12, f13, f14, f15, f16, f17;
};
constexpr B13Big b13_big{1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18};
constexpr bool b13_pred(const B13Big& b) { return b.f0 == 1 && b.f17 == 18; }
constexpr bool b13_apply(const B13Big& b, bool (*fn)(const B13Big&)) { return fn(b); }
static_assert(b13_apply(b13_big, b13_pred));

// 2. __PRETTY_FUNCTION__ + multi-field ce-obj ++/-- + ptrdiff + ref-param writeback
struct B13Norm {
  char* out;
  int len = 0;
  static constexpr bool skip_prefix(const char*& p, const char* e, const char* tok) {
    const char* q = p;
    while (*tok && q != e && *q == *tok) { ++q; ++tok; }
    if (*tok) return false;
    p = q;
    return true;
  }
  constexpr int run(const char* b, const char* e) {
    skip_prefix(b, e, "constexpr ");
    if (e - b > 0) {
      while (b != e) {
        if (out) *out++ = *b;
        ++b;
        len++;
      }
    }
    return len;
  }
};
template<typename T>
constexpr int b13_pf_len() {
  constexpr auto pf = __PRETTY_FUNCTION__;
  constexpr const char* b = pf;
  constexpr const char* e = pf + sizeof(__PRETTY_FUNCTION__) - 1;
  return B13Norm{nullptr}.run(b, e);
}
static_assert(b13_pf_len<int>() > 10);

// 3. std::initializer_list in constexpr
namespace std {
  template<class E> class initializer_list {
    const E* _M_array;
    unsigned long _M_len;
  public:
    constexpr initializer_list() noexcept : _M_array(0), _M_len(0) {}
    constexpr unsigned long size() const noexcept { return _M_len; }
    constexpr const E* begin() const noexcept { return _M_array; }
    constexpr const E* end() const noexcept { return _M_array + _M_len; }
  };
}
constexpr int b13_max(std::initializer_list<int> il) {
  int best = 0;
  for (const int* p = il.begin(); p != il.end(); ++p)
    if (*p > best) best = *p;
  return best;
}
static_assert(b13_max({3, 19, 7, 11}) == 19);

// 4. decltype(bool(dep < dep)) must SFINAE-fail when operator< does not exist
template<class... Ts> using b13_void_t = void;
template<class T> T&& b13_declval();
template<class T, class = void> struct B13HasLt { static constexpr bool value = false; };
template<class T>
struct B13HasLt<T, b13_void_t<decltype(bool(b13_declval<const T&>() < b13_declval<const T&>()))>> {
  static constexpr bool value = true;
};
struct B13NoLt { int x; };
struct B13YesLt { int x; bool operator<(const B13YesLt& o) const { return x < o.x; } };
static_assert(!B13HasLt<B13NoLt>::value);
static_assert(B13HasLt<B13YesLt>::value);

// 5. Nested partial spec whose non-pack arg expands enclosing class template's pack
template<class Fn, class... As>
struct B13HasCall {
  template<class F, class = void> struct Test { static constexpr bool value = false; };
  template<class F>
  struct Test<F, b13_void_t<decltype(b13_declval<F>().operator()(b13_declval<As>()...))>> {
    static constexpr bool value = true;
  };
  static constexpr bool value = Test<Fn>::value;
};

// 6. Implicit CTAD from constructor taking dependent class template pointer (including derived class)
template<class C> struct B13Iter;
template<class C> struct B13Iterable {
  int k;
  B13Iter<C> begin() const { return B13Iter(this, k); }
};
template<class C> struct B13Iter {
  const B13Iterable<C>* p;
  int v;
  explicit B13Iter(const B13Iterable<C>* p_, int v_) : p(p_), v(v_) {}
};
struct B13Assoc : B13Iterable<B13Assoc> {
  B13Iter<B13Assoc> find() { return B13Iter(this, 7); }
};

int main() {
  auto fn1 = [](int x) { return x + 1; };
  auto fn0 = []() { return 16; };
  static_assert(B13HasCall<decltype(fn1), int>::value);
  static_assert(B13HasCall<decltype(fn0)>::value);
  static_assert(!B13HasCall<decltype(fn0), int>::value);
  B13Assoc a;
  a.k = 7;
  if (a.begin().v != 7) return 1;
  return b13_max({3, 19, 7}) + fn0() + a.find().v; // 19 + 16 + 7 = 42
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch13.o"
                        "${OUT}/cxx_batch13.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch13.o"
                        -o "${OUT}/cxx_batch13" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch13" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch13 expected exit 42, got ${st}")
        endif()

        # Batch 14: cx-trivially-copyable-p does not instantiate unused copy ctors (qshareddata.h),
        # pack expansion in scalar direct-init (qarraydataops.h), C++17 base-class aggregate init,
        # non-deduced typename T::U* matched against nullptr_t (QTimer::singleShot), recursive
        # generic lambdas, and C++20 hybrid template<...> + auto-param functions.
        file(WRITE "${OUT}/cxx_batch14.cpp" [=[
template<class T> struct B14RRef { using type = T; };
template<class T> struct B14RRef<T&> { using type = T; };
template<class T> struct B14RRef<T&&> { using type = T; };
template<class T> typename B14RRef<T>::type&& b14_move(T&& x) {
  return static_cast<typename B14RRef<T>::type&&>(x);
}
template<class T> T&& b14_fwd(typename B14RRef<T>::type& x) { return static_cast<T&&>(x); }

// 1. Unused copy ctor on template with incomplete T must not be instantiated by lowering
struct B14Priv;
template<class T> struct B14Ptr {
  T* p;
  B14Ptr() : p(nullptr) {}
  B14Ptr(const B14Ptr& o) : p(o.p) { p->touch(); }
  B14Ptr(B14Ptr&& o) : p(o.p) { o.p = nullptr; }
};
struct B14Box {
  B14Ptr<B14Priv> d;
  B14Box() = default;
  B14Box(const B14Box&);
  B14Box(B14Box&& o) : d(b14_move(o.d)) {}
};
B14Box b14_pass_box(B14Box b) { return b14_move(b); }

// 2. Pack expansion in scalar direct-init: T tmp(fwd<Args>(args)...)
template<class T, class... As>
T b14_scalar_pack(As&&... as) {
  T tmp(b14_fwd<As>(as)...);
  return tmp;
}

// 3. C++17 base-class aggregate initialization (both brace-elided and nested braced)
struct B14Base { int a; int b; };
struct B14Der : B14Base { int c; };
struct B14DerEmpty : B14Base {};

// 4. Non-deduced const typename Ctx<F>::Type* matched against nullptr_t
struct B14Obj {};
template<class F> struct B14Ctx { using Type = B14Obj; };
template<class F>
int b14_single(const typename B14Ctx<F>::Type* r, F&& f) {
  return (r == nullptr ? 1 : 2) + f();
}

// 5. C++20 hybrid explicit template<typename Fn> + auto parameter
template<typename Fn>
int b14_hybrid(auto& val, Fn&& fn) {
  return fn(val);
}

int main() {
  B14Box b;
  B14Box b2 = b14_pass_box(b14_move(b));
  (void)b2;
  int x = b14_scalar_pack<int>(5);
  int z = b14_scalar_pack<int>();
  if (x != 5 || z != 0) return 1;
  B14Der d1{1, 2, 3};
  B14Der d2{{4, 5}, 6};
  B14DerEmpty de{7, 8};
  if (d1.a + d1.b + d1.c != 6) return 2;
  if (d2.a + d2.b + d2.c != 15) return 3;
  if (de.a + de.b != 15) return 4;
  int s = b14_single(nullptr, []() { return 4; }); // 1 + 4 = 5
  auto rec = [](auto&& self, int n) -> int { return n <= 0 ? 0 : n + self(self, n - 1); };
  int r = rec(rec, 4); // 10
  int v = 6;
  int h = b14_hybrid(v, [](int a) { return a * 2; }); // 12
  return d2.a + d2.b + d2.c + s + r + h; // 15 + 5 + 10 + 12 = 42
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch14.o"
                        "${OUT}/cxx_batch14.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch14.o"
                        -o "${OUT}/cxx_batch14" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch14" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch14 expected exit 42, got ${st}")
        endif()

        # Batch 15: unnamed namespace reuse, constexpr shifts + const-method ce-obj reclaim,
        # SFINAE *eval-ta-dep* isolation, brace-elided array pack expansion, const T(&)[N] deduction,
        # derived-to-base user ctor over deleted copy ctor, scalar += class, scoped enum ADL +,
        # explicit obj.operator= / Base::operator= on implicit operator=
        file(WRITE "${OUT}/cxx_batch15.cpp" [=[
// 1. Multiple unnamed namespace blocks in same enclosing namespace share one scope
namespace B15Ns {
namespace { int b15_anon_fn(int x); }
namespace { int b15_anon_fn(int x) { return x + 3; } }
int call_anon(int x) { return b15_anon_fn(x); }
}

// 2. Constexpr >>= and <<= compound shifts
constexpr unsigned b15_shift(unsigned v) {
  v <<= 2;
  v >>= 1;
  return v;
}
static_assert(b15_shift(5) == 10);

// 3. Const-method ce-obj reclaim across many iterations
struct B15Pair { int a; int b; };
struct B15Less {
  constexpr bool operator()(B15Pair x, B15Pair y) const { return x.a < y.a; }
};
constexpr int b15_cmp_many() {
  B15Less cmp{};
  int ok = 0;
  for (int i = 0; i < 300; ++i) {
    if (cmp(B15Pair{i, 1}, B15Pair{i + 1, 2})) ++ok;
  }
  return ok;
}
static_assert(b15_cmp_many() == 300);

// 4. Brace-elided array pack expansion (std::array-like wrapper)
template<class T, unsigned long N>
struct B15Arr { T elems[N]; };
template<class... As>
B15Arr<int, 1 + sizeof...(As)> b15_pack_arr(int first, As... rest) {
  B15Arr<int, 1 + sizeof...(As)> a = { first, (rest * 2)... };
  return a;
}

// 5. const T (&)[N] array-reference template deduction from non-const T[N]
template<unsigned long N>
unsigned long b15_arr_len(const unsigned long (&)[N]) { return N; }

// 6. Derived-class arg prefers declared base ctor over deleted copy ctor
struct B15DerFut;
struct B15BaseFut {
  int v;
  B15BaseFut(int x) : v(x) {}
  B15BaseFut(const B15BaseFut&) = delete;
  B15BaseFut(const B15DerFut& d);
};
struct B15DerFut : B15BaseFut {
  B15DerFut(int x) : B15BaseFut(x) {}
  B15DerFut(const B15DerFut& o) : B15BaseFut(o) {}
};
B15BaseFut::B15BaseFut(const B15DerFut& d) : v(d.v + 1) {}

// 7. Scalar += class with scalar conversion operator
struct B15Bf {
  int raw;
  operator int() const { return raw; }
};

// 8. Scoped enum ADL operator+ with non-exact integer conversion
namespace B15EnumNs {
enum class Attr : unsigned { Base = 10 };
constexpr Attr operator+(Attr a, unsigned long d) {
  return static_cast<Attr>(static_cast<unsigned long>(a) + d);
}
}

// 9. Explicit obj.operator= and Base::operator= on classes with implicit operator=
struct B15Empty { int x; };
struct B15Wrap : B15Empty {
  B15Wrap& operator=(const B15Wrap& o) {
    B15Empty::operator=(static_cast<const B15Empty&>(o));
    return *this;
  }
};

int main() {
  int s = B15Ns::call_anon(2); // 5
  auto a = b15_pack_arr(1, 2, 3); // {1, 4, 6} -> sum = 11
  unsigned long buf[4] = {0, 0, 0, 0};
  int alen = (int)b15_arr_len(buf); // 4
  B15DerFut d1(3);
  B15DerFut d2(d1); // d2.v = 4
  int w = 2;
  B15Bf bf{3};
  w += bf; // 5
  unsigned j = 2;
  auto ea = B15EnumNs::Attr::Base + (j * 1u); // 12
  B15Empty e1{1}, e2{0};
  e2.operator=(e1); // 1
  if (e2.x != 1) return 1;
  B15Wrap w1, w2;
  w1.x = 7; w2.x = 0;
  w2 = w1;
  if (w2.x != 7) return 2;
  return s + (a.elems[0] + a.elems[1] + a.elems[2]) + alen + d2.v + w + (int)ea + e2.x; // 5+11+4+4+5+12+1 = 42
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch15.o"
                        "${OUT}/cxx_batch15.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch15.o"
                        -o "${OUT}/cxx_batch15" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch15" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch15 expected exit 42, got ${st}")
        endif()

        # Batch 16: reentrant eval-const in initialize-variable, lambda -> auto, templated lambda
        # ovl arg skip, [&] capture across ->*, bit-field default member init, multi-pack braced
        # init expansion, std::get redecl merging, local-lambda block-scope ADL, fold over =
        file(WRITE "${OUT}/cxx_batch16.cpp" [=[
// 1. Nested constexpr member check during const-var eval-const (QString::isEmpty -> size -> maxSize)
struct B16Str {
  int sz;
  static constexpr int maxSize() { return 99; }
  constexpr int size() const { constexpr int M = maxSize(); (void)M; return sz; }
  constexpr bool isEmpty() const { return size() == 0; }
};

// 2. Lambda explicit trailing -> auto
int b16_arrow_auto(int x) {
  auto g = [](int v) -> auto { return v + 2; };
  return g(x);
}

// 3. Templated lambda with non-deduced type_identity and overloaded/template function address
template<class T> struct B16Id { using type = T; };
struct B16DT { int (*fn)(int); };
struct B16Impl {
  template<auto Field, class... As>
  static int Record(As... as) { return (0 + ... + as) + 3; }
  int run() {
    B16DT dt{nullptr};
    const auto set = [&]<class F>(F B16DT::* field, typename B16Id<F>::type fn) {
      dt.*field = fn;
    };
    set(&B16DT::fn, &Record<&B16DT::fn>);
    return dt.fn(4); // 7
  }
};

// 4. Default [&] capture of pointer-to-member used after ->*
struct B16Pmf { int add(int x) { return x + 5; } };
template<class Self, class F>
int b16_call_pmf(Self* self, F&& cb, int v) {
  auto lam = [&](auto& x) -> int { return (self->*cb)(x); };
  return lam(v);
}

// 5. C++20 bit-field default member initializer on const bit-field
struct B16Bf {
  const bool flag : 1 = true;
  int extra : 4 = 3;
  B16Bf();
};
B16Bf::B16Bf() {}

// 6. Lockstep multi-pack braced initializer expansion { ... }...
struct B16Pair { int a; int b; };
template<int... Xs> struct B16Seq {};
template<class... Ts, int... Is>
int b16_multipack(B16Seq<Is...>) {
  static const B16Pair tbl[] = { { (int)sizeof(Ts), Is }... };
  return tbl[0].a + tbl[0].b + tbl[1].a + tbl[1].b;
}

// 7. Function template redeclaration with [[nodiscard]] + std::size_t vs size_t
namespace std {
using size_t = unsigned long;
template<class T, size_t N> struct B16Arr { T d[N]; };
template<size_t I, class T, size_t N> constexpr const T& b16get(const B16Arr<T, N>&);
template<std::size_t I, class T, std::size_t N> [[nodiscard]] constexpr const T& b16get(const B16Arr<T, N>& a) { return a.d[I]; }
}

// 8. Local lambda ADL through enclosing block scope to enclosing namespace
namespace B16Adl {
template<class F> int call_later(F&& f) { return later_fn(f); }
template<class F> int later_fn(F&& f) { return f(); }
int test_adl() { return call_later([]() { return 6; }); }
}

// 9. Binary fold expression over '='
template<class... V>
int& b16_assign_fold(int& slot, V... v) {
  return (slot = ... = v);
}

int main() {
  B16Str s{0};
  const bool emp = s.isEmpty();
  if (!emp) return 1;
  int a = b16_arrow_auto(3); // 5
  B16Impl im;
  int b = im.run(); // 7
  B16Pmf pmf;
  int c = b16_call_pmf(&pmf, &B16Pmf::add, 2); // 7
  B16Bf bf;
  if (!bf.flag || bf.extra != 3) return 2;
  int d = b16_multipack<char, short>(B16Seq<1, 2>{}); // 1+1+2+2 = 6
  const std::B16Arr<int, 2> arr{{4, 9}};
  int e = std::b16get<0>(arr); // 4
  int f = B16Adl::test_adl(); // 6
  int slot = 0;
  b16_assign_fold(slot, 4); // 4
  if (b16_assign_fold(slot) != 4) return 3;
  return a + b + c + bf.extra + d + e + f + slot; // 5+7+7+3+6+4+6+4 = 42
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch16.o"
                        "${OUT}/cxx_batch16.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch16.o"
                        -o "${OUT}/cxx_batch16" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch16" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch16 expected exit 42, got ${st}")
        endif()

        # 33. Batch 17: uncaptured constexpr scalar addr, cpuid matching-output constraints, palignr/pblendw,
        #     static member fn template proto, const-default-constructible with user-ctor member, aggregate C({...}),
        #     CTAD with class-local typedefs, PMF deduction with outer pack, namespace forward-decl shadowing + friend,
        #     constexpr class/array NTTP + template-id auto NTTP, surrogate call functions, generic lambda if constexpr,
        #     function-pointer partial specialization with dependent return type + parameter pack
        file(WRITE "${OUT}/cxx_batch17.cpp" [=[
// 1. Uncaptured constexpr local scalar passed by const T& inside a lambda
const int& b17_min(const int& a, const int& b) { return a < b ? a : b; }
int b17_constexpr_addr(int x) {
  constexpr int K = 5;
  auto f = [&]() { return b17_min(K, x); };
  return f();
}

// 2. cpuid inline asm with matching-output digit input constraints and *ptr outputs
static inline void b17_cpuid(unsigned int leaf, unsigned int sub,
                             unsigned int* a, unsigned int* b, unsigned int* c, unsigned int* d) {
  __asm__ __volatile__("cpuid\n\t"
                       : "=a"(*a), "=b"(*b), "=c"(*c), "=d"(*d)
                       : "0"(leaf), "2"(sub));
}

// 3. __builtin_ia32_palignr128 and __builtin_ia32_pblendw128
typedef short b17_v8hi __attribute__((vector_size(16)));
typedef long long b17_v2di __attribute__((vector_size(16)));
int b17_vec_ops() {
  b17_v8hi lo = {1, 2, 3, 4, 5, 6, 7, 8};
  b17_v8hi hi = {10, 20, 30, 40, 50, 60, 70, 80};
  b17_v8hi al = (b17_v8hi)__builtin_ia32_palignr128((b17_v2di)hi, (b17_v2di)lo, 16); // shift right 2 bytes -> {2,3,4,5,6,7,8,10}
  b17_v8hi bl = __builtin_ia32_pblendw128(lo, hi, 0x05); // lanes 0,2 from hi -> {10,2,30,4,5,6,7,8}
  if (al[0] != 2 || al[7] != 10) return -100;
  if (bl[0] != 10 || bl[1] != 2 || bl[2] != 30) return -101;
  return 4;
}

// 4. static member function template forward declaration -> plain function pointer
struct B17Reg {
  template<class S, class O, class... Args>
  static int create(int x, Args&&... args);
};
template<class S, class O, class... Args>
int B17Reg::create(int x, Args&&...) { return x + (int)sizeof(S); }
int b17_static_ftmpl() {
  using Fn = int(*)(int);
  Fn fn = &B17Reg::create<int, char>;
  return fn(1); // 1 + 4 = 5
}

// 5. const-default-constructible with user-ctor member + defaulted ctor with user-ctor member
struct B17HasCtor { int v; B17HasCtor() : v(3) {} };
struct B17Slot { int id{1}; B17HasCtor hc; };
struct B17HasConst { const int k; B17HasConst() : k(2) {} };
struct B17DefOwner { B17HasConst hc; B17DefOwner() = default; };
int b17_const_default() {
  static const B17Slot none;
  B17DefOwner own;
  return none.id + none.hc.v + own.hc.k; // 1 + 3 + 2 = 6
}

// 6. Aggregate functional cast C({...})
struct B17Aggr { int a; int b; };
int b17_take_aggr(B17Aggr x) { return x.a + x.b; }
int b17_aggr_cast() { return b17_take_aggr(B17Aggr({2, 3})); } // 5

// 7. CTAD from constructor using class-local typedefs
template<class T, class Alloc = int>
struct B17Vec {
  typedef T value_type;
  typedef unsigned long size_type;
  typedef Alloc allocator_type;
  size_type n;
  value_type val;
  B17Vec(size_type cnt, const value_type& v, const allocator_type& = allocator_type()) : n(cnt), val(v) {}
};
int b17_ctad_typedef() {
  const B17Vec v(2u, 3);
  return (int)v.n + v.val; // 5
}

// 8. Member function template PMF deduction with outer class template parameter pack
template<class... Args>
struct B17Over {
  template<class R, class C>
  static constexpr auto of(R (C::*ptr)(Args...)) -> decltype(ptr) { return ptr; }
};
struct B17W { int ping() { return 3; } };
int b17_pmf_outer_pack() {
  B17W w;
  auto p = B17Over<>::of(&B17W::ping);
  return (w.*p)(); // 3
}

// 9. Namespace forward declaration shadowing outer tag + friend class does not shadow
struct B17Res { int outer; };
struct B17Outer { struct Inner { int x; }; friend struct B17Outer; };
namespace B17Ns { int dummy; }
namespace B17Ns::Sub { struct B17Res; }
namespace B17Ns::Sub { struct B17Res { int inner; }; }
int b17_fwd_shadow(const B17Ns::Sub::B17Res& r) { return r.inner; }

// 10. constexpr class/array variable NTTP + function template-id auto NTTP
struct B17Code { int a[2]; };
constexpr B17Code B17Arr{{1, 2}};
template<const auto& Code>
int b17_ref_nttp() { return Code.a[0] + Code.a[1]; } // 3
template<auto... Rs>
constexpr int b17_eval_any(int v) { return ((v == Rs.a[0] ? 2 : 0) + ...); }
template<auto Fn>
struct B17Guard { int run(int v) { return Fn(v); } };

// 11. Surrogate call function via conversion-to-function-pointer
struct B17Any { template<class T> B17Any(const T&) {} };
int b17_surr2(B17Any, B17Any) { return 2; }
struct B17BaseConv {
  typedef int (*fn2)(B17Any, B17Any);
  operator fn2() { return &b17_surr2; }
};
struct B17OneOp { int operator()(int x) const { return x; } };
struct B17Wrap : B17OneOp, B17BaseConv {};

// 12. Generic lambda with if constexpr discarding untaken branch
struct B17A { int x; int sec; };
struct B17B { int x; };
template<class T, class U> struct b17_same { static constexpr bool v = false; };
template<class T> struct b17_same<T, T> { static constexpr bool v = true; };
int b17_genlam_ifce() {
  int base = 1;
  auto fn = [&](const auto& d) {
    if constexpr (b17_same<decltype(d), const B17A&>::v) { return base + d.sec; }
    return base + d.x;
  };
  B17B b{1};
  return fn(b); // 2
}

// 13. Partial specialization matching function pointer with dependent return type + pack
template<class R> struct B17Tag {};
template<class T> struct B17Untag { static constexpr int val = 0; };
template<class R, class... As>
struct B17Untag<B17Tag<R>(*)(As...)> { static constexpr int val = (int)sizeof(R); };

int main() {
  unsigned int a = 0, b = 0, c = 0, d = 0;
  b17_cpuid(0, 0, &a, &b, &c, &d);
  B17Ns::Sub::B17Res r{2};
  B17Guard<b17_eval_any<B17Arr>> g;
  B17Wrap w;
  int tot = b17_constexpr_addr(10)                  // 5
          + b17_vec_ops()                           // 4
          + b17_static_ftmpl()                      // 5
          + b17_const_default()                     // 6
          + b17_aggr_cast()                         // 5
          + b17_ctad_typedef()                      // 5
          + b17_pmf_outer_pack()                    // 3
          + b17_fwd_shadow(r)                       // 2
          + b17_ref_nttp<B17Arr>()                  // 3
          + g.run(1)                                // 2
          + w(1, 2)                                 // 2 -> wait: sum = 5+4+5+6+5+5+3+2+3+2+2 = 42!
          + (b17_genlam_ifce() - 2)                 // 0
          + (B17Untag<B17Tag<int>(*)(char, double)>::val - 4); // 0
  return tot; // 42
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch17.o"
                        "${OUT}/cxx_batch17.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch17.o"
                        -o "${OUT}/cxx_batch17" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch17" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch17 expected exit 42, got ${st}")
        endif()

        # 34. Batch 18: non-variadic nested template partial-spec ordering, friend+throw() ftmpl merge,
        #     multi-base member lookup ambiguity & dominance ([class.member.lookup]/6), pshufb128 & pblendvb128
        file(WRITE "${OUT}/cxx_batch18.cpp" [=[
// 1. Non-variadic nested class-template partial spec beats variadic trailing-pack spec
template<class Fn, unsigned long... Dims> struct B18MA {};
template<unsigned long... Is> struct B18IS {};
template<class A, class B> struct B18Gen { static constexpr int kind = 0; };
template<class R, class V, unsigned long... Dims, class... Vs, unsigned long... Is>
struct B18Gen<B18MA<R(*)(V, Vs...), Dims...>, B18IS<Is...>> { static constexpr int kind = 1; };
template<class R, class V, class... Vs, unsigned long... Is>
struct B18Gen<B18MA<R(*)(V, Vs...)>, B18IS<Is...>> { static constexpr int kind = 2; };
static_assert(B18Gen<B18MA<void(*)(int, char)>, B18IS<0>>::kind == 2);
static_assert(B18Gen<B18MA<void(*)(int, char), 3>, B18IS<>>::kind == 1);

// 2. friend + throw() ftmpl proto merges with [[nodiscard]] inline + noexcept definition
class B18Loc {
  template<class F> friend int b18_has_facet(const B18Loc&) throw();
};
template<class F> [[nodiscard]] inline int b18_has_facet(const B18Loc&) noexcept { return (int)sizeof(F); }

// 3. Multi-base member lookup ambiguity (boost::asio is_dynamic_buffer_v1 SFINAE pattern) + dominance
struct B18Base { void size(); };
struct B18HasSize { unsigned long size() const { return 1; } };
struct B18NoSize {};
template<class T> struct B18Der : T, B18Base {};
template<class T, T> struct B18Chk {};
template<class> char (&b18_size_helper(...))[2];
template<class T> char b18_size_helper(B18Chk<void (B18Base::*)(), &B18Der<T>::size>*);
static_assert(sizeof(b18_size_helper<B18HasSize>(0)) == 2);
static_assert(sizeof(b18_size_helper<B18NoSize>(0)) == 1);

// Diamond dominance + using disambiguation remain unambiguous
struct B18Top { int val() const { return 3; } };
struct B18Left : B18Top { int val() const { return 7; } };
struct B18Right : B18Top {};
struct B18Diam : B18Left, B18Right {};

// 4. __builtin_ia32_pshufb128 and __builtin_ia32_pblendvb128
typedef char b18_v16qi __attribute__((vector_size(16)));
int b18_vec_shuf_blend() {
  b18_v16qi src = {10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25};
  b18_v16qi idx = {3, 0, -1, 15, 1, 2, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0};
  b18_v16qi sh = __builtin_ia32_pshufb128(src, idx); // {13, 10, 0, 25, 11, 12, ...}
  if (sh[0] != 13 || sh[1] != 10 || sh[2] != 0 || sh[3] != 25) return -1;
  b18_v16qi alt = {1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16};
  b18_v16qi msk = {0, -128, 0, -1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0};
  b18_v16qi bl = __builtin_ia32_pblendvb128(src, alt, msk); // {10, 2, 12, 4, ...}
  if (bl[0] != 10 || bl[1] != 2 || bl[2] != 12 || bl[3] != 4) return -2;
  return (int)sh[0] + (int)bl[1] + (int)bl[3]; // 13 + 2 + 4 = 19
}

int main() {
  B18Loc loc;
  B18Diam d;
  return B18Gen<B18MA<void(*)(int, char)>, B18IS<0>>::kind  // 2
       + b18_has_facet<int>(loc)                            // 4
       + (int)sizeof(b18_size_helper<B18HasSize>(0))        // 2
       + (int)sizeof(b18_size_helper<B18NoSize>(0))         // 1
       + d.val()                                            // 7
       + b18_vec_shuf_blend()                               // 19 -> wait: 2+4+2+1+7+19 = 35; add 7 -> 42!
       + 7;
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch18.o"
                        "${OUT}/cxx_batch18.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch18.o"
                        -o "${OUT}/cxx_batch18" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch18" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch18 expected exit 42, got ${st}")
        endif()

        # 35. Batch 19: multi-pack nested partial specializations, nested variadic alias templates,
        #     concept evaluation inside C++20 rewritten operators (*in-op-rewrite*), and SHA-256 NI builtins
        file(WRITE "${OUT}/cxx_batch19.cpp" [=[
// 1. Multi-pack nested partial specialization (std::variant __gen_vtable_impl pattern: 3 packs)
template<class Fn, unsigned long... Dims> struct B19MA {};
template<unsigned long... Is> struct B19IS {};
template<class A, class B> struct B19Gen;
template<class R, class V, unsigned long... Dims, class... Vs, unsigned long... Is>
struct B19Gen<B19MA<R(*)(V, Vs...), Dims...>, B19IS<Is...>> {
  static constexpr int n_dims = (int)sizeof...(Dims);
  static constexpr int n_vars = (int)sizeof...(Vs);
  static constexpr int n_idxs = (int)sizeof...(Is);
};
template<class R, class V, class... Vs, unsigned long... Is>
struct B19Gen<B19MA<R(*)(V, Vs...)>, B19IS<Is...>> {
  static constexpr int n_dims = 0;
  static constexpr int n_vars = (int)sizeof...(Vs);
  static constexpr int n_idxs = (int)sizeof...(Is);
};
static_assert(B19Gen<B19MA<void(*)(int, char, double), 12, 5>, B19IS<0>>::n_dims == 2);
static_assert(B19Gen<B19MA<void(*)(int, char, double), 12, 5>, B19IS<0>>::n_vars == 2);
static_assert(B19Gen<B19MA<void(*)(int, char, double), 12, 5>, B19IS<0>>::n_idxs == 1);
static_assert(B19Gen<B19MA<void(*)(int, char, double)>, B19IS<0, 1>>::n_dims == 0);
static_assert(B19Gen<B19MA<void(*)(int, char, double)>, B19IS<0, 1>>::n_vars == 2);
static_assert(B19Gen<B19MA<void(*)(int, char, double)>, B19IS<0, 1>>::n_idxs == 2);

// 2. Nested & multi-param variadic alias template deduction (fmt::detail::index_sequence / integer_sequence)
template<class T, T... Ns> struct B19IntSeq {};
template<class T, T... Ns> using B19IntSeq2 = B19IntSeq<T, Ns...>;
template<unsigned long... Ns> using B19IdxSeq = B19IntSeq<unsigned long, Ns...>;
template<unsigned long... Ns> using B19IdxSeq2 = B19IdxSeq<Ns...>;
template<unsigned long... Is> constexpr int b19_count_idx(B19IdxSeq2<Is...>) { return (int)sizeof...(Is); }
template<unsigned long... Is>
constexpr int b19_all_true(B19IdxSeq2<Is...>, B19IntSeq2<bool, (Is >= 0)...>) { return 1; }
constexpr int b19_all_true(...) { return 0; }
static_assert(b19_count_idx(B19IntSeq<unsigned long, 0, 1, 2>{}) == 3);
static_assert(b19_all_true(B19IdxSeq2<0, 1>{}, B19IntSeq2<bool, true, true>{}) == 1);

// 2b. Taking address of decltype(auto) member function deduces its return type (std::variant __visit_invoke)
template<class T> struct B19AutoAddr {
  static constexpr decltype(auto) fn(T) {}
  static constexpr void(*get())(T) { return &fn; }
};
static_assert(B19AutoAddr<int>::get() != 0);

// 3. Concept evaluating C++20 rewritten != inside an outer rewritten comparison (<=>)
struct B19Iter {
  int v;
  constexpr bool operator==(const B19Iter& o) const { return v == o.v; }
};
template<class T> concept B19Eq = requires(const T& a, const T& b) {
  { a == b };
  { a != b };
};
struct B19Ord {
  int v;
  constexpr int operator<=>(const B19Ord& o) const { return v - o.v; }
};
template<class T> requires B19Eq<B19Iter>
constexpr bool operator<(const B19Ord& a, const T& b) { return a.v < b.v; }
struct B19Other { int v; };
constexpr bool b19_cmp_test() {
  B19Ord a{1}; B19Other b{2};
  bool r1 = (a < b);
  return r1 && B19Eq<B19Iter>;
}
static_assert(b19_cmp_test());

// 4. SHA-256 NI builtins (__builtin_ia32_sha256msg1, sha256msg2, sha256rnds2) on NIST "abc" block
typedef int b19_v4si __attribute__((vector_size(16)));
int b19_sha256_abc() {
  static const unsigned int K[64] = {
    0x428a2f98u,0x71374491u,0xb5c0fbcfu,0xe9b5dba5u,0x3956c25bu,0x59f111f1u,0x923f82a4u,0xab1c5ed5u,
    0xd807aa98u,0x12835b01u,0x243185beu,0x550c7dc3u,0x72be5d74u,0x80deb1feu,0x9bdc06a7u,0xc19bf174u,
    0xe49b69c1u,0xefbe4786u,0x0fc19dc6u,0x240ca1ccu,0x2de92c6fu,0x4a7484aau,0x5cb0a9dcu,0x76f988dau,
    0x983e5152u,0xa831c66du,0xb00327c8u,0xbf597fc7u,0xc6e00bf3u,0xd5a79147u,0x06ca6351u,0x14292967u,
    0x27b70a85u,0x2e1b2138u,0x4d2c6dfcu,0x53380d13u,0x650a7354u,0x766a0abbu,0x81c2c92eu,0x92722c85u,
    0xa2bfe8a1u,0xa81a664bu,0xc24b8b70u,0xc76c51a3u,0xd192e819u,0xd6990624u,0xf40e3585u,0x106aa070u,
    0x19a4c116u,0x1e376c08u,0x2748774cu,0x34b0bcb5u,0x391c0cb3u,0x4ed8aa4au,0x5b9cca4fu,0x682e6ff3u,
    0x748f82eeu,0x78a5636fu,0x84c87814u,0x8cc70208u,0x90befffau,0xa4506cebu,0xbef9a3f7u,0xc67178f2u
  };
  // Initial SHA-256 H0..H7: state0=[F,E,B,A], state1=[H,G,D,C]
  b19_v4si st0 = { (int)0x9b05688cu, (int)0x510e527fu, (int)0xbb67ae85u, (int)0x6a09e667u };
  b19_v4si st1 = { (int)0x5be0cd19u, (int)0x1f83d9abu, (int)0xa54ff53au, (int)0x3c6ef372u };
  b19_v4si abef = st0, cdgh = st1;
  // Padded 64-byte message for "abc" (big-endian 32-bit words)
  b19_v4si w[4] = {
    { (int)0x61626380u, 0, 0, 0 },
    { 0, 0, 0, 0 },
    { 0, 0, 0, 0 },
    { 0, 0, 0, 24 }
  };
  for (int i = 0; i < 16; ++i) {
    if (i >= 4) {
      b19_v4si nx = __builtin_ia32_sha256msg1(w[i & 3], w[(i + 1) & 3]);
      b19_v4si wp = { w[(i + 2) & 3][1], w[(i + 2) & 3][2], w[(i + 2) & 3][3], w[(i + 3) & 3][0] };
      nx = nx + wp;
      w[i & 3] = __builtin_ia32_sha256msg2(nx, w[(i + 3) & 3]);
    }
    b19_v4si kv = { (int)K[4*i], (int)K[4*i+1], (int)K[4*i+2], (int)K[4*i+3] };
    b19_v4si msg = w[i & 3] + kv;
    st1 = __builtin_ia32_sha256rnds2(st1, st0, msg);
    b19_v4si msg2 = { msg[2], msg[3], msg[0], msg[1] };
    st0 = __builtin_ia32_sha256rnds2(st0, st1, msg2);
  }
  st0 = st0 + abef;
  st1 = st1 + cdgh;
  // Expected SHA-256("abc") = ba7816bf 8f01cfea 414140de 5dae2223 b00361a3 96177a9c b410ff61 f20015ad
  // st0 = [F, E, B, A], st1 = [H, G, D, C]
  if ((unsigned int)st0[3] != 0xba7816bfu) return 1;
  if ((unsigned int)st0[2] != 0x8f01cfeau) return 2;
  if ((unsigned int)st1[3] != 0x414140deu) return 3;
  if ((unsigned int)st1[2] != 0x5dae2223u) return 4;
  if ((unsigned int)st0[1] != 0xb00361a3u) return 5;
  if ((unsigned int)st0[0] != 0x96177a9cu) return 6;
  if ((unsigned int)st1[1] != 0xb410ff61u) return 7;
  if ((unsigned int)st1[0] != 0xf20015adu) return 8;
  return 30;
}

// 5. CRC32C builtins (__builtin_ia32_crc32qi/hi/si/di) on RFC 3720 check string "123456789" -> 0xE3069283
int b19_crc32c() {
  unsigned long long c64 = 0xffffffffu;
  // "12345678" little-endian = 0x3837363534333231ULL, then '9' = 0x39
  c64 = __builtin_ia32_crc32di(c64, 0x3837363534333231ULL);
  unsigned int c = __builtin_ia32_crc32qi((unsigned int)c64, (unsigned char)'9') ^ 0xffffffffu;
  if (c != 0xe3069283u) return -1;
  // Same check via si + hi + qi ("1234", "56", "78", '9')
  unsigned int c2 = 0xffffffffu;
  c2 = __builtin_ia32_crc32si(c2, 0x34333231u);
  c2 = __builtin_ia32_crc32hi(c2, (unsigned short)0x3635u);
  c2 = __builtin_ia32_crc32hi(c2, (unsigned short)0x3837u);
  c2 = __builtin_ia32_crc32qi(c2, (unsigned char)'9') ^ 0xffffffffu;
  if (c2 != 0xe3069283u) return -2;
  return 4;
}

// 6. extern "C" function body must not propagate C linkage to C++ templates instantiated inside ([dcl.link]/4)
template<class T, T V> struct B19IC {
  static constexpr T value = V;
  constexpr operator T() const noexcept { return value; }
};
extern "C" int b19_extern_c_tmpl() {
  B19IC<int, 3> c;
  return (int)c;
}

int main() {
  return b19_sha256_abc()                                                      // 30
       + b19_crc32c()                                                          // 4
       + (b19_extern_c_tmpl() - 3)                                             // 0
       + B19Gen<B19MA<void(*)(int, char, double), 12, 5>, B19IS<0>>::n_vars   // 2
       + B19Gen<B19MA<void(*)(int, char, double)>, B19IS<0, 1>>::n_idxs       // 2
       + b19_count_idx(B19IntSeq<unsigned long, 0, 1, 2>{})                   // 3
       + (b19_cmp_test() ? 1 : 0);                                            // 1 -> 42!
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch19.o"
                        "${OUT}/cxx_batch19.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch19.o"
                        -o "${OUT}/cxx_batch19" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch19" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch19 expected exit 42, got ${st}")
        endif()

        # 36. Batch 20: C const forward-struct completion sizeof, C++ elaborated struct shadowing variable before '.',
        #     and class-type NTTP converted constant expression in function-template deduction
        file(WRITE "${OUT}/cxx_batch20_c.c" [=[
typedef struct B20Fwd B20Fwd;
unsigned long b20_fwd_sizeof(const B20Fwd *p);
struct B20Fwd { int a; long b; };
unsigned long b20_fwd_sizeof(const B20Fwd *p) { return sizeof(*p); }
]=])
        file(WRITE "${OUT}/cxx_batch20.cpp" [=[
extern "C" unsigned long b20_fwd_sizeof(const void *p);

// 1. Elaborated struct type-specifier sharing name with a variable accessed via '.'
struct b20_type { int base; };
struct b20_box {
  b20_type type;
  int copy_base() const {
    struct b20_type local = type;
    local.base = type.base + 5;
    return local.base;
  }
};

// 2. Class NTTP converted constant expression in function template deduction (std::get<integral_constant>)
template<unsigned long N> struct B20IC {
  static constexpr unsigned long value = N;
  constexpr operator unsigned long() const noexcept { return value; }
};
template<unsigned long N, class T> constexpr int b20_pick(const T& x) { return (int)N + x; }
int b20_ic_deduce(B20IC<11> idx) { return b20_pick<idx>(10); }

int main() {
  b20_box bx{{0}};
  // sizeof(B20Fwd) = 16, bx.copy_base() = 5, b20_ic_deduce = 21 -> 16 + 5 + 21 = 42
  return (int)b20_fwd_sizeof(0) + bx.copy_base() + b20_ic_deduce(B20IC<11>{});
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" --tu-obj -c -o "${OUT}/cxx_batch20_c.o"
                        "${OUT}/cxx_batch20_c.c" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch20.o"
                        "${OUT}/cxx_batch20.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch20.o" "${OUT}/cxx_batch20_c.o"
                        -o "${OUT}/cxx_batch20" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch20" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch20 expected exit 42, got ${st}")
        endif()

        # 37. Batch 21: C --tu-obj native __builtin_trap/unreachable, external fn ptr, aggregate host args/returns
        #     (<=16B and >16B sret), float/double host varargs, C99 local VLAs, and GCC cpuid inline asm
        file(WRITE "${OUT}/cxx_batch21_c.c" [=[
typedef struct { long a; long b; long c; } B21Big;
typedef struct { int x; int y; } B21Pair;
extern int b21_ext_fn(int v);
extern B21Big b21_big_roundtrip(B21Big in, int delta);
extern B21Pair b21_pair_make(int x, int y);
extern int snprintf(char *buf, unsigned long n, const char *fmt, ...);

int b21_c_suite(int n, int mode) {
    // 1. __builtin_unreachable / __builtin_trap in native --tu-obj (no bitcode sys 0)
    if (mode < 0) __builtin_trap();
    if (mode > 100) __builtin_unreachable();

    // 2. External function pointer
    int (*fp)(int) = &b21_ext_fn;
    int r1 = fp(5); // 15

    // 3. Struct arg (>16B MEMORY) + >16B sret struct return + <=16B struct return
    B21Big b = { 1, 2, 3 };
    B21Big b2 = b21_big_roundtrip(b, 4); // {5, 6, 7} -> sum 18
    B21Pair p = b21_pair_make(3, 4);     // sum 7

    // 4. Float/double varargs host call
    char buf[32];
    snprintf(buf, sizeof(buf), "%.1f", 2.5);
    int r4 = (buf[0] == '2' && buf[1] == '.' && buf[2] == '5') ? 1 : 0;

    // 5. C99 local VLA with loop
    int acc = 0;
    {
        int arr[n + 2];
        for (int i = 0; i < n + 2; i++) arr[i] = i + 1;
        for (int i = 0; i < n + 2; i++) acc += arr[i]; // n=2 -> 1+2+3+4 = 10
    }

    // 6. GCC cpuid inline asm
    unsigned int leaf_max = 0, ebx = 0, ecx = 0, edx = 0;
    __asm__("cpuid" : "=a"(leaf_max), "=b"(ebx), "=c"(ecx), "=d"(edx) : "a"(0) :);
    int r6 = (leaf_max > 0) ? 1 : 0;

    // 15 + 18 + 7 + 1 + 10 + 1 - 10 = 42
    return r1 + (int)(b2.a + b2.b + b2.c) + (p.x + p.y) + r4 + acc + r6 - 10;
}
]=])
        file(WRITE "${OUT}/cxx_batch21.cpp" [=[
struct B21Big { long a; long b; long c; };
struct B21Pair { int x; int y; };
extern "C" {
int b21_ext_fn(int v) { return v * 3; }
B21Big b21_big_roundtrip(B21Big in, int delta) {
    return B21Big{ in.a + delta, in.b + delta, in.c + delta };
}
B21Pair b21_pair_make(int x, int y) { return B21Pair{ x, y }; }
int b21_c_suite(int n, int mode);
}
int main() { return b21_c_suite(2, 1); }
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" --tu-obj -c -o "${OUT}/cxx_batch21_c.o"
                        "${OUT}/cxx_batch21_c.c" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch21.o"
                        "${OUT}/cxx_batch21.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch21.o" "${OUT}/cxx_batch21_c.o"
                        -o "${OUT}/cxx_batch21" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch21" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch21 expected exit 42, got ${st}")
        endif()

        # 38. Batch 22: C 13..32-arg host calls via +r-va+, C float-to-int cast in static initialiser,
        #     and C++ elaborated struct specifier in block not hiding member variable of same name
        file(WRITE "${OUT}/cxx_batch22_c.c" [=[
extern int b22_sum16(int a0, int a1, int a2, int a3, int a4, int a5, int a6, int a7,
                     int a8, int a9, int a10, int a11, int a12, int a13, int a14, int a15);
typedef struct { int k1; int k2; } B22Tab;
static const B22Tab b22_tab = {
    ((int)(0.18 * ((long long)1 << 16) + 0.5)),
    ((int)((1.0 / 0.18) * ((long long)1 << 6) + 0.5))
};
int b22_c_check(void) {
    int s = b22_sum16(1, 2, 3, 4, 5, 6, 7, 8, 1, 1, 1, 1, 1, 1, 1, 1); // 36 + 8 = 44
    int ok = (b22_tab.k1 == 11796 && b22_tab.k2 == 356) ? 1 : 0;
    return s + ok; // 45
}
]=])
        file(WRITE "${OUT}/cxx_batch22.cpp" [=[
extern "C" {
int b22_sum16(int a0, int a1, int a2, int a3, int a4, int a5, int a6, int a7,
              int a8, int a9, int a10, int a11, int a12, int a13, int a14, int a15) {
    return a0+a1+a2+a3+a4+a5+a6+a7+a8+a9+a10+a11+a12+a13+a14+a15;
}
int b22_c_check(void);
}
namespace b22ns {
struct constant { int arr[2]; };
struct type { int base; };
struct expr {
    struct constant constant;
    struct type type;
    int run() {
        int acc = 0;
        for (int v : constant.arr) acc += v;
        auto take = [](struct constant &c, struct type &t) { return c.arr[0] + t.base; };
        struct constant &ref = constant;
        struct type local = type;
        local.base = type.base;
        return acc + take(ref, local) + take(constant, type);
    }
};
}
int main() {
    b22ns::expr e{ {{1, 2}}, {3} };
    // e.run() = (1+2) + (1+3) + (1+3) = 11; b22_c_check() = 45 -> 45 - 11 + 8 = 42
    return b22_c_check() - e.run() + 8;
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" --tu-obj -c -o "${OUT}/cxx_batch22_c.o"
                        "${OUT}/cxx_batch22_c.c" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch22.o"
                        "${OUT}/cxx_batch22.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch22.o" "${OUT}/cxx_batch22_c.o"
                        -o "${OUT}/cxx_batch22" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch22" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch22 expected exit 42, got ${st}")
        endif()

        # 39. Batch 23: C nested int-of-float cast in static const short struct, and static const tables of
        #     external function/object pointers populated via .init_array (__xcc_c_host_init)
        file(WRITE "${OUT}/cxx_batch23_c.c" [=[
typedef short s16;
typedef int s32;
typedef long long s64;
typedef struct {
    const s16 a;
    const s16 b;
} B23Tab;
const B23Tab b23_tab = {
    ((s32)((0.18) * ((s64)1 << 16) + 0.5)),
    ((s32)((1.0 / 0.18) * ((s64)1 << 6) + 0.5))
};
extern int b23_fn_a(int x);
extern int b23_fn_b(int x);
extern int b23_ext_arr[3];
typedef int (*b23_fn_t)(int);
static const int *const b23_ptr = &b23_ext_arr[1];

int b23_dispatch(int i, int x) {
    static const b23_fn_t tbl[2] = { b23_fn_a, b23_fn_b };
    int ok = (b23_tab.a == 11796 && b23_tab.b == 356) ? 1 : 0;
    return tbl[i](x) + *b23_ptr + ok;
}
]=])
        file(WRITE "${OUT}/cxx_batch23.cpp" [=[
extern "C" {
int b23_ext_arr[3] = { 10, 20, 30 };
int b23_fn_a(int x) { return x + 7; }
int b23_fn_b(int x) { return x * 3; }
int b23_dispatch(int i, int x);
}
int main() {
    // b23_dispatch(0, 4) = 11 + 20 + 1 = 32; b23_dispatch(1, 3) = 9 + 20 + 1 = 30 -> 32 + 30 - 20 = 42
    return b23_dispatch(0, 4) + b23_dispatch(1, 3) - 20;
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" --tu-obj -c -o "${OUT}/cxx_batch23_c.o"
                        "${OUT}/cxx_batch23_c.c" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch23.o"
                        "${OUT}/cxx_batch23.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch23.o" "${OUT}/cxx_batch23_c.o"
                        -o "${OUT}/cxx_batch23" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch23" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch23 expected exit 42, got ${st}")
        endif()

        # 40. Batch 24: sizeof(LocalStruct::member) inside a [this]-capturing lambda must not bind to outer this
        file(WRITE "${OUT}/cxx_batch24.cpp" [=[
struct B24Arr { unsigned int d[6]; };
class B24GP {
    int base = 18;
public:
    int run() {
        auto fn = [this, x = B24Arr{}]() {
            struct SC {
                B24Arr words;
                float down;
            };
            static_assert(sizeof(x) == sizeof(SC::words));
            return base + (int)sizeof(SC::words);
        };
        return fn();
    }
};
int main() {
    B24GP gp;
    // 18 + 24 = 42
    return gp.run();
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch24.o"
                        "${OUT}/cxx_batch24.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch24.o"
                        -o "${OUT}/cxx_batch24" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch24" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch24 expected exit 42, got ${st}")
        endif()

        # 41. Batch 25: Qt6 MOC static constexpr member extraction from constexpr variable template,
        #     and cbcaot direct thunk with FP args at index >= 8 (g >= 8, nf < max-f)
        file(WRITE "${OUT}/cxx_batch25_callee.cpp" [=[
extern "C" int b25_fp_late(int a0, int a1, int a2, int a3, int a4, int a5, int a6, int a7,
                           int a8, int a9, float f0, double d1) {
    return a0 + a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + (int)(f0 * 2.0f) + (int)d1;
}
]=])
        file(WRITE "${OUT}/cxx_batch25.cpp" [=[
extern "C" int b25_fp_late(int a0, int a1, int a2, int a3, int a4, int a5, int a6, int a7,
                           int a8, int a9, float f0, double d1);

struct B25Contents {
    struct StaticData { int vals[3]; } staticData;
    struct RelocData { int tag; } relocData;
};
struct B25Obj {
    template<typename> static constexpr auto make_meta() {
        return B25Contents{ { { 3, 5, 7 } }, { 9 } };
    }
    template<typename Tag> static constexpr inline auto content = make_meta<Tag>();
    template<typename Tag> static constexpr inline auto staticContent = content<Tag>.staticData;
    template<typename Tag> static constexpr inline auto relocTag = content<Tag>.relocData.tag;
};
struct B25Tag {};

int main() {
    // staticContent<B25Tag>.vals sum = 3+5+7 = 15; relocTag = 9
    int s1 = B25Obj::staticContent<B25Tag>.vals[0]
           + B25Obj::staticContent<B25Tag>.vals[1]
           + B25Obj::staticContent<B25Tag>.vals[2]
           + B25Obj::relocTag<B25Tag>;
    // b25_fp_late: (1+1+1+1+1+1+1+1+1+1) + (int)(2.5f*2) + 3 = 10 + 5 + 3 = 18
    int s2 = b25_fp_late(1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2.5f, 3.0);
    // 15 + 9 + 18 = 42
    return s1 + s2;
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch25_callee.o"
                        "${OUT}/cxx_batch25_callee.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch25.o"
                        "${OUT}/cxx_batch25.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch25.o" "${OUT}/cxx_batch25_callee.o"
                        -o "${OUT}/cxx_batch25" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch25" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch25 expected exit 42, got ${st}")
        endif()

        # 42. Batch 26: pack-expanded constructor mem-initializers (Qt6 UintDataStorage pattern, 0, 1 and 3 bases),
        #     in-class conversion operator weak/inline linkage across TUs, and exported variadic C function thunk
        file(WRITE "${OUT}/cxx_batch26_c.c" [=[
#include <stdarg.h>
int b26_var_sum(int n, ...) {
    va_list ap;
    va_start(ap, n);
    int s = 0;
    for (int i = 0; i < n; i++) s += va_arg(ap, int);
    va_end(ap);
    return s;
}
]=])
        file(WRITE "${OUT}/cxx_batch26_h.hpp" [=[
struct B26Box {
    int v;
    operator int() const { return v; }
};
]=])
        file(WRITE "${OUT}/cxx_batch26_tu2.cpp" [=[
#include "cxx_batch26_h.hpp"
int b26_from_tu2(B26Box b) { return (int)b; }
]=])
        file(WRITE "${OUT}/cxx_batch26.cpp" [=[
#include "cxx_batch26_h.hpp"
extern "C" int b26_var_sum(int n, ...);
int b26_from_tu2(B26Box b);

template<int... Ns> struct B26Seq {};
template<int Idx, typename T> struct B26Entry {
    T val;
    constexpr B26Entry(T &&v) : val(static_cast<T &&>(v)) {}
};
template<typename Seq, typename... Ts> struct B26Storage;
template<int... Idx, typename... Ts> struct B26Storage<B26Seq<Idx...>, Ts...>
    : B26Entry<Idx, Ts>...
{
    constexpr B26Storage(Ts &&... args)
        : B26Entry<Idx, Ts>(static_cast<Ts &&>(args))...
    {}
    constexpr int sum() const {
        int acc = 0;
        int dummy[] = { 0, (acc += (int)static_cast<const B26Entry<Idx, Ts> &>(*this).val, 0)... };
        (void)dummy;
        return acc;
    }
};
int main() {
    B26Storage<B26Seq<>> empty;
    B26Storage<B26Seq<0>, int> one(5);
    B26Storage<B26Seq<0, 1, 2>, int, short, long> three(2, (short)3, 4L);
    B26Box bx{6};
    // 0 + 5 + (2+3+4) + 6 + (int)bx(=6) + b26_var_sum(4, 1, 2, 5, 8)(=16) = 42
    return empty.sum() + one.sum() + three.sum() + b26_from_tu2(bx) + (int)bx + b26_var_sum(4, 1, 2, 5, 8);
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" --tu-obj -c -o "${OUT}/cxx_batch26_c.o"
                        "${OUT}/cxx_batch26_c.c" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -I "${OUT}" -o "${OUT}/cxx_batch26_tu2.o"
                        "${OUT}/cxx_batch26_tu2.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -I "${OUT}" -o "${OUT}/cxx_batch26.o"
                        "${OUT}/cxx_batch26.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch26.o" "${OUT}/cxx_batch26_tu2.o" "${OUT}/cxx_batch26_c.o"
                        -o "${OUT}/cxx_batch26" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch26" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch26 expected exit 42, got ${st}")
        endif()

        # 43. Batch 27: out-of-line definition of an in-class inline conversion operator inherits STB_WEAK across TUs
        file(WRITE "${OUT}/cxx_batch27_h.hpp" [=[
struct B27View {
    int n;
    inline operator int() const noexcept;
};
B27View::operator int() const noexcept { return n; }
]=])
        file(WRITE "${OUT}/cxx_batch27_tu2.cpp" [=[
#include "cxx_batch27_h.hpp"
int b27_other(B27View v) { return (int)v; }
]=])
        file(WRITE "${OUT}/cxx_batch27.cpp" [=[
#include "cxx_batch27_h.hpp"
int b27_other(B27View v);
int main() {
    B27View a{19}, b{23};
    return (int)a + b27_other(b);
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -I "${OUT}" -o "${OUT}/cxx_batch27_tu2.o"
                        "${OUT}/cxx_batch27_tu2.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -I "${OUT}" -o "${OUT}/cxx_batch27.o"
                        "${OUT}/cxx_batch27.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch27.o" "${OUT}/cxx_batch27_tu2.o"
                        -o "${OUT}/cxx_batch27" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch27" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch27 expected exit 42, got ${st}")
        endif()

        # 44. Batch 28: __GXX_WEAK__, nested template substitution mangling (NS...E), __asm("label"),
        #     function template weak linkage, external globals (extern+constexpr/zero-init), out-of-line
        #     = default ctor, and friend/member defaulted operator== & operator<=>
        file(WRITE "${OUT}/cxx_batch28_h.hpp" [=[
namespace b28ns {
    template<long A, long B> struct Rat {};
    namespace sub {
        template<typename T, typename R> struct Dur { T v; };
    }
    int take_durs(sub::Dur<long, Rat<1, 1>> a, sub::Dur<long, Rat<1, 1000>> b);
    extern const char tag[];
    extern int zero_g;
    struct DefCtor {
        int x = 7;
        DefCtor();
    };
    template<typename T>
    struct Iter {
        T *p;
        friend bool operator==(const Iter &, const Iter &) = default;
    };
    struct Key {
        int a;
        int b;
        auto operator<=>(const Key &) const = default;
    };
    template<typename T> T add_one(T x);
}
]=])
        file(WRITE "${OUT}/cxx_batch28_tu2.cpp" [=[
#include "cxx_batch28_h.hpp"
extern "C" int b28_c_target(int x) { return x + 5; }
namespace b28ns {
    int take_durs(sub::Dur<long, Rat<1, 1>> a, sub::Dur<long, Rat<1, 1000>> b) {
        return (int)(a.v + b.v);
    }
    constexpr const char tag[] = "AB";
    int zero_g{};
    DefCtor::DefCtor() = default;
    template<typename T> T add_one(T x) { T s = x; for (int i = 0; i < 1; i++) s += 1; return s; }
    int force_inst() { return add_one<int>(0); }
}
]=])
        file(WRITE "${OUT}/cxx_batch28.cpp" [=[
#include "cxx_batch28_h.hpp"
#if !defined(__GXX_WEAK__) || !__GXX_WEAK__
#error "__GXX_WEAK__ must be 1"
#endif
extern "C++" {
    int b28_aliased(int x) __asm("b28_c_target");
}
int main() {
    using namespace b28ns;
    int r = take_durs(sub::Dur<long, Rat<1, 1>>{3}, sub::Dur<long, Rat<1, 1000>>{4}); // 7
    r += b28_aliased(5); // +10 = 17
    if (tag[0] == 'A' && tag[1] == 'B' && zero_g == 0) r += 6; // +6 = 23
    DefCtor dc;
    r += dc.x; // +7 = 30
    int arr[2] = {1, 2};
    Iter<int> i0{&arr[0]}, i1{&arr[0]}, i2{&arr[1]};
    if ((i0 == i1) && !(i0 == i2)) r += 4; // +4 = 34
    Key k1{1, 2}, k2{1, 5}, k3{1, 2};
    if ((k1 < k2) && (k2 > k1) && (k1 == k3) && !(k1 == k2)) r += 5; // +5 = 39
    r += add_one<int>(2); // +3 = 42
    return r;
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -I "${OUT}" -o "${OUT}/cxx_batch28_tu2.o"
                        "${OUT}/cxx_batch28_tu2.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -I "${OUT}" -o "${OUT}/cxx_batch28.o"
                        "${OUT}/cxx_batch28.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch28.o" "${OUT}/cxx_batch28_tu2.o"
                        -o "${OUT}/cxx_batch28" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch28" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch28 expected exit 42, got ${st}")
        endif()

        # 45. Batch 29: C --tu-obj ELF TLS (.tdata/.tbss STT_TLS) shared with C++ extern thread_local,
        #     out-of-line class template static data members (regular + thread_local), and explicit
        #     class & function template instantiations across TUs
        file(WRITE "${OUT}/cxx_batch29_c.c" [=[
_Thread_local int b29_tls_arr[4] = {0};
_Thread_local int b29_tls_init = 7;
void b29_c_bump(void) {
    b29_tls_arr[1] += b29_tls_init;
}
]=])
        file(WRITE "${OUT}/cxx_batch29_h.hpp" [=[
template<typename T>
struct B29Factory {
    static T acc;
};
template<typename T>
T B29Factory<T>::acc;

template<typename T>
struct B29Tss {
    static thread_local T *ptr;
};
template<typename T>
thread_local T *B29Tss<T>::ptr;

template<typename T>
struct B29Box {
    T val;
    B29Box(T v);
    ~B29Box();
    T get() const;
};

struct B29Mgr {
    int base;
    template<typename T> T read(int k) const;
};
]=])
        file(WRITE "${OUT}/cxx_batch29_tu2.cpp" [=[
#include "cxx_batch29_h.hpp"

template<typename T> B29Box<T>::B29Box(T v) : val(v) {}
template<typename T> B29Box<T>::~B29Box() {}
template<typename T> T B29Box<T>::get() const { return val + 3; }
template class B29Box<int>;

template<typename T> T B29Mgr::read(int k) const { return (T)(base + k); }
template int B29Mgr::read<int>(int) const;
]=])
        file(WRITE "${OUT}/cxx_batch29.cpp" [=[
#include "cxx_batch29_h.hpp"
extern "C" {
    extern thread_local int b29_tls_arr[4];
    extern thread_local int b29_tls_init;
    void b29_c_bump();
}
int main() {
    b29_tls_arr[1] = 3;
    b29_c_bump(); // b29_tls_arr[1] == 10
    B29Factory<int>::acc = 5;
    int x = 6;
    B29Tss<int>::ptr = &x;
    B29Box<int> box(10); // box.get() == 13
    B29Mgr mgr{5};       // mgr.read<int>(3) == 8
    // 10 + 5 + 6 + 13 + 8 = 42
    return b29_tls_arr[1] + B29Factory<int>::acc + *B29Tss<int>::ptr + box.get() + mgr.read<int>(3);
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" --tu-obj -c -o "${OUT}/cxx_batch29_c.o"
                        "${OUT}/cxx_batch29_c.c" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -I "${OUT}" -o "${OUT}/cxx_batch29_tu2.o"
                        "${OUT}/cxx_batch29_tu2.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -I "${OUT}" -o "${OUT}/cxx_batch29.o"
                        "${OUT}/cxx_batch29.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch29.o" "${OUT}/cxx_batch29_tu2.o" "${OUT}/cxx_batch29_c.o"
                        -o "${OUT}/cxx_batch29" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch29" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch29 expected exit 42, got ${st}")
        endif()

        # 46. Batch 30: in-class = default copy-assignment on non-copyable template payload is implicitly inline
        #     (must not be force-seeded), and explicit class instantiation with defaulted ctor preserves *depth*
        file(WRITE "${OUT}/cxx_batch30.cpp" [=[
struct B30NoCopy {
    int v;
    B30NoCopy() : v(20) {}
    B30NoCopy(const B30NoCopy &) = delete;
    B30NoCopy &operator=(const B30NoCopy &) = delete;
};
template<typename T>
struct B30Opt {
    T val;
    B30Opt() = default;
    B30Opt &operator=(const B30Opt &) = default;
    int get() const { return val.v; }
};
template<typename T>
struct B30Table {
    T base = 22;
    B30Table() = default;
    T get() const { return base; }
};
template class B30Table<int>;
int main() {
    B30Opt<B30NoCopy> opt;
    B30Table<int> tbl;
    return opt.get() + tbl.get();
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch30.o"
                        "${OUT}/cxx_batch30.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch30.o"
                        -o "${OUT}/cxx_batch30" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch30" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch30 expected exit 42, got ${st}")
        endif()

        # 47. Batch 31: portable vector ptest builtins (__builtin_ia32_ptestz/c/nzc 128 & 256)
        file(WRITE "${OUT}/cxx_batch31.cpp" [=[
typedef long long v4di __attribute__((vector_size(32)));
int main() {
    v4di a = { 0, 0, 0, 0 };
    v4di b = { 1, 2, 3, 4 };
    v4di c = { 1, 0, 0, 0 };
    int r = 0;
    if (__builtin_ia32_ptestz256(a, b)) r += 10;     // (0 & b) == 0 -> 1
    if (!__builtin_ia32_ptestz256(c, b)) r += 10;    // (c & b) != 0 -> 0
    if (__builtin_ia32_ptestc256(b, c)) r += 11;     // (~b & c) == 0 -> 1
    if (__builtin_ia32_ptestnzc256(c, b)) r += 11;   // (c & b) != 0 && (~c & b) != 0 -> 1
    return r; // 42
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch31.o"
                        "${OUT}/cxx_batch31.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch31.o"
                        -o "${OUT}/cxx_batch31" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch31" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch31 expected exit 42, got ${st}")
        endif()

        # 48. Batch 32: block-scope static initialized by [this]-capturing lambda inside explicitly instantiated class template
        file(WRITE "${OUT}/cxx_batch32.cpp" [=[
static int g_b32_calls = 0;
int b32_runtime_val() { g_b32_calls += 1; return 20; }
struct B32RT {
    int offset;
    int get() const { return offset; }
};
template<typename P>
struct B32Cache {
    B32RT rt;
    int query();
};
template<typename P>
int B32Cache<P>::query() {
    static const int a = [this] { return rt.get(); }();
    static const int b = [] { return b32_runtime_val(); }();
    return a + b;
}
template class B32Cache<int>;
struct B32Api { int v; };
static int g_b32_api_calls = 0;
const B32Api &b32_get_api() {
    static const B32Api api = [] {
        g_b32_api_calls += 1;
        return B32Api{42};
    }();
    return api;
}
int main() {
    if (g_b32_calls != 0 || g_b32_api_calls != 0) return 2; // must NOT be hoisted into __xcc_c_init!
    B32Cache<int> c{{21}};
    int v1 = c.query(); // 21 + 20 = 41, g_b32_calls = 1
    int v2 = c.query(); // cached: 41, g_b32_calls still 1
    if (b32_get_api().v != 42 || g_b32_api_calls != 1) return 3;
    return (v1 == 41 && v2 == 41) ? (v1 + g_b32_calls) : 1; // 42
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch32.o"
                        "${OUT}/cxx_batch32.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch32.o"
                        -o "${OUT}/cxx_batch32" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch32" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch32 expected exit 42, got ${st}")
        endif()

        # 49. Batch 33: __USER_LABEL_PREFIX__, return-type deduction on explicit specs/insts,
        #     non-inline explicit fn template specializations, out-of-line abbreviated member templates,
        #     and partial ordering of dependent class-template params vs concrete typedefs
        file(WRITE "${OUT}/cxx_batch33.h" [=[
#define B33_STR2(x) #x
#define B33_STR(x) B33_STR2(x)
extern "C" int b33_asm_real() __asm(B33_STR(__USER_LABEL_PREFIX__) "b33_asm_target");

template<typename T> struct B33Box { T v; };
struct B33Holder {
    B33Box<int> ib{10};
    B33Box<long> lb{5};
    template<typename T> B33Box<T> &Get();
};

struct B33Parser {
    int vals[2] = { 3, 4 };
    int idx = 0;
    template<typename T> T Pop();
};
template<> inline int B33Parser::Pop() { return vals[idx++]; }

struct B33Repo {
    template<typename T> using Handle = B33Box<T>;
    template<typename T> using Set = B33Box<Handle<T>>;
    struct Table {
        Set<int> si{{6}};
        template<typename T> Set<T> &Pick();
    };
    Table tab;
};

struct B33Emitter {
    template<typename Dst, typename Src> Dst BitCast(Src s);
};

struct B33Svc {
    int base = 2;
    int load(int x, auto &&fn);
};

template<typename Traits>
struct B33Dev {
    int scale = Traits::k;
    int walk(int x, auto f1, auto f2);
};
template<typename Traits>
int B33Dev<Traits>::walk(int x, auto f1, auto f2) {
    return scale + f1(x) + f2(x);
}
struct B33Traits { static constexpr int k = 3; };

namespace b33_po {
template<class Tag, class T> struct ErrInfo { T v; };
struct TagA {};
typedef ErrInfo<TagA, int> InfoA;
template<class E, class Tag, class T> int set_info(const E &, const ErrInfo<Tag, T> &);
template<class E> int set_info(const E &e, const InfoA &a) { return e.x + a.v; }
template<class A, class B> struct NormIt { int v; };
template<class T> int niter(T) { return 99; }
template<class A, class B> int niter(NormIt<A, B> x) { return x.v; }
template<class Clock, class Dur> struct TP {
    static_assert(sizeof(typename Clock::tag) > 0);
    int v;
};
struct SteadyClock { using tag = int; };
template<class C, class D> int to_clk(const TP<C, D> &) { return 99; }
template<class D> int to_clk(const TP<SteadyClock, D> &x) { return x.v; }
struct Exc { int x; };
struct Arr4 { int a[4]; };
inline constexpr Arr4 g_arr = []() constexpr {
    Arr4 r{};
    r.a[0] = 1;
    return r;
}();
}
]=])
        file(WRITE "${OUT}/cxx_batch33_tu2.cpp" [=[
#include "cxx_batch33.h"
extern "C" int b33_asm_target() { return 2; }
template<typename T> B33Box<T> &B33Holder::Get() { return ib; }
template B33Box<int> &B33Holder::Get();
template<> B33Repo::Set<int> &B33Repo::Table::Pick() { return si; }
template<> int B33Emitter::BitCast<int, float>(float f) { return (int)f; }
]=])
        file(WRITE "${OUT}/cxx_batch33_tu1.cpp" [=[
#include "cxx_batch33.h"
int B33Svc::load(int x, auto &&fn) { return base + fn(x); }
int main() {
    int r = 0;
    r += b33_asm_real();                           // 2
    B33Holder h;
    r += h.Get<int>().v;                           // 10 -> 12
    B33Parser p;
    r += p.Pop<int>();                             // 3  -> 15
    B33Repo repo;
    repo.tab.si.v.v = 6;
    r += repo.tab.Pick<int>().v.v;                 // 6  -> 21
    B33Emitter em;
    r += em.BitCast<int, float>(4.0f);             // 4  -> 25
    B33Svc svc;
    r += svc.load(3, [](int a) { return a + 1; }); // 2 + 4 = 6 -> 31
    B33Dev<B33Traits> dev;
    r += dev.walk(2, [](int a) { return a; }, [](int a) { return a + 1; }); // 3 + 2 + 3 = 8 -> 39
    b33_po::Exc ex{1};
    r += b33_po::set_info(ex, b33_po::InfoA{1});   // 1 + 1 = 2 -> 41
    r += b33_po::niter(b33_po::NormIt<int, int>{0}) + b33_po::to_clk(b33_po::TP<b33_po::SteadyClock, int>{0}) + b33_po::g_arr.a[0]; // 0 + 0 + 1 = 1 -> 42
    return r;
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -I "${OUT}" -o "${OUT}/cxx_batch33_tu2.o"
                        "${OUT}/cxx_batch33_tu2.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -I "${OUT}" -o "${OUT}/cxx_batch33_tu1.o"
                        "${OUT}/cxx_batch33_tu1.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch33_tu1.o" "${OUT}/cxx_batch33_tu2.o"
                        -o "${OUT}/cxx_batch33" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch33" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch33 expected exit 42, got ${st}")
        endif()

        # 50. Batch 35: cbcaot FP block-local cache invalidation on rec-aot-rel-addr (float init followed by global array zero-init)
        file(WRITE "${OUT}/cxx_batch35.cpp" [=[
struct B35Big {
    char tag[4];
    int data[128];
};
float g_b35_f = 1.5f;
double g_b35_d = (double)1.5f;
B35Big g_b35_big = { {'B', 'M', 'O', 'K'}, {} };
struct B35FnTab { int (*fn)(int); };
constexpr B35FnTab g_b35_tab[] = { B35FnTab{ [](int v) -> int { return v + 1; } } };
int main() {
    int ok = (g_b35_f == 1.5f && g_b35_d == 1.5 && g_b35_big.tag[0] == 'B' && g_b35_big.tag[1] == 'M'
              && g_b35_big.data[127] == 0 && g_b35_tab[0].fn(41) == 42);
    return ok ? 42 : 1;
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch35.o"
                        "${OUT}/cxx_batch35.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch35.o"
                        -o "${OUT}/cxx_batch35" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch35" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch35 expected exit 42, got ${st}")
        endif()

        # 51. Batch 36: explicit class specializations and extern template classes do not inherit primary out-of-line static data members
        file(WRITE "${OUT}/cxx_batch36.h" [=[
template<typename T>
struct B36Facet {
    static int id;
};
template<typename T>
int B36Facet<T>::id = 99;

template<>
struct B36Facet<char> {
    static int id;
};

extern template struct B36Facet<short>;
]=])
        file(WRITE "${OUT}/cxx_batch36_tu2.cpp" [=[
template<typename T>
struct B36Facet {
    static int id;
};
template<typename T>
int B36Facet<T>::id = 12;
template<>
struct B36Facet<char> {
    static int id;
};
int B36Facet<char>::id = 20;
template struct B36Facet<short>;
]=])
        file(WRITE "${OUT}/cxx_batch36_tu1.cpp" [=[
#include "cxx_batch36.h"
int main() {
    // char: explicit spec -> TU2's 20; short: extern template -> TU2's 12; int: primary OOMV -> 99
    if (B36Facet<int>::id != 99) return 1;
    return B36Facet<char>::id + B36Facet<short>::id + 10; // 20 + 12 + 10 = 42
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -I "${OUT}" -o "${OUT}/cxx_batch36_tu2.o"
                        "${OUT}/cxx_batch36_tu2.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -I "${OUT}" -o "${OUT}/cxx_batch36_tu1.o"
                        "${OUT}/cxx_batch36_tu1.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch36_tu1.o" "${OUT}/cxx_batch36_tu2.o"
                        -o "${OUT}/cxx_batch36" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch36" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch36 expected exit 42, got ${st}")
        endif()

        # 52. Batch 36b: PR #6061 review regressions — ELF .tbss alignment bias with non-64-byte .tdata,
        #     standalone non-VLA C cpuid (=a/=b/=c/=d addr-taken and +a/+c read-write constraints),
        #     g>=8 float thunk arg 64-bit zero-extension, and unreferenced zero-init C++ thread_local export
        file(WRITE "${OUT}/cxx_batch36b_c.c" [=[
_Thread_local int b36b_tinit = 7;
/* No explicit initializer -> placed in .tbss after 4-byte .tdata; tests tbss-bias alignment preservation */
_Thread_local double b36b_tdbl;
_Alignas(16) _Thread_local int b36b_tarr[4];

/* Standalone non-VLA function (hascu == 0): outputs are register-allocation candidates unless marked addr-taken */
int b36b_cpuid_nonvla(void) {
    unsigned int a0 = 0xDEADBEEFu, b0 = 0xDEADBEEFu, c0 = 0xDEADBEEFu, d0 = 0xDEADBEEFu;
    __asm__("cpuid" : "=a"(a0), "=b"(b0), "=c"(c0), "=d"(d0) : "a"(0), "c"(0));
    if (a0 == 0 || a0 == 0xDEADBEEFu || b0 == 0) return 1;

    /* Read-write +a / +c constraints must pass leaf/subleaf in and write outputs back */
    unsigned int ra0 = 0, rb0 = 0, rc0 = 0, rd0 = 0;
    __asm__("cpuid" : "+a"(ra0), "=b"(rb0), "+c"(rc0), "=d"(rd0));
    if (ra0 != a0 || rb0 != b0 || rc0 != c0 || rd0 != d0) return 2;

    unsigned int ra1 = 1, rb1 = 0, rc1 = 0, rd1 = 0;
    __asm__("cpuid" : "+a"(ra1), "=b"(rb1), "+c"(rc1), "=d"(rd1));
    if (ra1 == 0 || ra1 == ra0) return 3;
    return 0;
}

int b36b_tls_check(void) {
    if (b36b_tinit != 7) return 10;
    if (((unsigned long)&b36b_tarr % 16) != 0) return 11;
    if (((unsigned long)&b36b_tdbl % 8) != 0) return 12;
    if (b36b_tarr[0] != 0 || b36b_tarr[3] != 0 || b36b_tdbl != 0.0) return 13;
    b36b_tarr[2] = 19;
    b36b_tdbl = 1.5;
    return (b36b_tarr[2] == 19 && b36b_tdbl == 1.5) ? 0 : 14;
}

int b36b_late_float(int i0, int i1, int i2, int i3, int i4, int i5, int i6, int i7, int i8, float f9, double d10) {
    union { float f; unsigned int u; } fu;
    fu.f = f9;
    if (fu.u != 0x40200000u) return -1;
    return i0 + i1 + i2 + i3 + i4 + i5 + i6 + i7 + i8 + (int)(f9 * 2.0f) + (int)d10;
}
]=])
        file(WRITE "${OUT}/cxx_batch36b_tu2.cpp" [=[
// Unreferenced zero-init external thread_local global in TU2 must still be placed & exported for TU1
thread_local int g_b36b_unref_tls;
]=])
        file(WRITE "${OUT}/cxx_batch36b_tu1.cpp" [=[
extern "C" {
    int b36b_cpuid_nonvla(void);
    int b36b_tls_check(void);
    int b36b_late_float(int, int, int, int, int, int, int, int, int, float, double);
    extern thread_local int b36b_tinit;
    extern thread_local int b36b_tarr[4];
}
extern thread_local int g_b36b_unref_tls;

int main() {
    int r = b36b_cpuid_nonvla();
    if (r != 0) return r;
    r = b36b_tls_check();
    if (r != 0) return r;
    if (((unsigned long)&b36b_tarr % 16) != 0) return 15;
    if (b36b_tinit != 7 || b36b_tarr[2] != 19) return 16;
    if (g_b36b_unref_tls != 0) return 17;
    g_b36b_unref_tls = 23;
    int lf = b36b_late_float(1, 1, 1, 1, 1, 1, 1, 1, 1, 2.5f, 5.0); // 9 + 5 + 5 = 19
    if (lf != 19) return 18;
    return g_b36b_unref_tls + lf; // 23 + 19 = 42
}
]=])
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" --tu-obj -c -o "${OUT}/cxx_batch36b_c.o"
                        "${OUT}/cxx_batch36b_c.c" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch36b_tu2.o"
                        "${OUT}/cxx_batch36b_tu2.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" -c -o "${OUT}/cxx_batch36b_tu1.o"
                        "${OUT}/cxx_batch36b_tu1.cpp" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${CC}" -no-pie "${OUT}/cxx_batch36b_tu1.o" "${OUT}/cxx_batch36b_tu2.o"
                        "${OUT}/cxx_batch36b_c.o" -o "${OUT}/cxx_batch36b" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
        execute_process(COMMAND "${OUT}/cxx_batch36b" RESULT_VARIABLE st TIMEOUT 60)
        if(NOT st EQUAL 42)
            message(FATAL_ERROR "cxx_batch36b expected exit 42, got ${st}")
        endif()
    endif()
endif()
