#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
# Copyright 2026 the ScarletNX contributors
"""winheaders.py - how far xcc reads the headers of Windows by MinGW-w64 (issue #4410). Work in progress: a probe that
prints, no test of ctest yet.

  winheaders.py --xcc XCC --mingw LLVM_MINGW_PREFIX --src XSPE --out DIR

1. Each word of C that the headers use, alone: ok, or xcc's first message.
2. Each header as it is, by xcc's own preprocessor.
3. Each header by clang's preprocessor (x86's intrinsic headers empty), with the words that xcc lacks taken out and its
   missing builtins declared. That shows only that the rest parses: packing, alignment, imports and inline assembly are
   gone from the text, so the layouts are wrong and nothing of it may run.
"""
import argparse
import pathlib
import re
import subprocess

WORDS = [
    ("attribute aligned", "typedef int T __attribute__((aligned(16))); T a;"),
    ("attribute dllimport", "__attribute__((dllimport)) int f(void); int g(void){return f();}"),
    ("attribute stdcall", "int __attribute__((__stdcall__)) f(int a){return a;}"),
    ("attribute cdecl", "int __attribute__((__cdecl__)) f(int a){return a;}"),
    ("attribute ms_abi", "int __attribute__((ms_abi)) f(int a){return a;}"),
    ("attribute gnu_inline", "extern __inline__ __attribute__((__always_inline__,__gnu_inline__)) int f(int a){return a;}"),
    ("attribute selectany", "__attribute__((selectany)) const int k = 1;"),
    ("attribute uuid", '__attribute__((uuid("00000000-0000-0000-0000-000000000000"))) struct S { int a; };'),
    ("attribute vector_size", "typedef float V __attribute__((__vector_size__(16))); V v;"),
    ("__declspec", "__declspec(dllimport) int f(void); int g(void){return f();}"),
    ("__stdcall", "int __stdcall f(int a){return a;}"),
    ("__int64", "__int64 a; unsigned __int64 b;"),
    ("unnamed union", "typedef struct { __extension__ union { struct { int lo, hi; }; long long q; }; } L; int g(L*l){return l->hi;}"),
    ("#pragma pack", '#pragma pack(push,1)\nstruct P { char a; int b; };\n#pragma pack(pop)\n_Static_assert(sizeof(struct P)==5,"pack");'),
    ("_Pragma", '_Pragma("pack(push,2)") struct Q { char a; int b; }; _Pragma("pack(pop)")\n_Static_assert(sizeof(struct Q)==6,"pack");'),
    ("push_macro", '#define A 1\n#pragma push_macro("A")\n#undef A\n#define A 2\n#pragma pop_macro("A")\n_Static_assert(A==1,"macro");'),
    ("asm label", 'int f(void) __asm__("g_real"); int h(void){return f();}'),
    ("asm gs:", 'unsigned long long f(void){ unsigned long long r; __asm__("movq %%gs:%1,%0":"=r"(r):"m"(*(unsigned long long*)0x30)); return r; }'),
    ("__WCHAR_TYPE__", 'typedef __WCHAR_TYPE__ W; W w;'),
    ("wide character of 2 bytes", "_Static_assert(sizeof(L'a')==2,\"wchar\");"),
    ("long of 4 bytes", '_Static_assert(sizeof(long)==4,"LLP64");'),
    ("#include_next", "#include_next <stddef.h>\nint x;"),
    ("__has_include_next", "#if __has_include_next(<stddef.h>)\n#endif\nint x;"),
    ("__has_builtin", "#if __has_builtin(__builtin_llabs)\n#endif\nint x;"),
    ("defined out of a macro", "#define M(n) (!defined(X_ ## n))\n#if M(a)\nint x;\n#else\n#error M\n#endif"),
    ("__builtin_va_list", "int f(int n, ...){ __builtin_va_list a; __builtin_va_start(a,n); int r=__builtin_va_arg(a,int); __builtin_va_end(a); return r; }"),
    ("__builtin_offsetof", "struct S { int a, b; }; int k = __builtin_offsetof(struct S, b);"),
    ("__sync_fetch_and_add", "long f(long volatile*p){return __sync_fetch_and_add(p,1);}"),
    ("__sync_val_compare_and_swap", "long f(long volatile*p){return __sync_val_compare_and_swap(p,1,2);}"),
    ("__builtin_llabs", "long long f(long long a){return __builtin_llabs(a);}"),
    ("_mm_sfence", "void f(void){__builtin_ia32_sfence();}"),
    ("enum before its body", "typedef enum E E;"),
    ("__int128", "typedef __int128 I; I v;"),
]
HEADERS = ["stdio.h", "windows.h", "winsock2.h", "d3d12.h", "d3d12sdklayers.h", "dxgi1_5.h", "xinput.h", "mmsystem.h", "objbase.h"]
INTRINSICS = "x86intrin immintrin emmintrin xmmintrin mmintrin pmmintrin tmmintrin smmintrin ammintrin mm3dnow wmmintrin cpuid mm_malloc"


def cut(text, word):
    """TEXT without WORD(...), its lines kept"""
    out, at = [], 0
    for m in re.finditer(r"\b" + word + r"\b\s*(?:__volatile__|volatile)?\s*\(", text):
        if m.start() < at:
            continue
        out.append(text[at:m.start()])
        deep, end = 1, m.end()
        while deep:
            deep += {"(": 1, ")": -1}.get(text[end], 0)
            end += 1
        out.append("\n" * text.count("\n", m.start(), end))
        at = end
    return "".join(out) + text[at:]


def strip(text):
    for word in ("__attribute__", "__declspec", "__asm__"):
        text = cut(text, word)
    text = re.sub(r"\b(__stdcall|__cdecl|__fastcall|__unaligned)\b", "", text)
    text = re.sub(r"\b__int64\b", "long long", text)
    text = re.sub(r"\b__builtin_va_list\b", "char *", text)
    return re.sub(r"__builtin_offsetof\s*\(([^,()]+),\s*([^()]+)\)", r"((unsigned long long)&((\1*)0)->\2)", text)


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    for name in ("--xcc", "--mingw", "--src", "--out"):
        ap.add_argument(name, required=True, type=pathlib.Path)
    a = ap.parse_args()
    a.out.mkdir(parents=True, exist_ok=True)
    inc = a.mingw / "generic-w64-mingw32/include"
    stub = a.out / "stub"
    stub.mkdir(exist_ok=True)
    for name in INTRINSICS.split():
        (stub / (name + ".h")).write_text("")

    def xcc(path, *more):
        r = subprocess.run([a.xcc.resolve(), "-t", "x86_64-win64", "--os=windows", *more, "-c", "-o", a.out / "o.obj", path],
                           capture_output=True, text=True, timeout=300, check=False)
        said = (r.stdout + r.stderr).strip().split("\n")[0].replace(str(inc) + "/", "").replace(str(a.out) + "/", "")
        return "ok" if r.returncode == 0 else said or "status %d and no message" % r.returncode

    for name, text in WORDS:
        path = a.out / "word.c"
        path.write_text(text + "\n")
        print("word  %-28s %s" % (name, xcc(path)))
    units = [(h, "#include <windows.h>\n#include <%s>\nint x;\n" % h) for h in HEADERS if h not in ("stdio.h", "winsock2.h")]
    units += [(h, "#include <%s>\nint x;\n" % h) for h in ("stdio.h", "winsock2.h")]
    units.append(("hostos_probe.c", (a.src / "cmake/hostos_probe.c").read_text()))
    for name, text in units:
        path = a.out / "unit.c"
        path.write_text(text)
        print("whole %-28s %s" % (name, xcc(path, "-isystem", inc)))
    for name, text in units:
        path, pre = a.out / "unit.c", a.out / "pre.c"
        path.write_text(text)
        subprocess.run([a.mingw / "bin/x86_64-w64-mingw32-clang", "-E", "-nostdinc", "-isystem", stub, "-isystem", inc,
                        path, "-o", pre], check=True)
        body, missing = strip(pre.read_text()), []
        while True:
            pre.write_text(" ".join("long long %s();" % m for m in missing) + "\n" + body)
            said = xcc(pre)
            m = re.search(r"'(__\w+)' is not declared", said)
            if not m or m[1] in missing:
                break
            missing.append(m[1])
        print("rest  %-28s %s; declared for it: %s" % (name, said, " ".join(missing)))


main()
