# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for WebAssembly (wasm32/wasm64 bare and WASI).
xspe_cabi_target(wasm32-cabi
    ABI wasm32-cabi
    DEFISA state.lisp
    ELF OFF
    PREDEF __wasm__ 1 __wasm32__ 1 __wasm32 1)

xspe_cabi_target(wasm64-cabi
    ABI wasm64-cabi
    DEFISA state.lisp
    ELF OFF
    PREDEF __wasm__ 1 __wasm64__ 1 __wasm64 1)

xspe_cabi_target(wasm32-wasi
    ABI wasm32-cabi
    DEFISA state.lisp
    ELF OFF
    PREDEF __wasm__ 1 __wasm32__ 1 __wasm32 1 __wasi__ 1)

xspe_cabi_target(wasm64-wasi
    ABI wasm64-cabi
    DEFISA state.lisp
    ELF OFF
    PREDEF __wasm__ 1 __wasm64__ 1 __wasm64 1 __wasi__ 1)
