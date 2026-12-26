# SPDX-License-Identifier: GPL-3.0-or-later
# wasm_opcodes_regen and wasm_module_regen are registered by tools/isagen/sources.cmake.
foreach(test enc sem fetch)
    add_test(NAME wasm_${test} COMMAND $<TARGET_FILE:ctil> @${xspe_ctil_optdir}/wasm_${test}.rsp
        --eval ${xspe_ctil_cache_args} ${XSPE_CORE} ${XSPE_WASM} ${CMAKE_CURRENT_LIST_DIR}/${test}.lisp)
endforeach()
xspe_lower_test(wasm ${XSPE_CORE} ${XSPE_WASM} ${CMAKE_CURRENT_LIST_DIR}/prog.lisp)
# every numeric instruction on edge operands, evaluated and lowered: the same hash for each in both golden files
xspe_eval_test(wasm_num ${XSPE_CORE} ${XSPE_WASM} ${CMAKE_CURRENT_LIST_DIR}/rows.lisp ${CMAKE_CURRENT_LIST_DIR}/num.lisp
    ${CMAKE_CURRENT_LIST_DIR}/numrun.lisp)
xspe_lower_test(wasm_num ${XSPE_CORE} ${XSPE_WASM} ${CMAKE_CURRENT_LIST_DIR}/rows.lisp ${CMAKE_CURRENT_LIST_DIR}/num.lisp)
# the module reader (src/lib/wasmmod.lisp) on our own modules (wmods.lisp) and on broken copies, and the store
# (src/sys/wasm/link.lisp) linking one to another by name, each failing import rolled back; src/sys/wasm runs
# the ISA's executor (run.lisp), so its files come after the ISA's
set(wasm_saved ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/sys/wasm/files.cmake)
set(wasm_sys ${XSPE_LISP})
set(XSPE_LISP ${wasm_saved})
xspe_eval_test(wasm_modread ${XSPE_CORE} ${XSPE_LIB} ${XSPE_WASM} ${wasm_sys} ${CMAKE_CURRENT_LIST_DIR}/wmods.lisp
    ${CMAKE_CURRENT_LIST_DIR}/modread.lisp ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_eval_test(wasm_link ${XSPE_CORE} ${XSPE_LIB} ${XSPE_WASM} ${wasm_sys} ${CMAKE_CURRENT_LIST_DIR}/wmods.lisp
    ${CMAKE_CURRENT_LIST_DIR}/link.lisp ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
# the store's memories and tables: their bytes and elements, the segments writing them (a trap after allocation
# taking nothing back), memory.grow and its room
xspe_eval_test(wasm_segs ${XSPE_CORE} ${XSPE_LIB} ${XSPE_WASM} ${wasm_sys} ${CMAKE_CURRENT_LIST_DIR}/wmods.lisp
    ${CMAKE_CURRENT_LIST_DIR}/segs.lisp ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
# W3C memory_grow.wast spec assertions (804-page grow, 6-page byte-by-byte zero check, bounds, operand positions,
# grown-memory imports, and reuse zeroing after reset): lowered because check-memory-zero runs ~5M instructions
xspe_lower_run(wasm_memgrow wasm_memgrow NO_ECL ${XSPE_CORE} ${XSPE_LIB} ${XSPE_WASM} ${wasm_sys}
    ${CMAKE_CURRENT_LIST_DIR}/wmods.lisp ${CMAKE_CURRENT_LIST_DIR}/memgrow.lisp)
# running modules: calls, blocks, calls between instances, the WASI host functions, traps, the fuel
xspe_eval_test(wasm_wasi ${XSPE_CORE} ${XSPE_LIB} ${XSPE_WASM} ${wasm_sys} ${CMAKE_CURRENT_LIST_DIR}/wmods.lisp
    ${CMAKE_CURRENT_LIST_DIR}/wasi.lisp ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
# the same, lowered to C (the runner, the WASI functions and the ISA's fetch in a kit's form): wasm_wasi's lines
# without the eval's [exit 0], which a lowered program does not print
xspe_lower_run(lower_wasm_wasi lower_wasm_wasi ${XSPE_CORE} ${XSPE_LIB} ${XSPE_WASM} ${wasm_sys}
    ${CMAKE_CURRENT_LIST_DIR}/wmods.lisp ${CMAKE_CURRENT_LIST_DIR}/wasi.lisp)

# The oracles. The numeric instructions on edge operands, each result against an engine's: V8 (node) and SpiderMonkey
# (js). engine.lisp makes the module and the cases, engine.js compares. JavaScriptCore has no relaxed SIMD yet.
find_program(XSPE_NODE node)
find_program(XSPE_SPIDERMONKEY NAMES js js140 js128 js115)
string(REPLACE ";" "|" wasm_engine_input "${XSPE_CORE};${XSPE_WASM};${CMAKE_CURRENT_LIST_DIR}/rows.lisp;${CMAKE_CURRENT_LIST_DIR}/engine.lisp")
foreach(engine v8=XSPE_NODE spidermonkey=XSPE_SPIDERMONKEY)
    string(REPLACE "=" ";" engine ${engine})
    list(GET engine 1 program)
    list(GET engine 0 engine)
    if(${program})
        add_test(NAME wasm_engine_${engine} COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil>
            -DOPTS=@${xspe_ctil_optdir}/wasm_engine_${engine}.rsp ${xspe_test_caches} "-DINPUT=${wasm_engine_input}"
            -DHEAD=${CMAKE_CURRENT_LIST_DIR}/engine.js -DOUT=${CMAKE_CURRENT_BINARY_DIR}/wasm/${engine}.js
            -DTOOL=${${program}} -P ${CMAKE_CURRENT_LIST_DIR}/engine.cmake)
    endif()
endforeach()
# the same cases in Wasmtime, as a script of the test suite's form
find_program(XSPE_WASMTIME wasmtime)
find_package(Python3 COMPONENTS Interpreter QUIET)
if(XSPE_WASMTIME AND Python3_Interpreter_FOUND)
    add_test(NAME wasm_engine_wasmtime COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil>
        -DOPTS=@${xspe_ctil_optdir}/wasm_engine_wasmtime.rsp ${xspe_test_caches} "-DINPUT=${wasm_engine_input}"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/wasm/wasmtime.js
        "-DTOOL=${Python3_EXECUTABLE}|${CMAKE_CURRENT_LIST_DIR}/wastime.py|${XSPE_WASMTIME}"
        -P ${CMAKE_CURRENT_LIST_DIR}/engine.cmake)
endif()

# The W3C test suite ([WASM3] test/core, and the threads proposal's atomic.wast), which wasm-tools turns into binary
# modules and spec.py into one script: XSPE_WASM_SUITE and XSPE_WASM_THREADS_SUITE, by default what XSPE_REGEN fetched.
find_program(XSPE_WASM_TOOLS wasm-tools)
set(XSPE_WASM_SUITE "" CACHE PATH "the test/core folder of WebAssembly/spec at cmake/deps.cmake's commit")
set(XSPE_WASM_THREADS_SUITE "" CACHE PATH "the test/core/threads folder of WebAssembly/threads at cmake/deps.cmake's commit")
set(wasm_suite ${XSPE_WASM_SUITE})
if(NOT wasm_suite AND XSPE_WASM_SPEC)
    set(wasm_suite ${XSPE_WASM_SPEC}/../test/core)
endif()
set(wasm_threads_suite ${XSPE_WASM_THREADS_SUITE})
if(NOT wasm_threads_suite AND XSPE_WASM_THREADS)
    set(wasm_threads_suite ${XSPE_WASM_THREADS}/test/core/threads)
endif()
if(XSPE_WASM_TOOLS AND Python3_Interpreter_FOUND)
    foreach(suite spec threads)
        if(suite STREQUAL "spec")
            set(root ${wasm_suite})
            file(GLOB_RECURSE scripts ${root}/*.wast)
        else()
            set(root ${wasm_threads_suite})
            set(scripts ${root}/atomic.wast)
        endif()
        if(NOT root OR NOT EXISTS "${root}")
            continue()
        endif()
        set(script ${CMAKE_CURRENT_BINARY_DIR}/wasm/${suite}.bin)
        file(MAKE_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}/wasm)
        add_test(NAME wasm_${suite}_script COMMAND Python3::Interpreter ${CMAKE_CURRENT_LIST_DIR}/spec.py
            ${XSPE_WASM_TOOLS} ${script} ${root} ${scripts})
        set_tests_properties(wasm_${suite}_script PROPERTIES FIXTURES_SETUP wasm_${suite}_script)
        xspe_lower_run(wasm_${suite} wasm_${suite} NO_ECL ${XSPE_CORE} ${XSPE_LIB} ${XSPE_WASM} ${wasm_sys}
            ${CMAKE_CURRENT_LIST_DIR}/spec.lisp ARGS ${script})
        set_tests_properties(wasm_${suite} PROPERTIES FIXTURES_REQUIRED wasm_${suite}_script)
    endforeach()
endif()

# The emitter: a module with every instruction of an edition, its text the golden file; the module's own validator
# accepts it. The first is lowered too (the same lines; the last, of 651 functions, compiles for a minute and more).
# wasm_val_<edition>: wasm-tools accepts it with that edition's features and not with fewer, and names each function's
# instruction as we do (val.py).
foreach(edition mvp:wasm1:- wasm20:wasm2:wasm1 wasm30:wasm3,threads:wasm2)
    string(REPLACE ":" ";" edition ${edition})
    list(GET edition 0 model)
    list(GET edition 1 features)
    list(GET edition 2 below)
    xspe_wasm_files(wasm_files ${model})
    xspe_eval_test(wasm_emit_${model} ${XSPE_CORE} ${wasm_files} ${CMAKE_CURRENT_LIST_DIR}/emit.lisp
        ${CMAKE_CURRENT_LIST_DIR}/numrun.lisp)
    if(model STREQUAL "mvp")
        xspe_lower_test(wasm_emit_${model} ${XSPE_CORE} ${wasm_files} ${CMAKE_CURRENT_LIST_DIR}/emit.lisp)
    endif()
    if(XSPE_WASM_TOOLS AND Python3_Interpreter_FOUND)
        add_test(NAME wasm_val_${model} COMMAND Python3::Interpreter ${CMAKE_CURRENT_LIST_DIR}/val.py ${XSPE_WASM_TOOLS}
            ${features} ${below} ${XSPE_GOLDEN_DIR}/wasm_emit_${model}.out)
    endif()
endforeach()

# The prices: every instruction has one under core's generic model and in each engine's (src/isa/wasm/cost, which
# tools/isameas measured). isameas_wasm_gen: the module that measures them is one that our validator accepts.
set(wasm_costs v8 spidermonkey jsc wasmtime)
list(TRANSFORM wasm_costs REPLACE "(.+)" "${PROJECT_SOURCE_DIR}/src/isa/wasm/cost/\\1.lisp")
xspe_wasm_files(wasm_files wasm30)
xspe_eval_test(wasm_cost ${XSPE_CORE} ${wasm_files} ${wasm_costs} ${CMAKE_CURRENT_LIST_DIR}/cost.lisp)
add_test(NAME isameas_wasm_gen COMMAND $<TARGET_FILE:ctil> @${xspe_ctil_optdir}/isameas_wasm_gen.rsp
    --set isameas=gen --set isameas-out=${CMAKE_CURRENT_BINARY_DIR}/wasm/bench.txt --eval ${xspe_ctil_cache_args}
    ${XSPE_CORE} ${wasm_files} ${PROJECT_SOURCE_DIR}/tools/isameas/isameas.lisp ${PROJECT_SOURCE_DIR}/tools/isameas/wasm.lisp)
