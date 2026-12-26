# SPDX-License-Identifier: GPL-3.0-or-later
# wasm.cmake - the models of the WebAssembly engines (README.md, "Engines"): cmake -DCTIL=... -DPYTHON=...
#   "-DINPUT=core and the ISA's files, joined with |" -DENGINES=v8=js|node|--no-liftoff,... -DHOST_CPU=...
#   -DWORK=dir -DOUT=folder [-DRUNS=1] -P wasm.cmake
# An engine is name=kind|command|argument...: its shell runs the module on its optimizing compiler alone, where it has
# an option for that, one engine after another (two at once would time each other).
cmake_minimum_required(VERSION 3.28)
if(NOT DEFINED RUNS)
    set(RUNS 1)
endif()
set(dir ${CMAKE_CURRENT_LIST_DIR})
file(MAKE_DIRECTORY ${WORK})
string(REPLACE "|" "\n" files "${INPUT}|${dir}/isameas.lisp|${dir}/wasm.lisp")
file(WRITE ${WORK}/files.rsp "${files}\n")
execute_process(COMMAND ${CTIL} --set isameas=gen --set isameas-out=${WORK}/bench.txt --eval @${WORK}/files.rsp
    RESULT_VARIABLE r)
if(NOT r EQUAL 0)
    message(FATAL_ERROR "isameas: no module: ${r}")
endif()
string(REPLACE "," ";" ENGINES "${ENGINES}")
foreach(engine IN LISTS ENGINES)
    string(REGEX MATCH "^([a-z0-9]+)=(.*)$" engine "${engine}")
    set(name ${CMAKE_MATCH_1})
    string(REPLACE "|" ";" command "${CMAKE_MATCH_2}")
    list(GET command 1 program)
    if(name STREQUAL "v8")
        execute_process(COMMAND ${program} -p process.versions.v8 OUTPUT_VARIABLE version OUTPUT_STRIP_TRAILING_WHITESPACE)
    elseif(name STREQUAL "jsc")
        # its shell has no version: the system's
        execute_process(COMMAND sw_vers -productVersion OUTPUT_VARIABLE version OUTPUT_STRIP_TRAILING_WHITESPACE)
        set(version "of macOS ${version}")
    else()
        execute_process(COMMAND ${program} --version OUTPUT_VARIABLE version OUTPUT_STRIP_TRAILING_WHITESPACE)
        string(REGEX MATCH "[0-9]+(\\.[0-9]+)+" version "${version}")
    endif()
    execute_process(COMMAND ${PYTHON} ${dir}/wasm.py ${WORK}/bench.txt ${WORK}/${name}.lisp ${RUNS} ${command}
        OUTPUT_VARIABLE said ERROR_VARIABLE err OUTPUT_STRIP_TRAILING_WHITESPACE RESULT_VARIABLE r)
    message(STATUS "isameas: ${name} ${version}: ${said}")
    if(NOT r EQUAL 0)
        message(FATAL_ERROR "isameas: ${name}: ${r}\n${err}")
    endif()
    set(spelt "v8=V8;spidermonkey=SpiderMonkey;jsc=JavaScriptCore;wasmtime=Wasmtime")
    list(FILTER spelt INCLUDE REGEX "^${name}=")
    string(REGEX REPLACE "^.*=" "" spelt "${spelt}")
    execute_process(COMMAND ${CTIL} --set isameas=model --set isameas-in=${WORK}/${name}.lisp --set isameas-name=${name}
        --set "isameas-doc=${spelt} ${version}, ${HOST_CPU}" --set isameas-out=${OUT}/${name}.lisp
        --eval @${WORK}/files.rsp RESULT_VARIABLE r)
    if(NOT r EQUAL 0)
        message(FATAL_ERROR "isameas: no model of ${name}: ${r}")
    endif()
endforeach()
