# SPDX-License-Identifier: GPL-3.0-or-later
# Incremental multi-part lowering (--emit-parts-stable --no-inline-shared):
# small functions stay out of <prefix>_shared.h, functions hash deterministically
# into parts 1..N-1 (part 0 holds globals/wrappers), and unchanged files keep
# their mtimes so Ninja restat skips recompiling them.
cmake_minimum_required(VERSION 3.28)
foreach(v CTIL CC RT CORE OUT)
    if(NOT DEFINED ${v})
        message(FATAL_ERROR "emit_parts_stable.cmake: -D${v}=... is required")
    endif()
endforeach()

include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)

set(ctil_cmd "${CTIL}")
if(CTIL_OPTS)
    list(APPEND ctil_cmd "${CTIL_OPTS}")
endif()

file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}")

function(write_prog delta)
    file(WRITE "${OUT}/prog.lisp"
"(in-package :core)
(defvar *seed* 17)

(defun fn-alpha (x y)
  (declare (type (unsigned-byte 32) x y))
  (wrap 32 (+ x y ${delta})))

(defun fn-beta (x)
  (declare (type (unsigned-byte 32) x))
  (wrap 32 (logxor (+ x 11) (ash x 2))))

(defun fn-gamma (x)
  (declare (type (unsigned-byte 32) x))
  (wrap 32 (logxor (+ x 23) (ash x 3))))

(defun fn-delta (x)
  (declare (type (unsigned-byte 32) x))
  (wrap 32 (logxor (+ x 37) (ash x 1))))

(define-entry main \"main\" ()
  (let* ((a (fn-alpha *seed* 25))
         (b (fn-beta a))
         (c (fn-gamma b))
         (d (fn-delta c)))
    (declare (type (unsigned-byte 32) a b c d))
    (host-write-udec a)
    (host-write-string \" \")
    (host-write-udec d)
    (host-newline))
  nil)
")
endfunction()

write_prog(0)

execute_process(
    COMMAND ${ctil_cmd} --emit "${OUT}/part_p0.c" --emit-parts 4
        --emit-parts-stable --no-inline-shared ${ctil_cache_args}
        -R ${host_res} ${ctil_prefix} ${CORE} "${OUT}/prog.lisp"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "--emit-parts 4 --emit-parts-stable failed (rc=${rc}):\n${out}\n${err}")
endif()

set(part_files part_shared.h part_p0.c part_p1.c part_p2.c part_p3.c)
foreach(f ${part_files})
    if(NOT EXISTS "${OUT}/${f}")
        message(FATAL_ERROR "missing expected multi-part output: ${OUT}/${f}")
    endif()
endforeach()

file(READ "${OUT}/part_shared.h" sh_text)
if(sh_text MATCHES "static inline [^\n]*fn_alpha")
    message(FATAL_ERROR "part_shared.h emitted fn_alpha as static inline despite --no-inline-shared")
endif()
if(NOT sh_text MATCHES "extern CTIL_PART_VIS [^\n]*fn_alpha[^\n]*;")
    message(FATAL_ERROR "part_shared.h did not declare fn_alpha as extern CTIL_PART_VIS")
endif()

foreach(f ${part_files})
    file(TIMESTAMP "${OUT}/${f}" ts_before_${f} "%Y%m%d%H%M%S")
endforeach()

# Wait >1s so any rewritten file gets a strictly newer 1-second timestamp
execute_process(COMMAND ${CMAKE_COMMAND} -E sleep 1.2)

# Modify only fn-alpha's body (same signature, same globals)
write_prog(100)

execute_process(
    COMMAND ${ctil_cmd} --emit "${OUT}/part_p0.c" --emit-parts 4
        --emit-parts-stable --no-inline-shared ${ctil_cache_args}
        -R ${host_res} ${ctil_prefix} ${CORE} "${OUT}/prog.lisp"
    OUTPUT_VARIABLE out2 ERROR_VARIABLE err2 RESULT_VARIABLE rc2)
if(NOT rc2 EQUAL 0)
    message(FATAL_ERROR "second --emit-parts-stable run failed (rc=${rc2}):\n${out2}\n${err2}")
endif()

foreach(f ${part_files})
    file(TIMESTAMP "${OUT}/${f}" ts_after_${f} "%Y%m%d%H%M%S")
endforeach()

if(NOT ts_before_part_shared.h STREQUAL ts_after_part_shared.h)
    message(FATAL_ERROR "part_shared.h mtime changed after body-only edit (${ts_before_part_shared.h} -> ${ts_after_part_shared.h})")
endif()
if(NOT ts_before_part_p0.c STREQUAL ts_after_part_p0.c)
    message(FATAL_ERROR "part_p0.c mtime changed after function-body-only edit (${ts_before_part_p0.c} -> ${ts_after_part_p0.c})")
endif()

set(changed_parts 0)
foreach(p 1 2 3)
    if(NOT ts_before_part_p${p}.c STREQUAL ts_after_part_p${p}.c)
        math(EXPR changed_parts "${changed_parts} + 1")
    endif()
endforeach()
if(NOT changed_parts EQUAL 1)
    message(FATAL_ERROR "expected exactly 1 changed function part among p1..p3, got ${changed_parts}")
endif()

xspe_cc_build("${OUT}/emit_parts_stable${host_exe}"
    FLAGS -std=c99 -ffp-contract=off -O1 -Wall -Wextra -Werror
          -Wno-unused-variable -Wno-unused-label -Wno-unused-parameter
          -Wno-unused-function -Wno-unused-but-set-variable
          "-I${OUT}" ${cc_prefix} ${host_inc}
    SOURCES "${OUT}/part_p0.c" "${OUT}/part_p1.c" "${OUT}/part_p2.c" "${OUT}/part_p3.c" ${host_src}
    LINK ${host_libs})
execute_process(COMMAND "${OUT}/emit_parts_stable${host_exe}"
    OUTPUT_VARIABLE run_out ERROR_VARIABLE run_err RESULT_VARIABLE run_rc)
if(NOT run_rc EQUAL 0)
    message(FATAL_ERROR "emit_parts_stable exited ${run_rc}: ${run_err}")
endif()
string(REPLACE "\r\n" "\n" run_out_n "${run_out}")
if(NOT run_out_n MATCHES "^142 [0-9]+\n$")
    message(FATAL_ERROR "unexpected runtime output (expected first value 142): '${run_out_n}'")
endif()
