# SPDX-License-Identifier: GPL-3.0-or-later
# 3. Run ctil0.xcc.exe under System32-only PATH: multi-round WORKER-MAP + --cache cold/warm
set(_sys_path "$ENV{SystemRoot}\\System32;$ENV{SystemRoot}")
set(wtest "${OUT}/worker_test.lisp")
file(WRITE "${wtest}"
"(in-package :core)
(let* ((a (worker-map (lambda (x) (* x x)) (list 1 2 3 4 5 6)))
       (b (worker-map (lambda (x) (+ x 100)) a)))
  (format t \"count=~D round1=~S round2=~S~%\" (%worker-count) a b))
")
set(want_out "count=2 round1=(1 4 9 16 25 36) round2=(101 104 109 116 125 136)")

set(cdir "${OUT}/rcache")
file(MAKE_DIRECTORY "${cdir}")

foreach(phase cold warm)
    execute_process(COMMAND ${CMAKE_COMMAND} -E env "PATH=${_sys_path}"
        "${ctil_bin}" --eval --workers 2 --cache "${cdir}"
        "${SRC}/src/core/package.lisp" "${SRC}/src/core/worker.lisp" "${wtest}"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "ctil0.xcc.exe --workers 2 --cache (${phase}) failed (${rc}):\n${o}${e}")
    endif()
    string(FIND "${o}" "${want_out}" pos)
    if(pos EQUAL -1)
        message(FATAL_ERROR "ctil0.xcc.exe (${phase}) unexpected stdout:\n${o}${e}")
    endif()
    if(phase STREQUAL "cold" AND NOT "${o}${e}" MATCHES "this run is kept in the run cache")
        message(FATAL_ERROR "ctil0.xcc.exe (cold) did not save to run cache:\n${o}${e}")
    elseif(phase STREQUAL "warm" AND NOT "${o}${e}" MATCHES "the run cache had this run")
        message(FATAL_ERROR "ctil0.xcc.exe (warm) did not hit run cache:\n${o}${e}")
    endif()
endforeach()

# 4. --emit comparison against Clang-built ctil0.exe (CRLF-normalised byte equality)
set(prog "${OUT}/emit_prog.lisp")
file(WRITE "${prog}"
"(in-package :core)
(defun add3 (a b c)
  (declare (type (unsigned-byte 32) a b c))
  (logand (+ a (+ b c)) #xffffffff))
(define-entry main-fn \"main_fn\" (x)
  (declare (type (unsigned-byte 32) x))
  (add3 x 10 20))
")
set(emit_xcc "${OUT}/emit_xcc.c")
set(emit_cc "${OUT}/emit_cc.c")

execute_process(COMMAND ${CMAKE_COMMAND} -E env "PATH=${_sys_path}"
    "${ctil_bin}" --emit "${emit_xcc}" --workers 2
    "${SRC}/src/core/package.lisp" "${SRC}/src/core/host.lisp" "${prog}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil0.xcc.exe --emit failed (${rc}):\n${o}${e}")
endif()

execute_process(COMMAND "${CTIL0}" --emit "${emit_cc}" --workers 2
    "${SRC}/src/core/package.lisp" "${SRC}/src/core/host.lisp" "${prog}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "Clang ctil0 --emit failed (${rc}):\n${o}${e}")
endif()

execute_process(COMMAND "${PYTHON}" -c
    "import sys; a=open(sys.argv[1],'rb').read().replace(b'\\r\\n',b'\\n'); b=open(sys.argv[2],'rb').read().replace(b'\\r\\n',b'\\n'); print(len(a)); sys.exit(0 if a and a==b else 1)"
    "${emit_xcc}" "${emit_cc}" OUTPUT_VARIABLE sz ERROR_VARIABLE se RESULT_VARIABLE crc)
if(NOT crc EQUAL 0)
    message(FATAL_ERROR "ctil0.xcc.exe --emit output differs from Clang ctil0 (${crc}): ${sz}${se}")
endif()
string(STRIP "${sz}" sz)
message(STATUS "xcc_ctil_win64: PASS (2-worker multi-round + runcache cold/warm + emit ${sz} bytes identical)")
