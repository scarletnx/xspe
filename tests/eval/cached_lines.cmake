# SPDX-License-Identifier: GPL-3.0-or-later
# eval_cached_lines: the file and line of each cons of a form that a cache keeps printed (%FORM-LINES and
# %FORM-LINES-SET, tools/btil/src/digest.c), and core's DEFMACRO-CACHED and CACHED-SEARCH-EVAL that use them.
# An error in the expansion gives the same words from an empty cache, from a full one, from a full one in a tree
# in another folder, and without a cache, and they name the line of the macro's body.
# cmake -DCTIL=<ctil> "-DCORE=<core's files>" -DOUT=<dir> -P cached_lines.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT}/cache ${OUT}/cache2)
set(failed "")
set(macro "(in-package :core)

(defmacro-cached lines-probe \"lines-probe:v1\" (x)
  (format t \"expanded~%\")
  `(progn
     (defun lines-probe-ok () '(a #1=(b) #1#))
     (defun lines-probe-bad ()
       (list ,x
             (car
              7)))))
")
foreach(tree one two)
    file(WRITE ${OUT}/${tree}/a/b/probe.lisp "${macro}")
    file(WRITE ${OUT}/${tree}/a/b/use.lisp "(in-package :core)\n(lines-probe 1)\n")
    file(WRITE ${OUT}/${tree}/a/b/call.lisp "(in-package :core)\n(lines-probe-bad)\n")
endforeach()
function(run var tree)
    set(call ${OUT}/${tree}/a/b/call.lisp)
    if(var MATCHES "^expands")
        set(call)       # no error: ctil prints what the expansion said
    endif()
    execute_process(COMMAND ${CTIL} ${ARGN} --eval ${CORE} ${OUT}/${tree}/a/b/probe.lisp ${OUT}/${tree}/a/b/use.lisp ${call}
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    string(REPLACE "${OUT}/${tree}/" "" e "${e}")
    set(${var} "${e}" PARENT_SCOPE)
    set(${var}_out "${o}" PARENT_SCOPE)
endfunction()
run(plain one)
run(miss one --set search-cache=${OUT}/cache)
run(hit one --set search-cache=${OUT}/cache)
run(moved two --set search-cache=${OUT}/cache)
run(expands_not two --set search-cache=${OUT}/cache)
run(expands one --set search-cache=${OUT}/cache2)
if(NOT expands_out MATCHES "expanded" OR expands_not_out MATCHES "expanded")
    string(APPEND failed "\n  expansions: empty cache [${expands_out}${expands}], full cache [${expands_not_out}${expands_not}]")
endif()
foreach(v plain miss hit moved)
    if(NOT ${v} MATCHES "a/b/probe\\.lisp:[0-9]+: ")
        string(APPEND failed "\n  ${v}: no line of the macro's file: ${${v}}")
    elseif(NOT ${v} STREQUAL plain)
        string(APPEND failed "\n  ${v}: ${${v}}  without a cache: ${plain}")
    endif()
endforeach()
# the copy has the lines of the form, one that is shared too; NIL takes them away; a search's result has none
file(WRITE ${OUT}/copy.lisp "(in-package :core)
(let* ((x '((a b
             #1=(c d)) #1#
            \"s\" (e . f)))
       (lines (%form-lines x))
       (y (worker-read (worker-print x))))
  (format t \"differ ~A~%\" (if (string= lines (%form-lines y)) 0 1))
  (%form-lines-set y lines)
  (format t \"same ~A equal ~A~%\" (if (string= lines (%form-lines y)) 1 0) (if (equal x y) 1 0))
  (format t \"none ~A~%\" (%form-lines (%form-lines-set y nil)))
  (format t \"search ~A~%\" (%form-lines (cached-search-eval \"lines\" 'k (lambda () '(a b))))))
")
foreach(pass 1 2)
    execute_process(COMMAND ${CTIL} --set search-cache=${OUT}/cache --eval ${CORE} ${OUT}/copy.lisp
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0 OR NOT o MATCHES "differ 1\nsame 1 equal 1\nnone 0 0 10;\nsearch 0 0 2;\n")
        string(APPEND failed "\n  copy.lisp, pass ${pass} (exit ${rc}): ${o}${e}")
    endif()
endforeach()
# a :keyed form runs at each call, and its value is in the key: here a setting that no digest has
file(WRITE ${OUT}/keyed.lisp "(in-package :core)
(defmacro-cached keyed-probe \"keyed-probe:v1\" (x)
  \"the doc\"
  (:keyed (v (progn (format t \"ran ~A~%\" x) (%setting \"plan-set\"))))
  (format t \"expanded~%\")
  `(defun keyed-value () '(,x ,v)))
(keyed-probe 1)
(format t \"~S~%\" (keyed-value))
")
foreach(pass "A;ran 1\nexpanded\n(1 \"A\")" "B;ran 1\nexpanded\n(1 \"B\")" "A;ran 1\n(1 \"A\")")
    list(GET pass 0 set)
    list(GET pass 1 want)
    execute_process(COMMAND ${CTIL} --set search-cache=${OUT}/cache --set plan-set=${set} --eval ${CORE} ${OUT}/keyed.lisp
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0 OR NOT o STREQUAL "${want}\n")
        string(APPEND failed "\n  keyed.lisp with ${set} (exit ${rc}): [${o}${e}] and not [${want}]")
    endif()
endforeach()
# what is no text of %FORM-LINES is an error: a file's number past 65535 (one that 32 bits make 1 too), a wrong length,
# a name for the file 0, a run of no cons, fewer or more conses than the form has
foreach(text "4294967297 1 1$" "65536 1 1$" "1 1$" "1 1 $" "=1 9 a.lisp$" "=1 0 $" "=1 6 a.lisp" " 1 1 1$"
        "=0 6 a.lisp$0 0 2$" "0 0 0$0 0 2$" "0 0 1$" "0 0 3$" "0 0 2$x" "")
    string(REPLACE "$" "\;" text "${text}")
    file(WRITE ${OUT}/bad.lisp "(in-package :core)\n(%form-lines-set (list 1 2) \"${text}\")\n")
    execute_process(COMMAND ${CTIL} --eval ${CORE} ${OUT}/bad.lisp OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(rc EQUAL 0 OR NOT e MATCHES "not a text of")
        string(APPEND failed "\n  the text [${text}] was taken (exit ${rc}): ${o}${e}")
    endif()
endforeach()
if(failed)
    message(FATAL_ERROR "eval_cached_lines:${failed}")
endif()
message(STATUS "eval_cached_lines: ${hit}")
