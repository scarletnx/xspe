# SPDX-License-Identifier: GPL-3.0-or-later
# ctil_errline: without a memory ceiling, an error deep inside a multi-line DEFUN names the form's own line
# (line 12, not masked), not the function's first line.
# cmake -DCTIL=<ctil> "-DINPUT=files..." -DOUT=<dir> -P errline.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CTIL} --emit ${OUT}/err.c ${INPUT} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 1)
    message(FATAL_ERROR "ctil_errline: expected exit 1, got ${rc}:\n${out}${err}")
endif()
if(NOT err MATCHES "errline\\.lisp:12: ")
    message(FATAL_ERROR "ctil_errline: expected exact form line :12: without ceiling, got:\n${err}")
endif()
if(err MATCHES "run without --max-committed-mib")
    message(FATAL_ERROR "ctil_errline: unexpected ceiling fallback notice without ceiling:\n${err}")
endif()
