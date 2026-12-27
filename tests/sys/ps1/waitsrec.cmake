# SPDX-License-Identifier: GPL-3.0-or-later
# Verify the PS1 recompiler's run loop with wait-turn skipping matches --no-idle-skip
# on exact instruction count and memory state while actually skipping busy-wait turns.
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")
file(REMOVE "${OUT}/waitsrec.exe")
execute_process(COMMAND ${CTIL} ${CTIL_OPTS} --eval ${INPUT} ${CMAKE_CURRENT_LIST_DIR}/waitsrec.lisp
    WORKING_DIRECTORY "${OUT}" COMMAND_ERROR_IS_FATAL ANY)

execute_process(COMMAND "${KIT}" --headless --no-gpu --deterministic --input-dev none --frames 5
    --peek 0x00020000 --no-idle-skip --exe "${OUT}/waitsrec.exe"
    OUTPUT_VARIABLE ref_out ERROR_VARIABLE ref_err RESULT_VARIABLE ref_rc TIMEOUT 60)
file(WRITE "${OUT}/ref.txt" "${ref_out}${ref_err}")
if(NOT ref_rc EQUAL 0)
    message(FATAL_ERROR "PS1 waitsrec (--no-idle-skip) failed (${ref_rc}), see ${OUT}/ref.txt\n${ref_err}")
endif()

execute_process(COMMAND "${KIT}" --headless --no-gpu --deterministic --input-dev none --frames 5
    --peek 0x00020000 --exe "${OUT}/waitsrec.exe"
    OUTPUT_VARIABLE got_out ERROR_VARIABLE got_err RESULT_VARIABLE got_rc TIMEOUT 60)
file(WRITE "${OUT}/got.txt" "${got_out}${got_err}")
if(NOT got_rc EQUAL 0)
    message(FATAL_ERROR "PS1 waitsrec (idle-skip on) failed (${got_rc}), see ${OUT}/got.txt\n${got_err}")
endif()

string(REGEX MATCH "run: instructions [0-9]+, frames [0-9]+" ref_insns "${ref_out}")
string(REGEX MATCH "run: instructions [0-9]+, frames [0-9]+" got_insns "${got_out}")
if(NOT ref_insns OR NOT ref_insns STREQUAL got_insns)
    message(FATAL_ERROR "Instruction/frame mismatch:\n  ref: ${ref_insns}\n  got: ${got_insns}")
endif()

string(REGEX MATCH "unknown calls [0-9]+, pc [0-9a-fA-F]+" ref_pc "${ref_out}")
string(REGEX MATCH "unknown calls [0-9]+, pc [0-9a-fA-F]+" got_pc "${got_out}")
if(NOT ref_pc OR NOT ref_pc STREQUAL got_pc)
    message(FATAL_ERROR "Final PC mismatch:\n  ref: ${ref_pc}\n  got: ${got_pc}")
endif()

string(REGEX MATCH "peek 00020000 [0-9a-fA-F]+" ref_peek "${ref_out}")
string(REGEX MATCH "peek 00020000 [0-9a-fA-F]+" got_peek "${got_out}")
if(NOT ref_peek MATCHES "12345678" OR NOT ref_peek STREQUAL got_peek)
    message(FATAL_ERROR "Memory peek mismatch:\n  ref: ${ref_peek}\n  got: ${got_peek}")
endif()

string(REGEX MATCH "ran ([0-9]+) instructions" _ "${ref_out}")
set(ref_ran "${CMAKE_MATCH_1}")
string(REGEX MATCH "ran ([0-9]+) instructions" _ "${got_out}")
set(got_ran "${CMAKE_MATCH_1}")
if(ref_ran AND got_ran)
    math(EXPR max_ran "${ref_ran} / 10")
    if(NOT got_ran LESS max_ran)
        message(FATAL_ERROR "Expected wait-turn skipping to cut recompiled instructions by >10x (ref=${ref_ran}, got=${got_ran})")
    endif()
endif()
message(STATUS "ps1_waits_rec: PASS (${got_insns}, ${got_pc}, ${got_peek}, rec ran ${got_ran} vs ${ref_ran})")
