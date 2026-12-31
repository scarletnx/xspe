# SPDX-License-Identifier: GPL-3.0-or-later
# ps3_synth: a PPU program of ours (synth.s), assembled by llvm-mc and linked by
# ld.lld (synth.ld) into a 64-bit big-endian ELF executable, then run by the
# kit with no GPU on the deterministic scheduler. It has no import and no
# process parameter: the loader takes its two segments and its entry OPD, and
# LV2's system calls answer it. Passes when the run says the line the program
# writes, with the sum 5050 (13BAh), and the program's exit status is 0.
# -DKIT= -DMC= -DLD= -DSRC= -DOUT=
cmake_minimum_required(VERSION 3.28)
function(run)
    execute_process(COMMAND ${ARGN} RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${ARGN}: ${rc}\n${out}${err}")
    endif()
endfunction()
file(MAKE_DIRECTORY ${OUT}/fs)
file(REMOVE_RECURSE ${OUT}/aot-cache)
file(MAKE_DIRECTORY ${OUT}/aot-cache)
run(${MC} --triple=powerpc64-unknown-unknown -filetype=obj -o ${OUT}/synth.o ${SRC}/synth.s)
run(${LD} -m elf64ppc -static -T ${SRC}/synth.ld -o ${OUT}/synth.elf ${OUT}/synth.o)
execute_process(COMMAND ${KIT} --no-gpu --deterministic --log 2 --shader-cache ${OUT}/aot-cache --fs-root ${OUT}/fs ${OUT}/synth.elf
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
string(REGEX MATCHALL "(elf|ps3|synth|process|run): [^\n]*|process exit [^\n]*" lines "${out}${err}")
foreach(l ${lines})
    message("${l}")
endforeach()
if(NOT out MATCHES "synth: a PPU program of ours, sum 000013BA\n")
    message(FATAL_ERROR "ps3_synth: the program's line is not in the run's output (exit ${rc}):\n${out}${err}")
endif()
if(NOT out MATCHES "process exit 0\n" OR NOT rc EQUAL 0)
    message(FATAL_ERROR "ps3_synth: the program did not exit 0 (kit exit ${rc}):\n${out}${err}")
endif()
if("${out}${err}" MATCHES "cpu recompiled")
    if(NOT "${out}${err}" MATCHES "ps3: pre-translated [1-9][0-9]* blocks across 1 modules \\(0 from disk cache, [1-9][0-9]* saved\\)")
        message(FATAL_ERROR "ps3_synth: cold run did not save PPU AOT cache blocks:\n${out}${err}")
    endif()
    # Second (warm) launch reusing the same AOT cache directory: must restore saved blocks from disk and match output
    execute_process(COMMAND ${KIT} --no-gpu --deterministic --log 2 --shader-cache ${OUT}/aot-cache --fs-root ${OUT}/fs ${OUT}/synth.elf
        OUTPUT_VARIABLE out2 ERROR_VARIABLE err2 RESULT_VARIABLE rc2)
    if(NOT out2 MATCHES "synth: a PPU program of ours, sum 000013BA\n")
        message(FATAL_ERROR "ps3_synth: warm run missing program line (exit ${rc2}):\n${out2}${err2}")
    endif()
    if(NOT out2 MATCHES "process exit 0\n" OR NOT rc2 EQUAL 0)
        message(FATAL_ERROR "ps3_synth: warm run did not exit 0 (kit exit ${rc2}):\n${out2}${err2}")
    endif()
    if(NOT "${out2}${err2}" MATCHES "ps3: pre-translated [1-9][0-9]* blocks across 1 modules \\([1-9][0-9]* from disk cache, 0 saved\\)")
        message(FATAL_ERROR "ps3_synth: warm run did not load PPU AOT cache blocks from disk:\n${out2}${err2}")
    endif()
endif()
