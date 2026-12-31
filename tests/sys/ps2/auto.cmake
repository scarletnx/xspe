# SPDX-License-Identifier: GPL-3.0-or-later
# Run one ps2autotests program [PS2AUTOTESTS] in the PS2's emulator binary, with no presenter and so with no card,
# and compare what it printed with the console's output, <name>.expected beside it: the lines from
# "-- TEST BEGIN" to "-- TEST END", CRLF read as LF. Without LINES every line is the console's and there are no
# others. With LINES, a program with a known fault, that many of the console's lines come out, in their order
# (as diff matches them): fewer is a fault, and more is a mend, whose count then goes into the list
# (auto-known.cmake), so it only rises. The log is OUT/log.txt, the lines compared OUT/got.txt and OUT/want.txt.
# cmake -DKIT=<binary> -DPROGRAM=<dir>/<name>.elf [-DLINES=<count>] -DOUT=<dir> -P auto.cmake
cmake_minimum_required(VERSION 3.28)
get_filename_component(dir ${PROGRAM} DIRECTORY)
get_filename_component(name ${PROGRAM} NAME_WE)
if(NOT EXISTS ${PROGRAM} OR NOT EXISTS ${dir}/${name}.expected)
    message(FATAL_ERROR "no ${PROGRAM} or no ${name}.expected beside it")
endif()
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CMAKE_COMMAND} -E env XDG_DATA_HOME=${OUT}/data KIT_AUDIO=none
        ${KIT} --headless --deterministic --no-gpu --input-dev none --frames 600 ${PROGRAM}
    WORKING_DIRECTORY ${OUT} OUTPUT_FILE ${OUT}/log.txt ERROR_FILE ${OUT}/err.txt RESULT_VARIABLE rc TIMEOUT 240)
if(NOT rc EQUAL 0)
    file(READ ${OUT}/err.txt err)
    message(FATAL_ERROR "the binary failed (${rc}) ${err}; its log: ${OUT}/log.txt")
endif()
# FILE's lines from the one mark to the other, both with them, into OUT/AS; to FILE's end where the last mark is not
# there, a program that did not come to its end
function(test_lines file as)
    file(READ ${file} text)
    string(REPLACE "\r\n" "\n" text "${text}")
    string(FIND "${text}" "-- TEST BEGIN\n" from)
    if(from EQUAL -1)
        message(FATAL_ERROR "FAIL: no line \"-- TEST BEGIN\" in ${file}")
    endif()
    string(SUBSTRING "${text}" ${from} -1 text)
    string(FIND "${text}" "-- TEST END" to)
    if(NOT to EQUAL -1)
        string(SUBSTRING "${text}" 0 ${to} text)
        string(APPEND text "-- TEST END\n")
    endif()
    file(WRITE ${OUT}/${as} "${text}")
endfunction()
test_lines(${dir}/${name}.expected want.txt)
test_lines(${OUT}/log.txt got.txt)
execute_process(COMMAND diff -u ${OUT}/want.txt ${OUT}/got.txt OUTPUT_VARIABLE d RESULT_VARIABLE differ)
execute_process(COMMAND diff --unchanged-line-format=x --old-line-format= --new-line-format= ${OUT}/want.txt ${OUT}/got.txt
    OUTPUT_VARIABLE same RESULT_VARIABLE rc)
if(NOT differ MATCHES "^[01]$" OR NOT rc MATCHES "^[01]$")
    message(FATAL_ERROR "diff failed (${differ}, ${rc})")
endif()
string(LENGTH "${same}" same)
string(LENGTH "${d}" length)
if(length GREATER 6000)
    string(SUBSTRING "${d}" 0 6000 d)
endif()
if(differ EQUAL 0 AND NOT DEFINED LINES)
    message("PASS: ${same} lines")
elseif(NOT DEFINED LINES)
    message(FATAL_ERROR "FAIL: the output differs from ${name}.expected (what a PS2 printed), ${same} of its lines are right\n${d}")
elseif(differ EQUAL 0)
    message(FATAL_ERROR "FAIL: every line is the console's now: take the program off the list in auto-known.cmake")
elseif(same LESS LINES)
    message(FATAL_ERROR "FAIL: ${same} of the console's lines are right, ${LINES} were\n${d}")
elseif(same GREATER LINES)
    message(FATAL_ERROR "FAIL: ${same} of the console's lines are right, more than the ${LINES} in auto-known.cmake: write ${same} there")
else()
    message("PASS: ${same} lines, as many as are known to be right\n${d}")
endif()
