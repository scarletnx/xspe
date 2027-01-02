# SPDX-License-Identifier: GPL-3.0-or-later
# What the optimiser knows of a comparison, a mask and a range (truths.c, tools/xcc/src/opt.lisp): the words of each
# function of the bitcode listing, the return counted, are at most the number here. A comparison as a value is the
# comparison's own word, with no branch; a mask on a mask is one word; a test that the way here has decided is not there.
# cmake -DXCC=... -DSRC=<tests/xcc/truths.c> -P truths.cmake
cmake_minimum_required(VERSION 3.28)
execute_process(COMMAND ${XCC} --bitcode ${SRC} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc --bitcode ${SRC} ended with ${rc}:\n${err}")
endif()
set(bad "")
function(words fn most)
    if(NOT "\n${out}" MATCHES "\n${fn}:\n(([0-9a-f]+ [^\n]*\n)+)")
        message(FATAL_ERROR "no function ${fn} in the bitcode listing")
    endif()
    set(text "${CMAKE_MATCH_1}")
    string(REGEX MATCHALL "\n" lines "${text}")
    list(LENGTH lines n)
    if(n GREATER most)
        set(bad "${bad}${fn}: ${n} words, at most ${most} wanted:\n${text}" PARENT_SCOPE)
    endif()
endfunction()
# x == y, x < y and their opposites as values; the jump's form costs 6 and more
foreach(fn is isnt isntnt is_long is_ptr is_wide is_float)
    words(${fn} 3)
endforeach()
foreach(fn is_less is_less_float)
    words(${fn} 2)
endforeach()
foreach(fn isnt_less isnt_float isnt_less_float)
    words(${fn} 4)
endforeach()
words(is_bit 6)
words(neither 7)
# a mask of a mask, a sign extension that the mask after it does not read, a load that nobody reads
foreach(fn mask_even mask_top mask_signed mask_low)
    words(${fn} 3)
endforeach()
words(unread 2)
# what both ways of a branch leave behind them, and a bound that a mask gives
words(either 9)
words(bounded 6)
# a volatile load stays
if(NOT "\n${out}" MATCHES "\nunread_volatile:\n([0-9a-f]+ [^\n]*\n)*[0-9a-f]+ [^\n]*ld")
    string(APPEND bad "unread_volatile: its load is gone\n")
endif()
if(bad)
    message(FATAL_ERROR "${bad}")
endif()
