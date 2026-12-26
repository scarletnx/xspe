# SPDX-License-Identifier: GPL-3.0-or-later
# One program on the graphics card at a time, among the tests of a build that run side by side.
#   xspe_card_take(<dir>)  waits for the card and takes it. <dir>: the test's folder in the build
#   xspe_card_free(<dir>)  gives it back; so does the end of the script, however it ends
# A test script takes it for the run of its program alone. What comes before (ctil, the C compiler: nearly all of the
# test's time) then runs beside other tests, where RUN_SERIAL would hold every CPU for it. A test whose program must
# not run beside other work at all (a measurement, a window, a raw device node) keeps RUN_SERIAL: ctest runs no test
# beside it, so it takes no lock.
# The lock is <build>/tests/card.lock, <build> the folder above <dir> that has the CMakeCache.txt.
function(_xspe_card_lock dir var)
    get_filename_component(d "${dir}" ABSOLUTE)
    while(NOT EXISTS "${d}/CMakeCache.txt")
        get_filename_component(up "${d}" DIRECTORY)
        if(up STREQUAL d)
            message(FATAL_ERROR "card.cmake: no CMakeCache.txt above ${dir}: which build's card lock?")
        endif()
        set(d "${up}")
    endwhile()
    set(${var} "${d}/tests/card.lock" PARENT_SCOPE)
endfunction()

function(xspe_card_take dir)
    _xspe_card_lock("${dir}" lock)
    # a program on the card takes seconds: a wait of ten minutes is one that hangs, said here and not as a timeout
    file(LOCK "${lock}" GUARD PROCESS TIMEOUT 600 RESULT_VARIABLE rc)
    if(NOT rc STREQUAL "0")
        message(FATAL_ERROR "another test has held the graphics card for 600 s (${lock}): ${rc}")
    endif()
endfunction()

function(xspe_card_free dir)
    _xspe_card_lock("${dir}" lock)
    file(LOCK "${lock}" RELEASE)
endfunction()
