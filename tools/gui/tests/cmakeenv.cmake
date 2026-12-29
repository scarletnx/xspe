# SPDX-License-Identifier: GPL-3.0-or-later
# cmake -E env: a variable set, one taken away (vkdevice.cmake takes the display from vulkaninfo so), both in any order, and
# the end of the options
cmake_minimum_required(VERSION 3.28)
set(ENV{XSPE_ENV_A} "a")
set(ENV{XSPE_ENV_B} "b")
set(say sh -c "echo \"A=\${XSPE_ENV_A-none} B=\${XSPE_ENV_B-none}\"")
foreach(words "XSPE_ENV_A=x" "--unset=XSPE_ENV_A" "--unset=XSPE_ENV_A;--unset=XSPE_ENV_B" "--unset=XSPE_ENV_A;XSPE_ENV_B=y"
        "XSPE_ENV_B=y;--unset=XSPE_ENV_A" "XSPE_ENV_A=;--unset=XSPE_ENV_NOT_THERE" "XSPE_ENV_A=x;--")
    execute_process(COMMAND ${CMAKE_COMMAND} -E env ${words} ${say} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    message("${words}: ${o}exit ${rc}")
endforeach()
