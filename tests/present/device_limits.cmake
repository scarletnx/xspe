# SPDX-License-Identifier: GPL-3.0-or-later
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")
execute_process(COMMAND ${CC} -std=c99 -Wall -Wextra -Werror -I${RT}/common "${T}/device_limits.c"
    -o "${OUT}/device_limits" COMMAND_ERROR_IS_FATAL ANY)
execute_process(COMMAND "${OUT}/device_limits" OUTPUT_FILE "${OUT}/limits.lisp" COMMAND_ERROR_IS_FATAL ANY)
execute_process(COMMAND "${CTIL}" --eval "${T}/device_limits.lisp" "${OUT}/limits.lisp" COMMAND_ERROR_IS_FATAL ANY)
