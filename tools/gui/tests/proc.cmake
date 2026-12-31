# SPDX-License-Identifier: GPL-3.0-or-later
# make check: execute_process through proc.c (its pipes, its status, a folder, the null device), against what
# cmake prints (proc.txt). sh is the command, so it runs on POSIX systems.
execute_process(COMMAND sh -c "echo out; echo err 1>&2; exit 3" OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE r)
message("[${o}] [${e}] ${r}")
execute_process(COMMAND sh -c "pwd" WORKING_DIRECTORY / OUTPUT_VARIABLE o RESULT_VARIABLE r)
message("[${o}] ${r}")
execute_process(COMMAND sh -c "cat; echo end" OUTPUT_VARIABLE o)
message("[${o}]")
# the folders that -E make_directory makes, parents too, take their mode from the umask alone
execute_process(COMMAND sh -c "umask 022; t=$(mktemp -d) && cd \"$t\" && \"$0\" -E make_directory d/e && ls -ld d d/e | cut -c1-10; rm -r \"$t\""
	${CMAKE_COMMAND} OUTPUT_VARIABLE o)
message("[${o}]")
# COMMAND_ERROR_IS_FATAL NONE does not fail on non-zero exit; OUTPUT_FILE creates an empty file on empty output
execute_process(COMMAND sh -c "exit 3" RESULT_VARIABLE r RESULTS_VARIABLE rs COMMAND_ERROR_IS_FATAL NONE)
message("none:${r}:${rs}")
execute_process(COMMAND sh -c "mktemp -d" OUTPUT_VARIABLE td OUTPUT_STRIP_TRAILING_WHITESPACE)
execute_process(COMMAND sh -c "true" OUTPUT_FILE "${td}/empty" RESULT_VARIABLE r)
file(SIZE "${td}/empty" sz)
file(REMOVE_RECURSE "${td}")
message("empty:${r}:${sz}")
