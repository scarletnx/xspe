# SPDX-License-Identifier: GPL-3.0-or-later
# rec_keptemit: a cached expansion of DEFINE-REC-EMITTERS notes the weakenings its plans take and says what stays
# interpreted when it is taken from the search cache as when it was made (keptemit.lisp).
# cmake -DCTIL=<ctil> [-DCTIL_OPTS=@<file>] "-DINPUT=a;b" -DOUT=<dir> -P keptemit.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT}/cache)
foreach(pass made taken)
    execute_process(COMMAND ${CTIL} ${CTIL_OPTS} --set "search-cache=${OUT}/cache" --set search-cache-files=1 --eval ${INPUT}
        OUTPUT_VARIABLE out_${pass} ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "rec_keptemit, ${pass} (exit ${rc}): ${out_${pass}}${err}")
    endif()
    file(GLOB kept_${pass} ${OUT}/cache/*)
endforeach()
string(CONCAT want "noted before: NIL\nrec spu sf: covered by isel, no variant fits [^\n]*: interpreted\n"
    "rec spu: of 2 instructions with proved plans 1 have none that fits, 0 have variants left out\n"
    "noted after: T\ntests: \\(T NIL\\)\ntests: \\(NIL T\\)\n")
if(NOT out_made MATCHES "${want}")
    message(FATAL_ERROR "rec_keptemit, made: ${out_made}")
endif()
if(NOT out_taken STREQUAL out_made)
    message(FATAL_ERROR "rec_keptemit, taken: ${out_taken}  and made: ${out_made}")
endif()
# an entry for each expansion, a file each (search-cache-files) named by its hash alone; the solver's answers are there
# too, under other names. Three: the definition's, then kept-tests' two, whose names are made after the definition's
# functions and kept-tests were read, and a name that was looked up is in a key. The second run took all of them and
# wrote none
string(REPEAT "[0-9a-f]" 64 hash)
set(expansions ${kept_made})
list(FILTER expansions INCLUDE REGEX "/${hash}\\.lisp$")
list(LENGTH expansions n)
if(NOT n EQUAL 3 OR NOT kept_taken STREQUAL kept_made)
    message(FATAL_ERROR "rec_keptemit: the cache after the first run: ${kept_made}; after the second: ${kept_taken}")
endif()
