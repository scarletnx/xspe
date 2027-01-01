# SPDX-License-Identifier: GPL-3.0-or-later
# XSPE_TOOLS_CC=xcc (cmake/kitcc.cmake, docs/run.md "The tools' compiler"): a tool of the build made by xcc.
#
# xspe_tools_cc_program(NAME XCC SRCS file... [DEFS name[=value]...] [INCS dir...] [OPTS option...]): the executable NAME, made
# from SRCS and tools/xcc/libc by the xcc target XCC (xcc --native --exe, with DEFS, INCS and OPTS) into an image of
# the C bitcode, then by cbcaot into an object of its blocks, linked with the runtime (cbcaot_rt). NDEBUG is
# defined where the build's C flags for its type define it, so a tool asserts as the build's C compiler's
# would. Run as a script, the two steps of one program:
#   cmake -DXCC=... -DCBCAOT=... "-DDEFS=a;b" "-DINCS=a;b" "-DOPTS=a;b" "-DSRCS=a;b" -DOUT=prefix -P cmake/toolscc.cmake
# writes OUT.img and OUT.o, or stops with the step's status and what it said.
if(CMAKE_SCRIPT_MODE_FILE STREQUAL CMAKE_CURRENT_LIST_FILE)
    set(args)
    foreach(d ${DEFS})
        list(APPEND args "-D${d}")
    endforeach()
    foreach(i ${INCS})
        list(APPEND args "-I${i}")
    endforeach()
    list(APPEND args ${OPTS})
    execute_process(COMMAND ${XCC} --native --exe ${OUT}.img ${args} ${SRCS}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${XCC} --native --exe ${OUT}.img ended with ${rc}:\n${out}${err}")
    endif()
    if(NOT "${out}${err}" STREQUAL "")
        message("${XCC} --native --exe ${OUT}.img said:\n${out}${err}")
    endif()
    # the object under another name until it is whole: a failed run leaves no object a build would take
    set(cbcaot_args)
    if(DEFINED FMT AND NOT FMT STREQUAL "")
        list(APPEND cbcaot_args "--format=${FMT}")
    endif()
    execute_process(COMMAND ${CBCAOT} ${cbcaot_args} ${OUT}.img OUTPUT_FILE ${OUT}.o.part ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${CBCAOT} ended with ${rc} on ${OUT}.img:\n${err}")
    endif()
    if(NOT err STREQUAL "")
        message("${CBCAOT} on ${OUT}.img said:\n${err}")
    endif()
    file(RENAME ${OUT}.o.part ${OUT}.o)
    return()
endif()

function(xspe_tools_cc_program name xcc)
    cmake_parse_arguments(PARSE_ARGV 2 tcc "" "" "SRCS;DEFS;INCS;OPTS")
    file(GLOB libc ${PROJECT_SOURCE_DIR}/tools/xcc/libc/*.c ${PROJECT_SOURCE_DIR}/src/os/*/libc/*.c)
    list(SORT libc)
    set(defs ${tcc_DEFS})
    string(TOUPPER "${CMAKE_BUILD_TYPE}" type)
    if(" ${CMAKE_C_FLAGS} ${CMAKE_C_FLAGS_${type}} " MATCHES " -DNDEBUG ")
        list(APPEND defs NDEBUG)
    endif()
    # what the build's C compiler defines on a unix host, xcc --exe does not: ctil's worker processes and run cache (on
    # Linux their end with ctil too), and the resolute's tables of pages that the system gives when they are touched
    if(UNIX)
        list(APPEND defs __unix__)
    endif()
    if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
        list(APPEND defs __linux__)
    endif()
    # every program's image and object take one name, in a folder of the program's: two builds of one program
    # then differ in their bytes alone (ctil and ctil_moved, whose digest leaves out only where their Lisp files
    # are, tools/ctil/c/digest.c; the linker keeps the object's name)
    set(out ${CMAKE_CURRENT_BINARY_DIR}/${name}.xcc/tool)
    file(MAKE_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}/${name}.xcc)
    add_custom_command(OUTPUT ${out}.o
        COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:${xcc}> -DCBCAOT=$<TARGET_FILE:${xspe_tools_cbcaot}> "-DDEFS=${defs}"
            "-DINCS=${tcc_INCS}" "-DOPTS=${tcc_OPTS}" "-DSRCS=${tcc_SRCS};${libc}" -DOUT=${out} -DFMT=${xspe_tools_obj_format} -P ${PROJECT_SOURCE_DIR}/cmake/toolscc.cmake
        DEPENDS ${xcc} ${xspe_tools_cbcaot} ${tcc_SRCS} ${libc} ${PROJECT_SOURCE_DIR}/cmake/toolscc.cmake
        COMMENT "${name}: its C and the library by xcc (${xcc}), then ${xspe_tools_cbcaot}"
        VERBATIM)
    set_source_files_properties(${out}.o PROPERTIES EXTERNAL_OBJECT ON GENERATED ON)
    add_executable(${name} ${out}.o)
    set_target_properties(${name} PROPERTIES LINKER_LANGUAGE C)
    target_link_libraries(${name} PRIVATE cbcaot_rt)
endfunction()
