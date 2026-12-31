# SPDX-License-Identifier: GPL-3.0-or-later
# The switch list that cmake/switch.cmake writes: gen/build.lisp holds the build model alone, and the
# per-switch list (state, source and text) is gen/build-switches.txt, which nothing loads and no command
# depends on. With one switch's DOC text changed in a copy of cmake/, a reconfigure leaves build.lisp
# byte-identical with the same mtime, while build-switches.txt changes. The configured project is the
# minimal tests/core/gpswitch fixture (cmake/switch.cmake included alone).
# cmake -DSRC=<source tree> -DOUT=<scratch dir> -P build_switches.cmake
cmake_minimum_required(VERSION 3.28)

if(NOT DEFINED SRC OR NOT DEFINED OUT)
    message(FATAL_ERROR "build_switches.cmake: -DSRC=<source> -DOUT=<dir> are required")
endif()

set(fixture ${SRC}/tests/core/gpswitch)
set(build ${OUT}/build)
set(root_copy ${OUT}/root)
# a unique fragment of one switch's DOC (boot-direct, cmake/switch.cmake); this test asks for an update
# when the text it names is gone
set(doc_fragment "leaves its payload")
set(marker "switch-list-text-changed")

function(configure_build dir src)
    execute_process(COMMAND ${CMAKE_COMMAND} -S ${fixture} -B ${dir} -DXSPE_SRC=${src}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "configure with XSPE_SRC=${src} failed (${rc}):\n${out}\n${err}")
    endif()
endfunction()

file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})

# the real tree first: it writes build.lisp and the switch list
configure_build(${build} ${SRC})

set(bl ${build}/gen/build.lisp)
set(sl ${build}/gen/build-switches.txt)
if(NOT EXISTS ${bl})
    message(FATAL_ERROR "no gen/build.lisp after configure")
endif()

file(SHA256 ${bl} bl_hash0)
file(TIMESTAMP ${bl} bl_time0 "%Y%m%d%H%M%S")
file(READ ${bl} bl_text0)
set(sl_hash0 "")
if(EXISTS ${sl})
    file(SHA256 ${sl} sl_hash0)
    file(READ ${sl} sl_text0)
endif()

# a copy of cmake/ with one switch's DOC text changed; switch.cmake includes its siblings from its own dir
execute_process(COMMAND ${CMAKE_COMMAND} -E copy_directory ${SRC}/cmake ${root_copy}/cmake)
set(copied_switch ${root_copy}/cmake/switch.cmake)
file(READ ${copied_switch} sw_text)
string(FIND "${sw_text}" "${doc_fragment}" at)
if(at LESS 0)
    message(FATAL_ERROR "the DOC fragment '${doc_fragment}' is gone from cmake/switch.cmake; update this test")
endif()
string(REPLACE "${doc_fragment}" "${doc_fragment} ${marker}" sw_text "${sw_text}")
file(WRITE ${copied_switch} "${sw_text}")

# past one second, so a rewritten build.lisp gets a strictly newer timestamp
execute_process(COMMAND ${CMAKE_COMMAND} -E sleep 1.2)

# reconfigure the SAME build dir from the patched copy
configure_build(${build} ${root_copy})

file(SHA256 ${bl} bl_hash1)
file(TIMESTAMP ${bl} bl_time1 "%Y%m%d%H%M%S")
file(READ ${bl} bl_text1)

# the build model is what plan searches read: a switch text edit moves none of its bytes or its mtime
if(NOT bl_hash0 STREQUAL bl_hash1)
    message(FATAL_ERROR "build.lisp bytes changed after a switch text edit (${bl_hash0} -> ${bl_hash1})")
endif()
if(NOT bl_time0 STREQUAL bl_time1)
    message(FATAL_ERROR "build.lisp was rewritten after a switch text edit (mtime ${bl_time0} -> ${bl_time1})")
endif()

# the list file carries the text, before and after the edit
if(NOT EXISTS ${sl})
    message(FATAL_ERROR "no gen/build-switches.txt: the switch list still goes into build.lisp?")
endif()
string(FIND "${sl_text0}" "boot-direct (XSPE_BOOT_DIRECT)" at)
if(at LESS 0)
    message(FATAL_ERROR "build-switches.txt lacks the boot-direct switch line")
endif()
string(FIND "${sl_text0}" "\n;;;; SPDX-License-Identifier: GPL-3.0-or-later\n" at)
if(at LESS 0)
    message(FATAL_ERROR "build-switches.txt: its head's lines are not whole")
endif()
if(bl_text0 MATCHES "XSPE_BOOT_DIRECT")
    message(FATAL_ERROR "build.lisp still carries the switch list (the XSPE_BOOT_DIRECT line)")
endif()

file(SHA256 ${sl} sl_hash1)
file(READ ${sl} sl_text1)
if(sl_hash0 STREQUAL sl_hash1)
    message(FATAL_ERROR "build-switches.txt did not change after its switch text changed")
endif()
string(FIND "${sl_text1}" "${marker}" at)
if(at LESS 0)
    message(FATAL_ERROR "the changed switch text is not in build-switches.txt")
endif()
string(FIND "${bl_text1}" "${marker}" at)
if(NOT at LESS 0)
    message(FATAL_ERROR "the changed switch text reached build.lisp")
endif()

message(STATUS "build switch list: build.lisp stable in bytes and time, build-switches.txt follows the text")
