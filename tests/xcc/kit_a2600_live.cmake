# SPDX-License-Identifier: GPL-3.0-or-later
# 5. Run kit.a2600.xcc.exe live with System32-only PATH: --help and 60-frame headless stripes.a26 render
set(_sys_path "$ENV{SystemRoot}\\System32;$ENV{SystemRoot}")
execute_process(COMMAND ${CMAKE_COMMAND} -E env "PATH=${_sys_path}" "${kit_bin}" --help
    OUTPUT_VARIABLE ho ERROR_VARIABLE he RESULT_VARIABLE hrc TIMEOUT 30)
if(NOT hrc EQUAL 0 OR NOT "${ho}${he}" MATCHES "usage: kit" OR NOT "${ho}${he}" MATCHES "machine a2600")
    message(FATAL_ERROR "kit.a2600.xcc.exe --help failed (${hrc}):\n${ho}${he}")
endif()

set(cart_path "${OUT}/stripes.a26")
execute_process(COMMAND "${PYTHON}" -c
    "import sys; b=bytearray(4096); h='78D8A2FF9AA9028500850285028502A90085008501A20086098502E8D0F98502850285024C05F0'; b[:len(h)//2]=bytes.fromhex(h); b[0xFFD]=b[0xFFF]=0xF0; open(sys.argv[1],'wb').write(b)"
    "${cart_path}" RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "failed to write stripes.a26 (${rc})")
endif()

execute_process(COMMAND ${CMAKE_COMMAND} -E env "PATH=${_sys_path}"
    "${kit_bin}" --headless --frames 60 --shot "${cart_path}"
    WORKING_DIRECTORY "${OUT}"
    OUTPUT_VARIABLE ro ERROR_VARIABLE re RESULT_VARIABLE rrc TIMEOUT 60)
if(NOT rrc EQUAL 0)
    message(FATAL_ERROR "kit.a2600.xcc.exe stripes.a26 failed (${rrc}):\n${ro}${re}")
endif()
if(NOT "${ro}${re}" MATCHES "instructions 61195, frames 60" OR NOT "${ro}${re}" MATCHES "shot kit-shot\\.ppm")
    message(FATAL_ERROR "unexpected kit.a2600.xcc.exe output:\n${ro}${re}")
endif()
if(NOT EXISTS "${OUT}/kit-shot.ppm")
    message(FATAL_ERROR "kit.a2600.xcc.exe did not write kit-shot.ppm")
endif()

execute_process(COMMAND "${PYTHON}" -c
    "import sys; d=open(sys.argv[1],'rb').read(); line=160*3; cs=set(); at=len(d)-line\nwhile at>0: cs.add(d[at:at+3]); at-=line\nprint(len(cs)); sys.exit(0 if len(cs)>=100 else 1)"
    "${OUT}/kit-shot.ppm" OUTPUT_VARIABLE co ERROR_VARIABLE ce RESULT_VARIABLE crc)
if(NOT crc EQUAL 0)
    message(FATAL_ERROR "kit-shot.ppm colour check failed (${crc}): ${co}${ce}")
endif()
string(STRIP "${co}" co)
message(STATUS "xcc_kit_a2600: PASS (kit-shot.ppm unique colours: ${co})")
