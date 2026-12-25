# SPDX-License-Identifier: GPL-3.0-or-later
# The System/370 around its CPU (src/sys/s390/README.md): the package, hardware revisions,
# the CPU and its storage (cpu.lisp), the unit-record devices (ur.lisp), OpenSIMH channel
# peripherals (simhdev.lisp: tape3420, ibm3270, ibm1403), the channels' hooks and the DASDs
# (chan.lisp), the Hercules configuration (conf.lisp), the IPL and the run (loop.lisp).
if(NOT DEFINED XSPE_S390HW_MODEL_FILES)
    xspe_machine_revisions(s390hw ${CMAKE_CURRENT_LIST_DIR} ibm3033)
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/storage/tape3420/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/io/ibm3270/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/io/ibm1403/files.cmake)
list(REMOVE_DUPLICATES XSPE_LISP)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_S390HW_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/cpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ur.lisp
    ${CMAKE_CURRENT_LIST_DIR}/simhdev.lisp
    ${CMAKE_CURRENT_LIST_DIR}/chan.lisp
    ${CMAKE_CURRENT_LIST_DIR}/conf.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
