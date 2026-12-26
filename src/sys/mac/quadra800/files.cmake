# SPDX-License-Identifier: GPL-3.0-or-later
# 68k Macintosh hardware family (default quadra800; src/sys/mac/quadra800/README.md):
# machine revisions (model/*.lisp), clocks and memory layout (sched.lisp), DAFB
# video and RAMDAC CLUT (dafb.lisp), picture hashing (present.lisp), DJMEMC/RBV/OSS/
# IOP/PSC/GSC (memc.lisp), Egret/CUDA/ADB/PMU/RTC (adb.lisp), ASC/EASC sound
# (asc.lisp), NCR 53C96 ESP + PDMA & NCR 5380 SCSI (scsi.lisp), DP83932 SONIC
# Ethernet (sonic.lisp), Z85C30 ESCC serial (scc.lisp), SWIM2/IWM floppy (swim.lisp),
# NuBus slot/super-slot decoding (nubus.lisp), dual 6522 VIA1/VIA2 (via.lisp),
# bus map (mem.lisp), ROM/binary loader (loader.lisp), and reset/run loop (loop.lisp).
if(NOT DEFINED XSPE_MAC_MODEL_FILES)
    xspe_machine_revisions(mac ${CMAKE_CURRENT_LIST_DIR} quadra800)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_MAC_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/dafb.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/memc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/adb.lisp
    ${CMAKE_CURRENT_LIST_DIR}/asc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/scsi.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sonic.lisp
    ${CMAKE_CURRENT_LIST_DIR}/scc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/swim.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nubus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/via.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
