# SPDX-License-Identifier: GPL-3.0-or-later
# QEMU's LoongArch virt machine (src/sys/virt/loong) in every build: a kernel booted from an ELF64 image made in the
# staging area, which reaches the board's devices (virt_loong), evaluated and lowered.
set(xspe_vl_saved ${XSPE_LISP})
set(xspe_vl_sys_saved ${XSPE_LOONGARCH_SYS})
set(XSPE_LISP)
set(XSPE_LOONGARCH_SYS ON)
xspe_loongarch_files(vl_isa la464)
foreach(a dev/dev dev/bus/pci dev/bus/virtio dev/irq/eiointc dev/irq/pchpic dev/irq/laipi dev/io/uart dev/timer/ls7artc
        dev/misc/fwcfg dev/misc/ged dev/storage/blk dev/storage/pflash dev/storage/virtblk dev/crypto/virtrng
        sys/virt/loong)
    include(${PROJECT_SOURCE_DIR}/src/${a}/files.cmake)
endforeach()
set(vl_files ${XSPE_LISP})
set(XSPE_LISP ${xspe_vl_saved})
set(XSPE_LOONGARCH_SYS ${xspe_vl_sys_saved})
set(virt_loong ${XSPE_CORE} ${XSPE_LIB} ${vl_isa} ${vl_files} ${CMAKE_CURRENT_LIST_DIR}/board.lisp)
xspe_eval_test(virt_loong ${virt_loong} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_virt_loong virt_loong ${virt_loong})
