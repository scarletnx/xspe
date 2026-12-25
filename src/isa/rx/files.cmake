# SPDX-License-Identifier: GPL-3.0-or-later
# The Renesas RX family (src/isa/rx/README.md, package ISA.RX):
# one description instantiated for RXv1, RXv2, and RXv3 (XSPE_RX_MODELS).
# Encodings generated from QEMU's target/rx/insns.decode (gen/, tools/isagen/rx.lisp).
include(${CMAKE_CURRENT_LIST_DIR}/../../core/isaframe.cmake)
xspe_isa_models(rx ${CMAKE_CURRENT_LIST_DIR} rxv1 rxv2 rxv3)

function(xspe_rx_files var models)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(use_bus OFF)
    if(ARGC GREATER 2)
        set(use_bus "${ARGV2}")
    endif()
    xspe_isa_model_files(model_files rx ${d} "${models}")
    set(l ${XSPE_CORE_ISAFRAME} ${d}/package.lisp ${d}/model.lisp ${model_files} ${d}/state.lisp)
    if(use_bus)
        list(APPEND l ${d}/bus.lisp)
    endif()
    list(APPEND l ${d}/defrx.lisp ${d}/gen/opcodes.lisp
        ${d}/alu.lisp ${d}/mem.lisp ${d}/bit.lisp ${d}/flow.lisp
        ${d}/fpu.lisp ${d}/sys.lisp ${d}/exec.lisp ${d}/asm.lisp ${d}/enc.lisp ${d}/cost.lisp ${d}/abi.lisp)
    set(${var} ${l} PARENT_SCOPE)
endfunction()

xspe_rx_files(xspe_rx_l "${XSPE_RX_MODELS}" "${XSPE_RX_BUS}")
list(APPEND XSPE_LISP ${xspe_rx_l})
list(REMOVE_DUPLICATES XSPE_LISP)
