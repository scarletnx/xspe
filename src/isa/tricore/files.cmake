# SPDX-License-Identifier: GPL-3.0-or-later
# Infineon TriCore (TC1.3 through TC1.6.2, src/isa/tricore/README.md, package ISA.TRICORE):
# one description instantiated per model of XSPE_TRICORE_MODELS (all five by default).
# Encodings and CSFR definitions generated from QEMU target/tricore (tools/isagen/tricore.lisp).
xspe_isa_models(tricore ${CMAKE_CURRENT_LIST_DIR} tc13 tc131 tc16 tc161 tc162)

function(xspe_tricore_files var models)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(use_bus OFF)
    if(ARGC GREATER 2)
        set(use_bus "${ARGV2}")
    endif()
    xspe_isa_model_files(model_files tricore ${d} "${models}")
    set(l ${d}/package.lisp ${d}/model.lisp ${model_files} ${d}/state.lisp)
    if(use_bus)
        list(APPEND l ${d}/bus.lisp)
    endif()
    list(APPEND l ${d}/deftc.lisp ${d}/gen/opcodes.lisp ${d}/gen/csfr.lisp
        ${d}/manenc.lisp ${d}/mmu.lisp ${d}/sys.lisp ${d}/alu.lisp ${d}/pack.lisp ${d}/bits.lisp
        ${d}/dsp.lisp ${d}/fpu.lisp ${d}/mem.lisp ${d}/branch.lisp
        ${d}/exc.lisp ${d}/exec.lisp ${d}/asm.lisp ${d}/enc.lisp ${d}/abi.lisp)
    set(${var} ${l} PARENT_SCOPE)
endfunction()

xspe_tricore_files(xspe_tricore_l "${XSPE_TRICORE_MODELS}" "${XSPE_TRICORE_BUS}")
list(APPEND XSPE_LISP ${xspe_tricore_l})
