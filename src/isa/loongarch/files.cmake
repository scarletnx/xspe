# SPDX-License-Identifier: GPL-3.0-or-later
# LoongArch (src/isa/loongarch/README.md): 1,905 encodings generated from
# QEMU's target/loongarch and binutils' LVZ and LBT tables (gen/,
# tools/isagen/loongarch.lisp). la64 has QEMU's 1,723 (357 scalar, 1,366
# LSX/LASX), all with semantics, la32 183, la464bt the LBT and LVZ ones too.
include(${CMAKE_CURRENT_LIST_DIR}/../../core/isaframe.cmake)
file(GLOB xspe_la_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_la_models REPLACE "\\.lisp$" "")
set(XSPE_LOONGARCH_MODEL la64 CACHE STRING "LoongArch model: src/isa/loongarch/model/<model>.lisp")
set_property(CACHE XSPE_LOONGARCH_MODEL PROPERTY STRINGS ${xspe_la_models})
if(NOT XSPE_LOONGARCH_MODEL IN_LIST xspe_la_models)
    message(FATAL_ERROR "XSPE_LOONGARCH_MODEL=${XSPE_LOONGARCH_MODEL}: no such model (${xspe_la_models})")
endif()
# A machine with the CPU's own storage, exceptions and timer sets XSPE_LOONGARCH_SYS (machine.cmake): the system
# build's files then come before every instruction's body. Without it the build is a user-level one on the flat memory.
function(xspe_loongarch_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(sys)
    if(XSPE_LOONGARCH_SYS)
        if(model MATCHES "^la32")
            message(FATAL_ERROR "XSPE_LOONGARCH_SYS with ${model}: only LA64's privileged architecture is described")
        endif()
        set(sys ${d}/csr.lisp ${d}/mmu.lisp ${d}/bus.lisp ${d}/exc.lisp)
    endif()
    set(${var}
        ${XSPE_CORE_ISAFRAME}
        ${d}/package.lisp
        ${d}/model/${model}.lisp
        ${d}/state.lisp
        ${d}/defla.lisp
        ${d}/gen/opcodes.lisp
        ${sys}
        ${d}/alu.lisp
        ${d}/mem.lisp
        ${d}/flow.lisp
        ${d}/fpval.lisp
        ${d}/fpu.lisp
        ${d}/vec.lisp
        ${d}/vecint.lisp
        ${d}/vecshf.lisp
        ${d}/vecfp.lisp
        ${d}/vecmem.lisp
        ${d}/lbt.lisp
        ${d}/sys.lisp
        ${d}/priv.lisp
        ${d}/exec.lisp
        ${d}/enc.lisp
        ${d}/asm.lisp
        ${d}/cost.lisp
        ${d}/abi.lisp
        PARENT_SCOPE)
endfunction()
xspe_loongarch_files(xspe_la_model_files ${XSPE_LOONGARCH_MODEL})
list(APPEND XSPE_LISP ${xspe_la_model_files})
list(REMOVE_DUPLICATES XSPE_LISP)
