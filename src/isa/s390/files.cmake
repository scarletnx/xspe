# SPDX-License-Identifier: GPL-3.0-or-later
# The IBM System/360, System/370, S/370-XA, ESA/390 and z/Architecture family
# (src/isa/s390/README.md, package ISA.S390): one description, instantiated for
# each CPU model of XSPE_S390_MODELS (model/<name>.lisp), all of them by default.
# Encodings from GNU binutils (gen/opcodes.lisp, tools/isagen/s390.lisp).
xspe_isa_models(s390 ${CMAKE_CURRENT_LIST_DIR} s360 s370 s370xa esa390 zarch)

function(xspe_s390_files var models)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    xspe_isa_model_files(model_files s390 ${d} "${models}")
    set(l ${d}/package.lisp ${d}/model.lisp ${model_files})
    list(APPEND l ${d}/state.lisp ${d}/defs390.lisp ${d}/gen/opcodes.lisp
        ${d}/alu.lisp ${d}/mem.lisp ${d}/branch.lisp ${d}/float.lisp ${d}/sys.lisp
        ${d}/exec.lisp ${d}/asm.lisp ${d}/enc.lisp)
    set(${var} ${l} PARENT_SCOPE)
endfunction()

xspe_s390_files(xspe_s390_l "${XSPE_S390_MODELS}")
list(APPEND XSPE_LISP ${xspe_s390_l})
