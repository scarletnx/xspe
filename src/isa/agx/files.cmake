# SPDX-License-Identifier: GPL-3.0-or-later
# Apple's GPUs (src/isa/agx/README.md): the shader ISA's encodings and the command structures, generated from Mesa's
# Asahi driver (gen/, tools/isagen/agx.lisp), their lookups, decoder and encoder (defagx.lisp, defcmd.lisp), the Asahi DRM
# uAPI (kmd.lisp, wait.lisp), the GPU as a guest (exec.lisp: the shaders; dev.lisp and cdm.lisp: the device a
# program's DRM calls reach) and the raw host's steps (drm.lisp).
# XSPE_AGX_MODEL: the GPU the build describes (model/<name>.lisp, a core defmodel of role :gpu); g13g (the M1's) by
# default.
file(GLOB xspe_agx_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_agx_models REPLACE "\\.lisp$" "")
set(XSPE_AGX_MODEL g13g CACHE STRING "Apple GPU model: src/isa/agx/model/<model>.lisp")
set_property(CACHE XSPE_AGX_MODEL PROPERTY STRINGS ${xspe_agx_models})
if(NOT XSPE_AGX_MODEL IN_LIST xspe_agx_models)
    message(FATAL_ERROR "XSPE_AGX_MODEL=${XSPE_AGX_MODEL}: no such model (${xspe_agx_models})")
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/model/${XSPE_AGX_MODEL}.lisp
    ${CMAKE_CURRENT_LIST_DIR}/defagx.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/isa.lisp
    ${CMAKE_CURRENT_LIST_DIR}/defcmd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/cmds.lisp
    ${CMAKE_CURRENT_LIST_DIR}/kmd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/vm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/exec.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cdm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/dev.lisp
    ${CMAKE_CURRENT_LIST_DIR}/drm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/abi.lisp)
