# SPDX-License-Identifier: GPL-3.0-or-later
# Arm's Mali GPUs (src/isa/mali/README.md): the descriptors, jobs and command stream instructions of Mesa's
# panfrost genxml, the Valhall shader ISA of Arm's XML and the Bifrost one of Mesa's, generated (gen/, tools/isagen/mali.lisp),
# their lookups (defxml.lisp, defva.lisp, defbi.lisp), the Valhall and Bifrost decoders and encoders (valhall.lisp,
# bifrost.lisp), their ALU semantics (alu.lisp), reference shader state and operations (shader.lisp,
# math.lisp, message.lisp, texture.lisp), the CS instructions and job chains
# both ways (cs.lisp), the pixel formats of Mesa's pan_format.c as texel formats (defformats.lisp, formats.lisp), kbase's ioctls and the steps that drive it (kmd.lisp), panthor and panfrost (drm.lisp), with
# tools/ctil/resolute/mali.
# XSPE_MALI_MODEL: the GPU the build describes (model/<name>.lisp, a core defmodel of role :gpu): g615 (v11,
# the command-stream frontend) by default, g57 (v9, job manager), g52 (v7 Bifrost, job manager).
file(GLOB xspe_mali_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_mali_models REPLACE "\\.lisp$" "")
set(XSPE_MALI_MODEL g615 CACHE STRING "Mali model: src/isa/mali/model/<model>.lisp")
set_property(CACHE XSPE_MALI_MODEL PROPERTY STRINGS ${xspe_mali_models})
if(NOT XSPE_MALI_MODEL IN_LIST xspe_mali_models)
    message(FATAL_ERROR "XSPE_MALI_MODEL=${XSPE_MALI_MODEL}: no such model (${xspe_mali_models})")
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/model/${XSPE_MALI_MODEL}.lisp
    ${CMAKE_CURRENT_LIST_DIR}/defxml.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/genxml.lisp
    ${CMAKE_CURRENT_LIST_DIR}/defva.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/valhall.lisp
    ${CMAKE_CURRENT_LIST_DIR}/valhall.lisp
    ${CMAKE_CURRENT_LIST_DIR}/defbi.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/bifrost.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bifrost.lisp
    ${CMAKE_CURRENT_LIST_DIR}/alu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/shader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/math.lisp
    ${CMAKE_CURRENT_LIST_DIR}/message.lisp
    ${CMAKE_CURRENT_LIST_DIR}/texture.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cs.lisp
    ${CMAKE_CURRENT_LIST_DIR}/kmd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/drm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/wait.lisp
    ${CMAKE_CURRENT_LIST_DIR}/defformats.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/formats.lisp
    ${CMAKE_CURRENT_LIST_DIR}/formats.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpustate.lisp
    ${CMAKE_CURRENT_LIST_DIR}/abi.lisp)
