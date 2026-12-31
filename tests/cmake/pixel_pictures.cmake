# SPDX-License-Identifier: GPL-3.0-or-later
# Who makes a machine's picture from its rules (src/present/pixels.cmake): the processor (nopixelpicture.lisp) where the
# raster calls are the graph interpreter's, which is the slow reference, and the calls everywhere else.
# cmake -DROOT=<source> -P pixel_pictures.cmake
cmake_minimum_required(VERSION 3.28)

# WANT: the file that DEFINE-PIXEL-PICTURE comes from. RASTER, PIXELS: what the GPU host has (src/files.cmake). SPU: the
# platform's SPUs run the graphs. PICTURES, SETS: the machine's XSPE_MACHINE_PICTURES and XSPE_MACHINE_PIXELS
function(check want gpu raster pixels spu pictures sets)
    set(XSPE_GPU ${gpu})
    set(XSPE_GPU_HAS_RASTER ${raster})
    set(XSPE_GPU_HAS_PIXELS ${pixels})
    set(XSPE_HOST_HAS_SPU ${spu})
    set(XSPE_MACHINE_PICTURES ${pictures})
    set(XSPE_MACHINE_PIXELS ${sets})
    include(${ROOT}/src/present/pixels.cmake)
    set(got ${XSPE_PIXEL_FILES})
    list(FILTER got INCLUDE REGEX "/(no)?pixelpicture[.]lisp$")
    list(TRANSFORM got REPLACE "^.*/" "")
    if(NOT "${got}" STREQUAL want)
        message(SEND_ERROR "${sets} (pictures ${pictures}) on ${gpu} (raster ${raster}, pixels ${pixels}, SPUs ${spu}): \"${got}\", not ${want}")
    endif()
    # the rules' nodes are the graphs' alone
    set(rules "")
    if(want STREQUAL "pixelpicture.lisp")
        set(rules "${sets}")
    endif()
    if(NOT "${XSPE_PIXEL_RULES}" STREQUAL "${rules}")
        message(SEND_ERROR "${sets} on ${gpu}: the rules \"${XSPE_PIXEL_RULES}\", not \"${rules}\"")
    endif()
endfunction()

# a machine that only shows its picture
check(nopixelpicture.lisp sw ON ON OFF ON vdp:screen)
check(nopixelpicture.lisp adreno ON ON OFF ON vdp:screen)
check(pixelpicture.lisp sw ON ON ON ON vdp:screen)
foreach(gpu vk amdgpu i915)
    check(pixelpicture.lisp ${gpu} ON ON OFF ON vdp:screen)
endforeach()
check(pixelpicture.lisp rsx OFF ON ON ON vdp:screen)
check(nopixelpicture.lisp voodoo OFF OFF OFF ON vdp:screen)
# one whose primitives go through the same calls (#6381)
foreach(gpu sw adreno vk)
    check(pixelpicture.lisp ${gpu} ON ON OFF OFF gpu:pixel)
    check(pixelpicture.lisp ${gpu} ON ON OFF ON "vdp:screen;gpu:pixel")
endforeach()
