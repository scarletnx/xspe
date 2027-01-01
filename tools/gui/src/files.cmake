# SPDX-License-Identifier: GPL-3.0-or-later
# Load after XSPE_CORE and XSPE_LIB. The existing frontend keeps its own build.
block(PROPAGATE gui_catalog)
    include(${CMAKE_CURRENT_LIST_DIR}/catalog.cmake)
endblock()
include(${CMAKE_CURRENT_LIST_DIR}/machines.cmake)
set(gui_machines ${CMAKE_CURRENT_BINARY_DIR}/gui-machines.lisp)
xspe_gui_machines(${gui_machines} ${CMAKE_CURRENT_LIST_DIR}/../../..)
set(gui_options ${CMAKE_CURRENT_BINARY_DIR}/gui-options.lisp)
xspe_gui_options(${gui_options} ${CMAKE_CURRENT_LIST_DIR}/../../..)
set(XSPE_GUI
    ${CMAKE_CURRENT_LIST_DIR}/../ui/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../ui/edit.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../ui/pace.lisp
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/state.lisp
    ${gui_catalog}
    ${CMAKE_CURRENT_LIST_DIR}/browser.lisp
    ${CMAKE_CURRENT_LIST_DIR}/parts.lisp
    ${CMAKE_CURRENT_LIST_DIR}/guilist.lisp
    ${CMAKE_CURRENT_LIST_DIR}/canvas.lisp
    ${CMAKE_CURRENT_LIST_DIR}/icons.lisp
    ${CMAKE_CURRENT_LIST_DIR}/letters.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ground.lisp
    ${CMAKE_CURRENT_LIST_DIR}/words.lisp
    ${CMAKE_CURRENT_LIST_DIR}/system.lisp
    ${gui_machines}
    ${gui_options}
    ${CMAKE_CURRENT_LIST_DIR}/rows.lisp
    ${CMAKE_CURRENT_LIST_DIR}/scan.lisp
    ${CMAKE_CURRENT_LIST_DIR}/kits.lisp
    ${CMAKE_CURRENT_LIST_DIR}/launch.lisp
    ${CMAKE_CURRENT_LIST_DIR}/making.lisp
    ${CMAKE_CURRENT_LIST_DIR}/art.lisp
    ${CMAKE_CURRENT_LIST_DIR}/artfetch.lisp
    ${CMAKE_CURRENT_LIST_DIR}/running.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sources.lisp
    ${CMAKE_CURRENT_LIST_DIR}/lists.lisp
    ${CMAKE_CURRENT_LIST_DIR}/own.lisp
    ${CMAKE_CURRENT_LIST_DIR}/machine.lisp
    ${CMAKE_CURRENT_LIST_DIR}/theme.lisp
    ${CMAKE_CURRENT_LIST_DIR}/splash.lisp
    ${CMAKE_CURRENT_LIST_DIR}/look.lisp
    ${CMAKE_CURRENT_LIST_DIR}/screen.lisp
    ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
# xspe_gui_program(OUT [SYSTEM s] [WINDOW w] [PRESENTER p] [DIR d] [TARGET t]): what only the program has, before present.lisp: its
# commit and the mark, looked up at each build (program.cmake). Without the words it is the program of this build; a release
# (release.cmake) is for another system
function(xspe_gui_program out)
    cmake_parse_arguments(PARSE_ARGV 1 p "" "SYSTEM;WINDOW;PRESENTER;DIR;TARGET" "")
    find_program(XSPE_RSVG_CONVERT rsvg-convert)
    if(NOT XSPE_RSVG_CONVERT)
        message(STATUS "The Lisp menu has no mark at its start: rsvg-convert (librsvg) is not here to draw dist/mascot.svg")
    endif()
    # which of system.lisp's systems this is (a kit that is built on Windows has XSPE_PLATFORM=unix)
    if(NOT p_SYSTEM AND XSPE_ON_WINDOWS)
        set(p_SYSTEM windows)
    endif()
    foreach(v "SYSTEM|${XSPE_PLATFORM}" "WINDOW|${XSPE_WINDOW_HOST_IS}" "PRESENTER|${XSPE_GPU}" "DIR|${CMAKE_CURRENT_BINARY_DIR}"
            "TARGET|xspe_xmb_program")
        string(REPLACE "|" ";" v "${v}")
        list(POP_FRONT v name)
        if(NOT p_${name})
            set(p_${name} ${v})
        endif()
    endforeach()
    set(files ${p_DIR}/commit.lisp ${p_DIR}/mark.lisp)
    add_custom_target(${p_TARGET}
        COMMAND ${CMAKE_COMMAND} -DSRC=${PROJECT_SOURCE_DIR} -DGPU=${p_PRESENTER} -DPLATFORM=${p_SYSTEM} -DWINDOW=${p_WINDOW}
            "-DRSVG=$<$<BOOL:${XSPE_RSVG_CONVERT}>:${XSPE_RSVG_CONVERT}>" -DOUT=${p_DIR} -P ${PROJECT_SOURCE_DIR}/tools/gui/src/program.cmake
        BYPRODUCTS ${files} VERBATIM)
    set(${out} ${files} PARENT_SCOPE)
endfunction()

# xspe_gui_gpu_spec(GPU OUT_BACKEND OUT_RESOLUTE OUT_SOURCES OUT_LISP OUT_DEPS):
# One declarative GPU presenter specification shared by tools/gui/src/CMakeLists.txt
# (all platforms, including unix, win32, android and lv2) and release.cmake.
function(xspe_gui_gpu_spec gpu out_backend out_resolute out_sources out_lisp out_deps)
    set(src ${PROJECT_SOURCE_DIR})
    set(_backend)
    set(_resolute)
    set(_sources)
    set(_lisp)
    set(_deps)
    if(gpu STREQUAL "vk" AND XSPE_WITH_VULKAN)
        set(_backend vulkan)
        set(_resolute vulkan)
        set(_sources vulkan/vulkan.c vulkan/present.c)
        set(_lisp ${XSPE_SPIRV} ${XSPE_VK} ${XSPE_PRESENT_VK})
        set(_deps vk_limits texdec_grvspv_plans texdec_spv)
    elseif(gpu STREQUAL "rsx")
        set(_backend screen)
        set(_resolute "screen,rsx")
        set(_sources rsx/rsx.c screen/screen.c)
        set(_lisp ${XSPE_RSX} ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV}
            ${src}/src/isel/rsxgrv.lisp ${src}/src/isel/rsxfp.lisp
            ${src}/src/isel/grvrsx.lisp ${XSPE_GEN_DIR}/grvrsxpl.lisp
            ${XSPE_RSX_HOST} ${XSPE_PRESENT_RSX})
        set(_deps ${XSPE_PREFIX})
    elseif(gpu STREQUAL "dx12")
        set(_backend dx12)
        set(_resolute dx12)
        set(_sources dx12/dx12.c dx12/present.c)
        set(_lisp ${XSPE_SPIRV} ${XSPE_DX12} ${XSPE_DXIL} ${XSPE_PRESENT_DX12}
            ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV} ${src}/src/isel/grvdxil.lisp
            ${XSPE_GEN_DIR}/grvdxilpl.lisp ${XSPE_PRESENT_DX12_GRV})
        set(_deps ${XSPE_PREFIX})
    elseif(gpu STREQUAL "mtl" AND XSPE_WITH_METAL)
        set(_backend metal)
        set(_resolute metal)
        set(_sources metal/metal.m metal/present.m metal/guest.c)
        set(_lisp ${XSPE_AIR} ${XSPE_MTL} ${XSPE_PRESENT_MTL} ${XSPE_PRESENT_MTL_GRV})
    elseif(gpu STREQUAL "amdgpu")
        set(_backend screen)
        set(_resolute "screen,amdgpu")
        set(_sources amdgpu/amdgpu.c screen/screen.c)
        set(_lisp ${XSPE_RDNA} ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV}
            ${src}/src/isel/rdnaforms.lisp ${src}/src/isel/rdna.lisp
            ${src}/src/isel/grvrdna.lisp ${XSPE_GEN_DIR}/grvrdnapl.lisp
            ${XSPE_PRESENT_AM} ${src}/src/present/am3d.lisp)
        set(_deps ${XSPE_PREFIX})
    elseif(gpu STREQUAL "adreno")
        set(_backend adreno)
        set(_resolute adreno)
        set(_sources adreno/adreno.c)
        set(_a8 ${XSPE_PRESENT_A8})
        list(FILTER _a8 EXCLUDE REGEX "/a8raster[.]lisp$")
        set(_lisp ${XSPE_ADRENO} ${_a8})
    elseif(gpu STREQUAL "sw")
        set(_backend screen)
        set(_resolute screen)
        set(_sources screen/screen.c)
        set(_lisp ${XSPE_PRESENT_SW})
    else()
        message(FATAL_ERROR "Select XSPE_GPU=vk, rsx, dx12, mtl, amdgpu, adreno or sw for the Lisp frontend (got ${gpu})")
    endif()
    set(${out_backend} "${_backend}" PARENT_SCOPE)
    set(${out_resolute} "${_resolute}" PARENT_SCOPE)
    set(${out_sources} "${_sources}" PARENT_SCOPE)
    set(${out_lisp} "${_lisp}" PARENT_SCOPE)
    set(${out_deps} "${_deps}" PARENT_SCOPE)
endfunction()

# xspe_gui_lisp_list(OUT [EXTRA_CORE ...] [GPU_LISP ...] [PROGRAM ...] [SCREEN_LISP ...] [HOST_LAYER ...]):
# Assemble the canonical Lisp source list for any GUI platform or release build.
function(xspe_gui_lisp_list out)
    cmake_parse_arguments(PARSE_ARGV 1 p "" "" "EXTRA_CORE;GPU_LISP;PROGRAM;SCREEN_LISP;HOST_LAYER")
    set(gdir ${PROJECT_SOURCE_DIR}/tools/gui/src)
    set(${out}
        ${XSPE_CORE} ${p_EXTRA_CORE} ${XSPE_LIB} ${gdir}/guifmt.lisp
        ${PROJECT_SOURCE_DIR}/src/run/package.lisp ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp
        ${p_GPU_LISP} ${XSPE_GUI} ${p_PROGRAM} ${p_SCREEN_LISP}
        ${gdir}/guigfx.lisp ${gdir}/present.lisp ${p_HOST_LAYER}
        PARENT_SCOPE)
endfunction()
