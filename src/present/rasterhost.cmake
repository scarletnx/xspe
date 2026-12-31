# SPDX-License-Identifier: GPL-3.0-or-later
# XSPE_GPU_HAS_RASTER and XSPE_GPU_HAS_PIXELS (src/files.cmake says what they are) of the GPU host XSPE_GPU, for the machine
# XSPE_MACHINE_PATH on the platform XSPE_PLATFORM.
include(${CMAKE_CURRENT_LIST_DIR}/../../cmake/recpairs.cmake)
if(XSPE_GPU MATCHES "^(vk|vk-cuda|cuda|vk-cuda-rop|vk-rocm|rocm|amdgpu)$"
   OR (XSPE_GPU STREQUAL "i915" AND XSPE_I915_GEN EQUAL 90))
    set(XSPE_GPU_HAS_RASTER ON)
elseif(XSPE_GPU MATCHES "^(sw|adreno)$")
    # Here the raster calls are the graph interpreter's (swgrvraster.lisp), and the processor makes the same picture from the
    # same rules, compiled (src/lib/picrows.lisp, the machine's own loops), in a small part of the instructions: it does. The
    # calls stay where the platform's SPUs run the graphs (src/os/lv2/swspu.lisp).
    xspe_platform_has_spu(XSPE_GPU_HAS_RASTER "${CMAKE_CURRENT_LIST_DIR}/../.." "${XSPE_PLATFORM}")
else()
    set(XSPE_GPU_HAS_RASTER OFF)
endif()
if(XSPE_GPU_HAS_RASTER OR XSPE_GPU STREQUAL "rsx")
    set(XSPE_GPU_HAS_PIXELS ON)
else()
    set(XSPE_GPU_HAS_PIXELS OFF)
endif()
