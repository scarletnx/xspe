# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Khronos SPIR-V 1.6 (OpenCL 32/64 and Vulkan).
xspe_cabi_target(spirv32-cl
    ABI spirv32-cl
    DEFISA decode.lisp
    ELF OFF
    PREDEF __SPIRV__ 1 __SPIRV32__ 1 __OPENCL_C_VERSION__ 300)

xspe_cabi_target(spirv64-cl
    ABI spirv64-cl
    DEFISA decode.lisp
    ELF OFF
    PREDEF __SPIRV__ 1 __SPIRV64__ 1 __OPENCL_C_VERSION__ 300)

xspe_cabi_target(spirv-vk
    ABI spirv-vk
    DEFISA decode.lisp
    ELF OFF
    PREDEF __SPIRV__ 1 __VULKAN__ 1)
