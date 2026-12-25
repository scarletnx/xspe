# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Intel Gen/Xe GPU Execution Units (i915 / xe).
xspe_cabi_target(i915-eu
    ABI i915-eu
    DEFISA defeu.lisp
    ELF OFF
    PREDEF __i915__ 1 __INTEL_GPU__ 1 __LP64__ 1)

xspe_cabi_target(i915-eu32
    ABI i915-eu32
    DEFISA defeu.lisp
    ELF OFF
    PREDEF __i915__ 1 __INTEL_GPU__ 1 __ILP32__ 1)
