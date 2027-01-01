# SPDX-License-Identifier: GPL-3.0-or-later
# buildplan.cmake - verify cmake/buildplan.cmake solver across small-memory consoles,
# SBCs, transient free-RAM dips, non-ThinLTO console cross builds, heterogeneous big.LITTLE
# hosts, workstations, and XSPE_KIT_CC=xcc parallel resolute compiles, matching src/core/buildplan.lisp.
cmake_minimum_required(VERSION 3.28)
include(${SRC}/cmake/buildplan.cmake)
set(fails 0)

macro(want what got expect)
    if(NOT "${got}" STREQUAL "${expect}")
        message(SEND_ERROR "${what}: \"${got}\", not \"${expect}\"")
        math(EXPR fails "${fails} + 1")
    endif()
endmacro()

# 1. PS3 LV2 self-hosted tier: 2 cores, 256 MiB total / 213 MiB avail, N64-sized kit (5120 KiB Lisp -> est_tu=2560 MiB, shared=160 MiB), no ThinLTO
#    stable_mib = 192 -> budget_var = 32 -> parts_ram = 2560/32 = 80 -> clamped to 64 parts, compile_jobs = 1 (never OOMs!)
xspe_solve_kit_build_plan(2 2 0 256 213 5120 0 OFF cc OFF p cj sw lj)
want("ps3-213m parts" "${p}" 64)
want("ps3-213m compile_jobs" "${cj}" 1)
want("ps3-213m search_workers" "${sw}" 1)
want("ps3-213m lto_jobs" "${lj}" 1)

# 2. 4 GiB SBC (4 cores, 4096 MiB total), Switch-sized kit (12288 KiB Lisp -> est_tu=6144 MiB, shared=384 MiB), ThinLTO ON:
#    stable_mib = 3072 -> budget_var = 1536 - 384 = 1152 -> parts_ram = ceil(6144/1152) = 6, parts_cores = 4 -> parts = 6!
#    per_part = 384 + 1024 = 1408:
#    - At 3200 MiB avail: compile_jobs = 3200/1408 = 2, search_workers = 4
#    - At 1500 MiB avail (busy-minute reconfigure): parts STAYS 6 (no hash invalidation!), compile_jobs drops to 1
xspe_solve_kit_build_plan(4 4 0 4096 3200 12288 0 OFF cc ON p cj sw lj)
want("sbc-4g parts" "${p}" 6)
want("sbc-4g compile_jobs" "${cj}" 2)
want("sbc-4g search_workers" "${sw}" 4)
want("sbc-4g lto_jobs" "${lj}" 1)

xspe_solve_kit_build_plan(4 4 0 4096 1500 12288 0 OFF cc ON p2 cj2 sw2 lj2)
want("sbc-4g-busy parts invariant" "${p2}" 6)
want("sbc-4g-busy compile_jobs" "${cj2}" 1)
want("sbc-4g-busy search_workers" "${sw2}" 2)

# 3. 1 GiB tight host (4 cores, 1024 MiB total, 768 MiB avail), Switch-sized kit (12288 KiB Lisp), no ThinLTO:
#    stable_mib = 768 -> budget_var = max(32, 384 - 384) = 32 -> parts_ram = 64 parts, compile_jobs = 1
xspe_solve_kit_build_plan(4 4 0 1024 768 12288 0 OFF cc OFF p cj sw lj)
want("tight-1g parts" "${p}" 64)
want("tight-1g compile_jobs" "${cj}" 1)
want("tight-1g search_workers" "${sw}" 1)
want("tight-1g lto_jobs" "${lj}" 1)

# 4. Heterogeneous 8-core big.LITTLE phone / hybrid laptop (8 phys, 8 logical, hetero=1, 8192 MiB total, 6144 MiB avail, GBA 2560 KiB, ThinLTO ON):
#    est_tu = 1280, shared = 80, budget_var = 3072 - 80 = 2992 -> parts_ram = 1, parts_cores = 8*2 = 16 -> parts = 16!
#    per_part = 80 + 80 = 160 -> compile_jobs = 8; lto_per = 640 -> lto_by_ram = 9 -> lto_jobs = 8
xspe_solve_kit_build_plan(8 8 1 8192 6144 2560 0 OFF cc ON p cj sw lj)
want("hetero-8c parts" "${p}" 16)
want("hetero-8c compile_jobs" "${cj}" 8)
want("hetero-8c search_workers" "${sw}" 8)
want("hetero-8c lto_jobs" "${lj}" 8)

# 5. 64 GiB 16-core/32-thread workstation (16 phys, 32 logical, hetero=0, 65536 total, 49152 avail, Switch 12288 KiB, ThinLTO ON):
#    est_tu = 6144, shared = 384 -> parts = 16, per_part = 768 -> compile_jobs = 16, search_workers = 32, lto_jobs = 16
xspe_solve_kit_build_plan(16 32 0 65536 49152 12288 0 OFF cc ON p cj sw lj)
want("ws-64g parts" "${p}" 16)
want("ws-64g compile_jobs" "${cj}" 16)
want("ws-64g search_workers" "${sw}" 32)
want("ws-64g lto_jobs" "${lj}" 16)

# 6. Console cross-build without ThinLTO (PS3 LV2 / Switch Horizon / MS-DOS on 64 GiB 16c workstation, 8192 KiB Lisp, HAS_LTO=OFF):
#    Preserves 1 part (full cross-function inlining!) when total RAM easily fits, while still allowing 11 parallel resolute compiles!
xspe_solve_kit_build_plan(16 32 0 65536 49152 8192 0 OFF cc OFF p cj sw lj)
want("console-no-lto parts" "${p}" 1)
want("console-no-lto compile_jobs" "${cj}" 11)

# 7. DEV_FAST uses 64 stable parts while still throttling compile_jobs to fit tight RAM!
xspe_solve_kit_build_plan(8 16 0 2048 900 12288 0 ON cc OFF p cj sw lj)
want("devfast-tight parts" "${p}" 64)
want("devfast-tight compile_jobs" "${cj}" 1)

# 8. XSPE_KIT_CC=xcc emits 1 whole-program image while allowing parallel C resolute compiles up to min(phys_cores, avail/128)
xspe_solve_kit_build_plan(16 32 1 65536 49152 12288 0 OFF xcc OFF p cj sw lj)
want("xcc-ws parts" "${p}" 1)
want("xcc-ws compile_jobs" "${cj}" 16)

xspe_solve_kit_build_plan(2 2 0 256 213 5120 0 OFF xcc OFF p3 cj3 sw3 lj3)
want("xcc-ps3 parts" "${p3}" 1)
want("xcc-ps3 compile_jobs" "${cj3}" 1)

if(fails GREATER 0)
    message(FATAL_ERROR "cmake_buildplan: ${fails} failure(s)")
endif()
