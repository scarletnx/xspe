# SPDX-License-Identifier: GPL-3.0-or-later
# buildplan.cmake - solver-driven kit part granularity and compile/search job pools
# from probed host CPU clusters, live available RAM, and measured kit description bytes.
#
# Separates two orthogonal decisions that hand-written CMake thresholds previously conflated:
#   1. Part granularity (KIT_PARTS): increases when either physical core count/heterogeneity
#      is high OR available RAM is small relative to the kit's measured Lisp description size,
#      so each translation unit's compiler working set shrinks to fit small machines (PS3 LV2,
#      Switch Horizon, MS-DOS, 4 GiB SBCs, phones, 32-bit hosts) up to ctil's 64-bit reach_parts
#      architectural bound.
#   2. Concurrent dispatch (COMPILE_JOBS, SEARCH_WORKERS, LTO_JOBS): decreases when live
#      available RAM is tight so Ninja's kit_compile job pool and ctil --workers never spawn
#      more simultaneous processes than fit in available memory.
#
# Matches src/core/buildplan.lisp (SOLVE-KIT-BUILD-PLAN). Can be run standalone via `cmake -P`
# with XSPE_BUILD_TEST_* overrides for deterministic unit tests (tests/core/buildplan.cmake).

include_guard(GLOBAL)
include(${CMAKE_CURRENT_LIST_DIR}/cputopo.cmake)

# Architectural bitmask width of reach_parts (uint64_t) in tools/ctil/c/kit.c.
set(XSPE_CTIL_PART_MASK_BITS 64)

# Probe total and currently available physical RAM in MiB across Linux, FreeBSD, macOS, and Windows.
function(xspe_probe_host_memory out_total_mib out_avail_mib)
    if(DEFINED XSPE_BUILD_TEST_TOTAL_MIB)
        set(_tot "${XSPE_BUILD_TEST_TOTAL_MIB}")
        if(DEFINED XSPE_BUILD_TEST_AVAIL_MIB)
            set(_avail "${XSPE_BUILD_TEST_AVAIL_MIB}")
        else()
            set(_avail "${_tot}")
        endif()
        set(${out_total_mib} "${_tot}" PARENT_SCOPE)
        set(${out_avail_mib} "${_avail}" PARENT_SCOPE)
        return()
    endif()

    set(_tot 0)
    set(_avail 0)

    if(EXISTS "/proc/meminfo")
        file(STRINGS "/proc/meminfo" _minfo REGEX "^(MemTotal|MemAvailable|MemFree|Buffers|Cached):" LIMIT_COUNT 8)
        set(_free_kib 0)
        foreach(_line IN LISTS _minfo)
            if(_line MATCHES "^MemTotal:[ \t]+([0-9]+)")
                math(EXPR _tot "${CMAKE_MATCH_1} / 1024")
            elseif(_line MATCHES "^MemAvailable:[ \t]+([0-9]+)")
                math(EXPR _avail "${CMAKE_MATCH_1} / 1024")
            elseif(_line MATCHES "^(MemFree|Buffers|Cached):[ \t]+([0-9]+)")
                math(EXPR _free_kib "${_free_kib} + ${CMAKE_MATCH_2}")
            endif()
        endforeach()
        if(_avail EQUAL 0 AND _free_kib GREATER 0)
            math(EXPR _avail "${_free_kib} / 1024")
        endif()
    endif()

    if(_tot EQUAL 0 AND NOT DEFINED CMAKE_SCRIPT_MODE_FILE)
        cmake_host_system_information(RESULT _cm_tot QUERY TOTAL_PHYSICAL_MEMORY)
        cmake_host_system_information(RESULT _cm_avail QUERY AVAILABLE_PHYSICAL_MEMORY)
        if(_cm_tot MATCHES "^[0-9]+$" AND _cm_tot GREATER 0)
            set(_tot "${_cm_tot}")
        endif()
        if(_cm_avail MATCHES "^[0-9]+$" AND _cm_avail GREATER 0)
            set(_avail "${_cm_avail}")
        endif()
    endif()

    if(CMAKE_HOST_SYSTEM_NAME STREQUAL "FreeBSD")
        if(_tot EQUAL 0)
            execute_process(COMMAND sysctl -n hw.physmem
                OUTPUT_VARIABLE _fb_phys OUTPUT_STRIP_TRAILING_WHITESPACE ERROR_QUIET RESULT_VARIABLE _rc)
            if(_rc EQUAL 0 AND _fb_phys MATCHES "^[0-9]+$")
                math(EXPR _tot "${_fb_phys} / 1048576")
            endif()
        endif()
        if(_avail EQUAL 0)
            execute_process(
                COMMAND sysctl -n vm.stats.vm.v_page_size vm.stats.vm.v_free_count
                                  vm.stats.vm.v_inactive_count vm.stats.vm.v_laundry_count
                OUTPUT_VARIABLE _fb_vm OUTPUT_STRIP_TRAILING_WHITESPACE ERROR_QUIET RESULT_VARIABLE _rc)
            string(REGEX MATCHALL "[0-9]+" _nums "${_fb_vm}")
            list(LENGTH _nums _nlen)
            if(_nlen GREATER_EQUAL 3)
                list(GET _nums 0 _ps)
                list(GET _nums 1 _fc)
                list(GET _nums 2 _ic)
                set(_lc 0)
                if(_nlen GREATER_EQUAL 4)
                    list(GET _nums 3 _lc)
                endif()
                if(_ps GREATER 0)
                    math(EXPR _avail "((${_fc} + ${_ic} + ${_lc}) * ${_ps}) / 1048576")
                endif()
            endif()
        endif()
    elseif(CMAKE_HOST_SYSTEM_NAME STREQUAL "Darwin")
        if(_tot EQUAL 0)
            execute_process(COMMAND sysctl -n hw.memsize
                OUTPUT_VARIABLE _mac_mem OUTPUT_STRIP_TRAILING_WHITESPACE ERROR_QUIET RESULT_VARIABLE _rc)
            if(_rc EQUAL 0 AND _mac_mem MATCHES "^[0-9]+$")
                math(EXPR _tot "${_mac_mem} / 1048576")
            endif()
        endif()
    endif()

    if(_tot EQUAL 0)
        # Fixed fallback allowed only when no host query exists; must log its value (AGENTS.md).
        set(_tot 1024)
        message(STATUS "buildplan: host physical memory could not be queried; using fallback ${_tot} MiB")
    endif()
    if(_avail EQUAL 0 OR _avail GREATER _tot)
        math(EXPR _avail "(${_tot} * 3) / 4")
        if(_avail LESS 64)
            set(_avail "${_tot}")
        endif()
    endif()

    set(${out_total_mib} "${_tot}" PARENT_SCOPE)
    set(${out_avail_mib} "${_avail}" PARENT_SCOPE)
endfunction()

# Probe physical core count, logical CPU count, and cluster heterogeneity from cputopo.cmake.
function(xspe_probe_host_cpu_units out_phys_cores out_logical_cpus out_hetero)
    if(DEFINED XSPE_BUILD_TEST_PHYS_CORES)
        set(_phys "${XSPE_BUILD_TEST_PHYS_CORES}")
        if(DEFINED XSPE_BUILD_TEST_LOGICAL_CPUS)
            set(_log "${XSPE_BUILD_TEST_LOGICAL_CPUS}")
        else()
            set(_log "${_phys}")
        endif()
        if(DEFINED XSPE_BUILD_TEST_HETERO)
            set(_het "${XSPE_BUILD_TEST_HETERO}")
        else()
            set(_het 0)
        endif()
        set(${out_phys_cores} "${_phys}" PARENT_SCOPE)
        set(${out_logical_cpus} "${_log}" PARENT_SCOPE)
        set(${out_hetero} "${_het}" PARENT_SCOPE)
        return()
    endif()

    set(_phys 0)
    set(_log 0)
    set(_het 0)

    # Query sysfs / FreeBSD scheduler topology on native host builds (not cross-Android device trees).
    if(XSPE_CPU_SYSFS STREQUAL "")
        xspe_cpu_topology(_ncl _cl_lines)
        if(_ncl GREATER 0)
            string(REGEX MATCHALL "\\(defcpucluster [^\n]+" _defs "${_cl_lines}")
            set(_s0 -1)
            set(_l0 -1)
            foreach(_d IN LISTS _defs)
                if(_d MATCHES ":cores ([0-9]+)")
                    math(EXPR _phys "${_phys} + ${CMAKE_MATCH_1}")
                endif()
                if(_d MATCHES ":cpus \\(([0-9 ]+)\\)")
                    string(STRIP "${CMAKE_MATCH_1}" _cpustr)
                    string(REPLACE " " ";" _cpulist "${_cpustr}")
                    list(LENGTH _cpulist _nc)
                    math(EXPR _log "${_log} + ${_nc}")
                endif()
                set(_cap 1024)
                set(_mhz 1)
                set(_l3 0)
                if(_d MATCHES ":capacity ([0-9]+)")
                    set(_cap "${CMAKE_MATCH_1}")
                endif()
                if(_d MATCHES ":clock-mhz ([0-9]+)")
                    set(_mhz "${CMAKE_MATCH_1}")
                endif()
                if(_d MATCHES ":l3-kib ([0-9]+)")
                    set(_l3 "${CMAKE_MATCH_1}")
                endif()
                math(EXPR _spd "${_cap} * ${_mhz}")
                if(_s0 LESS 0)
                    set(_s0 "${_spd}")
                    set(_l0 "${_l3}")
                elseif(NOT _spd EQUAL _s0 OR NOT _l3 EQUAL _l0)
                    set(_het 1)
                endif()
            endforeach()
        endif()
    endif()

    if((_phys EQUAL 0 OR _log EQUAL 0) AND NOT DEFINED CMAKE_SCRIPT_MODE_FILE)
        cmake_host_system_information(RESULT _cm_phys QUERY NUMBER_OF_PHYSICAL_CORES)
        cmake_host_system_information(RESULT _cm_log QUERY NUMBER_OF_LOGICAL_CORES)
        if(_phys EQUAL 0 AND _cm_phys MATCHES "^[0-9]+$" AND _cm_phys GREATER 0)
            set(_phys "${_cm_phys}")
        endif()
        if(_log EQUAL 0 AND _cm_log MATCHES "^[0-9]+$" AND _cm_log GREATER 0)
            set(_log "${_cm_log}")
        endif()
    endif()

    if(_phys EQUAL 0 AND CMAKE_HOST_SYSTEM_NAME STREQUAL "FreeBSD")
        execute_process(COMMAND sysctl -n hw.ncpu
            OUTPUT_VARIABLE _fb_ncpu OUTPUT_STRIP_TRAILING_WHITESPACE ERROR_QUIET RESULT_VARIABLE _rc)
        if(_rc EQUAL 0 AND _fb_ncpu MATCHES "^[0-9]+$" AND _fb_ncpu GREATER 0)
            set(_phys "${_fb_ncpu}")
            if(_log EQUAL 0)
                set(_log "${_fb_ncpu}")
            endif()
        endif()
    endif()

    if(_phys LESS 1)
        set(_phys 1)
        message(STATUS "buildplan: host physical core count could not be queried; using fallback 1")
    endif()
    if(_log LESS _phys)
        set(_log "${_phys}")
    endif()

    set(${out_phys_cores} "${_phys}" PARENT_SCOPE)
    set(${out_logical_cpus} "${_log}" PARENT_SCOPE)
    set(${out_hetero} "${_het}" PARENT_SCOPE)
endfunction()

# Measure total Lisp source description size in KiB across FILES.
function(xspe_measure_kit_lisp_kib out_kib)
    set(_bytes 0)
    foreach(_f IN LISTS ARGN)
        if(EXISTS "${_f}")
            file(SIZE "${_f}" _sz)
            math(EXPR _bytes "${_bytes} + ${_sz}")
        endif()
    endforeach()
    math(EXPR _kib "(${_bytes} + 1023) / 1024")
    if(_kib LESS 64)
        set(_kib 64)
    endif()
    set(${out_kib} "${_kib}" PARENT_SCOPE)
endfunction()

# Pure solver matching src/core/buildplan.lisp (SOLVE-KIT-BUILD-PLAN):
# Given probed PHYS_CORES, LOGICAL_CPUS, HETERO (0/1), TOTAL_MIB, AVAIL_MIB, KIT_LISP_KIB,
# USER_PARTS (0=auto, >=1 explicit), DEV_FAST (ON/OFF), KIT_CC ("cc"/"xcc"), HAS_LTO (ON/OFF),
# computes:
#   OUT_PARTS          : number of translation-unit parts (1..64), derived from TOTAL_MIB (stable
#                        across reconfigures) and splitting by core count only when HAS_LTO is ON.
#                        When KIT_CC != "cc" (xcc/cbcaot), OUT_PARTS is 1 because kitcc-aot.cmake
#                        lowers one whole-program image until per-function Lisp->CBC lowering lands.
#   OUT_COMPILE_JOBS   : concurrent Ninja kit_compile pool slots (>= 1), derived from live AVAIL_MIB
#                        and NOT capped by OUT_PARTS so C resolutes compile in parallel even when
#                        OUT_PARTS is 1 (e.g. XSPE_KIT_CC=xcc or non-ThinLTO builds).
#   OUT_SEARCH_WORKERS : concurrent ctil plan-search workers (>= 1)
#   OUT_LTO_JOBS       : concurrent ThinLTO backend threads (>= 1)
function(xspe_solve_kit_build_plan
         phys_cores logical_cpus hetero total_mib avail_mib kit_lisp_kib
         user_parts dev_fast kit_cc has_lto
         out_parts out_compile_jobs out_search_workers out_lto_jobs)
    set(_tot "${total_mib}")
    if(_tot LESS 64)
        set(_tot 64)
    endif()
    math(EXPR _stable_mib "(${_tot} * 3) / 4")
    if(_stable_mib LESS 64)
        set(_stable_mib 64)
    endif()
    set(_usable "${avail_mib}")
    if(_usable LESS 64 OR _usable GREATER _tot)
        set(_usable "${_stable_mib}")
    endif()
    if(_usable LESS 64)
        set(_usable 64)
    endif()

    # 1. ctil plan-search workers: each forked CoW search worker dirties ~min(768 MiB, ctil image);
    #    scale up to logical_cpus while keeping total worker RSS within usable RAM.
    #    Measured worker delta: ~512 MiB on full ISA searches; always allow >= 1 worker.
    math(EXPR _search_by_ram "${_usable} / 512")
    if(_search_by_ram LESS 1)
        set(_search_by_ram 1)
    endif()
    set(_search "${logical_cpus}")
    if(_search GREATER _search_by_ram)
        set(_search "${_search_by_ram}")
    endif()
    if(_search LESS 1)
        set(_search 1)
    endif()

    # 2. Estimated single-TU C compile working set and shared-header parse baseline from measured
    #    kit Lisp description size (calibrated on GBA 2.5 MiB -> 405 MiB, N64 5.1 MiB -> 2252 MiB,
    #    Switch 12 MiB -> ~6000 MiB): est_tu_mib = kit_lisp_kib / 2, shared_mib = kit_lisp_kib / 32.
    math(EXPR _est_tu_mib "${kit_lisp_kib} / 2")
    if(_est_tu_mib LESS 96)
        set(_est_tu_mib 96)
    endif()
    math(EXPR _shared_mib "${kit_lisp_kib} / 32")
    if(_shared_mib LESS 48)
        set(_shared_mib 48)
    endif()

    # 3. Part granularity (1..XSPE_CTIL_PART_MASK_BITS):
    #    - Core-parallel sharding (_parts_cores > 1) applies ONLY when HAS_LTO is ON, so targets
    #      without ThinLTO (PS3 LV2, Switch Horizon, MS-DOS, or XSPE_KIT_LTO=OFF) retain full
    #      single-TU cross-function inlining unless host TOTAL_MIB requires memory sharding.
    #    - Memory sharding (_parts_ram) depends on _stable_mib (from TOTAL_MIB, never fluctuating
    #      AVAIL_MIB) so transient memory pressure during a CMake reconfigure never alters part
    #      hashes or triggers a full kit rebuild.
    set(_parts 1)
    if(kit_cc STREQUAL "cc")
        if(user_parts GREATER 0)
            set(_parts "${user_parts}")
        elseif(dev_fast)
            set(_parts "${XSPE_CTIL_PART_MASK_BITS}")
        else()
            if(has_lto AND phys_cores GREATER 1)
                if(hetero)
                    math(EXPR _parts_cores "${phys_cores} * 2")
                else()
                    set(_parts_cores "${phys_cores}")
                endif()
            else()
                set(_parts_cores 1)
            endif()
            math(EXPR _budget_var "(${_stable_mib} / 2) - ${_shared_mib}")
            if(_budget_var LESS 32)
                set(_budget_var 32)
            endif()
            if(_est_tu_mib GREATER _budget_var)
                math(EXPR _parts_ram "(${_est_tu_mib} + ${_budget_var} - 1) / ${_budget_var}")
            else()
                set(_parts_ram 1)
            endif()
            set(_parts "${_parts_cores}")
            if(_parts_ram GREATER _parts)
                set(_parts "${_parts_ram}")
            endif()
        endif()
        if(_parts GREATER XSPE_CTIL_PART_MASK_BITS)
            set(_parts "${XSPE_CTIL_PART_MASK_BITS}")
        endif()
        if(_parts LESS 1)
            set(_parts 1)
        endif()
    endif()

    # 4. Concurrent compile slots (Ninja JOB_POOLS kit_compile):
    #    - For KIT_CC=cc, each part compile uses ~(_shared_mib + ceil(_est_tu_mib / _parts)) MiB.
    #    - For KIT_CC!=cc (xcc/cbcaot), kit.c lowers via kitcc-aot.cmake while JOB_POOL_COMPILE
    #      covers the C resolutes (~128 MiB per resolute compile).
    #    - Never cap _cjobs by _parts so resolutes compile in parallel even when _parts is 1.
    math(EXPR _per_part_mib "${_shared_mib} + ((${_est_tu_mib} + ${_parts} - 1) / ${_parts})")
    if(_per_part_mib LESS 64)
        set(_per_part_mib 64)
    endif()
    if(kit_cc STREQUAL "cc")
        set(_per_compile_mib "${_per_part_mib}")
    else()
        set(_per_compile_mib 128)
    endif()
    math(EXPR _compile_by_ram "${_usable} / ${_per_compile_mib}")
    if(_compile_by_ram LESS 1)
        set(_compile_by_ram 1)
    endif()
    set(_cjobs "${phys_cores}")
    if(_cjobs GREATER _compile_by_ram)
        set(_cjobs "${_compile_by_ram}")
    endif()
    if(_cjobs LESS 1)
        set(_cjobs 1)
    endif()

    # 5. ThinLTO backend link threads: each LTO backend thread holds module + summaries (~4x per-part working set).
    math(EXPR _lto_per_job_mib "${_per_part_mib} * 4")
    if(_lto_per_job_mib LESS 256)
        set(_lto_per_job_mib 256)
    endif()
    math(EXPR _lto_by_ram "${_usable} / ${_lto_per_job_mib}")
    if(_lto_by_ram LESS 1)
        set(_lto_by_ram 1)
    endif()
    set(_ljobs "${phys_cores}")
    if(_ljobs GREATER _parts)
        set(_ljobs "${_parts}")
    endif()
    if(_ljobs GREATER _lto_by_ram)
        set(_ljobs "${_lto_by_ram}")
    endif()
    if(_ljobs LESS 1)
        set(_ljobs 1)
    endif()

    set(${out_parts} "${_parts}" PARENT_SCOPE)
    set(${out_compile_jobs} "${_cjobs}" PARENT_SCOPE)
    set(${out_search_workers} "${_search}" PARENT_SCOPE)
    set(${out_lto_jobs} "${_ljobs}" PARENT_SCOPE)
endfunction()
