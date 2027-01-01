# SPDX-License-Identifier: GPL-3.0-or-later
# cmake -DSRC=<source tree> -DOUT=<scratch dir> -P gpu_limits_absent.cmake
# Verifies that Metal limits are never queried or logged on non-Apple targets,
# and Vulkan limits are never queried or logged when Vulkan is absent (DOS, LV2,
# Horizon, Win98/win32, XSPE_WITH_VULKAN=OFF, or a host without Vulkan).
cmake_minimum_required(VERSION 3.28)
unset(ENV{VK_DRIVER_FILES})
unset(ENV{VK_ICD_FILENAMES})
unset(ENV{VULKAN_SDK})
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})

set(proj ${OUT}/proj)
file(MAKE_DIRECTORY ${proj})
file(WRITE ${proj}/CMakeLists.txt "cmake_minimum_required(VERSION 3.28)
project(gpu_limits_absent NONE)
if(TEST_HIDE_VK)
    set(CMAKE_IGNORE_PATH /usr/bin /usr/local/bin /usr/include /usr/local/include /usr/lib /usr/local/lib /lib /lib64 /usr/lib64 /bin /sbin /usr/sbin /opt/homebrew/bin /opt/homebrew/lib /opt/homebrew/include)
    set(CMAKE_SYSTEM_IGNORE_PATH /usr/bin /usr/local/bin /usr/include /usr/local/include /usr/lib /usr/local/lib /lib /lib64 /usr/lib64 /bin /sbin /usr/sbin /opt/homebrew/bin /opt/homebrew/lib /opt/homebrew/include)
    set(CMAKE_FIND_USE_SYSTEM_ENVIRONMENT_PATH FALSE)
    set(CMAKE_FIND_USE_CMAKE_SYSTEM_PATH FALSE)
endif()
if(DEFINED TEST_APPLE)
    set(APPLE \${TEST_APPLE})
endif()
if(DEFINED TEST_WIN32)
    set(WIN32 \${TEST_WIN32})
endif()
if(DEFINED TEST_SYSVER)
    set(CMAKE_SYSTEM_VERSION \"\${TEST_SYSVER}\")
endif()
set(PROJECT_SOURCE_DIR \"\${XSPE_SRC}\")
set(XSPE_PREFIX kit)
include(\"\${XSPE_SRC}/cmake/vklimits.cmake\")
include(\"\${XSPE_SRC}/cmake/mtllimits.cmake\")
include(\"\${XSPE_SRC}/cmake/hostgpu.cmake\")
message(STATUS \"SUMMARY VK_PRESENT=\${XSPE_VULKAN_PRESENT} VK_IS=\${XSPE_VK_LIMITS_IS} MTL_PRESENT=\${XSPE_METAL_PRESENT} MTL_IS=\${XSPE_MTL_LIMITS_IS} COST=\${XSPE_HOST_COST_GPU}\")
")

# Trap vulkaninfo: if invoked, touches TRAP_HIT and exits 99
set(trap_hit ${OUT}/trap_hit)
set(trap_vi ${OUT}/trap-vulkaninfo.sh)
file(WRITE ${trap_vi} "#!/bin/sh\necho hit > '${trap_hit}'\nexit 99\n")
if(UNIX)
    file(CHMOD ${trap_vi} PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE)
endif()

set(failed "")
macro(check_case name args ok must_match must_not_match expect_vk_file expect_mtl_file)
    set(dir ${OUT}/${name})
    file(REMOVE_RECURSE ${dir})
    file(MAKE_DIRECTORY ${dir})
    file(REMOVE ${trap_hit})
    execute_process(COMMAND ${CMAKE_COMMAND} -S ${proj} -B ${dir} -DXSPE_SRC=${SRC} ${args}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    set(all "${out}${err}")
    string(REGEX REPLACE "[ \t\n]+" " " flat "${all}")
    if(${ok} AND NOT rc EQUAL 0)
        string(APPEND failed "\n  ${name}: configure failed (${rc}): ${all}")
    elseif(NOT ${ok} AND rc EQUAL 0)
        string(APPEND failed "\n  ${name}: configured, expected failure: ${all}")
    endif()
    if(NOT "${must_match}" STREQUAL "" AND NOT flat MATCHES "${must_match}")
        string(APPEND failed "\n  ${name}: missing \"${must_match}\" in: ${all}")
    endif()
    if(NOT "${must_not_match}" STREQUAL "" AND flat MATCHES "${must_not_match}")
        string(APPEND failed "\n  ${name}: unexpected \"${must_not_match}\" in: ${all}")
    endif()
    if(EXISTS ${trap_hit})
        string(APPEND failed "\n  ${name}: vulkaninfo trap was executed!")
    endif()
    if(${expect_vk_file} EQUAL 1 AND NOT EXISTS ${dir}/gen/vklimits.lisp)
        string(APPEND failed "\n  ${name}: expected ${dir}/gen/vklimits.lisp to exist")
    elseif(${expect_vk_file} EQUAL 0 AND EXISTS ${dir}/gen/vklimits.lisp)
        string(APPEND failed "\n  ${name}: unexpected ${dir}/gen/vklimits.lisp written")
    endif()
    if(${expect_mtl_file} EQUAL 1 AND NOT EXISTS ${dir}/gen/mtllimits.lisp)
        string(APPEND failed "\n  ${name}: expected ${dir}/gen/mtllimits.lisp to exist")
    elseif(${expect_mtl_file} EQUAL 0 AND EXISTS ${dir}/gen/mtllimits.lisp)
        string(APPEND failed "\n  ${name}: unexpected ${dir}/gen/mtllimits.lisp written")
    endif()
    message(STATUS "${name}: rc=${rc}")
endmacro()

# 1. Non-Apple without Vulkan and testing OFF: silent for both Metal and Vulkan, zero generated limit files
check_case(non-apple-no-vk-off
    "-DTEST_APPLE=0;-DTEST_HIDE_VK=ON;-DXSPE_ENABLE_TESTING=OFF" 1
    "SUMMARY VK_PRESENT=OFF VK_IS=spec MTL_PRESENT=OFF MTL_IS=spec COST=generic"
    "Metal limits:|Build Metal GPU:|Vulkan limits:|Build GPU: no Vulkan device"
    0 0)

# 2. Non-Apple without Vulkan and testing ON: still zero Metal/Vulkan log noise, spec files generated silently for offline tests
check_case(non-apple-no-vk-testing-on
    "-DTEST_APPLE=0;-DTEST_HIDE_VK=ON;-DXSPE_ENABLE_TESTING=ON" 1
    "SUMMARY VK_PRESENT=OFF VK_IS=spec MTL_PRESENT=OFF MTL_IS=spec COST=generic"
    "Metal limits:|Build Metal GPU:|Vulkan limits:|Build GPU: no Vulkan device"
    1 1)

# 3. Cross-targets without Vulkan or Metal (DOS, LV2, Horizon, Win98/win32): trap vulkaninfo must NEVER run
foreach(plat dos lv2 horizon win32)
    check_case(plat-${plat}
        "-DTEST_APPLE=0;-DXSPE_PLATFORM=${plat};-DXSPE_VULKANINFO=${trap_vi};-DXSPE_ENABLE_TESTING=OFF" 1
        "SUMMARY VK_PRESENT=OFF VK_IS=spec MTL_PRESENT=OFF MTL_IS=spec COST=generic"
        "Metal limits:|Build Metal GPU:|Vulkan limits:|Build GPU: no Vulkan device"
        0 0)
endforeach()

# 4. Explicit XSPE_WITH_VULKAN=OFF: trap vulkaninfo must NEVER run
check_case(with-vulkan-off
    "-DTEST_APPLE=0;-DXSPE_WITH_VULKAN=OFF;-DXSPE_VULKANINFO=${trap_vi};-DXSPE_ENABLE_TESTING=OFF" 1
    "SUMMARY VK_PRESENT=OFF VK_IS=spec MTL_PRESENT=OFF MTL_IS=spec COST=generic"
    "Metal limits:|Build Metal GPU:|Vulkan limits:|Build GPU: no Vulkan device"
    0 0)

# 5. Simulated Windows 98 (WIN32=1, CMAKE_SYSTEM_VERSION=4.10): trap vulkaninfo must NEVER run
check_case(win98-native
    "-DTEST_APPLE=0;-DTEST_WIN32=1;-DTEST_SYSVER=4.10;-DXSPE_VULKANINFO=${trap_vi};-DXSPE_ENABLE_TESTING=OFF" 1
    "SUMMARY VK_PRESENT=OFF VK_IS=spec MTL_PRESENT=OFF MTL_IS=spec COST=generic"
    "Metal limits:|Build Metal GPU:|Vulkan limits:|Build GPU: no Vulkan device"
    0 0)

# 6. Simulated Apple without Vulkan (APPLE=1, hidden Vulkan, XSPE_WITH_METAL=OFF): zero Vulkan or Metal noise
check_case(apple-no-vk
    "-DTEST_APPLE=1;-DTEST_HIDE_VK=ON;-DXSPE_WITH_METAL=OFF;-DXSPE_ENABLE_TESTING=OFF" 1
    "SUMMARY VK_PRESENT=OFF VK_IS=spec MTL_PRESENT=OFF MTL_IS=spec COST=generic"
    "Metal limits:|Build Metal GPU:|Vulkan limits:|Build GPU: no Vulkan device"
    0 0)

# 7. Android cross-build: API >= 24 has Vulkan (NDK, not build host's) -> VK_PRESENT=ON, VK_IS=spec,
#    host trap vulkaninfo must NEVER run; API < 24 has no Vulkan -> VK_PRESENT=OFF
check_case(plat-android-api33
    "-DTEST_APPLE=0;-DXSPE_PLATFORM=android;-DXSPE_ANDROID_API=33;-DXSPE_VULKANINFO=${trap_vi};-DXSPE_ENABLE_TESTING=OFF" 1
    "SUMMARY VK_PRESENT=ON VK_IS=spec MTL_PRESENT=OFF MTL_IS=spec COST=generic"
    "Metal limits:|Build Metal GPU:"
    1 0)
check_case(plat-android-api23
    "-DTEST_APPLE=0;-DXSPE_PLATFORM=android;-DXSPE_ANDROID_API=23;-DXSPE_VULKANINFO=${trap_vi};-DXSPE_ENABLE_TESTING=OFF" 1
    "SUMMARY VK_PRESENT=OFF VK_IS=spec MTL_PRESENT=OFF MTL_IS=spec COST=generic"
    "Metal limits:|Build Metal GPU:|Vulkan limits:|Build GPU: no Vulkan device"
    0 0)

# 8. Reconfigure updates cached generated limit files (no stale NOT EXISTS skip)
set(rec_dir ${OUT}/reconfigure)
file(REMOVE_RECURSE ${rec_dir})
file(MAKE_DIRECTORY ${rec_dir})
execute_process(COMMAND ${CMAKE_COMMAND} -S ${proj} -B ${rec_dir} -DXSPE_SRC=${SRC}
    -DTEST_APPLE=0 -DTEST_HIDE_VK=ON -DXSPE_ENABLE_TESTING=ON -DXSPE_MTL_FAMILY=apple7 -DXSPE_VK_LIMITS=spec
    OUTPUT_VARIABLE o1 ERROR_VARIABLE e1 RESULT_VARIABLE rc1)
if(NOT rc1 EQUAL 0)
    string(APPEND failed "\n  reconfigure(1): failed (${rc1}): ${o1}${e1}")
else()
    file(READ ${rec_dir}/gen/mtllimits.lisp m1)
    file(READ ${rec_dir}/gen/vklimits.h v1)
    execute_process(COMMAND ${CMAKE_COMMAND} -S ${proj} -B ${rec_dir} -DXSPE_SRC=${SRC}
        -DTEST_APPLE=0 -DTEST_HIDE_VK=ON -DXSPE_ENABLE_TESTING=ON -DXSPE_MTL_FAMILY=apple9 -DXSPE_VK_LIMITS=dynamic
        OUTPUT_VARIABLE o2 ERROR_VARIABLE e2 RESULT_VARIABLE rc2)
    if(NOT rc2 EQUAL 0)
        string(APPEND failed "\n  reconfigure(2): failed (${rc2}): ${o2}${e2}")
    else()
        file(READ ${rec_dir}/gen/mtllimits.lisp m2)
        file(READ ${rec_dir}/gen/vklimits.h v2)
        if(NOT m1 MATCHES "apple7" OR NOT m2 MATCHES "apple9")
            string(APPEND failed "\n  reconfigure: mtllimits.lisp did not update from apple7 to apple9")
        endif()
        if(v1 MATCHES "#define KIT_VK_DYNAMIC 1" OR NOT v2 MATCHES "#define KIT_VK_DYNAMIC 1")
            string(APPEND failed "\n  reconfigure: vklimits.h did not update from spec to dynamic")
        endif()
    endif()
    message(STATUS "reconfigure: rc1=${rc1} rc2=${rc2}")
endif()

# 9. Explicit device mode stays strict when Metal or Vulkan is absent
check_case(strict-mtl-device-absent
    "-DTEST_APPLE=0;-DXSPE_MTL_LIMITS=device;-DTEST_HIDE_VK=ON;-DXSPE_ENABLE_TESTING=OFF" 0
    "XSPE_MTL_LIMITS=device needs a Metal 4 Apple GPU" ""
    0 0)
check_case(strict-vk-device-absent
    "-DTEST_APPLE=0;-DXSPE_PLATFORM=dos;-DXSPE_VK_LIMITS=device;-DXSPE_VULKANINFO=${trap_vi};-DXSPE_ENABLE_TESTING=OFF" 0
    "XSPE_VK_LIMITS=device needs vulkaninfo" ""
    0 0)

if(failed)
    message(FATAL_ERROR "gpu_limits_absent:${failed}")
endif()
message(STATUS "cmake_gpu_limits_absent: all cases passed")
