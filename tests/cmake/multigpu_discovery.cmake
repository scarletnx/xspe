# SPDX-License-Identifier: GPL-3.0-or-later
# cmake -DSRC=<source tree> -DOUT=<scratch dir> -P multigpu_discovery.cmake
# Tests Track M1a multi-GPU discovery without real GPUs or root:
#   1. FreeBSD pciconf -l (vendor/device and legacy chip=0xDDDDVVVV) + discrete-before-integrated ordering
#   2. FreeBSD sysctl CPU topology XML (single-cluster SMT and dual-CCD) + clock fallback
#   3. Linux sysfs discrete-before-integrated ordering
#   4. Intel Gen9/9.5/11/12 iGPU PCI IDs + :shared memory in src/isa/vk/gpus.lisp
#   5. Vulkan primary GPU auto selection (discrete > integrated > virtual > CPU) and multi-ICD unpinning
cmake_minimum_required(VERSION 3.28)
unset(ENV{VK_DRIVER_FILES})
unset(ENV{VK_ICD_FILENAMES})
unset(ENV{VULKAN_SDK})
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT}/gen)

set(failed "")

# ---- 1. Intel Gen9/9.5/11/12 iGPU PCI IDs & :shared memory ----
include(${SRC}/cmake/costauto.cmake)
xspe_gpu_table_read(${SRC})
foreach(pair
        "0x1912|SKL_GT2" "0x1916|SKL_GT2" "0x191b|SKL_GT2"
        "0x5912|KBL_GT2" "0x5916|KBL_GT2" "0x591b|KBL_GT2"
        "0x3e98|CFL_GT2" "0x3e92|CFL_GT2" "0x3e9b|CFL_GT2" "0x3e91|CFL_GT2"
        "0x9bc5|CML_GT2" "0x9bc8|CML_GT2"
        "0x8a52|ICL_GT2" "0x8a56|ICL_GT2"
        "0x9a49|TGL_GT2" "0x9a40|TGL_GT2"
        "0x4680|ADL_S"   "0x4690|ADL_S"   "0x46a6|ADL_P"
        "0xa780|RPL"     "0xa7a0|RPL")
    string(REPLACE "|" ";" p "${pair}")
    list(GET p 0 hexid)
    list(GET p 1 want_chip)
    math(EXPR dec_v "0x8086")
    math(EXPR dec_d "${hexid}")
    set(got_chip "${xspe_gpu_dev_${dec_v}_${dec_d}_chip}")
    set(got_mem "${xspe_gpu_chip_${got_chip}_memory}")
    if(NOT got_chip STREQUAL want_chip OR NOT got_mem STREQUAL "shared")
        string(APPEND failed "\n  8086:${hexid}: got chip='${got_chip}' mem='${got_mem}', want '${want_chip}' 'shared'")
    endif()
endforeach()

# ---- 2. FreeBSD pciconf -l + sysctl CPU topology (6C/12T SMT + UHD 630 + RX 6700 XT) ----
set(fbsd_proj ${OUT}/fbsd_multi)
file(MAKE_DIRECTORY ${fbsd_proj})
set(fbsd_topo "<groups>
 <group level=\"1\" cache-level=\"0\">
  <cpu count=\"12\" mask=\"fff\">0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11</cpu>
  <children>
   <group level=\"2\" cache-level=\"2\">
    <cpu count=\"12\" mask=\"fff\">0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11</cpu>
    <children>
     <group level=\"3\" cache-level=\"1\"><cpu count=\"2\" mask=\"3\">0, 1</cpu><flags><flag name=\"THREAD\">THREAD group</flag><flag name=\"SMT\">SMT group</flag></flags></group>
     <group level=\"3\" cache-level=\"1\"><cpu count=\"2\" mask=\"c\">2, 3</cpu><flags><flag name=\"THREAD\">THREAD group</flag><flag name=\"SMT\">SMT group</flag></flags></group>
     <group level=\"3\" cache-level=\"1\"><cpu count=\"2\" mask=\"30\">4, 5</cpu><flags><flag name=\"THREAD\">THREAD group</flag><flag name=\"SMT\">SMT group</flag></flags></group>
     <group level=\"3\" cache-level=\"1\"><cpu count=\"2\" mask=\"c0\">6, 7</cpu><flags><flag name=\"THREAD\">THREAD group</flag><flag name=\"SMT\">SMT group</flag></flags></group>
     <group level=\"3\" cache-level=\"1\"><cpu count=\"2\" mask=\"300\">8, 9</cpu><flags><flag name=\"THREAD\">THREAD group</flag><flag name=\"SMT\">SMT group</flag></flags></group>
     <group level=\"3\" cache-level=\"1\"><cpu count=\"2\" mask=\"c00\">10, 11</cpu><flags><flag name=\"THREAD\">THREAD group</flag><flag name=\"SMT\">SMT group</flag></flags></group>
    </children>
   </group>
  </children>
 </group>
</groups>")
set(fbsd_pciconf "hostb0@pci0:0:0:0:	class=0x060000 rev=0x07 hdr=0x00 vendor=0x8086 device=0x3ec2 subvendor=0x1458 subdevice=0x5000
vgapci0@pci0:0:2:0:	class=0x030000 rev=0x00 hdr=0x00 vendor=0x8086 device=0x3e98 subvendor=0x1458 subdevice=0xd000
vgapci1@pci0:1:0:0:	class=0x030000 rev=0xc1 hdr=0x00 vendor=0x1002 device=0x73df subvendor=0x1002 subdevice=0x0e36
")
file(WRITE ${fbsd_proj}/run.cmake "cmake_minimum_required(VERSION 3.28)
set(PROJECT_SOURCE_DIR \"${SRC}\")
set(CMAKE_BINARY_DIR \"${fbsd_proj}/out\")
file(MAKE_DIRECTORY \"\${CMAKE_BINARY_DIR}/gen\")
set(CMAKE_SYSTEM_NAME FreeBSD)
set(XSPE_GPU vk CACHE STRING \"\" FORCE)
set(XSPE_GPUS auto CACHE STRING \"\" FORCE)
set(XSPE_GPU_MODEL native)
set(XSPE_CPU_MODEL native)
set(XSPE_CPU_SYSFS \"\" CACHE STRING \"\" FORCE)
set(XSPE_PCI_SYSFS_DIR \"${fbsd_proj}/no_sysfs\")
set(XSPE_PCICONF_TEXT [=[${fbsd_pciconf}]=])
set(XSPE_FREEBSD_SYSCTL_TOPO [=[${fbsd_topo}]=])
set(XSPE_FREEBSD_SYSCTL_NCPU 12)
set(XSPE_FREEBSD_SYSCTL_FREQ_LEVELS \"4600/65000 3700/65000 2800/45000\")
include(\"${SRC}/cmake/gpuslots.cmake\")
message(STATUS \"SLOTS=\${xspe_slots}\")
")
execute_process(COMMAND ${CMAKE_COMMAND} -P ${fbsd_proj}/run.cmake
    OUTPUT_VARIABLE out1 ERROR_VARIABLE err1 RESULT_VARIABLE rc1)
if(NOT rc1 EQUAL 0)
    string(APPEND failed "\n  fbsd_multi failed (${rc1}): ${out1}${err1}")
endif()
file(STRINGS ${fbsd_proj}/out/gen/gpuslots.lisp fbsd_slots REGEX "^\\(defgpuslot")
set(fbsd_slots_str "${fbsd_slots}")
if(NOT fbsd_slots_str MATCHES "defgpuslot 1 :host :vk :cost navi22 :device \"0000:01:00\\.0\" :memory :local")
    string(APPEND failed "\n  fbsd_multi slot 1 not discrete navi22: ${fbsd_slots_str}")
endif()
if(NOT fbsd_slots_str MATCHES "defgpuslot 2 :host :vk :cost generic-gpu :device \"0000:00:02\\.0\" :memory :shared")
    string(APPEND failed "\n  fbsd_multi slot 2 not shared iGPU: ${fbsd_slots_str}")
endif()

# Direct FreeBSD CPU topology & clock tests (independent of Linux /sys/devices/system/cpu)
include(${SRC}/cmake/cputopo.cmake)
set(XSPE_FREEBSD_SYSCTL_TOPO "${fbsd_topo}")
set(XSPE_FREEBSD_SYSCTL_NCPU 12)
set(XSPE_FREEBSD_SYSCTL_FREQ_LEVELS "4600/65000 3700/65000 2800/45000")
xspe_cpu_topology_freebsd(fn1 flines1)
if(NOT fn1 EQUAL 1)
    string(APPEND failed "\n  fbsd SMT topo: expected 1 cluster, got ${fn1}")
endif()
set(want_c0 "(defcpucluster 0 :kind \"core\" :cpus (0 1 2 3 4 5 6 7 8 9 10 11) :cores 6 :smt 2 :clock-mhz 4600 :capacity 1024)")
if(NOT flines1 STREQUAL want_c0)
    string(APPEND failed "\n  fbsd SMT cluster mismatch: ${flines1}")
endif()

# FreeBSD sched_ule.c prints <flag name="HTT"> ahead of THREAD/SMT inside <flags>
set(XSPE_FREEBSD_SYSCTL_TOPO "<groups><group level=\"1\" cache-level=\"0\"><cpu count=\"4\">0, 1, 2, 3</cpu><children>
 <group level=\"2\" cache-level=\"2\"><cpu count=\"4\">0, 1, 2, 3</cpu><children>
  <group level=\"3\" cache-level=\"1\"><cpu count=\"2\">0, 1</cpu><flags><flag name=\"HTT\">HTT group</flag><flag name=\"THREAD\">THREAD group</flag><flag name=\"SMT\">SMT group</flag></flags></group>
  <group level=\"3\" cache-level=\"1\"><cpu count=\"2\">2, 3</cpu><flags><flag name=\"HTT\">HTT group</flag><flag name=\"THREAD\">THREAD group</flag><flag name=\"SMT\">SMT group</flag></flags></group>
 </children></group>
</children></group></groups>")
set(XSPE_FREEBSD_SYSCTL_NCPU 4)
set(XSPE_FREEBSD_SYSCTL_FREQ_LEVELS "3600/65000")
xspe_cpu_topology_freebsd(fn_htt flines_htt)
set(want_htt "(defcpucluster 0 :kind \"core\" :cpus (0 1 2 3) :cores 2 :smt 2 :clock-mhz 3600 :capacity 1024)")
if(NOT fn_htt EQUAL 1 OR NOT flines_htt STREQUAL want_htt)
    string(APPEND failed "\n  fbsd HTT flag cluster mismatch: n=${fn_htt} lines=${flines_htt}")
endif()

# Two-level FreeBSD topology (package level="1" directly containing level="2" SMT sibling groups,
# no separate LLC level): must produce 1 cluster of 6 cores x 2, not 6 clusters of 1 core x 2.
set(XSPE_FREEBSD_SYSCTL_TOPO "<groups><group level=\"1\" cache-level=\"0\"><cpu count=\"12\">0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11</cpu><children>
 <group level=\"2\" cache-level=\"1\"><cpu count=\"2\">0, 1</cpu><flags><flag name=\"HTT\">HTT group</flag><flag name=\"THREAD\">THREAD group</flag><flag name=\"SMT\">SMT group</flag></flags></group>
 <group level=\"2\" cache-level=\"1\"><cpu count=\"2\">2, 3</cpu><flags><flag name=\"HTT\">HTT group</flag><flag name=\"THREAD\">THREAD group</flag><flag name=\"SMT\">SMT group</flag></flags></group>
 <group level=\"2\" cache-level=\"1\"><cpu count=\"2\">4, 5</cpu><flags><flag name=\"HTT\">HTT group</flag><flag name=\"THREAD\">THREAD group</flag><flag name=\"SMT\">SMT group</flag></flags></group>
 <group level=\"2\" cache-level=\"1\"><cpu count=\"2\">6, 7</cpu><flags><flag name=\"HTT\">HTT group</flag><flag name=\"THREAD\">THREAD group</flag><flag name=\"SMT\">SMT group</flag></flags></group>
 <group level=\"2\" cache-level=\"1\"><cpu count=\"2\">8, 9</cpu><flags><flag name=\"HTT\">HTT group</flag><flag name=\"THREAD\">THREAD group</flag><flag name=\"SMT\">SMT group</flag></flags></group>
 <group level=\"2\" cache-level=\"1\"><cpu count=\"2\">10, 11</cpu><flags><flag name=\"HTT\">HTT group</flag><flag name=\"THREAD\">THREAD group</flag><flag name=\"SMT\">SMT group</flag></flags></group>
</children></group></groups>")
set(XSPE_FREEBSD_SYSCTL_NCPU 12)
set(XSPE_FREEBSD_SYSCTL_FREQ_LEVELS "4600/65000")
xspe_cpu_topology_freebsd(fn_2lvl flines_2lvl)
set(want_2lvl "(defcpucluster 0 :kind \"core\" :cpus (0 1 2 3 4 5 6 7 8 9 10 11) :cores 6 :smt 2 :clock-mhz 4600 :capacity 1024)")
if(NOT fn_2lvl EQUAL 1 OR NOT flines_2lvl STREQUAL want_2lvl)
    string(APPEND failed "\n  fbsd 2-level SMT topo mismatch: n=${fn_2lvl} lines=${flines_2lvl}")
endif()

# Dual-CCD FreeBSD XML + hw.clockrate fallback (freq_levels and freq empty)
set(XSPE_FREEBSD_SYSCTL_TOPO "<groups><group level=\"1\"><cpu count=\"8\">0, 1, 2, 3, 4, 5, 6, 7</cpu><children>
 <group level=\"2\" cache-level=\"3\"><cpu count=\"4\">0, 1, 2, 3</cpu></group>
 <group level=\"2\" cache-level=\"3\"><cpu count=\"4\">4, 5, 6, 7</cpu></group>
</children></group></groups>")
set(XSPE_FREEBSD_SYSCTL_NCPU 8)
set(XSPE_FREEBSD_SYSCTL_FREQ_LEVELS "")
set(XSPE_FREEBSD_SYSCTL_FREQ "")
set(XSPE_FREEBSD_SYSCTL_CLOCKRATE 3800)
xspe_cpu_topology_freebsd(fn2 flines2)
if(NOT fn2 EQUAL 2)
    string(APPEND failed "\n  fbsd dual-CCD topo: expected 2 clusters, got ${fn2}")
else()
    list(GET flines2 0 c0)
    list(GET flines2 1 c1)
    set(want_ccd0 "(defcpucluster 0 :kind \"core\" :cpus (0 1 2 3) :cores 4 :smt 1 :clock-mhz 3800 :capacity 1024)")
    set(want_ccd1 "(defcpucluster 1 :kind \"core\" :cpus (4 5 6 7) :cores 4 :smt 1 :clock-mhz 3800 :capacity 1024)")
    if(NOT c0 STREQUAL want_ccd0)
        string(APPEND failed "\n  fbsd CCD 0 mismatch: ${c0}")
    endif()
    if(NOT c1 STREQUAL want_ccd1)
        string(APPEND failed "\n  fbsd CCD 1 mismatch: ${c1}")
    endif()
endif()

# ---- 3. Legacy FreeBSD chip=0xDDDDVVVV format + raw vendor filter ----
set(fbsd_legacy ${OUT}/fbsd_legacy)
file(MAKE_DIRECTORY ${fbsd_legacy})
file(WRITE ${fbsd_legacy}/run.cmake "cmake_minimum_required(VERSION 3.28)
set(PROJECT_SOURCE_DIR \"${SRC}\")
set(CMAKE_BINARY_DIR \"${fbsd_legacy}/out\")
file(MAKE_DIRECTORY \"\${CMAKE_BINARY_DIR}/gen\")
set(CMAKE_SYSTEM_NAME FreeBSD)
set(XSPE_GPU i915 CACHE STRING \"\" FORCE)
set(XSPE_GPUS auto CACHE STRING \"\" FORCE)
set(XSPE_GPU_MODEL native)
set(XSPE_CPU_MODEL dynamic)
set(XSPE_PCI_SYSFS_DIR \"${fbsd_legacy}/no_sysfs\")
set(XSPE_PCICONF_TEXT \"vgapci0@pci0:0:2:0:\tclass=0x030000 card=0xd0001458 chip=0x3e988086 rev=0x00 hdr=0x00
vgapci1@pci0:1:0:0:\tclass=0x030000 card=0x0e361002 chip=0x73df1002 rev=0xc1 hdr=0x00
\")
include(\"${SRC}/cmake/gpuslots.cmake\")
message(STATUS \"LEGACY_SLOTS=\${xspe_slots}\")
")
execute_process(COMMAND ${CMAKE_COMMAND} -P ${fbsd_legacy}/run.cmake
    OUTPUT_VARIABLE out2 ERROR_VARIABLE err2 RESULT_VARIABLE rc2)
if(NOT rc2 EQUAL 0)
    string(APPEND failed "\n  fbsd_legacy failed (${rc2}): ${out2}${err2}")
endif()
if(NOT out2 MATCHES "LEGACY_SLOTS=sw;i915@0000:00:02\\.0")
    string(APPEND failed "\n  fbsd_legacy raw i915 filter failed: ${out2}${err2}")
endif()

# ---- 4. Linux sysfs discrete-before-integrated ordering ----
set(sysfs_test ${OUT}/linux_sysfs)
file(MAKE_DIRECTORY ${sysfs_test}/pci/0000:00:02.0 ${sysfs_test}/pci/0000:03:00.0 ${sysfs_test}/out/gen)
file(WRITE ${sysfs_test}/pci/0000:00:02.0/class "0x030000\n")
file(WRITE ${sysfs_test}/pci/0000:00:02.0/vendor "0x8086\n")
file(WRITE ${sysfs_test}/pci/0000:00:02.0/device "0x3e98\n")
file(WRITE ${sysfs_test}/pci/0000:03:00.0/class "0x030000\n")
file(WRITE ${sysfs_test}/pci/0000:03:00.0/vendor "0x1002\n")
file(WRITE ${sysfs_test}/pci/0000:03:00.0/device "0x73df\n")
file(WRITE ${sysfs_test}/run.cmake "cmake_minimum_required(VERSION 3.28)
set(PROJECT_SOURCE_DIR \"${SRC}\")
set(CMAKE_BINARY_DIR \"${sysfs_test}/out\")
set(CMAKE_SYSTEM_NAME Linux)
set(XSPE_GPU vk CACHE STRING \"\" FORCE)
set(XSPE_GPUS auto CACHE STRING \"\" FORCE)
set(XSPE_GPU_MODEL native)
set(XSPE_CPU_MODEL dynamic)
set(XSPE_PCI_SYSFS_DIR \"${sysfs_test}/pci\")
include(\"${SRC}/cmake/gpuslots.cmake\")
message(STATUS \"LINUX_SLOTS=\${xspe_slots}\")
")
execute_process(COMMAND ${CMAKE_COMMAND} -P ${sysfs_test}/run.cmake
    OUTPUT_VARIABLE out3 ERROR_VARIABLE err3 RESULT_VARIABLE rc3)
if(NOT rc3 EQUAL 0)
    string(APPEND failed "\n  linux_sysfs failed (${rc3}): ${out3}${err3}")
endif()
if(NOT out3 MATCHES "LINUX_SLOTS=sw;vk@0000:03:00\\.0;vk@0000:00:02\\.0")
    string(APPEND failed "\n  linux_sysfs discrete-before-iGPU ordering failed: ${out3}${err3}")
endif()

# ---- 5. Vulkan primary GPU auto selection & multi-ICD unpinning ----
if(UNIX)
    include(${SRC}/cmake/vkgpuid.cmake)
    file(MAKE_DIRECTORY ${OUT}/icd3)
    set(icd_igpu ${OUT}/icd3/01_intel_icd.json)
    set(icd_dgpu ${OUT}/icd3/02_radeon_icd.json)
    set(icd_lvp  ${OUT}/icd3/03_lvp_icd.json)
    file(WRITE ${icd_igpu} "{}\n")
    file(WRITE ${icd_dgpu} "{}\n")
    file(WRITE ${icd_lvp}  "{}\n")

    set(vi3 ${OUT}/vulkaninfo3)
    file(WRITE ${vi3} "#!/bin/sh
igpu_sum() {
cat <<EOT
GPU\$1:
\tapiVersion         = 1.3.290
\tvendorID           = 0x8086
\tdeviceID           = 0x3e98
\tdeviceType         = PHYSICAL_DEVICE_TYPE_INTEGRATED_GPU
\tdeviceName         = Intel(R) UHD Graphics 630 (CFL GT2)
\tdriverID           = DRIVER_ID_INTEL_OPEN_SOURCE_MESA
\tdeviceUUID         = 8680983e-0200-0000-0002-000000000000
EOT
}
dgpu_sum() {
cat <<EOT
GPU\$1:
\tapiVersion         = 1.3.290
\tvendorID           = 0x1002
\tdeviceID           = 0x73df
\tdeviceType         = PHYSICAL_DEVICE_TYPE_DISCRETE_GPU
\tdeviceName         = AMD Radeon RX 6700 XT (RADV NAVI22)
\tdriverID           = DRIVER_ID_MESA_RADV
\tdeviceUUID         = 0210df73-0100-0000-0001-000000000000
EOT
}
lvp_sum() {
cat <<EOT
GPU\$1:
\tapiVersion         = 1.3.290
\tvendorID           = 0x10005
\tdeviceID           = 0x0000
\tdeviceType         = PHYSICAL_DEVICE_TYPE_CPU
\tdeviceName         = llvmpipe (LLVM 19.1.7, 256 bits)
\tdriverID           = DRIVER_ID_MESA_LLVMPIPE
\tdeviceUUID         = 6d657361-3236-2e32-2e32-000000000000
EOT
}
if [ \"\$1\" = \"--summary\" ]; then
    echo 'Devices:'
    echo '========'
    case \"\$VK_DRIVER_FILES\" in
    ''|*:*|${OUT}/icd3) igpu_sum 0; dgpu_sum 1; lvp_sum 2 ;;
    ${icd_igpu}) igpu_sum 0 ;;
    ${icd_dgpu}) dgpu_sum 0 ;;
    ${icd_lvp})  lvp_sum 0 ;;
    *) exit 1 ;;
    esac
    exit 0
fi
exit 1
")
    file(CHMOD ${vi3} PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE)

    xspe_vk_summary(s3 ${vi3} "")
    if(NOT s3_ok OR NOT s3_count EQUAL 3)
        string(APPEND failed "\n  s3 summary failed: ok=${s3_ok} count=${s3_count}")
    endif()
    if(NOT s3_0_type STREQUAL "INTEGRATED_GPU" OR NOT s3_1_type STREQUAL "DISCRETE_GPU" OR NOT s3_2_type STREQUAL "CPU")
        string(APPEND failed "\n  s3 types wrong: ${s3_0_type} ${s3_1_type} ${s3_2_type}")
    endif()
    xspe_vk_pick_primary(s3 idx3 hw3)
    if(NOT idx3 EQUAL 1 OR NOT hw3 EQUAL 2)
        string(APPEND failed "\n  pick_primary 3-GPU: got idx=${idx3} hw=${hw3}, want 1 and 2")
    endif()

    # Stand-in with CPU at 0, iGPU at 1 (hw_count = 1 -> skips CPU, picks iGPU 1)
    set(vi_cpu_first ${OUT}/vulkaninfo_cf)
    file(WRITE ${vi_cpu_first} "#!/bin/sh
if [ \"\$1\" = \"--summary\" ]; then
    echo 'Devices:'
    echo '========'
    cat <<EOT
GPU0:
\tapiVersion         = 1.3.290
\tvendorID           = 0x10005
\tdeviceID           = 0x0000
\tdeviceType         = PHYSICAL_DEVICE_TYPE_CPU
\tdeviceName         = llvmpipe
\tdriverID           = DRIVER_ID_MESA_LLVMPIPE
\tdeviceUUID         = 6d657361-3236-2e32-2e32-000000000000
GPU1:
\tapiVersion         = 1.3.290
\tvendorID           = 0x8086
\tdeviceID           = 0x3e98
\tdeviceType         = PHYSICAL_DEVICE_TYPE_INTEGRATED_GPU
\tdeviceName         = Intel(R) UHD Graphics 630 (CFL GT2)
\tdriverID           = DRIVER_ID_INTEL_OPEN_SOURCE_MESA
\tdeviceUUID         = 8680983e-0200-0000-0002-000000000000
EOT
    exit 0
fi
exit 1
")
    file(CHMOD ${vi_cpu_first} PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE)
    xspe_vk_summary(scf ${vi_cpu_first} "")
    xspe_vk_pick_primary(scf idxcf hwcf)
    if(NOT idxcf EQUAL 1 OR NOT hwcf EQUAL 1)
        string(APPEND failed "\n  pick_primary CPU+iGPU: got idx=${idxcf} hw=${hwcf}, want 1 and 1")
    endif()

    # End-to-end vklimits.cmake + hostgpu.cmake test using spec-compliant mock vulkaninfo JSON
    set(vk_proj ${OUT}/vk_proj)
    file(MAKE_DIRECTORY ${vk_proj})
    file(WRITE ${vk_proj}/CMakeLists.txt "cmake_minimum_required(VERSION 3.28)
project(vk_multigpu NONE)
set(PROJECT_SOURCE_DIR \"\${XSPE_SRC}\")
set(XSPE_PREFIX kit)
set(XSPE_ENABLE_TESTING OFF)
include(\"\${XSPE_SRC}/cmake/vklimits.cmake\")
include(\"\${XSPE_SRC}/cmake/hostgpu.cmake\")
message(STATUS \"VK_OUT IS=\${XSPE_VK_LIMITS_IS} CACHE_ICD=\${XSPE_VK_ICD} CACHE_GPU=\${XSPE_VK_GPU} PROBE_ICD=\${XSPE_VK_PROBE_ICD} PROBE_GPU=\${XSPE_VK_PROBE_GPU} DEV=\${XSPE_VK_DEVICE_NAME} COST=\${XSPE_HOST_COST_GPU}\")
")
    set(vi_full ${OUT}/vulkaninfo_full)
    set(j_igpu ${OUT}/igpu.json)
    set(j_dgpu ${OUT}/dgpu.json)
    file(STRINGS ${SRC}/src/isa/vk/gen/limits.lisp bit_lines REGEX "^\\(defvkbits ")
    foreach(bl IN LISTS bit_lines)
        if(bl MATCHES "^\\(defvkbits \"([^\"]+)\" (.*)\\)$")
            set(btype "${CMAKE_MATCH_1}")
            set(brest "${CMAKE_MATCH_2}")
            string(REGEX MATCHALL "\\(\"([^\"]+)\" ([0-9]+)\\)" bpairs "${brest}")
            set(blist_${btype})
            foreach(bp IN LISTS bpairs)
                if(bp MATCHES "^\\(\"([^\"]+)\" ([0-9]+)\\)$")
                    list(APPEND blist_${btype} "${CMAKE_MATCH_2}|${CMAKE_MATCH_1}")
                endif()
            endforeach()
        endif()
    endforeach()
    file(STRINGS ${SRC}/src/isa/vk/gen/limits.lisp lim_lines REGEX "^\\(defvk(limit|feature) ")
    set(prop_structs)
    set(feat_structs)
    foreach(ll IN LISTS lim_lines)
        if(ll MATCHES "^\\(defvklimit ([^ ]+) (:[a-z]+) \"([^\"]+)\" \"([^\"]+)\" \"([^\"]+)\" ([0-9]+) \\((.*)\\)\\)$")
            set(l_kind "${CMAKE_MATCH_2}")
            set(l_st "${CMAKE_MATCH_3}")
            set(l_mem "${CMAKE_MATCH_4}")
            set(l_type "${CMAKE_MATCH_5}")
            set(l_reqs "${CMAKE_MATCH_7}")
            string(REGEX MATCHALL "\"([0-9]+\\.[0-9]+)\" (\\([^)]*\\)|[^ ]+)" pairs "${l_reqs}")
            set(val "")
            foreach(pr IN LISTS pairs)
                if(pr MATCHES "^\"([0-9]+\\.[0-9]+)\" (.*)$")
                    if(NOT CMAKE_MATCH_1 VERSION_GREATER "1.3")
                        set(val "${CMAKE_MATCH_2}")
                    endif()
                endif()
            endforeach()
            if(NOT val STREQUAL "")
                if(l_kind STREQUAL ":subset")
                    string(REPLACE "Flags" "FlagBits" btype "${l_type}")
                    set(bnames)
                    foreach(bp IN LISTS blist_${btype})
                        string(REPLACE "|" ";" p "${bp}")
                        list(GET p 0 bval)
                        list(GET p 1 bname)
                        math(EXPR hit "${val} & ${bval}")
                        if(NOT hit EQUAL 0)
                            list(APPEND bnames "\"${bname}\"")
                        endif()
                    endforeach()
                    list(JOIN bnames ", " arr)
                    set(jval "[${arr}]")
                elseif(val MATCHES "^\\((.*)\\)$")
                    string(REGEX REPLACE "[ ]+" ", " arr "${CMAKE_MATCH_1}")
                    set(jval "[${arr}]")
                elseif(val STREQUAL "t")
                    set(jval "true")
                elseif(val STREQUAL "nil")
                    set(jval "false")
                else()
                    set(jval "${val}")
                endif()
                if(NOT l_st IN_LIST prop_structs)
                    list(APPEND prop_structs "${l_st}")
                    set(pfields_${l_st})
                endif()
                list(APPEND pfields_${l_st} "\"${l_mem}\": ${jval}")
            endif()
        elseif(ll MATCHES "^\\(defvkfeature ([^ ]+) \"([^\"]+)\" \"([^\"]+)\" \\((.*)\\)\\)$")
            set(f_st "${CMAKE_MATCH_2}")
            set(f_mem "${CMAKE_MATCH_3}")
            set(f_reqs "${CMAKE_MATCH_4}")
            string(REGEX MATCHALL "\"([0-9]+\\.[0-9]+)\" t" pairs "${f_reqs}")
            set(req_on OFF)
            foreach(pr IN LISTS pairs)
                if(pr MATCHES "^\"([0-9]+\\.[0-9]+)\"")
                    if(NOT CMAKE_MATCH_1 VERSION_GREATER "1.3")
                        set(req_on ON)
                    endif()
                endif()
            endforeach()
            if(req_on)
                if(NOT f_st IN_LIST feat_structs)
                    list(APPEND feat_structs "${f_st}")
                    set(ffields_${f_st})
                endif()
                list(APPEND ffields_${f_st} "\"${f_mem}\": true")
            endif()
        endif()
    endforeach()
    set(extra_props "")
    set(limits_json "")
    foreach(st IN LISTS prop_structs)
        list(JOIN pfields_${st} ", " body)
        if(st STREQUAL "VkPhysicalDeviceLimits")
            set(limits_json "${body}")
        else()
            string(APPEND extra_props ",\n        \"${st}\": { ${body} }")
        endif()
    endforeach()
    set(feat_blocks)
    foreach(st IN LISTS feat_structs)
        list(JOIN ffields_${st} ", " body)
        list(APPEND feat_blocks "\"${st}\": { ${body} }")
    endforeach()
    list(JOIN feat_blocks ",\n        " feats_json)
    foreach(spec_pair "j_igpu|32902|16024|Intel(R) UHD Graphics 630 (CFL GT2)|DRIVER_ID_INTEL_OPEN_SOURCE_MESA"
                      "j_dgpu|4098|29663|AMD Radeon RX 6700 XT (RADV NAVI22)|DRIVER_ID_MESA_RADV")
        string(REPLACE "|" ";" sp "${spec_pair}")
        list(GET sp 0 jvar)
        list(GET sp 1 vid)
        list(GET sp 2 did)
        list(GET sp 3 dname)
        list(GET sp 4 drvid)
        file(WRITE ${${jvar}} "{
  \"profiles\": {
    \"VP_mock\": { \"label\": \"${dname}\" }
  },
  \"capabilities\": {
    \"device\": {
      \"properties\": {
        \"VkPhysicalDeviceProperties\": {
          \"apiVersion\": 4206882,
          \"driverVersion\": 1,
          \"vendorID\": ${vid},
          \"deviceID\": ${did},
          \"deviceName\": \"${dname}\",
          \"limits\": { ${limits_json} }
        },
        \"VkPhysicalDeviceDriverProperties\": {
          \"driverID\": \"${drvid}\",
          \"driverName\": \"Mesa\",
          \"driverInfo\": \"Mesa 26.2.0\"
        }${extra_props}
      },
      \"features\": {
        ${feats_json}
      },
      \"extensions\": {},
      \"formats\": {}
    }
  }
}
")
    endforeach()
    file(WRITE ${vi_full} "#!/bin/sh
if [ \"\$1\" = \"--summary\" ]; then
    exec ${vi3} --summary
fi
out='vulkaninfo.json'
for a in \"\$@\"; do
    case \"\$a\" in
    --output=*) out=\"\${a#--output=}\" ;;
    esac
done
src=''
case \"\$VK_DRIVER_FILES\" in
${icd_igpu}) src='${j_igpu}' ;;
${icd_dgpu}) src='${j_dgpu}' ;;
*)
    for a in \"\$@\"; do
        case \"\$a\" in
        --json=0) src='${j_igpu}' ;;
        --json=1) src='${j_dgpu}' ;;
        esac
    done ;;
esac
[ -n \"\$src\" ] || exit 1
cp \"\$src\" \"\$out\"
")
    file(CHMOD ${vi_full} PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE)

    # 5a. Multi-GPU (2 hardware GPUs + llvmpipe): auto selects dGPU (GPU 1 -> dgpu_icd GPU 0) and leaves XSPE_VK_ICD unpinned!
    set(ENV{VK_DRIVER_FILES} "${OUT}/icd3")
    set(b_multi ${OUT}/b_vk_multi)
    execute_process(COMMAND ${CMAKE_COMMAND} -S ${vk_proj} -B ${b_multi}
        -DXSPE_SRC=${SRC} -DXSPE_VULKANINFO=${vi_full}
        OUTPUT_VARIABLE ov1 ERROR_VARIABLE ev1 RESULT_VARIABLE rcv1)
    if(NOT rcv1 EQUAL 0)
        string(APPEND failed "\n  vk_multi configure failed (${rcv1}): ${ov1}${ev1}")
    endif()
    if(NOT ov1 MATCHES "VK_OUT IS=device CACHE_ICD= CACHE_GPU=auto PROBE_ICD=${icd_dgpu} PROBE_GPU=0 DEV=AMD Radeon RX 6700 XT .RADV NAVI22. COST=navi22")
        string(APPEND failed "\n  vk_multi wrong pick/unpin: ${ov1}${ev1}")
    endif()
    file(READ ${b_multi}/gen/vkgpu.h h_multi)
    if(NOT h_multi MATCHES "#define CTIL_VK_GPU_VENDOR 0x1002u" OR NOT h_multi MATCHES "#define CTIL_VK_GPU_DEVICE 0x73dfu")
        string(APPEND failed "\n  vk_multi vkgpu.h wrong:\n${h_multi}")
    endif()

    # 5b. Explicit -DXSPE_VK_GPU=0 on 2-hardware-GPU host: respects index 0 (iGPU) and keeps XSPE_VK_ICD unpinned
    set(b_exp0 ${OUT}/b_vk_exp0)
    execute_process(COMMAND ${CMAKE_COMMAND} -S ${vk_proj} -B ${b_exp0}
        -DXSPE_SRC=${SRC} -DXSPE_VULKANINFO=${vi_full} -DXSPE_VK_GPU=0
        OUTPUT_VARIABLE ov2 ERROR_VARIABLE ev2 RESULT_VARIABLE rcv2)
    if(NOT rcv2 EQUAL 0)
        string(APPEND failed "\n  vk_exp0 configure failed (${rcv2}): ${ov2}${ev2}")
    endif()
    if(NOT ov2 MATCHES "VK_OUT IS=device CACHE_ICD= CACHE_GPU=0 PROBE_ICD=${icd_igpu} PROBE_GPU=0 DEV=Intel.R. UHD Graphics 630 .CFL GT2. COST=generic")
        string(APPEND failed "\n  vk_exp0 wrong pick/unpin: ${ov2}${ev2}")
    endif()

    # 5c. Single hardware GPU + llvmpipe (hw_count = 1): still pins XSPE_VK_ICD to the 1 hardware GPU's manifest
    file(MAKE_DIRECTORY ${OUT}/icd1)
    set(icd1_igpu ${OUT}/icd1/01_intel_icd.json)
    set(icd1_lvp  ${OUT}/icd1/02_lvp_icd.json)
    file(WRITE ${icd1_igpu} "{}\n")
    file(WRITE ${icd1_lvp}  "{}\n")
    set(vi_1hw ${OUT}/vulkaninfo_1hw)
    file(WRITE ${vi_1hw} "#!/bin/sh
if [ \"\$1\" = \"--summary\" ]; then
    echo 'Devices:'
    echo '========'
    case \"\$VK_DRIVER_FILES\" in
    ''|*:*|${OUT}/icd1)
        cat <<EOT
GPU0:
\tapiVersion         = 1.3.290
\tvendorID           = 0x10005
\tdeviceID           = 0x0000
\tdeviceType         = PHYSICAL_DEVICE_TYPE_CPU
\tdeviceName         = llvmpipe
\tdriverID           = DRIVER_ID_MESA_LLVMPIPE
\tdeviceUUID         = 6d657361-3236-2e32-2e32-000000000000
GPU1:
\tapiVersion         = 1.3.290
\tvendorID           = 0x8086
\tdeviceID           = 0x3e98
\tdeviceType         = PHYSICAL_DEVICE_TYPE_INTEGRATED_GPU
\tdeviceName         = Intel(R) UHD Graphics 630 (CFL GT2)
\tdriverID           = DRIVER_ID_INTEL_OPEN_SOURCE_MESA
\tdeviceUUID         = 8680983e-0200-0000-0002-000000000000
EOT
        ;;
    ${icd1_igpu})
        cat <<EOT
GPU0:
\tapiVersion         = 1.3.290
\tvendorID           = 0x8086
\tdeviceID           = 0x3e98
\tdeviceType         = PHYSICAL_DEVICE_TYPE_INTEGRATED_GPU
\tdeviceName         = Intel(R) UHD Graphics 630 (CFL GT2)
\tdriverID           = DRIVER_ID_INTEL_OPEN_SOURCE_MESA
\tdeviceUUID         = 8680983e-0200-0000-0002-000000000000
EOT
        ;;
    *) exit 1 ;;
    esac
    exit 0
fi
out='vulkaninfo.json'
for a in \"\$@\"; do
    case \"\$a\" in
    --output=*) out=\"\${a#--output=}\" ;;
    esac
done
cp '${j_igpu}' \"\$out\"
")
    file(CHMOD ${vi_1hw} PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE)
    set(ENV{VK_DRIVER_FILES} "${OUT}/icd1")
    set(b_1hw ${OUT}/b_vk_1hw)
    execute_process(COMMAND ${CMAKE_COMMAND} -S ${vk_proj} -B ${b_1hw}
        -DXSPE_SRC=${SRC} -DXSPE_VULKANINFO=${vi_1hw}
        OUTPUT_VARIABLE ov3 ERROR_VARIABLE ev3 RESULT_VARIABLE rcv3)
    if(NOT rcv3 EQUAL 0)
        string(APPEND failed "\n  vk_1hw configure failed (${rcv3}): ${ov3}${ev3}")
    endif()
    if(NOT ov3 MATCHES "VK_OUT IS=device CACHE_ICD=${icd1_igpu} CACHE_GPU=0 PROBE_ICD=${icd1_igpu} PROBE_GPU=0 DEV=Intel.R. UHD Graphics 630 .CFL GT2.")
        string(APPEND failed "\n  vk_1hw single-hw pinning failed: ${ov3}${ev3}")
    endif()
    unset(ENV{VK_DRIVER_FILES})
endif()

if(failed)
    message(FATAL_ERROR "multigpu_discovery:${failed}")
endif()
message(STATUS "cmake_multigpu_discovery: all cases passed")
