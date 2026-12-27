# SPDX-License-Identifier: GPL-3.0-or-later
# Apple Metal IR (AIR 2.9): semantics, cost models, binary emitter, and GPU hardware checks.
set(air_dir ${CMAKE_CURRENT_LIST_DIR})

# Behavioral semantics against src/core/float.lisp and shade.lisp
xspe_eval_test(air_sem ${XSPE_CORE} ${XSPE_AIR} ${air_dir}/sem.lisp)

# Generic and Apple M5 cost models
xspe_eval_test(air_cost ${XSPE_CORE} ${XSPE_AIR}
    ${PROJECT_SOURCE_DIR}/src/isa/air/cost/apple-m5.lisp
    ${air_dir}/cost.lisp)

# Binary AIR 2.9 + MTLB emitter for vertex (invariant pos), fragment ([[color(0)]]), and compute
xspe_eval_test(air_emit ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/isel/package.lisp
    ${PROJECT_SOURCE_DIR}/tests/isel/fileout.lisp ${XSPE_AIR} ${air_dir}/emit.lisp)

xspe_eval_test(air_private ${XSPE_CORE} ${XSPE_AIR} ${air_dir}/private.lisp)

xspe_eval_test(air_sample ${XSPE_CORE} ${XSPE_AIR} ${air_dir}/sample.lisp)

# Bidirectional generic matching (SPIR-V -> AIR and AIR -> SPIR-V) via src/isel
xspe_eval_test(air_bidir ${XSPE_CORE} ${XSPE_SPIRV} ${XSPE_AIR} ${XSPE_ISEL_CORE} ${XSPE_ISEL_SPV} ${air_dir}/bidir.lisp)

set(air_val_live OFF)
if(APPLE)
    if(XSPE_WITH_METAL)
        set(air_val_live ON)
    endif()
endif()
# air_val_test(<name> GEN <file> SRC <runner> MODULES <name>=<function>=<type>... OK <text> [SPECS]
#   [EXPECT <name>=<regex>,...] [REJECT <name>=<regex>...]): val.cmake on the modules of GEN, checked offline
#   everywhere and on the Metal device where the build has one
function(air_val_test name)
    cmake_parse_arguments(PARSE_ARGV 1 t "SPECS" "GEN;SRC;OK;EXPECT" "MODULES;REJECT")
    if(t_SPECS)
        set(specs ON)
    else()
        set(specs OFF)
    endif()
    xspe_validation_test(NAME ${name} TOOLS READOBJ LLVMDIS AIRVAL_PYTHON
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/${name}.rsp ${XSPE_CC_ARG}
            "-DLISP=${XSPE_CORE};${PROJECT_SOURCE_DIR}/src/isel/package.lisp;${XSPE_AIR}" -DGEN=${air_dir}/${t_GEN}
            "-DMODULES=${t_MODULES}" -DTESTSRC=${air_dir}/${t_SRC} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/${name}
            -DLIVE=${air_val_live} -DRUN_SPECS=${specs} "-DRUN_OK=${t_OK}" "-DEXPECT=${t_EXPECT}" "-DREJECT=${t_REJECT}"
            -P ${air_dir}/val.cmake)
    set_property(TEST ${name} APPEND PROPERTY SKIP_REGULAR_EXPRESSION "SKIP: no Metal device")
    if(air_val_live)
        set_tests_properties(${name} PROPERTIES RUN_SERIAL TRUE)
    endif()
endfunction()

air_val_test(air_val GEN emit.lisp SRC val_test.m OK "air_val ok"
    MODULES vs=vs_main=vertex fs=fs_main=fragment cs=cs_main=kernel tw=cs_main=kernel pv=cs_main=kernel
    EXPECT "vs=air\\.invariant,fs=air\\.compile\\.framebuffer_fetch_enable,pv=alloca i32")

# strict IEEE f32 and f16: NaNs, infinities, signed zeros, a*b+c not contracted, denormals, on the device
air_val_test(air_math_strict GEN math_strict.lisp SRC math_strict.m OK "air_math_strict ok"
    MODULES strict_f32=k_f32=kernel strict_f16=k_f16=kernel)

# each part of the interface shade.lisp writes makes a pipeline, and a module has nothing of the one before
air_val_test(air_abi GEN abi.lisp SRC airval.m OK "air val ok" SPECS
    MODULES blocks=cs_main=kernel vertex=vs_main=vertex tex2d=fs_main=fragment shadow2d=fs_main=fragment tex3d=fs_main=fragment
        cube=fs_main=fragment shadowcube=fs_main=fragment point=fs_main=fragment atomic=cs_main=kernel after=cs_main=kernel
    EXPECT "blocks=alloca i32,vertex=air\\.point_size,vertex=air\\.clip_distance,tex2d=air\\.sample_texture_2d_grad,tex2d=air\\.gather_texture_2d,tex2d=air\\.get_width_texture_2d,tex2d=air\\.dfdy\\.f32,shadow2d=air\\.get_height_depth_2d,tex3d=air\\.sample_texture_3d_grad,tex3d=air\\.get_depth_texture_3d,point=air\\.front_facing,point=air\\.point_coord,atomic=air\\.atomic\\.global\\.add,atomic=air\\.atomic\\.global\\.and,atomic=air\\.atomic\\.global\\.or"
    REJECT "after=air\\.atomic")

# air.fmin and air.fmax on the device against departures.lisp, bit for bit
add_test(NAME air_minmax
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/air_minmax.rsp ${XSPE_CC_ARG}
        "-DINPUT=${XSPE_CORE};${PROJECT_SOURCE_DIR}/src/isel/package.lisp;${XSPE_AIR};${PROJECT_SOURCE_DIR}/tests/isel/airgpu_util.lisp;${air_dir}/minmax.lisp"
        -DTESTSRC=${PROJECT_SOURCE_DIR}/tests/isel/airgpurun.m -DLIVE=${air_val_live}
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/air_minmax -P ${PROJECT_SOURCE_DIR}/tests/isel/airgpu.cmake)
set_tests_properties(air_minmax PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: ")
if(air_val_live)
    set_tests_properties(air_minmax PROPERTIES RUN_SERIAL TRUE)
endif()
