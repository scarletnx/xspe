# SPDX-License-Identifier: GPL-3.0-or-later
if(CMAKE_HOST_UNIX)
    # Link the hosted DOS runtime with a small xcc entry point on the build host.
    if(NOT CMAKE_CROSSCOMPILING)
        set(dist_rt ${PROJECT_SOURCE_DIR}/tools/ctil/resolute)
        add_executable(dist_djgpp_dirent ${CMAKE_CURRENT_LIST_DIR}/djgpp_dirent.c ${dist_rt}/dos/djgpp.c)
        target_include_directories(dist_djgpp_dirent PRIVATE ${dist_rt}/common ${dist_rt}/unix)
        target_compile_definitions(dist_djgpp_dirent PRIVATE CTIL_PREFIX=xcc CTIL_ONE_THREAD CTIL_MEM_WINDOW=4096)
        target_link_libraries(dist_djgpp_dirent PRIVATE m)
        set(dist_fixture ${CMAKE_CURRENT_BINARY_DIR}/djgpp-dirent)
        file(MAKE_DIRECTORY "${dist_fixture}/sdk/include")
        file(WRITE "${dist_fixture}/sdk/version" "1")
        add_test(NAME dist_djgpp_dirent COMMAND dist_djgpp_dirent WORKING_DIRECTORY "${dist_fixture}")
    endif()

    # The spin pauses, assembled for dist.sh's oldest ARM (armel): a Clang can, whatever this host is.
    if(CMAKE_C_COMPILER_ID MATCHES "Clang")
        add_test(NAME dist_armel_pause COMMAND ${CMAKE_C_COMPILER} --target=armv5te-linux-gnueabi -ffreestanding
            -I${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
            -c ${CMAKE_CURRENT_LIST_DIR}/armpause.c -o ${CMAKE_CURRENT_BINARY_DIR}/armpause.o)
    else()
        message(STATUS "dist_armel_pause is not run: it needs a Clang, not ${CMAKE_C_COMPILER_ID}")
    endif()

    set(dist_sdk_test ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/win_sdk.py)
    add_test(NAME dist_win_sdk COMMAND ${dist_sdk_test})
    # Exercise the unpacked dist.sh pin when available. Never fetch a toolchain for this test.
    if(TARGET xcc AND NOT CMAKE_CROSSCOMPILING)
        set(dist_cache "${CPM_SOURCE_CACHE}")
        if(NOT dist_cache)
            set(dist_cache "${PROJECT_SOURCE_DIR}/.cache/cpm")
        endif()
        file(READ "${PROJECT_SOURCE_DIR}/cpmfile.json" dist_pins)
        string(JSON dist_version GET "${dist_pins}" llvm-mingw version)
        string(JSON dist_url GET "${dist_pins}" llvm-mingw url)
        get_filename_component(dist_archive "${dist_url}" NAME)
        string(REGEX REPLACE "[.]tar[.]xz$" "" dist_dir "${dist_archive}")
        set(dist_pin "${dist_cache}/llvmmingw/llvm-mingw-${dist_version}/${dist_dir}")
        if(IS_DIRECTORY "${dist_pin}")
            add_test(NAME dist_win_sdk_pin COMMAND ${dist_sdk_test} "${dist_pin}" $<TARGET_FILE:xcc>)
            set_tests_properties(dist_win_sdk_pin PROPERTIES LABELS "build:xcc")
        endif()
    endif()
endif()
