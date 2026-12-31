# SPDX-License-Identifier: GPL-3.0-or-later
# The abstract window state (src/lib/window.lisp, tools/ctil/resolute/window; docs/window.md).
set(window_t ${CMAKE_CURRENT_LIST_DIR})
set(window_rt ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/window)
# its transitions: one script evaluated on the reference bodies and lowered onto window.c's none back end, one golden
xspe_eval_test(window_state ${XSPE_CORE} ${XSPE_LIB} ${window_t}/state.lisp ${window_t}/run.lisp)
xspe_lower_test(window_state ${XSPE_CORE} ${XSPE_LIB} ${window_t}/state.lisp)
# mode-following window sizing (enlarge small modes in aspect, preserve user drag on same shape, respect overrides)
xspe_eval_test(window_mode ${XSPE_CORE} ${XSPE_LIB} ${window_t}/winmode.lisp ${window_t}/run.lisp)
xspe_lower_test(window_mode ${XSPE_CORE} ${XSPE_LIB} ${window_t}/winmode.lisp)
# maximised and tiled windows: preserve compositor size, ignore fit wants, restore mode-following cleanly
xspe_eval_test(window_max ${XSPE_CORE} ${XSPE_LIB} ${window_t}/winmax.lisp ${window_t}/run.lisp)
xspe_lower_test(window_max ${XSPE_CORE} ${XSPE_LIB} ${window_t}/winmax.lisp)
# The Cocoa ABI without a display. On macOS also compile and link the AppKit implementation.
if(CMAKE_C_COMPILER_ID MATCHES "Clang" AND NOT CMAKE_CROSSCOMPILING AND UNIX)
    add_executable(window_cocoa ${window_t}/cocoa.c ${window_rt}/window.c)
    target_include_directories(window_cocoa PRIVATE ${window_rt} ${window_rt}/../common)
    target_compile_definitions(window_cocoa PRIVATE CTIL_WINDOW_COCOA CTIL_WIN_N=2 CTIL_WINDOW_NO_VULKAN)
    target_compile_options(window_cocoa PRIVATE -Wall -Wextra -Werror)
    if(CMAKE_SYSTEM_NAME STREQUAL "Darwin")
        include(${PROJECT_SOURCE_DIR}/cmake/window.cmake)
        xspe_window_cocoa(window_cocoa ${window_rt})
    endif()
    add_test(NAME window_cocoa COMMAND window_cocoa)
endif()
# the picture in its aspect (winfit.h) and work-area outer-size fit/placement arithmetic (window.h), on the host
add_executable(window_winfit ${window_t}/winfit.c)
target_include_directories(window_winfit PRIVATE ${window_rt} ${window_rt}/../common)
add_test(NAME window_winfit COMMAND window_winfit)
if(UNIX)
    # X11 XI 2.2 multi-touch, no-double-input, and quick-tap latch (hidxraw.c / hidx11.c / touchslots.h)
    add_executable(window_touch_x11 ${window_t}/touch_x11.c ${window_rt}/window.c ${window_rt}/../hid/hidxraw.c)
    target_include_directories(window_touch_x11 PRIVATE ${window_rt} ${window_rt}/../hid ${window_rt}/../common)
    target_compile_definitions(window_touch_x11 PRIVATE CTIL_PREFIX=t CTIL_WINDOW_HOST="x11_raw" CTIL_WIN_N=1
        CTIL_WINDOW_NO_VULKAN CTIL_XRAW_INPUT CTIL_XRAW_XI2)
    target_compile_options(window_touch_x11 PRIVATE -Wall -Wextra -Werror)
    add_test(NAME window_touch_x11 COMMAND window_touch_x11)
    # Wayland wl_touch multi-touch and quick-tap latch (hidwlraw.c / touchslots.h)
    add_executable(window_touch_wl ${window_t}/touch_wl.c ${window_rt}/window.c ${window_rt}/../hid/hidwlraw.c)
    target_include_directories(window_touch_wl PRIVATE ${window_rt} ${window_rt}/../hid ${window_rt}/../common)
    target_compile_definitions(window_touch_wl PRIVATE CTIL_PREFIX=t CTIL_WINDOW_HOST="wayland_raw" CTIL_WIN_N=1
        CTIL_WINDOW_NO_VULKAN CTIL_WLRAW_INPUT)
    target_compile_options(window_touch_wl PRIVATE -Wall -Wextra -Werror)
    add_test(NAME window_touch_wl COMMAND window_touch_wl)
endif()
# Standalone evdev MT Type-B multi-touch, quick-tap latch, and DRM panel orientation (evdev.c / touchslots.h)
if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
    add_executable(window_touch_evdev ${window_t}/touch_evdev.c ${window_rt}/../unix/evdev.c)
    target_include_directories(window_touch_evdev PRIVATE ${window_rt}/../hid ${window_rt}/../common)
    target_compile_definitions(window_touch_evdev PRIVATE CTIL_PREFIX=t)
    target_compile_options(window_touch_evdev PRIVATE -Wall -Wextra -Werror)
    add_test(NAME window_touch_evdev COMMAND window_touch_evdev)
    # evdev.c as a 32-bit target with a 64-bit time_t reads it (armhf, m68k, ppc: struct input_event has no `time`
    # there). This host's compiler checks it, where it can make such a unit at all.
    set(evdev_time64 -m32 -D_FILE_OFFSET_BITS=64 -D_TIME_BITS=64)
    include(CheckCSourceCompiles)
    include(CMakePushCheckState)
    cmake_push_check_state(RESET)
    set(CMAKE_TRY_COMPILE_TARGET_TYPE STATIC_LIBRARY)
    string(JOIN " " CMAKE_REQUIRED_FLAGS ${evdev_time64})
    check_c_source_compiles("#include <linux/input.h>
#include <time.h>
_Static_assert(sizeof(long) == 4 && sizeof(time_t) == 8, \"\");
int main(void) { return 0; }" XSPE_CC_HAS_32BIT_TIME64)
    cmake_pop_check_state()
    if(XSPE_CC_HAS_32BIT_TIME64)
        add_test(NAME window_evdev_time64 COMMAND ${CMAKE_C_COMPILER} ${evdev_time64} -fsyntax-only -Werror
            -DCTIL_PREFIX=t -I${window_rt}/../hid -I${window_rt}/../common ${window_rt}/../unix/evdev.c)
    else()
        message(STATUS "window_evdev_time64 is not run: ${CMAKE_C_COMPILER} makes no 32-bit unit with a 64-bit time_t")
    endif()
    # the menu's screen as a protocol (menuscr.h): the place of every word, for a menu that is not written in C
    add_executable(window_menuscr_layout ${window_t}/menuscr_layout.c)
    target_include_directories(window_menuscr_layout PRIVATE ${window_rt})
    target_compile_options(window_menuscr_layout PRIVATE -Wall -Wextra -Werror)
    add_test(NAME window_menuscr_layout COMMAND window_menuscr_layout)
    # the menu's screen (winmenu.c, hidmenu.c, menuaud.c; tools/gui/gscreen.c): both sides, the kit's in a child, no window
    add_executable(window_menuscr ${window_t}/menuscr.c ${window_rt}/window.c ${window_rt}/winmenu.c
        ${window_rt}/../hid/hidmenu.c ${window_rt}/../unix/menuaud.c ${PROJECT_SOURCE_DIR}/tools/gui/gscreen.c
        ${PROJECT_SOURCE_DIR}/tools/gui/proc.c)
    target_include_directories(window_menuscr PRIVATE ${window_rt} ${window_rt}/../hid ${window_rt}/../common)
    target_compile_definitions(window_menuscr PRIVATE CTIL_PREFIX=t_ CTIL_WINDOW_HOST="menu" CTIL_WIN_N=1
        CTIL_WINDOW_MENU CTIL_WINDOW_NO_VULKAN CTIL_INPUT_MENU CTIL_INPUT_EXTERN CTIL_AUDIO_MENU)
    target_compile_options(window_menuscr PRIVATE -Wall -Wextra -Werror)
    add_test(NAME window_menuscr COMMAND window_menuscr)
    # and both sides as 32-bit programs (android-arm, android-x86), where a card's largest picture finds no room
    cmake_push_check_state(RESET)
    set(CMAKE_TRY_COMPILE_TARGET_TYPE EXECUTABLE) # the check above asked for a library alone
    set(CMAKE_REQUIRED_FLAGS -m32)
    set(CMAKE_REQUIRED_LINK_OPTIONS -m32)
    check_c_source_compiles("#include <stdio.h>
_Static_assert(sizeof(void *) == 4, \"\");
int main(void) { return puts(\"\") < 0; }" XSPE_CC_LINKS_32BIT)
    cmake_pop_check_state()
    if(XSPE_CC_LINKS_32BIT)
        get_target_property(menuscr_files window_menuscr SOURCES)
        add_executable(window_menuscr_32 ${menuscr_files})
        foreach(p INCLUDE_DIRECTORIES COMPILE_DEFINITIONS)
            get_target_property(v window_menuscr ${p})
            set_target_properties(window_menuscr_32 PROPERTIES ${p} "${v}")
        endforeach()
        target_compile_options(window_menuscr_32 PRIVATE -m32 -Wall -Wextra -Werror)
        target_link_options(window_menuscr_32 PRIVATE -m32)
        add_test(NAME window_menuscr_32 COMMAND window_menuscr_32)
    else()
        message(STATUS "window_menuscr_32 is not run: ${CMAKE_C_COMPILER} links no 32-bit program")
    endif()
endif()
# a machine's screens as definitions (cmake/window.cmake) come through the shell as they are (screendefs.cmake)
add_test(NAME window_screen_defs COMMAND ${CMAKE_COMMAND} -DROOT=${PROJECT_SOURCE_DIR} -P ${window_t}/screendefs.cmake)
# a machine of two screens: the layout that fits a display, and the one asked for (--screens; layout.c)
add_executable(window_layout ${window_t}/layout.c ${window_rt}/window.c)
target_include_directories(window_layout PRIVATE ${window_rt} ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common)
target_compile_definitions(window_layout PRIVATE CTIL_PREFIX=t_ CTIL_WINDOW_HOST="none" CTIL_WIN_N=1 CTIL_SCREENS=2
    CTIL_SCREEN_RECTS=0,0,256,192,0,192,256,192)
add_test(NAME window_layout COMMAND window_layout)
# the state between the thread that asks and the one that pumps: a size, a title, a flag, none lost or halved (shared.c)
if(UNIX)
    find_package(Threads REQUIRED)
    add_executable(window_shared ${window_t}/shared.c ${window_rt}/window.c)
    target_include_directories(window_shared PRIVATE ${window_rt} ${window_rt}/../common)
    target_compile_definitions(window_shared PRIVATE CTIL_PREFIX=t_ CTIL_WINDOW_HOST="none" CTIL_WIN_N=1)
    target_compile_options(window_shared PRIVATE -std=gnu11 -O2 -Wall -Wextra -Werror)
    target_link_libraries(window_shared PRIVATE Threads::Threads)
    add_test(NAME window_shared COMMAND window_shared)
    set_tests_properties(window_shared PROPERTIES TIMEOUT 60 PROCESSORS 2)
endif()
# pixels of guest memory in one call (screen/scrguest.h) against a put of each
add_executable(window_scrguest ${window_t}/scrguest.c)
target_include_directories(window_scrguest PRIVATE ${window_rt} ${window_rt}/../screen ${window_rt}/../common)
# (a window's byte order, B G R X; no window is opened)
target_compile_definitions(window_scrguest PRIVATE CTIL_PREFIX=t_ CTIL_SCREENS=2 CTIL_WINDOW_WAYLAND CTIL_WINDOW_NO_VULKAN)
add_test(NAME window_scrguest COMMAND window_scrguest)
# the back ends against real window systems (backend.c): the X11 ones (x11_raw, x11_xcb, x11_xlib) on an Xvfb of
# their own, sdl3 on SDL's offscreen driver; one window, and two as a multiplexing build has them. Vulkan's surface
# on lavapipe only. Each says "skipped" without its window system (no Xvfb, no SDL 3). The X11 ones run with the
# facts asked at run time (the window build model dynamic, as CI builds); window_<host>_probe_* bake them from a
# probe of an Xvfb first (native), and window_x11_raw_probe_mismatch must be refused at connect
set(window_backends)
foreach(h x11_raw x11_raw_iouring x11_xcb x11_xlib)
    if(XSPE_HOST_AVAIL_XSPE_WINDOW_HOST_${h})
        list(APPEND window_backends ${h})
    endif()
endforeach()
if(XSPE_HOST_AVAIL_XSPE_WINDOW_HOST_sdl3)
    list(APPEND window_backends sdl3)
endif()
get_filename_component(window_sdllib "${XSPE_SDL3_LIBRARY}" DIRECTORY)
foreach(host ${window_backends})
    foreach(n 1 2)
        add_test(NAME window_${host}_${n}
            COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -DHOST=${host} -DN=${n} -DVKINC=${XSPE_VULKAN_INCLUDE}
                -DVKLIB=${XSPE_VULKAN_LIB} -DLVP=${XSPE_LVP_ICD} -DSDLINC=${XSPE_SDL3_INCLUDE} -DSDLLIB=${window_sdllib}
                -P ${window_t}/backend.cmake)
        set_tests_properties(window_${host}_${n} PROPERTIES SKIP_REGULAR_EXPRESSION "skipped" RUN_SERIAL TRUE)
    endforeach()
endforeach()
foreach(host ${window_backends})
    if(host MATCHES "^x11_")
        foreach(p ON MISMATCH)
            if(p STREQUAL "MISMATCH" AND NOT host MATCHES "^x11_raw(_iouring)?$")
                continue()
            endif()
            string(TOLOWER ${p} pl)
            if(p STREQUAL "ON")
                set(pl 1)
            endif()
            add_test(NAME window_${host}_probe_${pl}
                COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -DHOST=${host} -DN=1 -DPROBE=${p}
                    -DVKINC=${XSPE_VULKAN_INCLUDE} -DVKLIB=${XSPE_VULKAN_LIB} -DLVP=${XSPE_LVP_ICD}
                    -P ${window_t}/backend.cmake)
            if(p STREQUAL "ON")
                set_tests_properties(window_${host}_probe_${pl} PROPERTIES SKIP_REGULAR_EXPRESSION "skipped"
                    RUN_SERIAL TRUE)
            else()
                # its back end says "skipped" (no display it will take): refused is the pass, the script checks it
                set_tests_properties(window_${host}_probe_${pl} PROPERTIES RUN_SERIAL TRUE)
            endif()
        endforeach()
    endif()
endforeach()
# wayland_raw against a server of the test's own (wayland.c: a child on a socketpair, never the session's
# compositor), and its opcodes against the protocol's XML files of the system (wlproto.py; skipped without them)
if(XSPE_HOST_AVAIL_XSPE_WINDOW_HOST_wayland_raw)
    add_test(NAME window_wayland_raw
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -P ${window_t}/wayland.cmake)
    # the multiplexer's two windows on the one connection (CTIL_WIN_N 2), dynamic and with single-window baked facts
    add_test(NAME window_wayland_raw_mux
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -DWINS=2 -P ${window_t}/wayland.cmake)
    add_test(NAME window_wayland_raw_mux_baked
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -DWINS=2 -DWAYS=muxbaked -P ${window_t}/wayland.cmake)
    # the ways as a build fixes them (the solver's constants): the floor's, and dma-buf pictures baked; and
    # tools/wlprobe's facts of the test's server; self-hosted wl_seat / wl_keyboard / wl_pointer input; and the
    # compositor's window frame (xdg-decoration)
    foreach(ways floor baked probe seat deco)
        add_test(NAME window_wayland_raw_${ways}
            COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -DWAYS=${ways} -P ${window_t}/wayland.cmake)
    endforeach()
    add_test(NAME window_wayland_raw_mux_deco
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -DWINS=2 -DWAYS=deco -P ${window_t}/wayland.cmake)
    # wayland_raw_iouring: the same wire protocol and ways over Linux io_uring (raw syscalls)
    if(XSPE_HOST_AVAIL_XSPE_WINDOW_HOST_wayland_raw_iouring)
        add_test(NAME window_wayland_raw_iouring
            COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -DHOST=wayland_raw_iouring -P ${window_t}/wayland.cmake)
        add_test(NAME window_wayland_raw_iouring_mux
            COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -DHOST=wayland_raw_iouring -DWINS=2 -P ${window_t}/wayland.cmake)
        foreach(ways floor baked seat deco)
            add_test(NAME window_wayland_raw_iouring_${ways}
                COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -DHOST=wayland_raw_iouring -DWAYS=${ways}
                    -P ${window_t}/wayland.cmake)
        endforeach()
    endif()
    # wayland_raw_iouring refusal under seccomp EPERM (runs on Linux whenever <linux/io_uring.h> is present)
    if(CMAKE_SYSTEM_NAME STREQUAL "Linux" AND xspe_have_uring_hdr)
        add_test(NAME window_wayland_raw_iouring_refuse
            COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -P ${window_t}/wlrawur.cmake)
    endif()
    # wayland_lease: a connector leased from servers of ours (the KMS commits need a real lease: not here), and the
    # toplevel where no lease works: the run's way, a build of the lease, a build of the toplevel
    if(XSPE_HOST_AVAIL_XSPE_WINDOW_HOST_wayland_lease)
        foreach(ways lease leasebaked leasefloor)
            set(name window_wayland_${ways})
            if(ways STREQUAL "lease")
                set(name window_wayland_lease)
            endif()
            add_test(NAME ${name}
                COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -DWAYS=${ways} -P ${window_t}/wayland.cmake)
        endforeach()
    endif()
    # display memory shown in place: a lowered program's display buffers sampled by the window, no copy
    add_test(NAME window_dispmem
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/window_dispmem.rsp -DPREFIX=${XSPE_PREFIX}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window
            "-DINPUT=${XSPE_CORE};${window_t}/dispmem.lisp" -P ${window_t}/dispmem.cmake)
    set_tests_properties(window_dispmem PROPERTIES SKIP_REGULAR_EXPRESSION "skipped \\(")
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_FOUND)
        set(window_wlxml /usr/share/wayland/wayland.xml
            /usr/share/wayland-protocols/stable/xdg-shell/xdg-shell.xml
            /usr/share/wayland-protocols/stable/presentation-time/presentation-time.xml
            /usr/share/wayland-protocols/stable/viewporter/viewporter.xml
            /usr/share/wayland-protocols/stable/linux-dmabuf/linux-dmabuf-v1.xml
            /usr/share/wayland-protocols/staging/tearing-control/tearing-control-v1.xml
            /usr/share/wayland-protocols/staging/fifo/fifo-v1.xml
            /usr/share/wayland-protocols/staging/commit-timing/commit-timing-v1.xml
            /usr/share/wayland-protocols/staging/linux-drm-syncobj/linux-drm-syncobj-v1.xml
            /usr/share/wayland-protocols/staging/drm-lease/drm-lease-v1.xml
            /usr/share/wayland-protocols/staging/cursor-shape/cursor-shape-v1.xml
            /usr/share/wayland-protocols/unstable/xdg-decoration/xdg-decoration-unstable-v1.xml)
        add_test(NAME window_wayland_proto
            COMMAND ${Python3_EXECUTABLE} ${window_t}/wlproto.py ${window_rt}/wlraw.c ${window_wlxml})
        set_tests_properties(window_wayland_proto PROPERTIES SKIP_REGULAR_EXPRESSION "^skipped")
    endif()
endif()
# the X11 input back ends with their window (input.c): XTEST's keys and buttons through the HID state, the focus,
# and the latency from the request to the state; sdl3 on the same Xvfb (SDL's x11 driver) for the comparison
set(window_inputs)
if(XSPE_HOST_AVAIL_XSPE_WINDOW_HOST_x11_raw)
    list(APPEND window_inputs x11_raw:x11_raw x11_raw:x11_raw_xi2 x11_raw:x11_raw_core)
endif()
if(XSPE_HOST_AVAIL_XSPE_WINDOW_HOST_x11_raw_iouring)
    list(APPEND window_inputs x11_raw_iouring:x11_raw x11_raw_iouring:x11_raw_xi2 x11_raw_iouring:x11_raw_core)
endif()
if(XSPE_HOST_AVAIL_XSPE_WINDOW_HOST_x11_xcb AND TARGET PkgConfig::XSPE_PC_XCB_XINPUT)
    list(APPEND window_inputs x11_xcb:x11_xinput x11_xcb:x11_core)
endif()
if(XSPE_HOST_AVAIL_XSPE_WINDOW_HOST_x11_xlib AND TARGET PkgConfig::XSPE_PC_XCB_XINPUT)
    list(APPEND window_inputs x11_xlib:x11_xinput)
endif()
if(XSPE_HOST_AVAIL_XSPE_WINDOW_HOST_sdl3)
    list(APPEND window_inputs sdl3:sdl3)
endif()
foreach(pair ${window_inputs})
    string(REPLACE ":" ";" pair ${pair})
    list(GET pair 0 wh)
    list(GET pair 1 ih)
    add_test(NAME window_hid_${wh}_${ih}
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window_hid -DHOST=${wh} -DINPUT=${ih} -DSDLINC=${XSPE_SDL3_INCLUDE}
            -DSDLLIB=${window_sdllib} -P ${window_t}/input.cmake)
    set_tests_properties(window_hid_${wh}_${ih} PROPERTIES SKIP_REGULAR_EXPRESSION "skipped" RUN_SERIAL TRUE)
    # a machine of two screens, a window each: the pointer in the second (SDL's is its own back end's)
    if(NOT wh STREQUAL "sdl3")
        add_test(NAME window_hid_${wh}_${ih}_two
            COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window_hid -DHOST=${wh} -DINPUT=${ih} -DN=2 -P ${window_t}/input.cmake)
        set_tests_properties(window_hid_${wh}_${ih}_two PROPERTIES SKIP_REGULAR_EXPRESSION "skipped" RUN_SERIAL TRUE)
    endif()
endforeach()
# Vulkan on x11_raw / x11_raw_iouring with no WSI (dmabuf.c): exported images, DRI3, Present; compiled only where
# the device exports no dma-buf (lavapipe) or the server has no DRI3 (Xvfb), which it says
foreach(h x11_raw x11_raw_iouring)
    if(XSPE_HOST_AVAIL_XSPE_WINDOW_HOST_${h} AND XSPE_VULKAN_INCLUDE)
        add_test(NAME window_${h}_dmabuf
            COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -DHOST=${h} -DVKINC=${XSPE_VULKAN_INCLUDE}
                -DVKLIB=${XSPE_VULKAN_LIB} -DLVP=${XSPE_LVP_ICD} -P ${window_t}/dmabuf.cmake)
        set_tests_properties(window_${h}_dmabuf PROPERTIES SKIP_REGULAR_EXPRESSION "skipped" RUN_SERIAL TRUE)
    endif()
endforeach()
# linux_kms (winkms.c + kmsat.c): self-hosted atomic KMS + PRIME dma-buf test without a compositor or real card
if(XSPE_HOST_AVAIL_XSPE_WINDOW_HOST_linux_kms)
    add_test(NAME window_linux_kms
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -DVKINC=${XSPE_VULKAN_INCLUDE} -P ${window_t}/linuxkms.cmake)
endif()
# Vulkan without WSI (present.c + vkdmabuf.c) on wayland_raw, wayland_raw_iouring and linux_kms: zero
# libwayland-client and zero SDL 3 dependencies, self-hosted Wayland socketpair server on lavapipe
foreach(h wayland_raw wayland_raw_iouring linux_kms)
    if(XSPE_HOST_AVAIL_XSPE_WINDOW_HOST_${h} AND XSPE_VULKAN_INCLUDE AND XSPE_VULKAN_LIB)
        add_test(NAME window_${h}_vkdmabuf
            COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute
                -DGEN=${XSPE_GEN_DIR} -DT=${window_t} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -DHOST=${h}
                -DVKINC=${XSPE_VULKAN_INCLUDE} -DVKLIB=${XSPE_VULKAN_LIB} -DLVP=${XSPE_LVP_ICD}
                -P ${window_t}/vkpresent.cmake)
        set_tests_properties(window_${h}_vkdmabuf PROPERTIES SKIP_REGULAR_EXPRESSION "skipped:")
    endif()
    # a compositor that keeps every buffer: said in the log while it is so
    if(h STREQUAL "wayland_raw" AND XSPE_HOST_AVAIL_XSPE_WINDOW_HOST_${h} AND XSPE_VULKAN_INCLUDE AND XSPE_VULKAN_LIB)
        add_test(NAME window_${h}_vkheld
            COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute
                -DGEN=${XSPE_GEN_DIR} -DT=${window_t} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -DHOST=${h}
                -DVKINC=${XSPE_VULKAN_INCLUDE} -DVKLIB=${XSPE_VULKAN_LIB} -DLVP=${XSPE_LVP_ICD} -DHOLD=1600
                -P ${window_t}/vkpresent.cmake)
        set_tests_properties(window_${h}_vkheld PROPERTIES SKIP_REGULAR_EXPRESSION "skipped:")
    endif()
endforeach()
# one connection, two threads: a picture's thread shows, another pumps, and the server answers at once (the raw Wayland
# host shows GPU dma-bufs on Linux alone)
foreach(h x11_raw x11_raw_iouring wayland_raw wayland_raw_iouring)
    if(XSPE_HOST_AVAIL_XSPE_WINDOW_HOST_${h} AND (h MATCHES "^x11" OR CMAKE_SYSTEM_NAME STREQUAL "Linux"))
        add_test(NAME window_${h}_oneconn
            COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -DHOST=${h} -P ${window_t}/oneconn.cmake)
        set_tests_properties(window_${h}_oneconn PROPERTIES SKIP_REGULAR_EXPRESSION "skipped" TIMEOUT 90 PROCESSORS 3)
    endif()
endforeach()
# x11_raw_iouring refusal under seccomp EPERM (runs on Linux whenever <linux/io_uring.h> is present, even when
# kernel.io_uring_disabled is non-zero)
if(CMAKE_SYSTEM_NAME STREQUAL "Linux" AND xspe_have_uring_hdr)
    add_test(NAME window_x11_raw_iouring_refuse
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -P ${window_t}/xrawur.cmake)
endif()
# win_raw (winwin.c), built by winegcc as an x86-64 Windows program (tests/audio's XSPE_WINEGCC); run by wine on an
# Xvfb of its own with XSPE_TEST_WIN_WINEPREFIX (a wine prefix of its own, made by wine at the first run: about
# 600 MB, minutes), else compiled only
find_program(XSPE_WINEGCC winegcc)
find_program(XSPE_WINE wine)
set(XSPE_TEST_WIN_WINEPREFIX "" CACHE PATH "a wine prefix of its own that the win_raw window tests run in (e.g. ~/.cache/xspe-wine/prefix); empty: they are compiled only")
if(XSPE_WINEGCC AND NOT WIN32)
    foreach(n 1 2)
        add_test(NAME window_win_raw_${n}
            COMMAND ${CMAKE_COMMAND} -DCC=${XSPE_WINEGCC} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -DHOST=win_raw -DN=${n} -DWINE=${XSPE_WINE}
                -DWINEPREFIX=${XSPE_TEST_WIN_WINEPREFIX} -P ${window_t}/backend.cmake)
        set_tests_properties(window_win_raw_${n} PROPERTIES SKIP_REGULAR_EXPRESSION "skipped" RUN_SERIAL TRUE
            TIMEOUT 900)
    endforeach()
endif()
# win_gdi (winwin.c with CTIL_WINDOW_GDI), built by mingw-w64's gcc as a Windows 98 program (tests/win32's
# XSPE_TEST_WIN32_CC); run by wine as win_raw is, else compiled only
find_program(XSPE_TEST_WIN32_CC i686-w64-mingw32-gcc)
if(XSPE_TEST_WIN32_CC AND NOT WIN32)
    foreach(n 1 2)
        add_test(NAME window_win_gdi_${n}
            COMMAND ${CMAKE_COMMAND} -DCC=${XSPE_TEST_WIN32_CC} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute
                -DT=${window_t} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/window -DHOST=win_gdi -DN=${n} -DWINE=${XSPE_WINE}
                -DWINEPREFIX=${XSPE_TEST_WIN_WINEPREFIX} -P ${window_t}/backend.cmake)
        set_tests_properties(window_win_gdi_${n} PROPERTIES SKIP_REGULAR_EXPRESSION "skipped" RUN_SERIAL TRUE
            TIMEOUT 300)
    endforeach()
endif()
if(WIN32)
    add_test(NAME window_win_frame
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/winframe -DHOST=win_raw -P ${window_t}/winframe.cmake)
    set_tests_properties(window_win_frame PROPERTIES RUN_SERIAL TRUE TIMEOUT 120)
    add_test(NAME window_win_frame_refuse
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${window_t}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/winframe -DHOST=win_gdi -P ${window_t}/winframe.cmake)
    set_tests_properties(window_win_frame_refuse PROPERTIES RUN_SERIAL TRUE TIMEOUT 120)
endif()
