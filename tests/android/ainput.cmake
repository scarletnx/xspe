# SPDX-License-Identifier: GPL-3.0-or-later
# ainput.cmake: the ainput back end built for the building system, twice: as a program with menus of its own has it, and as
# a kit has it (CTIL_AINPUT_BACK_LEAVES, cmake/kit.cmake). The names of the NDK's key codes are read from the back end.
# cmake -DCC=... -DRT=<resolute dir> -DT=<tests/android> -DOUT=<scratch> -P ainput.cmake
cmake_minimum_required(VERSION 3.28)
foreach(h configuration log looper native_activity native_window)
    file(WRITE ${OUT}/ndk/android/${h}.h "")
endforeach()
file(WRITE ${OUT}/ndk/jni.h "")
file(COPY_FILE ${T}/inputfake.h ${OUT}/ndk/android/input.h)
file(READ ${RT}/android/ainput.c back_end)
string(REGEX MATCHALL "AKEYCODE_[A-Z0-9_]+" keys "${back_end}")
list(REMOVE_DUPLICATES keys)
list(JOIN keys ", " keys)
file(WRITE ${OUT}/ndk/android/keycodes.h "enum { AKEYCODE_UNKNOWN, ${keys} };\n")
set(flags -std=gnu11 -O1 -Wall -Wextra -Werror -D__ANDROID_API__=21 -DCTIL_PREFIX=t -DCTIL_INPUT_EXTERN
    -I${OUT}/ndk -I${RT}/common -I${RT}/hid -I${RT}/android -include ${T}/ndkfake.h)
foreach(kit "" -DCTIL_AINPUT_BACK_LEAVES)
    execute_process(COMMAND ${CC} ${flags} ${kit} ${RT}/android/ainput.c ${T}/ainput.c -o ${OUT}/ainput${kit}
        COMMAND_ERROR_IS_FATAL ANY)
    execute_process(COMMAND ${OUT}/ainput${kit} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
    message("ainput${kit}: ${rc}\n${out}${err}")
    if(NOT rc STREQUAL 0)
        message(SEND_ERROR "android_ainput${kit}: it ended with ${rc}")
    endif()
endforeach()
