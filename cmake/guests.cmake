# SPDX-License-Identifier: GPL-3.0-or-later
# Guest ISA expansions (DXIL before DX12, unified multi-mode ISAs) and the declarative table of per-guest
# generated tables and stand-in fonts (replacing the eight per-guest cmake/<guest>.cmake files).

# A guest whose programs are in another guest ISA: XSPE_GUEST_PROGRAMS_<isa> in its src/isa/<isa>/files.cmake
# (Direct3D 12's are DXIL). xspe_guests_expand puts each such ISA in the guests, before the guest that names
# it, once: the pairs load in the guests' order (src/isel/files.cmake), and a command pair reads its program
# command-stream replay goes through src/isa/dx12/stream.lisp + the host presenter (vkgfx / amframe). A machine names only the API (src/sys/xsx: dx12).
# xspe_guests_expand(OUT guest ...)
function(xspe_guests_expand out)
    set(all)
    foreach(g ${ARGN})
        foreach(p ${XSPE_GUEST_PROGRAMS_${g}})
            if(NOT p IN_LIST all)
                list(APPEND all ${p})
            endif()
        endforeach()
        if(NOT g IN_LIST all)
            list(APPEND all ${g})
        endif()
    endforeach()
    set(${out} ${all} PARENT_SCOPE)
endfunction()

# xspe_guests_sub_isas(OUT guest ...): expand unified multi-mode ISAs (e.g. arm -> a32 / a64) into their active sub-ISAs
function(xspe_guests_sub_isas out)
    set(all)
    foreach(g ${ARGN})
        if(DEFINED XSPE_GUEST_SUB_ISAS_${g})
            list(APPEND all ${XSPE_GUEST_SUB_ISAS_${g}})
        else()
            list(APPEND all ${g})
        endif()
    endforeach()
    set(${out} ${all} PARENT_SCOPE)
endfunction()

function(_xspe_guest_embed_u32 path out_bytes out_count out_words)
    if(path AND EXISTS "${path}")
        file(READ "${path}" hex HEX)
        string(LENGTH "${hex}" hlen)
        math(EXPR nbytes "${hlen} / 2")
        math(EXPR rem "${nbytes} % 4")
        if(rem EQUAL 1)
            string(APPEND hex "000000")
        elseif(rem EQUAL 2)
            string(APPEND hex "0000")
        elseif(rem EQUAL 3)
            string(APPEND hex "00")
        endif()
        math(EXPR nwords "(${nbytes} + 3) / 4")
        if(nwords EQUAL 0)
            set(nwords 1)
            set(words "0")
        else()
            string(REGEX REPLACE
                "([0-9a-f][0-9a-f])([0-9a-f][0-9a-f])([0-9a-f][0-9a-f])([0-9a-f][0-9a-f])"
                "#x\\4\\3\\2\\1 " words "${hex}")
            string(REGEX REPLACE
                "(#x[0-9a-f]+ #x[0-9a-f]+ #x[0-9a-f]+ #x[0-9a-f]+ #x[0-9a-f]+ #x[0-9a-f]+ #x[0-9a-f]+ #x[0-9a-f]+ )"
                "\\1\n    " words "${words}")
        endif()
        set(${out_bytes} "${nbytes}" PARENT_SCOPE)
        set(${out_count} "${nwords}" PARENT_SCOPE)
        set(${out_words} "${words}" PARENT_SCOPE)
    else()
        set(${out_bytes} "0" PARENT_SCOPE)
        set(${out_count} "1" PARENT_SCOPE)
        set(${out_words} "0" PARENT_SCOPE)
    endif()
endfunction()

# xspe_guest(<name>
#   [TABLE <var> <relpath>]
#   [FROM <cache_var> [<desc>]]...
#   [CHECK <relpath>]
#   [PATCH <target> <script>]
#   [EMBED <cpm_key>...]
#   [FONTS <cpm_key>...]
#   [ROMFS <relpath>]
#   [OUT <var-or-filename>])
function(xspe_guest name)
    set(_keywords TABLE FROM CHECK PATCH EMBED FONTS ROMFS OUT)
    set(_table_var "")
    set(_table_rel "")
    set(_from_vars "")
    set(_from_descs "")
    set(_check "")
    set(_patch_target "")
    set(_patch_script "")
    set(_embed "")
    set(_fonts "")
    set(_romfs "")
    set(_out "")

    set(_args "${ARGN}")
    list(LENGTH _args _n)
    set(_i 0)
    while(_i LESS _n)
        list(GET _args ${_i} _tok)
        math(EXPR _i "${_i} + 1")
        if(_tok STREQUAL "TABLE")
            list(GET _args ${_i} _table_var)
            math(EXPR _i "${_i} + 1")
            list(GET _args ${_i} _table_rel)
            math(EXPR _i "${_i} + 1")
        elseif(_tok STREQUAL "FROM")
            list(GET _args ${_i} _fv)
            math(EXPR _i "${_i} + 1")
            set(_fd "-")
            if(_i LESS _n)
                list(GET _args ${_i} _next)
                if(NOT _next IN_LIST _keywords)
                    set(_fd "${_next}")
                    math(EXPR _i "${_i} + 1")
                endif()
            endif()
            list(APPEND _from_vars "${_fv}")
            list(APPEND _from_descs "${_fd}")
        elseif(_tok STREQUAL "CHECK")
            list(GET _args ${_i} _check)
            math(EXPR _i "${_i} + 1")
        elseif(_tok STREQUAL "PATCH")
            list(GET _args ${_i} _patch_target)
            math(EXPR _i "${_i} + 1")
            list(GET _args ${_i} _patch_script)
            math(EXPR _i "${_i} + 1")
        elseif(_tok STREQUAL "EMBED")
            while(_i LESS _n)
                list(GET _args ${_i} _next)
                if(_next IN_LIST _keywords)
                    break()
                endif()
                list(APPEND _embed "${_next}")
                math(EXPR _i "${_i} + 1")
            endwhile()
        elseif(_tok STREQUAL "FONTS")
            while(_i LESS _n)
                list(GET _args ${_i} _next)
                if(_next IN_LIST _keywords)
                    break()
                endif()
                list(APPEND _fonts "${_next}")
                math(EXPR _i "${_i} + 1")
            endwhile()
        elseif(_tok STREQUAL "ROMFS")
            list(GET _args ${_i} _romfs)
            math(EXPR _i "${_i} + 1")
        elseif(_tok STREQUAL "OUT")
            list(GET _args ${_i} _out)
            math(EXPR _i "${_i} + 1")
        else()
            message(FATAL_ERROR "xspe_guest(${name}): unexpected token '${_tok}'")
        endif()
    endwhile()

    # Committed tables regenerated on request with -DXSPE_REGEN=ON (docs/design.md, "Tables of another project").
    if(_table_var)
        set(${_table_var} "${PROJECT_SOURCE_DIR}/${_table_rel}" PARENT_SCOPE)
    endif()
    list(LENGTH _from_vars _nf)
    if(_nf GREATER 0)
        set(_fi 0)
        while(_fi LESS _nf)
            list(GET _from_vars ${_fi} _fv)
            list(GET _from_descs ${_fi} _fd)
            if(NOT _fd STREQUAL "-")
                if(_nf GREATER 1)
                    set(_doc "${_fd}: with XSPE_REGEN, an input of ${_table_rel}")
                elseif(name STREQUAL "horizon")
                    set(_doc "${_fd}: with XSPE_REGEN, the input of the tables made from it")
                else()
                    set(_doc "${_fd}: with XSPE_REGEN, the input of ${_table_rel}")
                endif()
                set(${_fv} "" CACHE PATH "${_doc}")
            endif()
            math(EXPR _fi "${_fi} + 1")
        endwhile()
        list(GET _from_vars 0 _from0)
        if(_check AND XSPE_REGEN AND ${_from0})
            set(_check_path "${${_from0}}/${_check}")
            if(NOT EXISTS "${_check_path}")
                message(FATAL_ERROR "${_from0}=${${_from0}}: no ${_check}")
            endif()
            if(_out AND NOT _fonts AND NOT _embed)
                set(${_out} "${_check_path}" PARENT_SCOPE)
            endif()
        endif()
        if(_patch_target)
            if(XSPE_REGEN AND ${_from0})
                find_package(Python3 COMPONENTS Interpreter REQUIRED)
                set(XSPE_WINSPEC ${Python3_EXECUTABLE} -I ${PROJECT_SOURCE_DIR}/${_patch_script}
                    --wine ${${_from0}} --out ${PROJECT_SOURCE_DIR}/${_table_rel} CACHE INTERNAL "")
                add_custom_target(${_patch_target}
                    COMMAND ${XSPE_WINSPEC}
                    COMMENT "winspec: ${_table_rel} patched from Wine's spec files"
                    VERBATIM)
            else()
                unset(XSPE_WINSPEC CACHE)
            endif()
        endif()
    endif()

    if(NOT XSPE_MACHINE STREQUAL "${name}")
        return()
    endif()

    # Machine-local stand-in fonts fetched at configure time via cpmfile.json (cmake/cpmfile.cmake).
    if(_embed)
        include(${CMAKE_CURRENT_FUNCTION_LIST_DIR}/cpmfile.cmake)
        file(READ "${PROJECT_SOURCE_DIR}/cpmfile.json" _cpm_json)
        list(GET _embed 0 _k1)
        list(GET _embed 1 _k2)
        xspe_cpm_file("${_cpm_json}" ${_k1} _f1
            "the PS1 BIOS's Krom2RawAdd will answer -1 for charset 2 (8140h-84BEh), and the test ps1_kanji fails")
        xspe_cpm_file("${_cpm_json}" ${_k2} _f2
            "the PS1 BIOS's Krom2RawAdd will answer -1 for charset 3 (889Fh-9872h), and the test ps1_kanji fails")
        _xspe_guest_embed_u32("${_f1}" _f1_bytes _f1_count _f1_words)
        _xspe_guest_embed_u32("${_f2}" _f2_bytes _f2_count _f2_words)
        set(_out_lisp "${XSPE_GEN_DIR}/${_out}")
        set(XSPE_PS1_FONT_LISP "${_out_lisp}" PARENT_SCOPE)
        file(CONFIGURE OUTPUT "${_out_lisp}" CONTENT ";;;; ${_out} - the PS1 BIOS's Kanji font bytes: generated by cmake/guests.cmake.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ps1.bios)

(declaim (type u32 *kanji-font1-bytes* *kanji-font2-bytes*)
         (type (simple-array u32 (${_f1_count})) *kanji-font1*)
         (type (simple-array u32 (${_f2_count})) *kanji-font2*))
(defparameter *kanji-font1-bytes* ${_f1_bytes})
(defparameter *kanji-font2-bytes* ${_f2_bytes})
(defparameter *kanji-font1*
  (make-array ${_f1_count} :element-type 'u32 :initial-contents '(
    ${_f1_words})))
(defparameter *kanji-font2*
  (make-array ${_f2_count} :element-type 'u32 :initial-contents '(
    ${_f2_words})))
")
    elseif(_fonts AND _romfs)
        include(${CMAKE_CURRENT_FUNCTION_LIST_DIR}/cpmfile.cmake)
        file(READ "${PROJECT_SOURCE_DIR}/cpmfile.json" _cpm_json)
        list(GET _fonts 0 _fkey)
        xspe_cpm_file("${_cpm_json}" ${_fkey} _font_header
            "APT will refuse the shared font, which it stands in for")
        set(_font_rel "")
        if(_font_header)
            set(_font_romfs "${PROJECT_BINARY_DIR}/${_romfs}")
            get_filename_component(_romfs_dir "${_font_romfs}" DIRECTORY)
            set(_font_rel "${_romfs}")
            set(_font_gen ${PROJECT_SOURCE_DIR}/tools/isagen/core/package.lisp
                ${PROJECT_SOURCE_DIR}/tools/isagen/core/text.lisp ${PROJECT_SOURCE_DIR}/tools/isagen/core/scan.lisp
                ${PROJECT_SOURCE_DIR}/tools/isagen/ctrfont.lisp)
            list(JOIN _font_gen "|" _font_in)
            add_custom_command(OUTPUT ${_font_romfs}
                COMMAND ${CMAKE_COMMAND} -E make_directory ${_romfs_dir}
                COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DCTIL_OPTS=@${xspe_ctil_rsp} "-DINPUT=${_font_in}"
                    "-DSETS=in=${_font_header}" -DOUT=${_font_romfs}
                    -P ${PROJECT_SOURCE_DIR}/tools/isagen/buildgen.cmake
                DEPENDS ctil ${xspe_ctil_rsp} ${_font_gen} ${_font_header} ${PROJECT_SOURCE_DIR}/tools/isagen/buildgen.cmake
                COMMENT "tools/isagen: the 3DS's shared font stand-in (ctrfont.lisp)"
                VERBATIM)
            add_custom_target(ctr_shared_font ALL DEPENDS ${_font_romfs})
        endif()
        set(_out_lisp "${XSPE_GEN_DIR}/${_out}")
        set(XSPE_CTR_FONT_LISP "${_out_lisp}" PARENT_SCOPE)
        file(CONFIGURE OUTPUT "${_out_lisp}" CONTENT ";;;; ${_out} - the relative path of the 3DS's shared font stand-in: generated by cmake/guests.cmake.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.hle)

(defun shared-font-path (ea)
  \"the relative path of the shared font stand-in written at EA -> its length, 0 for none\"
  (declare (type u32 ea) (ignorable ea))
  (put-literal ea \"${_font_rel}\"))
")
    elseif(_fonts)
        include(${CMAKE_CURRENT_FUNCTION_LIST_DIR}/cpmfile.cmake)
        file(READ "${PROJECT_SOURCE_DIR}/cpmfile.json" _cpm_json)
        # in FLASH-FONT-PATH's order: 0 Latin, 1 Japanese, 2 Simplified Chinese, 3 Korean
        set(_scripts Latin Japanese "Simplified Chinese" Korean)
        set(_cases "")
        set(_which 0)
        foreach(_fkey ${_fonts})
            list(GET _scripts ${_which} _script)
            xspe_cpm_file("${_cpm_json}" ${_fkey} _ffile
                "the kit will refuse the firmware's ${_script} fonts, which it stands in for")
            string(LENGTH "${_ffile}" _flen)
            if(_flen GREATER 1023)        # the HLE's path scratch (CELL_FS_MAX_FS_PATH_LENGTH)
                message(FATAL_ERROR "the package cache's path of cpmfile.json's ${_fkey} is ${_flen} bytes, "
                    "over the 1023 a path of the kit's takes: ${_ffile}")
            endif()
            string(APPEND _cases "    (${_which} (fs-put-literal ea 0 \"${_ffile}\"))\n")
            math(EXPR _which "${_which} + 1")
        endforeach()
        set(_out_lisp "${XSPE_GEN_DIR}/${_out}")
        set(XSPE_PS3_FONT_LISP "${_out_lisp}" PARENT_SCOPE)
        file(CONFIGURE OUTPUT "${_out_lisp}" CONTENT ";;;; ${_out} - where the stand-ins of the PS3's firmware fonts are: generated by cmake/guests.cmake.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ps3.lv2)

(defun flash-font-path (which ea)
  \"the host path of font stand-in WHICH (0 Latin, 1 Japanese, 2 Simplified Chinese, 3 Korean) written at EA
   -> its length, 0 where cmake/guests.cmake could not have it\"
  (declare (type (unsigned-byte 32) which ea))
  (case which
${_cases}    (t 0)))
" @ONLY)
    endif()
endfunction()

macro(xspe_guests_configure)
    xspe_guest(horizon TABLE XSPE_SVC_LISP          src/os/horizon/gen/svc.lisp
                       FROM  XSPE_SCARLETNX_DIR     "a ScarletNX checkout" CHECK src/nx/hle/svc/hos.svc OUT XSPE_HOS_SVC)
    xspe_guest(vita    TABLE XSPE_VITA_NID_LISP     src/sys/vita/gen/nid.lisp            FROM XSPE_SCARLETNX_DIR)
    xspe_guest(xbox    TABLE XSPE_XBOX_EXPORTS_LISP src/sys/xbox/kernel/gen/exports.lisp FROM XSPE_NXDK_DIR  "an nxdk checkout")
    xspe_guest(orbis   TABLE XSPE_ORBIS_NIDS_LISP   src/os/orbis/gen/nids.lisp
                       FROM  XSPE_ANYPS5_DIR        "an AnyPS5 checkout"                 FROM XSPE_KYTY_DIR  "a KytyPS5 checkout")
    xspe_guest(win32   TABLE XSPE_WIN32_DLL_DIR     src/os/win32/dll                     FROM XSPE_WINE_DIR  "a Wine checkout"
                       CHECK dlls/kernel32/kernel32.spec PATCH win32_spec_gen tools/winspec/winspec.py)
    xspe_guest(ps1     EMBED openbios-font1 openbios-font2                               OUT  ps1font.lisp)
    xspe_guest(ctr     FONTS azahar-shared-font     ROMFS ctr/shared_font.romfs          OUT  ctrfont.lisp)
    xspe_guest(ps3     TABLE XSPE_PS3_FUNCS_LISP    src/sys/ps3/gen/funcs.lisp           FROM XSPE_RPCS3_DIR "an RPCS3 checkout"
                       FONTS noto-sans noto-sans-jp noto-sans-sc noto-sans-kr            OUT  ps3font.lisp)
endmacro()
