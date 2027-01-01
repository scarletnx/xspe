# SPDX-License-Identifier: GPL-3.0-or-later
# Guest ISA expansions (DXIL before DX12, unified multi-mode ISAs) and the declarative table of per-guest
# generated tables and stand-in files.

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

function(_xspe_standin_embed_u32 path out_bytes out_count out_words)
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
            set(words "")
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
        set(${out_count} "0" PARENT_SCOPE)
        set(${out_words} "" PARENT_SCOPE)
    endif()
endfunction()

function(_xspe_lisp_escape str out_var)
    string(REPLACE "\\" "\\\\" _s "${str}")
    string(REPLACE "\"" "\\\"" _s "${_s}")
    set(${out_var} "${_s}" PARENT_SCOPE)
endfunction()

# xspe_guest(<name>
#   [TABLE <var> <relpath>]
#   [FROM <cache_var> [<desc>]]...
#   [CHECK <relpath>]
#   [OUT <var>]
#   [PATCH <target> <script>]
#   [STANDIN <num> <cpm_key> <label> <consequence> [EMBED | GEN <target> <relpath> <script>]]...)
function(xspe_guest name)
    set(_keywords TABLE FROM CHECK OUT PATCH STANDIN)
    set(_table_var "")
    set(_table_rel "")
    set(_from_vars "")
    set(_from_descs "")
    set(_check "")
    set(_check_out "")
    set(_patch_target "")
    set(_patch_script "")
    set(_si_count 0)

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
        elseif(_tok STREQUAL "OUT")
            list(GET _args ${_i} _check_out)
            math(EXPR _i "${_i} + 1")
        elseif(_tok STREQUAL "PATCH")
            list(GET _args ${_i} _patch_target)
            math(EXPR _i "${_i} + 1")
            list(GET _args ${_i} _patch_script)
            math(EXPR _i "${_i} + 1")
        elseif(_tok STREQUAL "STANDIN")
            list(GET _args ${_i} _s_num)
            math(EXPR _i "${_i} + 1")
            list(GET _args ${_i} _s_key)
            math(EXPR _i "${_i} + 1")
            list(GET _args ${_i} _s_label)
            math(EXPR _i "${_i} + 1")
            list(GET _args ${_i} _s_cons)
            math(EXPR _i "${_i} + 1")
            set(_s_kind "PATH")
            set(_s_tgt "")
            set(_s_rel "")
            set(_s_scr "")
            if(_i LESS _n)
                list(GET _args ${_i} _next)
                if(_next STREQUAL "EMBED")
                    set(_s_kind "EMBED")
                    math(EXPR _i "${_i} + 1")
                elseif(_next STREQUAL "GEN")
                    set(_s_kind "GEN")
                    math(EXPR _i "${_i} + 1")
                    list(GET _args ${_i} _s_tgt)
                    math(EXPR _i "${_i} + 1")
                    list(GET _args ${_i} _s_rel)
                    math(EXPR _i "${_i} + 1")
                    list(GET _args ${_i} _s_scr)
                    math(EXPR _i "${_i} + 1")
                endif()
            endif()
            set(_si_num_${_si_count} "${_s_num}")
            set(_si_key_${_si_count} "${_s_key}")
            set(_si_label_${_si_count} "${_s_label}")
            set(_si_cons_${_si_count} "${_s_cons}")
            set(_si_kind_${_si_count} "${_s_kind}")
            set(_si_tgt_${_si_count} "${_s_tgt}")
            set(_si_rel_${_si_count} "${_s_rel}")
            set(_si_scr_${_si_count} "${_s_scr}")
            math(EXPR _si_count "${_si_count} + 1")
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
            if(_check_out)
                set(${_check_out} "${_check_path}" PARENT_SCOPE)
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

    if(NOT XSPE_MACHINE STREQUAL "${name}" OR _si_count EQUAL 0)
        return()
    endif()

    # Stand-in files fetched at configure time via cpmfile.json (cmake/cpmfile.cmake) into one neutral
    # <build>/gen/standin.lisp table in package :core.standin; each guest reads and enforces its own rules in Lisp.
    include(${CMAKE_CURRENT_FUNCTION_LIST_DIR}/cpmfile.cmake)
    file(READ "${PROJECT_SOURCE_DIR}/cpmfile.json" _cpm_json)
    set(_max_num 0)
    set(_si 0)
    while(_si LESS _si_count)
        if(_si_num_${_si} GREATER _max_num)
            set(_max_num ${_si_num_${_si}})
        endif()
        math(EXPR _si "${_si} + 1")
    endwhile()
    math(EXPR _nslots "${_max_num} + 1")
    set(_k 0)
    while(_k LESS _nslots)
        set(_slot_bytes_${_k} 0)
        set(_slot_off_${_k} 0)
        math(EXPR _k "${_k} + 1")
    endwhile()

    set(_entries "")
    set(_data_words "")
    set(_data_count 0)
    set(_standin_targets "${XSPE_STANDIN_TARGETS}")
    set(_si 0)
    while(_si LESS _si_count)
        set(_num "${_si_num_${_si}}")
        set(_key "${_si_key_${_si}}")
        set(_label "${_si_label_${_si}}")
        set(_cons "${_si_cons_${_si}}")
        set(_kind "${_si_kind_${_si}}")
        xspe_cpm_file("${_cpm_json}" ${_key} _fetched "${_cons}")
        set(_path "")
        if(_kind STREQUAL "EMBED")
            _xspe_standin_embed_u32("${_fetched}" _eb _ew _words)
            set(_slot_bytes_${_num} ${_eb})
            if(_ew GREATER 0)
                set(_slot_off_${_num} ${_data_count})
                string(APPEND _data_words "${_words}\n    ")
                math(EXPR _data_count "${_data_count} + ${_ew}")
            endif()
        elseif(_kind STREQUAL "GEN")
            if(_fetched)
                set(_gen_out "${PROJECT_BINARY_DIR}/${_si_rel_${_si}}")
                get_filename_component(_gen_dir "${_gen_out}" DIRECTORY)
                set(_gen_srcs ${PROJECT_SOURCE_DIR}/tools/isagen/core/package.lisp
                    ${PROJECT_SOURCE_DIR}/tools/isagen/core/text.lisp
                    ${PROJECT_SOURCE_DIR}/tools/isagen/core/scan.lisp
                    ${PROJECT_SOURCE_DIR}/${_si_scr_${_si}})
                list(JOIN _gen_srcs "|" _gen_in)
                add_custom_command(OUTPUT ${_gen_out}
                    COMMAND ${CMAKE_COMMAND} -E make_directory ${_gen_dir}
                    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DCTIL_OPTS=@${xspe_ctil_rsp}
                        "-DINPUT=${_gen_in}" "-DSETS=in=${_fetched}" -DOUT=${_gen_out}
                        -P ${PROJECT_SOURCE_DIR}/tools/isagen/buildgen.cmake
                    DEPENDS ctil ${xspe_ctil_rsp} ${_gen_srcs} ${_fetched}
                        ${PROJECT_SOURCE_DIR}/tools/isagen/buildgen.cmake
                    COMMENT "tools/isagen: ${_label} stand-in (${_si_rel_${_si}})"
                    VERBATIM)
                add_custom_target(${_si_tgt_${_si}} ALL DEPENDS ${_gen_out})
                list(APPEND _standin_targets "${_si_tgt_${_si}}")
                set(_path "${_si_rel_${_si}}")
            endif()
        else()
            set(_path "${_fetched}")
        endif()
        _xspe_lisp_escape("${_label}" _elabel)
        _xspe_lisp_escape("${_path}" _epath)
        string(APPEND _entries "      (${_num} \"${_elabel}\" \"${_epath}\")\n")
        math(EXPR _si "${_si} + 1")
    endwhile()

    set(_bytes_init "")
    set(_off_init "")
    set(_k 0)
    while(_k LESS _nslots)
        string(APPEND _bytes_init "${_slot_bytes_${_k}} ")
        string(APPEND _off_init "${_slot_off_${_k}} ")
        math(EXPR _k "${_k} + 1")
    endwhile()
    if(_data_count EQUAL 0)
        set(_data_count 1)
        set(_data_words "0")
    endif()

    set(_out_lisp "${XSPE_GEN_DIR}/standin.lisp")
    set(XSPE_STANDIN_LISP "${_out_lisp}" PARENT_SCOPE)
    set(XSPE_STANDIN_TARGETS "${_standin_targets}" PARENT_SCOPE)
    file(CONFIGURE OUTPUT "${_out_lisp}" CONTENT ";;;; standin.lisp - stand-in files for ${name}: generated by cmake/guests.cmake.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core.standin)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *standins*
    '(
${_entries}     ))
  (defun standin-path (n)
    \"configured path of stand-in N (or empty string when absent)\"
    (let ((e (assoc n *standins*))) (if e (third e) \"\")))
  (defun standin-name (n)
    \"name of stand-in N (or empty string when absent)\"
    (let ((e (assoc n *standins*))) (if e (second e) \"\"))))

(declaim (type (simple-array u32 (${_nslots})) *standin-bytes* *standin-off*)
         (type (simple-array u32 (${_data_count})) *standin-data*))
(defparameter *standin-bytes*
  (make-array ${_nslots} :element-type 'u32 :initial-contents '(${_bytes_init})))
(defparameter *standin-off*
  (make-array ${_nslots} :element-type 'u32 :initial-contents '(${_off_init})))
(defparameter *standin-data*
  (make-array ${_data_count} :element-type 'u32 :initial-contents '(
    ${_data_words})))

(defun standin-bytes (n)
  \"embedded byte count of stand-in N (0 when absent or path-only)\"
  (declare (type u32 n))
  (if (< n ${_nslots}) (aref *standin-bytes* n) 0))

(defun standin-word (n i)
  \"little-endian u32 word I of embedded stand-in N\"
  (declare (type u32 n i))
  (if (< n ${_nslots}) (aref *standin-data* (+ (aref *standin-off* n) i)) 0))
" @ONLY)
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
    xspe_guest(ps1
                       STANDIN 0 openbios-font1 "charset 2"
                               "the PS1 BIOS's Krom2RawAdd will answer -1 for charset 2 (8140h-84BEh), and the test ps1_kanji fails" EMBED
                       STANDIN 1 openbios-font2 "charset 3"
                               "the PS1 BIOS's Krom2RawAdd will answer -1 for charset 3 (889Fh-9872h), and the test ps1_kanji fails" EMBED)
    xspe_guest(ctr
                       STANDIN 0 azahar-shared-font "shared font"
                               "APT will refuse the shared font, which it stands in for"
                               GEN ctr_shared_font ctr/shared_font.romfs tools/isagen/ctrfont.lisp)
    xspe_guest(ps3     TABLE XSPE_PS3_FUNCS_LISP    src/sys/ps3/gen/funcs.lisp           FROM XSPE_RPCS3_DIR "an RPCS3 checkout"
                       STANDIN 0 noto-sans    "Latin"              "the kit will refuse the firmware's Latin fonts, which it stands in for"
                       STANDIN 1 noto-sans-jp "Japanese"           "the kit will refuse the firmware's Japanese fonts, which it stands in for"
                       STANDIN 2 noto-sans-sc "Simplified Chinese" "the kit will refuse the firmware's Simplified Chinese fonts, which it stands in for"
                       STANDIN 3 noto-sans-kr "Korean"             "the kit will refuse the firmware's Korean fonts, which it stands in for")
endmacro()
