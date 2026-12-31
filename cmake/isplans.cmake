# SPDX-License-Identifier: GPL-3.0-or-later
# isplans.cmake: a pair's instruction selection plans, searched once per
# build (they depend only on the descriptions, the cost model and the build
# CPU) and written as Lisp that the kit's lowering loads instead of
# searching again (src/isel/pair.lisp, DEFINE-PAIR-PLANS).
#
#   cmake -DCTIL=ctil ("-DINPUT=files..." | -DINPUT_RSP=<file>) (-DSCRIPT=<file> | "-DFORM=(dump-pair-plans \"ppcx86\")") -DOUT=<file>
#       [-DWORKERS=n] [-DCACHE=<folder> [-DCACHE_MAX=<MiB>]] -P isplans.cmake
#
#   Bulk mode (multiple plan files produced in a single ctil process, sharing startup, loaded base files,
#   worker pool, and GPU session, while keeping ctil --cache intact via framed stdout):
#   cmake -DCTIL=ctil [-DBASE="shared files..."] -DBULK=<manifest> [-DWORKERS=n]
#       [-DCACHE=<folder>] [-DSEC_CACHE=<folder>] -P isplans.cmake
#   The manifest's files are ones ctil is started with, never LOAD forms of a driver: a form that names a file
#   holds the tree's path in its bytes, which are in the keys of the run cache and of the search cache, and
#   no other tree would find the run or a plan of it (tests/ctil/bulkcache.cmake).
#   SEC_CACHE keeps each section's output under the digest of ctil, the options, BASE and that section's own
#   LOAD/RELOAD, SCRIPT/FORM: a held section is copied to its OUT and left out of the ctil run, so a file one
#   guest reads searches that guest alone; the other sections are restored (tests/ctil/bulksections.cmake).
#
# FORM: one form of the ISEL package that prints the file (cmake/pairplans.cmake), in place of a SCRIPT that
# holds it.
#
# WORKERS: the worker processes of the search (ctil --workers, docs/ctil.md).
# CACHE: ctil's run cache (cmake/ctilcache.cmake): a run that read the same before gives the file, and
# nothing is searched; ctil says on stderr which it was.
cmake_minimum_required(VERSION 3.28)
# ctil's options from the test (-DCTIL_OPTS=@<file>, tests/CMakeLists.txt): ctil reads no environment variable
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
if(NOT DEFINED CTIL)
    message(FATAL_ERROR "isplans.cmake: -DCTIL=... is required")
endif()
string(RANDOM LENGTH 8 _isplans_tag)
set(cache)
if(DEFINED WORKERS)
    set(cache --workers ${WORKERS})
endif()
if(DEFINED CACHE)
    list(APPEND cache --cache ${CACHE})
    if(DEFINED CACHE_MAX)
        list(APPEND cache --cache-max ${CACHE_MAX})
    endif()
    if(CACHE_BIN)
        list(APPEND cache --cache-bin ${CACHE_BIN})
    endif()
    if(CACHE_SRC)
        list(APPEND cache --cache-src ${CACHE_SRC})
    endif()
endif()
include(${CMAKE_CURRENT_LIST_DIR}/rsp.cmake)

# ctil ended with RC: what it was (a number, or how it was killed), its warnings, and the end of its output, where a
# Lisp program says what went wrong; the output's file goes
function(xspe_isplans_failed who rc err output)
    set(_last "")
    if(EXISTS "${output}")
        file(SIZE "${output}" _n)
        set(_from 0)
        if(_n GREATER 2000)
            math(EXPR _from "${_n} - 2000")
        endif()
        file(READ "${output}" _last OFFSET ${_from})
        file(REMOVE "${output}")
    endif()
    message(FATAL_ERROR "${who}: ctil failed (${rc}): ${err}\nthe end of its output:\n${_last}")
endfunction()

# a section's own Lisp: its marks on stdout and its form, in a file whose name and bytes are the same in every
# tree and at every run, so that ctil --cache has the same key for them. Its CL symbols are qualified: *PACKAGE*
# is whatever the files before it left
function(_xspe_bulk_part path text)
    set(_old "")
    if(EXISTS "${path}")
        file(READ "${path}" _old)
    endif()
    if(NOT _old STREQUAL "${text}")
        file(WRITE "${path}" "${text}")
    endif()
endfunction()

# a file in a section's key: its name after the last / (as ctil's run key hashes a started file,
# docs/ctil.md, "The run cache") and the SHA-256 of its bytes; M/D say it is missing or a folder
function(_xspe_bulk_file_rec path outvar)
    get_filename_component(_nm "${path}" NAME)
    if(IS_DIRECTORY "${path}")
        set(${outvar} "D ${_nm}\n" PARENT_SCOPE)
    elseif(EXISTS "${path}")
        file(SHA256 "${path}" _h)
        set(${outvar} "F ${_nm} ${_h}\n" PARENT_SCOPE)
    else()
        set(${outvar} "M ${_nm}\n" PARENT_SCOPE)
    endif()
endfunction()

# one section's body in a bulk stream: found only when its begin mark and its own end mark are both present
# and in order. It reads the marks by index in the whole text, so a failed run's finished sections are found
# without consuming the stream or failing on the section that did not end.
function(_xspe_bulk_section_body text i bodyvar foundvar)
    set(_bmark ";;;; ===XSPE-BULK-BEGIN:${i}===\n")
    set(_emark ";;;; ===XSPE-BULK-END:${i}===\n")
    string(FIND "${text}" "${_bmark}" _bp)
    if(_bp LESS 0)
        set(${foundvar} 0 PARENT_SCOPE)
        return()
    endif()
    string(LENGTH "${_bmark}" _blen)
    math(EXPR _afterb "${_bp} + ${_blen}")
    string(FIND "${text}" "${_emark}" _ep)
    if(_ep LESS ${_afterb})
        set(${foundvar} 0 PARENT_SCOPE)
        return()
    endif()
    math(EXPR _bodylen "${_ep} - ${_afterb}")
    string(SUBSTRING "${text}" ${_afterb} ${_bodylen} _body)
    set(${bodyvar} "${_body}" PARENT_SCOPE)
    set(${foundvar} 1 PARENT_SCOPE)
endfunction()

# write one section's body to its OUT and, with SEC_CACHE, to its content entry, staged then renamed
function(_xspe_bulk_store i body)
    set(_out "${_sec_out_${i}}")
    set(_part_tmp "${_out}.${_isplans_tag}.tmp")
    file(WRITE "${_part_tmp}" "${body}")
    file(COPY_FILE "${_part_tmp}" "${_out}" ONLY_IF_DIFFERENT)
    if(_sec_cache_dir)
        file(MAKE_DIRECTORY "${_sec_cache_dir}")
        set(_key "${_sec_key_${i}}")
        set(_stage "${_sec_cache_dir}/.${_key}.${_isplans_tag}.tmp")
        file(COPY_FILE "${_part_tmp}" "${_stage}")
        # another build may hold the entry open (Windows): it is the same one
        file(RENAME "${_stage}" "${_sec_cache_dir}/${_key}" RESULT _moved)
        if(NOT _moved EQUAL 0)
            file(REMOVE "${_stage}")
        endif()
    endif()
    file(REMOVE "${_part_tmp}")
endfunction()

if(DEFINED BULK)
    if(NOT EXISTS "${BULK}")
        message(FATAL_ERROR "isplans.cmake: bulk manifest '${BULK}' does not exist")
    endif()
    file(READ "${BULK}" _raw)
    string(REPLACE "\r\n" "\n" _raw "${_raw}")
    string(REPLACE ";" "__XSPE_BULK_SEMI__" _raw "${_raw}")
    string(REPLACE "\n" ";" _lines "${_raw}")

    # Each section keeps its own ordered LOAD/RELOAD entries and its script or form. The files ctil loads for
    # the sections that run are put in order after the cache check (one loaded already is not loaded again, a
    # RELOAD one is), with the section's begin mark, its script or form, and its end mark.
    set(_sec_idx 0)
    set(_in_sec OFF)
    set(_cur_out "")
    set(_cur_script "")
    set(_cur_form "")
    set(_cur_entries "")
    foreach(_ln IN LISTS _lines)
        string(REPLACE "__XSPE_BULK_SEMI__" ";" _ln "${_ln}")
        if(_ln STREQUAL "")
            continue()
        endif()
        if(_ln MATCHES "^OUT\\|(.*)$")
            set(_in_sec ON)
            set(_cur_out "${CMAKE_MATCH_1}")
            set(_cur_script "")
            set(_cur_form "")
            set(_cur_entries "")
        elseif(_ln MATCHES "^LOAD\\|(.*)$")
            list(APPEND _cur_entries "L|${CMAKE_MATCH_1}")
        elseif(_ln MATCHES "^RELOAD\\|(.*)$")
            list(APPEND _cur_entries "R|${CMAKE_MATCH_1}")
        elseif(_ln MATCHES "^SCRIPT\\|(.*)$")
            set(_cur_script "${CMAKE_MATCH_1}")
        elseif(_ln MATCHES "^FORM\\|(.*)$")
            set(_cur_form "${CMAKE_MATCH_1}")
        elseif(_ln STREQUAL "END")
            if(NOT _in_sec OR _cur_out STREQUAL "" OR (_cur_script STREQUAL "" AND _cur_form STREQUAL ""))
                message(FATAL_ERROR "isplans.cmake: malformed section ${_sec_idx} in ${BULK}")
            endif()
            set(_sec_out_${_sec_idx} "${_cur_out}")
            set(_sec_script_${_sec_idx} "${_cur_script}")
            set(_sec_form_${_sec_idx} "${_cur_form}")
            set(_sec_entries_${_sec_idx} ${_cur_entries})
            set(_begin "(common-lisp:fresh-line)\n(common-lisp:format common-lisp:t \";;;; ===XSPE-BULK-BEGIN:${_sec_idx}===~%\")\n")
            set(_end "(common-lisp:fresh-line)\n(common-lisp:format common-lisp:t \";;;; ===XSPE-BULK-END:${_sec_idx}===~%\")\n")
            if(_cur_form STREQUAL "")
                _xspe_bulk_part("${BULK}.${_sec_idx}.begin.lisp" "${_begin}")
                _xspe_bulk_part("${BULK}.${_sec_idx}.end.lisp" "${_end}")
            else()
                _xspe_bulk_part("${BULK}.${_sec_idx}.lisp" "${_begin}(common-lisp:in-package :isel)\n${_cur_form}\n${_end}")
            endif()
            math(EXPR _sec_idx "${_sec_idx} + 1")
            set(_in_sec OFF)
        else()
            message(FATAL_ERROR "isplans.cmake: unknown bulk directive '${_ln}' in ${BULK}")
        endif()
    endforeach()

    if(_sec_idx EQUAL 0)
        message(FATAL_ERROR "isplans.cmake: bulk manifest '${BULK}' has no sections")
    endif()

    # A per-section output cache (SEC_CACHE), issue #6396. A section's key is the shared BASE and that
    # section's own declared list, which the manifest already holds (its ordered LOAD/RELOAD files and its
    # SCRIPT or FORM), with ctil's identity and the options every section shares. Nothing here is kept by hand
    # per machine, guest or instruction: the lists are the build's declarations (XSPE_<ISA>, ...) that
    # xspe_bulk_append_section wrote into the manifest. A section with an entry is copied to its OUT and left
    # out of the ctil invocation, so a changed file of one guest searches that guest alone; the misses still
    # run together in one ctil process, so a cold build loads BASE once. A run that does start keeps ctil's own
    # --cache, whose notes verify what that run really read. The unsafe float-model sections need no group: each
    # RELOADs its model and lists its own files, and a section's dump reads only what its own files define.
    # Cutting assumes each section's own list is its complete input closure. A section that uses a file an
    # earlier section LOADed but does not list (cmake/hosthw.cmake's dynamic AES-CTR section does) must keep
    # SEC_CACHE off for that manifest until keys come from what ctil really read (#6396).
    set(_sec_cache_dir "")
    if(SEC_CACHE)
        get_filename_component(_bulk_name "${BULK}" NAME)
        get_filename_component(_sec_cache_dir "${SEC_CACHE}/${_bulk_name}" ABSOLUTE)
    endif()

    # the options' text, of the files and of the arguments beside them
    set(_opt_text "")
    set(_ctil_args ${CTIL})     # CTIL_OPTS are at its end
    list(POP_FRONT _ctil_args _ctil_exe)
    foreach(_o IN LISTS _ctil_args)
        string(REGEX REPLACE "^@" "" _of "${_o}")
        if(_o MATCHES "^@" AND EXISTS "${_of}")
            file(READ "${_of}" _t)
            string(REPLACE "\r\n" "\n" _t "${_t}")
            string(APPEND _opt_text "${_t}\n")
        else()
            string(APPEND _opt_text "${_o}\n")
        endif()
    endforeach()
    # a run that writes a plan set (planset.cmake's XSPE_PLAN_SET_OUT) has files besides its output, which a held
    # section would not write
    if(_opt_text MATCHES "plan-set-out=")
        set(_sec_cache_dir "")
    endif()

    set(_run_idx)
    set(_hit_n 0)
    if(_sec_cache_dir)
        # the key part every section shares: ctil, the options and BASE. No folder is in it, so that the trees that
        # share a cache share its sections
        set(_key_common "xspe-bulk-section 3\n")
        # ctil by its own digest, which leaves out where it was built, as the run cache has it (docs/ctil.md, "The input
        # digest"): it holds ctil's Lisp by CTIL_SOURCES_ID. A ctil that gives none counts by its file
        set(_id_lisp "${BULK}.${_isplans_tag}.id.lisp")
        file(WRITE "${_id_lisp}" "(common-lisp:format common-lisp:t \"ctil-build ~A~%\" (%ctil-build))\n")
        execute_process(COMMAND ${CTIL} --eval "${_id_lisp}" OUTPUT_VARIABLE _id RESULT_VARIABLE _id_rc ERROR_QUIET)
        file(REMOVE "${_id_lisp}")
        if(_id_rc EQUAL 0 AND _id MATCHES "ctil-build ([^\n]+)")
            string(APPEND _key_common "ctil ${CMAKE_MATCH_1}\n")
        else()
            _xspe_bulk_file_rec("${_ctil_exe}" _ctil_rec)
            string(APPEND _key_common "ctil\n${_ctil_rec}")
        endif()
        # this driver writes the section wrappers and splits the framed output: its bytes are an input too
        _xspe_bulk_file_rec("${CMAKE_CURRENT_LIST_FILE}" _self_rec)
        string(APPEND _key_common "driver\n${_self_rec}")
        # an option that names a folder counts by what is in it, not by its name: a plan set's files, which the
        # searches prove before use, and the Lisp that ctil loads first from --lisp-dir. The search cache holds
        # answers and decides none. A value is quoted, or ends at a space; each one counts, as ctil takes the last
        set(_v "(\"[^\"\n]*\"|[^\" \t\n]+)")
        string(REGEX REPLACE "\"(search-cache|plan-set)=([^\"\n]*)\"" "\\1=\"\\2\"" _opt_text "${_opt_text}")
        string(REGEX REPLACE "search-cache=${_v}" "search-cache=" _opt_text "${_opt_text}")
        string(REGEX MATCHALL "(plan-set=|--lisp-dir[ \t\n]+)${_v}" _named "${_opt_text}")
        foreach(_n IN LISTS _named)
            string(REGEX MATCH "^(plan-set=|--lisp-dir[ \t\n]+)\"?([^\"\n]*)" _ "${_n}")
            set(_at "${CMAKE_MATCH_2}")
            if(_n MATCHES "^--lisp-dir")
                set(_files prelude.lisp clsyms.lisp)
            elseif(IS_DIRECTORY "${_at}")
                file(GLOB_RECURSE _files LIST_DIRECTORIES false RELATIVE "${_at}" "${_at}/*")
                list(SORT _files)
            else()
                get_filename_component(_files "${_at}" NAME)
                get_filename_component(_at "${_at}" DIRECTORY)
            endif()
            string(APPEND _key_common "folder\n")
            foreach(_f IN LISTS _files)
                _xspe_bulk_file_rec("${_at}/${_f}" _rec)
                string(APPEND _key_common "${_f} ${_rec}")
            endforeach()
        endforeach()
        string(REGEX REPLACE "(plan-set=|--lisp-dir[ \t\n]+)${_v}" "\\1" _opt_text "${_opt_text}")
        string(APPEND _key_common "options\n${_opt_text}")
        string(APPEND _key_common "base\n")
        foreach(_f IN LISTS BASE)
            _xspe_bulk_file_rec("${_f}" _rec)
            string(APPEND _key_common "${_rec}")
        endforeach()

        set(_i 0)
        while(_i LESS _sec_idx)
            set(_key "${_key_common}section\n")
            foreach(_e IN LISTS _sec_entries_${_i})
                if(_e MATCHES "^([LR])\\|(.*)$")
                    string(APPEND _key "${CMAKE_MATCH_1}\n")
                    _xspe_bulk_file_rec("${CMAKE_MATCH_2}" _rec)
                    string(APPEND _key "${_rec}")
                endif()
            endforeach()
            if(NOT "${_sec_script_${_i}}" STREQUAL "")
                string(APPEND _key "script\n")
                _xspe_bulk_file_rec("${_sec_script_${_i}}" _rec)
                string(APPEND _key "${_rec}")
            else()
                string(APPEND _key "form\n${_sec_form_${_i}}\n")
            endif()
            string(SHA256 _key_hex "${_key}")
            set(_sec_key_${_i} "${_key_hex}")
            if(EXISTS "${_sec_cache_dir}/${_key_hex}")
                file(COPY_FILE "${_sec_cache_dir}/${_key_hex}" "${_sec_out_${_i}}" ONLY_IF_DIFFERENT)
                math(EXPR _hit_n "${_hit_n} + 1")
            else()
                list(APPEND _run_idx "${_i}")
            endif()
            math(EXPR _i "${_i} + 1")
        endwhile()

        if("${_run_idx}" STREQUAL "")
            set(_msg "isplans (bulk): all ${_sec_idx} sections of ${_bulk_name} from the section cache")
            message(STATUS "${_msg}; ctil not started")
            return()
        endif()
    else()
        # no section cache: every section runs, in the manifest's order
        set(_i 0)
        while(_i LESS _sec_idx)
            list(APPEND _run_idx "${_i}")
            math(EXPR _i "${_i} + 1")
        endwhile()
    endif()

    # the files ctil loads for the sections that run, in the manifest's order
    set(_loaded_files ${BASE})
    foreach(_i IN LISTS _run_idx)
        foreach(_e IN LISTS _sec_entries_${_i})
            if(_e MATCHES "^([LR])\\|(.*)$")
                set(_kind "${CMAKE_MATCH_1}")
                set(_p "${CMAKE_MATCH_2}")
                if(_kind STREQUAL "L")
                    if(NOT "${_p}" IN_LIST _loaded_files)
                        list(APPEND _loaded_files "${_p}")
                    endif()
                else()
                    list(APPEND _loaded_files "${_p}")
                endif()
            endif()
        endforeach()
        if(NOT "${_sec_script_${_i}}" STREQUAL "")
            list(APPEND _loaded_files "${BULK}.${_i}.begin.lisp" "${_sec_script_${_i}}"
                "${BULK}.${_i}.end.lisp")
        else()
            list(APPEND _loaded_files "${BULK}.${_i}.lisp")
        endif()
    endforeach()

    set(_isplans_rsp "${BULK}.${_isplans_tag}.rsp")
    set(_isplans_tmp "${BULK}.${_isplans_tag}.tmp")
    xspe_write_rsp(${_isplans_rsp} ${_loaded_files})
    execute_process(COMMAND ${CTIL} --eval ${cache} @${_isplans_rsp}
        OUTPUT_FILE ${_isplans_tmp} RESULT_VARIABLE rc ERROR_VARIABLE err)
    file(REMOVE ${_isplans_rsp})
    if(NOT rc EQUAL 0)
        # ctil stops at its first error, so the sections that ended before the one it stopped in are good: keep
        # them (SEC_CACHE and their OUT), and the next try starts at the one that failed. When every section
        # ended and ctil failed all the same, nothing says which one is wrong: none is kept.
        if(_sec_cache_dir AND EXISTS "${_isplans_tmp}")
            file(READ "${_isplans_tmp}" _partial)
            string(REPLACE "\r\n" "\n" _partial "${_partial}")
            set(_ended "")
            set(_stopped 0)
            foreach(_i IN LISTS _run_idx)
                _xspe_bulk_section_body("${_partial}" ${_i} _body _ok)
                if(NOT _ok)
                    set(_stopped 1)
                    break()
                endif()
                list(APPEND _ended ${_i})
            endforeach()
            if(_stopped AND NOT "${_ended}" STREQUAL "")
                foreach(_i IN LISTS _ended)
                    _xspe_bulk_section_body("${_partial}" ${_i} _body _ok)
                    _xspe_bulk_store(${_i} "${_body}")
                endforeach()
                list(LENGTH _ended _kept)
                message(STATUS "isplans (bulk): kept ${_kept} finished section(s) after ctil failed (${_bulk_name})")
            endif()
        endif()
        xspe_isplans_failed("isplans (bulk)" "${rc}" "${err}" "${_isplans_tmp}")
    endif()
    if(err)
        message(STATUS "${err}")
    endif()

    file(READ "${_isplans_tmp}" _rest)
    file(REMOVE "${_isplans_tmp}")
    string(REPLACE "\r\n" "\n" _rest "${_rest}")
    foreach(_i IN LISTS _run_idx)
        _xspe_bulk_section_body("${_rest}" ${_i} _body _ok)
        if(NOT _ok)
            message(FATAL_ERROR "isplans (bulk): missing begin/end marker for section ${_i} (${_sec_out_${_i}})")
        endif()
        _xspe_bulk_store(${_i} "${_body}")
    endforeach()

    if(_sec_cache_dir)
        list(LENGTH _run_idx _nrun)
        message(STATUS "isplans (bulk): ${_hit_n} section(s) from the section cache, ${_nrun} searched (${_bulk_name})")
    endif()
    return()
endif()

if(DEFINED INPUT_RSP)
    if(NOT EXISTS "${INPUT_RSP}")
        message(FATAL_ERROR "isplans.cmake: INPUT_RSP '${INPUT_RSP}' does not exist")
    endif()
elseif(NOT DEFINED INPUT)
    message(FATAL_ERROR "isplans.cmake: -DINPUT=... or -DINPUT_RSP=... is required")
endif()
if(NOT DEFINED OUT)
    message(FATAL_ERROR "isplans.cmake: -DOUT=... is required")
endif()
if(DEFINED FORM)
    # the file's name is in the run's key: the tag, which keeps two runs of one rule apart, is its folder's
    set(SCRIPT ${OUT}.${_isplans_tag}/form.lisp)
    file(WRITE ${SCRIPT} "(in-package :isel)\n${FORM}\n")
elseif(NOT DEFINED SCRIPT)
    message(FATAL_ERROR "isplans.cmake: -DSCRIPT=... or -DFORM=... is required")
endif()
set(_isplans_tmp ${OUT}.${_isplans_tag}.tmp)
if(DEFINED INPUT_RSP)
    execute_process(COMMAND ${CTIL} --eval ${cache} @${INPUT_RSP} ${SCRIPT}
        OUTPUT_FILE ${_isplans_tmp} RESULT_VARIABLE rc ERROR_VARIABLE err)
else()
    set(_isplans_rsp ${OUT}.${_isplans_tag}.rsp)
    xspe_write_rsp(${_isplans_rsp} ${INPUT} ${SCRIPT})
    execute_process(COMMAND ${CTIL} --eval ${cache} @${_isplans_rsp}
        OUTPUT_FILE ${_isplans_tmp} RESULT_VARIABLE rc ERROR_VARIABLE err)
    file(REMOVE ${_isplans_rsp})
endif()
if(DEFINED FORM)
    file(REMOVE_RECURSE ${OUT}.${_isplans_tag})
endif()
if(NOT rc EQUAL 0)
    xspe_isplans_failed("isplans" "${rc}" "${err}" "${_isplans_tmp}")
endif()
if(err)
    message(STATUS "${err}")
endif()
file(COPY_FILE ${_isplans_tmp} ${OUT} ONLY_IF_DIFFERENT)
file(REMOVE ${_isplans_tmp})
