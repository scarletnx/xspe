# SPDX-License-Identifier: GPL-3.0-or-later
# eval_runcache_paths: regression test for #6637 (ctil's run cache sharing across build/source trees).
#
# Verifies that:
#  1. Two distinct build folders sharing one run cache produce a cache hit on the second run (evaluated = NO),
#     with the cached .run storing <bin>/<src> instead of tree A's raw paths, and restoring tree B's paths on read
#     so both runs match the golden through tests/golden.cmake (tests/goldcmp.cmake).
#  2. Both nested build-inside-source (BIN longer than SRC) and nested source-inside-build (SRC longer than BIN)
#     replace the longer prefix first without partial mangling.
#  3. Literal "<bin>", "<src>", "<>", and "<><bin>" in program output round-trip losslessly across cache hits.
#  4. A run without --cache-bin does not take a cached entry whose output requires <bin> substitution, and
#     --cache-verify from tree B against tree A's cached .run passes.
#  5. A sibling directory whose name starts with BIN (e.g. <bin>2/file) is not mangled into <bin>.
#  6. Binary --cbc output is never byte-rewritten by path normalisation (exact byte identity), while its stdout
#     still normalises/restores <bin>.
#  7. Relative --cache-src / --cache-bin values are ignored and never corrupt emitted C identifiers.
#  8. Un-normalised path occurrences (e.g. -I<src>/...) record rawpaths so another tree misses instead of
#     receiving stale paths.
#  9. --mux forwards per-job --cache-bin / --cache-src (including cold child fallback) and shares cached entries.
#
# cmake -DCTIL=<ctil> -DRUN_CACHE=OFF "-DCORE=<core files>" -DTESTS=<tests dir> -DOUT=<dir> -P runcache_paths.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}")

function(split_err err run_var said_var)
    set(said NONE)
    if(err MATCHES "ctil: this run is kept in the run cache: [^\n]*\n")
        set(said KEPT)
    elseif(err MATCHES "ctil: the run cache had this run: [^\n]*\n")
        set(said TAKEN)
    elseif(err MATCHES "ctil: this run is not kept in the run cache: [^\n]*\n")
        set(said "NOT KEPT")
    endif()
    string(REGEX REPLACE
        "ctil: (this run is kept in the run cache|the run cache had this run|this run is not kept in the run cache): [^\n]*\n"
        "" err "${err}")
    set(${run_var} "${err}" PARENT_SCOPE)
    set(${said_var} "${said}" PARENT_SCOPE)
endfunction()

function(expect_contains label haystack needle)
    string(FIND "${haystack}" "${needle}" _pos)
    if(_pos EQUAL -1)
        message(FATAL_ERROR "${label}: expected substring '${needle}' not found in:\n${haystack}")
    endif()
endfunction()

function(expect_not_contains label haystack needle)
    string(FIND "${haystack}" "${needle}" _pos)
    if(NOT _pos EQUAL -1)
        message(FATAL_ERROR "${label}: unexpected substring '${needle}' found in:\n${haystack}")
    endif()
endfunction()

# Shared Lisp body: prints BIN paths (via --set plan-set, mirroring isel_planset), SRC paths (via warning +
# --set src-dir), and literal <bin>/<src>/<>/<><bin> tokens. Marks evaluation via %cache-write to ran-marker.
set(test_lisp "(let ((ps (%setting \"plan-set\"))
      (sd (%setting \"src-dir\"))
      (mk (%setting \"ran-marker\")))
  (format t \"bin ~A/artifact.txt~%\" ps)
  (format t \"src ~A/data.txt~%\" sd)
  (format t \"lit <bin> <src> <> <><bin>~%\")
  (%say (format nil \"unreadable: ~A/unreadable.lisp cannot be read\" ps))
  (warn \"warn from source\")
  (when (and mk (string/= mk \"\"))
    (%cache-write mk \"ran\")))
")

set(expected_golden "${OUT}/expected.out")
file(WRITE "${expected_golden}"
"bin <bin>/tests/planset/artifact.txt
src <src>/sub/data.txt
lit <bin> <src> <> <><bin>
ctil: unreadable: <bin>/tests/planset/unreadable.lisp cannot be read
<src>/p.lisp:<line>: warning: warn from source
[exit 0]
")

# ---- 1. Same source folder, two distinct build folders sharing one cache (exact #6637 case) ----
set(c1 "${OUT}/cache1")
set(s1 "${OUT}/same/src")
set(b1a "${OUT}/same/build-a")
set(b1b "${OUT}/same/build-b")
file(MAKE_DIRECTORY "${c1}" "${s1}" "${b1a}/tests/golden" "${b1b}/tests/golden")
file(WRITE "${s1}/p.lisp" "${test_lisp}")

set(mk1a "${b1a}/ran.txt")
set(mk1b "${b1b}/ran.txt")
execute_process(COMMAND "${CTIL}"
        --set "plan-set=${b1a}/tests/planset" --set "src-dir=${s1}/sub" --set "ran-marker=${mk1a}"
        --eval --cache "${c1}" --cache-max 0 --cache-bin "${b1a}" --cache-src "${s1}" "${s1}/p.lisp"
    OUTPUT_VARIABLE o1a ERROR_VARIABLE e1a RESULT_VARIABLE rc1a)
split_err("${e1a}" e1a_clean s1a)
if(NOT rc1a EQUAL 0 OR NOT s1a STREQUAL "KEPT" OR NOT EXISTS "${mk1a}")
    message(FATAL_ERROR "case 1 (build-a): rc=${rc1a}, said=${s1a}, ran=${mk1a}, err=${e1a}")
endif()

# Verify the .run file holds <bin> and <src> tokens, not raw build-a or same/src paths.
file(GLOB runs1 "${c1}/*.run")
list(LENGTH runs1 nruns1)
if(NOT nruns1 EQUAL 1)
    message(FATAL_ERROR "case 1: expected 1 .run file in ${c1}, got ${nruns1}")
endif()
file(READ "${runs1}" run1_bytes)
expect_contains("case 1 .run" "${run1_bytes}" "<bin>/tests/planset/unreadable.lisp")
expect_contains("case 1 .run" "${run1_bytes}" "<src>/p.lisp:")
expect_not_contains("case 1 .run" "${run1_bytes}" "build-a")

# Run from build-b with the same cache: MUST be a cache hit (TAKEN, did not evaluate) and hold build-b's paths!
execute_process(COMMAND "${CTIL}"
        --set "plan-set=${b1b}/tests/planset" --set "src-dir=${s1}/sub" --set "ran-marker=${mk1b}"
        --eval --cache "${c1}" --cache-max 0 --cache-bin "${b1b}" --cache-src "${s1}" "${s1}/p.lisp"
    OUTPUT_VARIABLE o1b ERROR_VARIABLE e1b RESULT_VARIABLE rc1b)
split_err("${e1b}" e1b_clean s1b)
if(NOT rc1b EQUAL 0 OR NOT s1b STREQUAL "TAKEN" OR EXISTS "${mk1b}")
    message(FATAL_ERROR "case 1 (build-b): expected TAKEN cache hit without evaluation; rc=${rc1b}, said=${s1b}, err=${e1b}")
endif()
expect_contains("case 1 (build-b) stdout" "${o1b}" "bin ${b1b}/tests/planset/artifact.txt")
expect_contains("case 1 (build-b) stderr" "${e1b_clean}" "ctil: unreadable: ${b1b}/tests/planset/unreadable.lisp")
expect_contains("case 1 (build-b) literal" "${o1b}" "lit <bin> <src> <> <><bin>")
expect_not_contains("case 1 (build-b) stdout" "${o1b}" "build-a")
expect_not_contains("case 1 (build-b) stderr" "${e1b_clean}" "build-a")

# Both build folders pass tests/golden.cmake against the same golden (and build-b hits the cache!).
set(rsp1a "${b1a}/opts.rsp")
set(rsp1b "${b1b}/opts.rsp")
file(WRITE "${rsp1a}" "--set \"plan-set=${b1a}/tests/planset\" --set \"src-dir=${s1}/sub\"\n")
file(WRITE "${rsp1b}" "--set \"plan-set=${b1b}/tests/planset\" --set \"src-dir=${s1}/sub\"\n")
foreach(pair "a;${b1a};${rsp1a}" "b;${b1b};${rsp1b}")
    list(GET pair 0 tag)
    list(GET pair 1 bdir)
    list(GET pair 2 rfile)
    execute_process(COMMAND "${CMAKE_COMMAND}"
            -DCTIL=${CTIL} -DRUN_CACHE=${c1} -DRUN_CACHE_MAX=0
            -DRUN_CACHE_BIN=${bdir} -DRUN_CACHE_SRC=${s1}
            -DCTIL_OPTS=@${rfile} -DMODE=--eval "-DINPUT=${s1}/p.lisp"
            -DEXPECTED=${expected_golden} -DGOT=case1_${tag}.out
            -DACCEPT=OFF -DSRC=${s1} -DBIN=${bdir}
            -P "${TESTS}/golden.cmake"
        OUTPUT_VARIABLE go ERROR_VARIABLE ge RESULT_VARIABLE grc)
    if(NOT grc EQUAL 0)
        message(FATAL_ERROR "case 1 golden.cmake (${tag}) failed (${grc}): ${go}${ge}")
    endif()
endforeach()
message("case 1 (two build folders, shared cache, golden.cmake): KEPT -> TAKEN, both match golden")

# ---- 2. Nested BIN inside SRC (tree A) -> out-of-tree BIN (tree B) + --cache-verify ----
set(c2 "${OUT}/cache2")
set(s2a "${OUT}/treeA")
set(b2a "${OUT}/treeA/build")
set(s2b "${OUT}/treeB/src")
set(b2b "${OUT}/treeB-build")
file(MAKE_DIRECTORY "${c2}" "${s2a}" "${b2a}/tests/golden" "${s2b}" "${b2b}/tests/golden")
file(WRITE "${s2a}/p.lisp" "${test_lisp}")
file(WRITE "${s2b}/p.lisp" "${test_lisp}")

set(mk2a "${b2a}/ran.txt")
set(mk2b "${b2b}/ran.txt")
execute_process(COMMAND "${CTIL}"
        --set "plan-set=${b2a}/tests/planset" --set "src-dir=${s2a}/sub" --set "ran-marker=${mk2a}"
        --eval --cache "${c2}" --cache-max 0 --cache-bin "${b2a}" --cache-src "${s2a}" "${s2a}/p.lisp"
    OUTPUT_VARIABLE o2a ERROR_VARIABLE e2a RESULT_VARIABLE rc2a)
split_err("${e2a}" e2a_clean s2a_said)
if(NOT rc2a EQUAL 0 OR NOT s2a_said STREQUAL "KEPT" OR NOT EXISTS "${mk2a}")
    message(FATAL_ERROR "case 2 (nested treeA): rc=${rc2a}, said=${s2a_said}, err=${e2a}")
endif()

execute_process(COMMAND "${CTIL}"
        --set "plan-set=${b2b}/tests/planset" --set "src-dir=${s2b}/sub" --set "ran-marker=${mk2b}"
        --eval --cache "${c2}" --cache-max 0 --cache-bin "${b2b}" --cache-src "${s2b}" "${s2b}/p.lisp"
    OUTPUT_VARIABLE o2b ERROR_VARIABLE e2b RESULT_VARIABLE rc2b)
split_err("${e2b}" e2b_clean s2b_said)
if(NOT rc2b EQUAL 0 OR NOT s2b_said STREQUAL "TAKEN" OR EXISTS "${mk2b}")
    message(FATAL_ERROR "case 2 (treeB): expected TAKEN cache hit without evaluation; rc=${rc2b}, said=${s2b_said}, err=${e2b}")
endif()
expect_contains("case 2 (treeB) bin" "${o2b}" "bin ${b2b}/tests/planset/artifact.txt")
expect_contains("case 2 (treeB) src" "${o2b}" "src ${s2b}/sub/data.txt")
expect_contains("case 2 (treeB) err bin" "${e2b_clean}" "ctil: unreadable: ${b2b}/tests/planset/unreadable.lisp")
expect_contains("case 2 (treeB) err src" "${e2b_clean}" "${s2b}/p.lisp:")
expect_not_contains("case 2 (treeB) stdout" "${o2b}" "treeA")
expect_not_contains("case 2 (treeB) stderr" "${e2b_clean}" "treeA")

# --cache-verify from tree B against tree A's cached .run must succeed (exit 0)
execute_process(COMMAND "${CTIL}"
        --set "plan-set=${b2b}/tests/planset" --set "src-dir=${s2b}/sub" --set "ran-marker=${mk2b}"
        --eval --cache "${c2}" --cache-verify --cache-bin "${b2b}" --cache-src "${s2b}" "${s2b}/p.lisp"
    OUTPUT_VARIABLE ov ERROR_VARIABLE ev RESULT_VARIABLE rcv)
if(NOT rcv EQUAL 0)
    message(FATAL_ERROR "case 2 (--cache-verify from treeB): rc=${rcv}, err=${ev}")
endif()
expect_contains("case 2 --cache-verify" "${ev}" "--cache-verify: this run gave the bytes the run cache keeps")

# Missing --cache-bin must NOT take the entry that uses <bin>
execute_process(COMMAND "${CTIL}"
        --set "plan-set=${b2b}/tests/planset" --set "src-dir=${s2b}/sub" --set "ran-marker=${mk2b}"
        --eval --cache "${c2}" --cache-max 0 --cache-src "${s2b}" "${s2b}/p.lisp"
    OUTPUT_VARIABLE onb ERROR_VARIABLE enb RESULT_VARIABLE rcnb)
split_err("${enb}" enb_clean snb)
if(NOT rcnb EQUAL 0 OR NOT snb STREQUAL "KEPT")
    message(FATAL_ERROR "case 2 (without --cache-bin): expected KEPT (miss); rc=${rcnb}, said=${snb}, err=${enb}")
endif()
expect_contains("case 2 (without --cache-bin)" "${onb}" "bin ${b2b}/tests/planset/artifact.txt")
message("case 2 (nested BIN-in-SRC -> out-of-tree BIN, --cache-verify, missing --cache-bin): OK")

# ---- 3. Nested SRC inside BIN (longer SRC replaced first) ----
set(c3 "${OUT}/cache3")
set(b3a "${OUT}/nestA")
set(s3a "${OUT}/nestA/src")
set(b3b "${OUT}/nestB/bin")
set(s3b "${OUT}/nestB/src")
file(MAKE_DIRECTORY "${c3}" "${b3a}/tests/golden" "${s3a}" "${b3b}/tests/golden" "${s3b}")
file(WRITE "${s3a}/p.lisp" "${test_lisp}")
file(WRITE "${s3b}/p.lisp" "${test_lisp}")

set(mk3a "${b3a}/ran.txt")
set(mk3b "${b3b}/ran.txt")
execute_process(COMMAND "${CTIL}"
        --set "plan-set=${b3a}/tests/planset" --set "src-dir=${s3a}/sub" --set "ran-marker=${mk3a}"
        --eval --cache "${c3}" --cache-max 0 --cache-bin "${b3a}" --cache-src "${s3a}" "${s3a}/p.lisp"
    OUTPUT_VARIABLE o3a ERROR_VARIABLE e3a RESULT_VARIABLE rc3a)
split_err("${e3a}" e3a_clean s3a_said)
if(NOT rc3a EQUAL 0 OR NOT s3a_said STREQUAL "KEPT")
    message(FATAL_ERROR "case 3 (nestA): rc=${rc3a}, said=${s3a_said}, err=${e3a}")
endif()
execute_process(COMMAND "${CTIL}"
        --set "plan-set=${b3b}/tests/planset" --set "src-dir=${s3b}/sub" --set "ran-marker=${mk3b}"
        --eval --cache "${c3}" --cache-max 0 --cache-bin "${b3b}" --cache-src "${s3b}" "${s3b}/p.lisp"
    OUTPUT_VARIABLE o3b ERROR_VARIABLE e3b RESULT_VARIABLE rc3b)
split_err("${e3b}" e3b_clean s3b_said)
if(NOT rc3b EQUAL 0 OR NOT s3b_said STREQUAL "TAKEN" OR EXISTS "${mk3b}")
    message(FATAL_ERROR "case 3 (nestB): expected TAKEN hit; rc=${rc3b}, said=${s3b_said}, err=${e3b}")
endif()
expect_contains("case 3 (nestB) bin" "${o3b}" "bin ${b3b}/tests/planset/artifact.txt")
expect_contains("case 3 (nestB) src" "${o3b}" "src ${s3b}/sub/data.txt")
expect_not_contains("case 3 (nestB) stdout" "${o3b}" "nestA")
expect_not_contains("case 3 (nestB) stderr" "${e3b_clean}" "nestA")
message("case 3 (nested SRC-in-BIN -> separate BIN/SRC): OK")

# ---- 4. Sibling prefix safety: BIN=sib/b must not mangle sib/b2/file ----
set(c4 "${OUT}/cache4")
set(b4 "${OUT}/sib/b")
set(s4 "${OUT}/sib/src")
file(MAKE_DIRECTORY "${c4}" "${b4}" "${s4}")
file(WRITE "${OUT}/sib/s.lisp" "(format t \"own ~A/x sib ~A2/y~%\" (%setting \"own\") (%setting \"own\"))\n")
execute_process(COMMAND "${CTIL}"
        --set "own=${b4}"
        --eval --cache "${c4}" --cache-max 0 --cache-bin "${b4}" --cache-src "${s4}" "${OUT}/sib/s.lisp"
    OUTPUT_VARIABLE o4a ERROR_VARIABLE e4a RESULT_VARIABLE rc4a)
split_err("${e4a}" e4a_clean s4a_said)
if(NOT rc4a EQUAL 0 OR NOT s4a_said STREQUAL "KEPT")
    message(FATAL_ERROR "case 4 (sib first): rc=${rc4a}, said=${s4a_said}, err=${e4a}")
endif()
file(GLOB runs4 "${c4}/*.run")
file(READ "${runs4}" run4_bytes)
expect_contains("case 4 (sib boundary)" "${run4_bytes}" "own <bin>/x sib ${b4}2/y")
message("case 4 (sibling prefix boundary): OK")

# ---- 5. Binary --cbc output is untouched by path normalisation (byte-for-byte identical) ----
list(GET CORE 0 _core0)
get_filename_component(_core_dir "${_core0}" DIRECTORY)
set(_cbc_core "${_core_dir}/package.lisp" "${_core_dir}/types.lisp" "${_core_dir}/host.lisp")
set(c5 "${OUT}/cache5")
set(b5a "${OUT}/cbc/build-a")
set(b5b "${OUT}/cbc/build-b-longer-name")
set(s5 "${OUT}/cbc/src")
file(MAKE_DIRECTORY "${c5}" "${b5a}" "${b5b}" "${s5}")
file(WRITE "${s5}/prog.lisp" "(in-package :core)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (format t \"cbc-bin ~A/ok~%\" (%setting \"plan-set\")))
(defparameter *s1* \"${b5a}/embedded\")
(defparameter *s2* \"<bin>\")
(define-entry main \"main\" ()
  (+ (char-code (char *s1* 0)) (char-code (char *s2* 0))))
")
execute_process(COMMAND "${CTIL}"
        --set "plan-set=${b5a}/ps"
        --cbc -o "${b5a}/plain.cbc" ${_cbc_core} "${s5}/prog.lisp"
    OUTPUT_VARIABLE o5p ERROR_VARIABLE e5p RESULT_VARIABLE rc5p)
if(NOT rc5p EQUAL 0)
    message(FATAL_ERROR "case 5 (--cbc plain): rc=${rc5p}, err=${e5p}")
endif()
execute_process(COMMAND "${CTIL}"
        --set "plan-set=${b5a}/ps"
        --cbc -o "${b5a}/kept.cbc" --cache "${c5}" --cache-max 0 --cache-bin "${b5a}" --cache-src "${s5}"
        ${_cbc_core} "${s5}/prog.lisp"
    OUTPUT_VARIABLE o5a ERROR_VARIABLE e5a RESULT_VARIABLE rc5a)
split_err("${e5a}" e5a_clean s5a_said)
if(NOT rc5a EQUAL 0 OR NOT s5a_said STREQUAL "KEPT")
    message(FATAL_ERROR "case 5 (--cbc kept): rc=${rc5a}, said=${s5a_said}, err=${e5a}")
endif()
execute_process(COMMAND "${CTIL}"
        --set "plan-set=${b5b}/ps"
        --cbc -o "${b5b}/taken.cbc" --cache "${c5}" --cache-max 0 --cache-bin "${b5b}" --cache-src "${s5}"
        ${_cbc_core} "${s5}/prog.lisp"
    OUTPUT_VARIABLE o5b ERROR_VARIABLE e5b RESULT_VARIABLE rc5b)
split_err("${e5b}" e5b_clean s5b_said)
if(NOT rc5b EQUAL 0 OR NOT s5b_said STREQUAL "TAKEN")
    message(FATAL_ERROR "case 5 (--cbc taken): expected TAKEN hit; rc=${rc5b}, said=${s5b_said}, err=${e5b}")
endif()
expect_contains("case 5 (--cbc stdout restored)" "${o5b}" "cbc-bin ${b5b}/ps/ok")
execute_process(COMMAND "${CMAKE_COMMAND}" -E compare_files "${b5a}/plain.cbc" "${b5b}/taken.cbc"
    RESULT_VARIABLE cmp5)
if(NOT cmp5 EQUAL 0)
    message(FATAL_ERROR "case 5 (--cbc binary): cached .cbc differed from uncached binary!")
endif()
message("case 5 (binary --cbc untouched, stdout restored): OK")

# ---- 6. Relative --cache-src / --cache-bin are ignored and never corrupt emitted C identifiers ----
set(c6 "${OUT}/cache6")
set(d6 "${OUT}/rel")
file(MAKE_DIRECTORY "${c6}" "${d6}")
file(WRITE "${d6}/id.lisp" "(in-package :core)
(defun f (src out)
  (declare (type u32 src out))
  (wrap 32 (+ src out)))
(define-entry main \"main\" ()
  (host-write-udec (f 3 4))
  (host-newline)
  nil)
")
execute_process(COMMAND "${CTIL}" --emit "${d6}/plain.c" ${CORE} "${d6}/id.lisp"
    OUTPUT_VARIABLE o6p ERROR_VARIABLE e6p RESULT_VARIABLE rc6p)
if(NOT rc6p EQUAL 0)
    message(FATAL_ERROR "case 6 (relative plain): rc=${rc6p}, err=${e6p}")
endif()
execute_process(COMMAND "${CTIL}" --emit "${d6}/kept.c" --cache "${c6}" --cache-max 0
        --cache-src src --cache-bin out ${CORE} "${d6}/id.lisp"
    OUTPUT_VARIABLE o6a ERROR_VARIABLE e6a RESULT_VARIABLE rc6a)
split_err("${e6a}" e6a_clean s6a_said)
if(NOT rc6a EQUAL 0 OR NOT s6a_said STREQUAL "KEPT")
    message(FATAL_ERROR "case 6 (relative kept): rc=${rc6a}, said=${s6a_said}, err=${e6a}")
endif()
file(GLOB runs6 "${c6}/*.run")
file(READ "${runs6}" run6_bytes)
expect_not_contains("case 6 .run" "${run6_bytes}" "<src>")
expect_not_contains("case 6 .run" "${run6_bytes}" "<bin>")
execute_process(COMMAND "${CTIL}" --emit "${d6}/taken.c" --cache "${c6}" --cache-max 0
        --cache-src "${OUT}/other-src" --cache-bin "${OUT}/other-bin" ${CORE} "${d6}/id.lisp"
    OUTPUT_VARIABLE o6b ERROR_VARIABLE e6b RESULT_VARIABLE rc6b)
split_err("${e6b}" e6b_clean s6b_said)
if(NOT rc6b EQUAL 0 OR NOT s6b_said STREQUAL "TAKEN")
    message(FATAL_ERROR "case 6 (relative taken): rc=${rc6b}, said=${s6b_said}, err=${e6b}")
endif()
execute_process(COMMAND "${CMAKE_COMMAND}" -E compare_files "${d6}/plain.c" "${d6}/taken.c"
    RESULT_VARIABLE cmp6)
if(NOT cmp6 EQUAL 0)
    message(FATAL_ERROR "case 6 (relative --cache-src/--cache-bin): emitted C was corrupted!")
endif()
message("case 6 (relative --cache-src/--cache-bin ignored, emitted C intact): OK")

# ---- 7. Un-normalised path occurrence (-I<src>/...) records rawpaths and does not poison Tree B ----
set(c7 "${OUT}/cache7")
set(s7a "${OUT}/rawA/src")
set(s7b "${OUT}/rawB/src")
set(b7a "${OUT}/rawA/build")
set(b7b "${OUT}/rawB/build")
file(MAKE_DIRECTORY "${c7}" "${s7a}" "${s7b}" "${b7a}" "${b7b}")
set(raw_lisp "(format t \"flag -I~A/include~%\" (%setting \"inc-root\"))\n")
file(WRITE "${s7a}/u.lisp" "${raw_lisp}")
file(WRITE "${s7b}/u.lisp" "${raw_lisp}")
execute_process(COMMAND "${CTIL}"
        --set "inc-root=${s7a}"
        --eval --cache "${c7}" --cache-max 0 --cache-bin "${b7a}" --cache-src "${s7a}" "${s7a}/u.lisp"
    OUTPUT_VARIABLE o7a ERROR_VARIABLE e7a RESULT_VARIABLE rc7a)
split_err("${e7a}" e7a_clean s7a_said)
if(NOT rc7a EQUAL 0 OR NOT s7a_said STREQUAL "KEPT")
    message(FATAL_ERROR "case 7 (rawA): rc=${rc7a}, said=${s7a_said}, err=${e7a}")
endif()
execute_process(COMMAND "${CTIL}"
        --set "inc-root=${s7b}"
        --eval --cache "${c7}" --cache-max 0 --cache-bin "${b7b}" --cache-src "${s7b}" "${s7b}/u.lisp"
    OUTPUT_VARIABLE o7b ERROR_VARIABLE e7b RESULT_VARIABLE rc7b)
split_err("${e7b}" e7b_clean s7b_said)
if(NOT rc7b EQUAL 0 OR NOT s7b_said STREQUAL "KEPT")
    message(FATAL_ERROR "case 7 (rawB): expected KEPT (miss on rawpaths), got rc=${rc7b}, said=${s7b_said}, out=${o7b}, err=${e7b}")
endif()
expect_contains("case 7 (rawB) stdout" "${o7b}" "flag -I${s7b}/include")
expect_not_contains("case 7 (rawB) stdout" "${o7b}" "rawA")
message("case 7 (un-normalised -I<src>/... isolated via rawpaths, zero poisoning): OK")

# ---- 8. --mux forwards per-job --cache-bin / --cache-src (including cold child fallback) ----
set(c8 "${OUT}/cache8")
set(s8 "${OUT}/mux/src")
set(b8a "${OUT}/mux/build-a")
set(b8b "${OUT}/mux/build-b")
file(MAKE_DIRECTORY "${c8}" "${s8}" "${b8a}" "${b8b}")
file(WRITE "${s8}/shared.lisp" "(defparameter *mux-tag* (%setting \"shared-tag\"))\n")
file(WRITE "${s8}/job1.lisp" "(format t \"mux ~A ~A/out.txt~%\" *mux-tag* (%setting \"plan-set\"))\n")
file(WRITE "${s8}/job2.lisp" "(format t \"mux ~A ~A/out.txt~%\" *mux-tag* (%setting \"plan-set\"))\n")

# Run A via --mux with per-job --cache-bin/--cache-src and a per-job --set override of shared-tag (forces cold fallback)
execute_process(COMMAND "${CTIL}" --workers 2 --mux --cache "${c8}" --cache-max 0
        --shared "${s8}/shared.lisp"
        --job --set "shared-tag=v1" --set "plan-set=${b8a}/ps" --cache-bin "${b8a}" --cache-src "${s8}" --eval "${s8}/job1.lisp"
        --job --set "shared-tag=v2" --set "plan-set=${b8a}/ps" --cache-bin "${b8a}" --cache-src "${s8}" --eval "${s8}/job2.lisp"
    OUTPUT_VARIABLE o8a ERROR_VARIABLE e8a RESULT_VARIABLE rc8a)
if(NOT rc8a EQUAL 0)
    message(FATAL_ERROR "case 8 (--mux build-a): rc=${rc8a}, err=${e8a}")
endif()
expect_contains("case 8 (--mux build-a v1)" "${o8a}" "mux v1 ${b8a}/ps/out.txt")
expect_contains("case 8 (--mux build-a v2)" "${o8a}" "mux v2 ${b8a}/ps/out.txt")

# Run B via --mux with build-b: both jobs must hit the cache (TAKEN) and restore build-b's paths!
execute_process(COMMAND "${CTIL}" --workers 2 --mux --cache "${c8}" --cache-max 0
        --shared "${s8}/shared.lisp"
        --job --set "shared-tag=v1" --set "plan-set=${b8b}/ps" --cache-bin "${b8b}" --cache-src "${s8}" --eval "${s8}/job1.lisp"
        --job --set "shared-tag=v2" --set "plan-set=${b8b}/ps" --cache-bin "${b8b}" --cache-src "${s8}" --eval "${s8}/job2.lisp"
    OUTPUT_VARIABLE o8b ERROR_VARIABLE e8b RESULT_VARIABLE rc8b)
if(NOT rc8b EQUAL 0)
    message(FATAL_ERROR "case 8 (--mux build-b): rc=${rc8b}, err=${e8b}")
endif()
expect_contains("case 8 (--mux build-b hit)" "${e8b}" "ctil: the run cache had this run:")
expect_not_contains("case 8 (--mux build-b no cold)" "${e8b}" "ctil: this run is kept in the run cache:")
expect_contains("case 8 (--mux build-b v1)" "${o8b}" "mux v1 ${b8b}/ps/out.txt")
expect_contains("case 8 (--mux build-b v2)" "${o8b}" "mux v2 ${b8b}/ps/out.txt")
expect_not_contains("case 8 (--mux build-b no leak)" "${o8b}" "build-a")
message("case 8 (--mux per-job --cache-bin/--cache-src + cold fallback + cache hit): OK")
