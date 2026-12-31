# SPDX-License-Identifier: GPL-3.0-or-later
# Native pure-C99 .tar.xz / .tar unpacking in tools/gui/cmk.c (tarxz.c) with PATH="" (zero external tar or xz):
#   - CMake-generated .tar.xz (CRC64, nested dirs, empty file, multi-chunk file)
#   - XZ checks NONE, CRC32, CRC64, SHA-256; small 4 KiB dictionary wrap; mixed uncompressed+LZMA2 chunks;
#     concatenated multi-stream XZ with stream padding; PAX & GNU long filenames; plain uncompressed .tar
#   - Negative cases: corrupt stream header CRC32, corrupt block CRC32/CRC64/SHA-256, corrupt footer CRC32,
#     path traversal (../, sub/../../, /abs), symlink, hardlink, and non-archive garbage.
# cmake -DBUILDER=<xmbtools> -DOUT=<dir> -P tarxz.cmake
cmake_minimum_required(VERSION 3.28)
find_package(Python3 REQUIRED COMPONENTS Interpreter)

file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}/src/sub" "${OUT}/archives")

# 1. Real .tar.xz built by CMake itself (libarchive + liblzma default CRC64)
file(WRITE "${OUT}/src/a-plan.lisp" "(((ISA.M::ADD (1 ((:CALL ISA.M::F \"f\" 16))))))\n")
file(WRITE "${OUT}/src/b-2.lisp" "(((ISA.M::SUB (2 ((:CALL ISA.M::G \"g\" 32))))))\n")
file(WRITE "${OUT}/src/empty.lisp" "")
file(WRITE "${OUT}/src/sub/nested.lisp" "(((ISA.M::MUL (3 ((:CALL ISA.M::H \"h\" 64))))))\n")

# Generate a >128 KiB mixed repetitive + pseudo-random file for multi-chunk LZMA2 coverage
set(gen_py "${OUT}/gen.py")
file(WRITE "${gen_py}" [=[
import hashlib, io, lzma, os, random, struct, sys, tarfile

out = sys.argv[1]
src = os.path.join(out, "src")
arc = os.path.join(out, "archives")

rng = random.Random(0x58535045)
big = bytearray()
for i in range(64):
    big += f"(defplan p-{i:04d} :cost {i * 7} :ops (add sub mul xor))\n".encode() * 20
    big += bytes(rng.getrandbits(8) for _ in range(1024))
with open(os.path.join(src, "big-plan.lisp"), "wb") as f:
    f.write(big)

def make_tar_bytes(entries, fmt=tarfile.USTAR_FORMAT):
    buf = io.BytesIO()
    with tarfile.open(fileobj=buf, mode="w", format=fmt) as tf:
        for kind, name, data in entries:
            ti = tarfile.TarInfo(name=name)
            if kind == "file":
                ti.type = tarfile.REGTYPE
                ti.size = len(data)
                ti.mode = 0o644
                tf.addfile(ti, io.BytesIO(data))
            elif kind == "dir":
                ti.type = tarfile.DIRTYPE
                ti.mode = 0o755
                tf.addfile(ti)
            elif kind == "symlink":
                ti.type = tarfile.SYMTYPE
                ti.linkname = data
                tf.addfile(ti)
            elif kind == "hardlink":
                ti.type = tarfile.LNKTYPE
                ti.linkname = data
                tf.addfile(ti)
    return buf.getvalue()

# Plain tar + XZ check variants (NONE, CRC32, CRC64, SHA256) with tiny 4 KiB dict forcing ring wrap
# and random data forcing LZMA2 uncompressed chunks
wrap_payload = (b"alpha-beta-gamma-0123456789\n" * 400) + bytes(rng.getrandbits(8) for _ in range(24576)) + (b"tail-repeat-" * 500)
base_entries = [
    ("dir", "dir", b""),
    ("file", "dir/wrap.lisp", wrap_payload),
    ("file", "plain.lisp", b"(plan ok)\n"),
]
plain_tar = make_tar_bytes(base_entries, tarfile.USTAR_FORMAT)
with open(os.path.join(arc, "plain.tar"), "wb") as f:
    f.write(plain_tar)

filters_4k = [{"id": lzma.FILTER_LZMA2, "dict_size": 4096, "preset": 1}]
for cname, cid in [("none", lzma.CHECK_NONE), ("crc32", lzma.CHECK_CRC32),
                   ("crc64", lzma.CHECK_CRC64), ("sha256", lzma.CHECK_SHA256)]:
    xz = lzma.compress(plain_tar, format=lzma.FORMAT_XZ, check=cid, filters=filters_4k)
    with open(os.path.join(arc, f"chk-{cname}.tar.xz"), "wb") as f:
        f.write(xz)

# Concatenated two-stream XZ with 8 bytes of zero stream padding
half = len(plain_tar) // 2
s1 = lzma.compress(plain_tar[:half], format=lzma.FORMAT_XZ, check=lzma.CHECK_CRC64, filters=filters_4k)
s2 = lzma.compress(plain_tar[half:], format=lzma.FORMAT_XZ, check=lzma.CHECK_CRC32, filters=filters_4k)
with open(os.path.join(arc, "concat.tar.xz"), "wb") as f:
    f.write(s1 + b"\x00\x00\x00\x00\x00\x00\x00\x00" + s2)

# PAX and GNU long filenames (> 120 chars)
long_name = "longdir/" + ("plan_" * 26) + "tail.lisp"
assert len(long_name) > 120
for label, fmt in [("pax", tarfile.PAX_FORMAT), ("gnu", tarfile.GNU_FORMAT)]:
    tb = make_tar_bytes([("file", long_name, b"(long-ok)\n")], fmt)
    with open(os.path.join(arc, f"{label}.tar.xz"), "wb") as f:
        f.write(lzma.compress(tb, format=lzma.FORMAT_XZ, check=lzma.CHECK_CRC64))

# Negative: corrupt stream header CRC32 (byte 10)
good_crc64 = open(os.path.join(arc, "chk-crc64.tar.xz"), "rb").read()
bad_hdr = bytearray(good_crc64)
bad_hdr[10] ^= 0x01
with open(os.path.join(arc, "bad-hdr-crc.tar.xz"), "wb") as f:
    f.write(bad_hdr)

# Negative: corrupt footer CRC32 (12 bytes from end)
bad_ftr = bytearray(good_crc64)
bad_ftr[-11] ^= 0x01
with open(os.path.join(arc, "bad-ftr-crc.tar.xz"), "wb") as f:
    f.write(bad_ftr)

# Negative: corrupt block check for CRC32, CRC64, SHA-256
# In a single-block XZ stream: [StreamHdr 12][Block][Index][StreamFooter 12]
# Backward size in footer bytes [-8:-4] gives exact index size = (backward_size + 1) * 4,
# so the block check ends immediately before Index at len(data) - 12 - index_size.
for cname in ("crc32", "crc64", "sha256"):
    raw = bytearray(open(os.path.join(arc, f"chk-{cname}.tar.xz"), "rb").read())
    bwd = struct.unpack("<I", raw[-8:-4])[0]
    idx_size = (bwd + 1) * 4
    chk_end = len(raw) - 12 - idx_size
    raw[chk_end - 1] ^= 0x80
    with open(os.path.join(arc, f"bad-blk-{cname}.tar.xz"), "wb") as f:
        f.write(raw)

# Negative: path traversal (../escape.txt, sub/../../escape.txt, /abs/escape.txt)
for label, bad_path in [("dotdot", "../escape.txt"),
                        ("nested-dotdot", "sub/../../escape.txt"),
                        ("abs", "/tmp/xspe-tarxz-abs-escape.txt")]:
    tb = make_tar_bytes([("file", bad_path, b"evil\n")], tarfile.PAX_FORMAT)
    with open(os.path.join(arc, f"evil-{label}.tar.xz"), "wb") as f:
        f.write(lzma.compress(tb, format=lzma.FORMAT_XZ, check=lzma.CHECK_CRC64))

# Negative: symlink and hardlink entries
tb_sym = make_tar_bytes([("symlink", "link.lisp", "/etc/passwd")], tarfile.USTAR_FORMAT)
with open(os.path.join(arc, "evil-symlink.tar.xz"), "wb") as f:
    f.write(lzma.compress(tb_sym, format=lzma.FORMAT_XZ, check=lzma.CHECK_CRC64))

tb_hln = make_tar_bytes([("file", "a.lisp", b"hi\n"), ("hardlink", "b.lisp", "a.lisp")], tarfile.USTAR_FORMAT)
with open(os.path.join(arc, "evil-hardlink.tar.xz"), "wb") as f:
    f.write(lzma.compress(tb_hln, format=lzma.FORMAT_XZ, check=lzma.CHECK_CRC64))

# Negative: non-archive garbage
with open(os.path.join(arc, "garbage.tar.xz"), "wb") as f:
    f.write(b"no archive\n")

# Record expected SHA-256 of wrap.lisp for CMake verification
with open(os.path.join(out, "wrap.sha256"), "w") as f:
    f.write(hashlib.sha256(wrap_payload).hexdigest())
]=])

execute_process(COMMAND "${Python3_EXECUTABLE}" "${gen_py}" "${OUT}"
    RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "gen.py failed (${rc}):\n${out}\n${err}")
endif()

set(cmake_arc "${OUT}/archives/cmake-set.tar.xz")
execute_process(
    COMMAND "${CMAKE_COMMAND}" -E tar cJf "${cmake_arc}" a-plan.lisp b-2.lisp big-plan.lisp empty.lisp sub/nested.lisp
    WORKING_DIRECTORY "${OUT}/src"
    RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cmake -E tar cJf failed (${rc}):\n${out}\n${err}")
endif()

# Helper: run BUILDER -E tar <op> <archive> with PATH="" (zero external tar or xz!)
function(run_tar op archive workdir out_rc out_stdout out_stderr)
    execute_process(
        COMMAND "${CMAKE_COMMAND}" -E env "PATH=" "${BUILDER}" -E tar "${op}" "${archive}"
        WORKING_DIRECTORY "${workdir}"
        RESULT_VARIABLE _rc
        OUTPUT_VARIABLE _out
        ERROR_VARIABLE _err)
    set(${out_rc} "${_rc}" PARENT_SCOPE)
    set(${out_stdout} "${_out}" PARENT_SCOPE)
    set(${out_stderr} "${_err}" PARENT_SCOPE)
endfunction()

# Check 1: CMake-created .tar.xz with PATH=""
run_tar(tf "${cmake_arc}" "${OUT}" rc out err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "tar tf on cmake-set.tar.xz failed (${rc}):\n${err}")
endif()
string(REPLACE "\r\n" "\n" out "${out}")
set(want_tf "a-plan.lisp\nb-2.lisp\nbig-plan.lisp\nempty.lisp\nsub/nested.lisp\n")
if(NOT out STREQUAL want_tf)
    message(FATAL_ERROR "tar tf mismatch:\n--- want\n${want_tf}--- got\n${out}")
endif()

file(MAKE_DIRECTORY "${OUT}/extract-cmake")
run_tar(xf "${cmake_arc}" "${OUT}/extract-cmake" rc out err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "tar xf on cmake-set.tar.xz failed (${rc}):\n${err}")
endif()
foreach(rel a-plan.lisp b-2.lisp big-plan.lisp empty.lisp sub/nested.lisp)
    file(SHA256 "${OUT}/src/${rel}" want_h)
    file(SHA256 "${OUT}/extract-cmake/${rel}" got_h)
    if(NOT got_h STREQUAL want_h)
        message(FATAL_ERROR "SHA-256 mismatch on ${rel}: got ${got_h}, want ${want_h}")
    endif()
endforeach()

# Check 2: plain .tar, all 4 XZ check types (NONE/CRC32/CRC64/SHA-256), and concatenated XZ stream
file(READ "${OUT}/wrap.sha256" want_wrap_sha)
string(STRIP "${want_wrap_sha}" want_wrap_sha)
foreach(name plain.tar chk-none.tar.xz chk-crc32.tar.xz chk-crc64.tar.xz chk-sha256.tar.xz concat.tar.xz)
    set(a "${OUT}/archives/${name}")
    run_tar(tf "${a}" "${OUT}" rc out err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "tar tf on ${name} failed (${rc}):\n${err}")
    endif()
    string(FIND "${out}" "dir/wrap.lisp" at)
    if(at LESS 0)
        message(FATAL_ERROR "tar tf on ${name} missing dir/wrap.lisp:\n${out}")
    endif()
    set(d "${OUT}/ext-${name}")
    file(MAKE_DIRECTORY "${d}")
    run_tar(xf "${a}" "${d}" rc out err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "tar xf on ${name} failed (${rc}):\n${err}")
    endif()
    file(SHA256 "${d}/dir/wrap.lisp" got_h)
    if(NOT got_h STREQUAL want_wrap_sha)
        message(FATAL_ERROR "${name}: dir/wrap.lisp SHA-256 mismatch: ${got_h} != ${want_wrap_sha}")
    endif()
    file(READ "${d}/plain.lisp" got_p)
    if(NOT got_p STREQUAL "(plan ok)\n")
        message(FATAL_ERROR "${name}: plain.lisp content mismatch: ${got_p}")
    endif()
endforeach()

# Check 3: PAX and GNU long filenames (> 120 chars)
set(long_rel "longdir/plan_plan_plan_plan_plan_plan_plan_plan_plan_plan_plan_plan_plan_plan_plan_plan_plan_plan_plan_plan_plan_plan_plan_plan_plan_plan_tail.lisp")
foreach(fmt pax gnu)
    set(a "${OUT}/archives/${fmt}.tar.xz")
    run_tar(tf "${a}" "${OUT}" rc out err)
    string(REPLACE "\r\n" "\n" out "${out}")
    if(NOT rc EQUAL 0 OR NOT out STREQUAL "${long_rel}\n")
        message(FATAL_ERROR "${fmt} long name tar tf failed (${rc}):\n${out}\n${err}")
    endif()
    set(d "${OUT}/ext-${fmt}")
    file(MAKE_DIRECTORY "${d}")
    run_tar(xf "${a}" "${d}" rc out err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${fmt} long name tar xf failed (${rc}):\n${err}")
    endif()
    file(READ "${d}/${long_rel}" got_l)
    if(NOT got_l STREQUAL "(long-ok)\n")
        message(FATAL_ERROR "${fmt} long name content mismatch: ${got_l}")
    endif()
endforeach()

# Check 4: Negative tests - corrupt CRCs / SHA-256 / garbage must fail on both tf and xf
foreach(bad bad-hdr-crc.tar.xz bad-ftr-crc.tar.xz bad-blk-crc32.tar.xz bad-blk-crc64.tar.xz bad-blk-sha256.tar.xz garbage.tar.xz)
    set(a "${OUT}/archives/${bad}")
    run_tar(tf "${a}" "${OUT}" rc out err)
    if(rc EQUAL 0)
        message(FATAL_ERROR "tar tf unexpectedly succeeded on corrupt archive ${bad}")
    endif()
    set(d "${OUT}/ext-${bad}")
    file(MAKE_DIRECTORY "${d}")
    run_tar(xf "${a}" "${d}" rc out err)
    if(rc EQUAL 0)
        message(FATAL_ERROR "tar xf unexpectedly succeeded on corrupt archive ${bad}")
    endif()
endforeach()

# Check 5: Negative tests - path traversal and symlinks/hardlinks must fail on xf and write nothing outside
foreach(evil evil-dotdot.tar.xz evil-nested-dotdot.tar.xz evil-abs.tar.xz evil-symlink.tar.xz evil-hardlink.tar.xz)
    set(a "${OUT}/archives/${evil}")
    set(parent "${OUT}/sandbox-${evil}")
    set(d "${parent}/work")
    file(MAKE_DIRECTORY "${d}")
    run_tar(xf "${a}" "${d}" rc out err)
    if(rc EQUAL 0)
        message(FATAL_ERROR "tar xf unexpectedly accepted unsafe archive ${evil}")
    endif()
    if(EXISTS "${parent}/escape.txt" OR EXISTS "${OUT}/escape.txt" OR EXISTS "/tmp/xspe-tarxz-abs-escape.txt")
        message(FATAL_ERROR "tar xf wrote escaped file for ${evil}")
    endif()
    if(IS_SYMLINK "${d}/link.lisp" OR EXISTS "${d}/b.lisp")
        message(FATAL_ERROR "tar xf created forbidden link for ${evil}")
    endif()
endforeach()

message(STATUS "gui_builder_tarxz OK: native pure-C99 tar.xz/tar tf+xf verified with PATH=''")
