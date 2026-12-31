#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""a64opt.py OBJECT | --emit-eval ELF OUT.lisp:
  1. OBJECT: verify AArch64 cbcaot codegen invariants on a64opt.o:
     - Constant folding (immediate add/sub, logical bitmasks, shifts, cmp/cmn, cbz/cbnz, wzr/xzr stores)
     - b.cond-over-b inversion (zero b.cond +8; b pairs anywhere in .text)
     - Redundant ubfx 0,32 elimination and single-instruction mul32/shifts (zero redundant ubfx, zero umull)
     - Preservation of necessary 32-bit zero-extensions after 64-bit arithmetic in ops32_and_ubfx.
  2. --emit-eval ELF OUT.lisp: emit a self-contained isa.a64 el0 runner script for a standalone AArch64 ELF."""

import struct
import sys

R_AARCH64_CALL26 = 283


def sections(elf):
    shoff, = struct.unpack_from("<Q", elf, 0x28)
    size, count, shstrndx = struct.unpack_from("<HHH", elf, 0x3A)
    secs = [struct.unpack_from("<IIQQQQIIQQ", elf, shoff + size * k) for k in range(count)]
    return secs, shstrndx


def main():
    path = sys.argv[1]
    elf = open(path, "rb").read()
    secs, shstrndx = sections(elf)

    # Count interpreter fallback calls (aot_rec_step)
    steps = 0
    for _, kind, _, _, off, size, link, _, _, _ in secs:
        if kind != 4:  # SHT_RELA
            continue
        symtab = secs[link]
        names = secs[symtab[6]][4]
        for at in range(off, off + size, 24):
            _, info, _ = struct.unpack_from("<QQq", elf, at)
            name, = struct.unpack_from("<I", elf, symtab[4] + 24 * (info >> 32))
            end = elf.index(b"\0", names + name)
            steps += elf[names + name:end] == b"aot_rec_step" and (info & 0xFFFFFFFF) == R_AARCH64_CALL26

    # Collect .text words
    text = b"".join(elf[off:off + size] for _, kind, flags, _, off, size, *_ in secs if kind == 1 and (flags & 4))
    words = struct.unpack(f"<{len(text) // 4}I", text)

    # 1. b.cond +8 followed by unconditional b
    bcond_over_b = 0
    for i in range(len(words) - 1):
        w0, w1 = words[i], words[i + 1]
        if (w0 & 0xFF000010) == 0x54000000 and ((w0 >> 5) & 0x7FFFF) == 2 and (w1 & 0xFC000000) == 0x14000000:
            bcond_over_b += 1

    # Direct conditional branches (b.cond and cbz/cbnz)
    direct_bcond = sum(1 for w in words if (w & 0xFF000010) == 0x54000000 and ((w >> 5) & 0x7FFFF) != 2)
    cbz_cbnz = sum(1 for w in words if (w & 0x7E000000) == 0x34000000)

    # 2. Immediate ALU/cmp/shift/zero-store forms
    addsub_imm = sum(1 for w in words if (w & 0x1F000000) == 0x11000000)  # ADD/SUB/ADDS/SUBS imm
    cmp_cmn_imm = sum(1 for w in words if (w & 0x3F00001F) == 0x3100001F) # ADDS/SUBS ZR, Rn, #imm
    cmn_imm = sum(1 for w in words if (w & 0x7F00001F) == 0x3100001F)     # ADDS ZR, Rn, #imm (CMN)
    log_imm = sum(1 for w in words if (w & 0x1F800000) == 0x12000000)     # AND/ORR/EOR/ANDS imm
    shift_imm = sum(1 for w in words if (w & 0x5F800000) == 0x13000000)   # SBFM/UBFM (shifts/extends)
    str_zr = sum(
        1 for w in words
        if (w & 0x3FC0001F) == 0x3900001F       # STRB/H/W/X WZR/XZR, [Xn, #uimm]
        or (w & 0x3FE00C1F) == 0x3800001F       # STURB/H/W/X WZR/XZR, [Xn, #simm]
        or (w & 0x3FE00C1F) == 0x3820081F       # STRB/H/W/X WZR/XZR, [Xn, Xm, ...]
    )

    # 3. Redundant ubfx 0,32 and umull checks
    # ubfx Xd, Xn, #0, #32 is 0xD3407C00 | (rn<<5) | rd; ubfx Wd, Wn, #0, #32 is 0x53007C00 | (rn<<5) | rd
    ubfx32_all = sum(1 for w in words if (w & 0xFFFFFC00) in (0xD3407C00, 0x53007C00))
    ubfx32_inplace = sum(
        1 for w in words
        if (w & 0xFFFFFC00) in (0xD3407C00, 0x53007C00) and (w & 31) == ((w >> 5) & 31)
    )
    umull = sum(1 for w in words if (w & 0xFFE0FC00) == 0x9BA07C00)
    mul32 = sum(1 for w in words if (w & 0xFFE0FC00) == 0x1B007C00)

    # Inspect ops32_and_ubfx.cbc specifically: verify LDR S (V=1) + preserved 32-bit zero-extends after 64-bit ops
    ops32_ldr_s = 0
    ops32_zext32 = 0
    text_idx = next((idx for idx, (_, kind, flags, *_) in enumerate(secs) if kind == 1 and (flags & 4)), None)
    text_off = secs[text_idx][4] if text_idx is not None else None
    text_size = secs[text_idx][5] if text_idx is not None else 0
    for _, kind, _, _, off, size, link, _, _, entsize in secs:
        if kind != 2 or text_off is None:  # SHT_SYMTAB
            continue
        names = secs[link][4]
        syms = []
        for at in range(off, off + size, entsize or 24):
            st_name, _, _, st_shndx, st_value, _ = struct.unpack_from("<IBBHQQ", elf, at)
            if st_name == 0 or st_shndx != text_idx:
                continue
            end = elf.index(b"\0", names + st_name)
            syms.append((st_value, elf[names + st_name:end]))
        syms.sort()
        for idx, (val, sym_name) in enumerate(syms):
            if sym_name == b"ops32_and_ubfx.cbc":
                end_val = syms[idx + 1][0] if idx + 1 < len(syms) else text_size
                fn_words = struct.unpack(f"<{(end_val - val) // 4}I", elf[text_off + val:text_off + end_val])
                ops32_ldr_s = sum(
                    1 for w in fn_words
                    if (w & 0xFFC00000) == 0xBD400000
                    or (w & 0xFFE00C00) in (0xBC400000, 0xBC600800)
                )
                ops32_zext32 = sum(
                    1 for w in fn_words
                    if (w & 0xFFFFFC00) in (0xD3407C00, 0x53007C00)
                    or (w & 0xFFE0FFE0) == 0x2A0003E0  # mov Wd, Wm (orr Wd, WZR, Wm)
                )
                break

    print(
        f"a64opt: words={len(words)} steps={steps} bcond_over_b={bcond_over_b} "
        f"bcond={direct_bcond} cbz={cbz_cbnz} addsub_imm={addsub_imm} cmp_imm={cmp_cmn_imm} "
        f"cmn_imm={cmn_imm} log_imm={log_imm} shift_imm={shift_imm} str_zr={str_zr} "
        f"ubfx32={ubfx32_all} (inplace={ubfx32_inplace}) mul32={mul32} umull={umull} "
        f"ops32_ldr_s={ops32_ldr_s} ops32_zext32={ops32_zext32}"
    )

    errors = []
    if steps > 2:
        errors.append(f"unexpected aot_rec_step calls: {steps} (expected <= 2)")
    if bcond_over_b != 0:
        errors.append(f"found {bcond_over_b} b.cond +8; b pairs (expected 0)")
    if direct_bcond < 10:
        errors.append(f"too few direct b.cond branches: {direct_bcond} (expected >= 10)")
    if cbz_cbnz < 3:
        errors.append(f"too few cbz/cbnz zero-compare branches: {cbz_cbnz} (expected >= 3)")
    if cmp_cmn_imm < 10 or cmn_imm < 3:
        errors.append(f"expected immediate cmp/cmn folding (cmp_imm={cmp_cmn_imm}, cmn_imm={cmn_imm})")
    if log_imm < 6:
        errors.append(f"expected immediate bitmask ALU folding (log_imm={log_imm}, expected >= 6)")
    if shift_imm < 10:
        errors.append(f"expected immediate shift folding (shift_imm={shift_imm}, expected >= 10)")
    if str_zr < 5:
        errors.append(f"expected zero-store wzr/xzr folding (str_zr={str_zr}, expected >= 5)")
    if ubfx32_inplace > 2:
        # At most 2 necessary in-place ubfx 0,32 (add64 and fcvtzs64 truncations in ops32_and_ubfx)
        errors.append(f"too many in-place ubfx 0,32 instructions: {ubfx32_inplace} (expected <= 2)")
    if umull != 0:
        errors.append(f"found {umull} umull instructions for mul32 (expected 0)")
    if mul32 < 2:
        errors.append(f"expected single-instruction 32-bit mul (mul32={mul32}, expected >= 2)")
    if ops32_ldr_s < 2:
        errors.append(f"expected 32-bit FP loads (LDR S) in ops32_and_ubfx.cbc (got {ops32_ldr_s})")
    if ops32_zext32 < 2:
        errors.append(f"required 32-bit zero-extensions after 64-bit ops were wrongly eliminated in ops32_and_ubfx.cbc (got {ops32_zext32})")

    if errors:
        sys.exit("a64opt.py FAILED:\n  " + "\n  ".join(errors))


def emit_eval(elf_path, out_path):
    elf = open(elf_path, "rb").read()
    e_entry, e_phoff = struct.unpack_from("<QQ", elf, 24)
    e_phentsize, e_phnum = struct.unpack_from("<HH", elf, 54)
    segs = []
    for i in range(e_phnum):
        p_type, _, p_off, p_vaddr, _, p_filesz, p_memsz, _ = struct.unpack_from(
            "<IIQQQQQQ", elf, e_phoff + i * e_phentsize
        )
        if p_type == 1 and p_filesz > 0:
            segs.append((p_vaddr, elf[p_off:p_off + p_filesz]))

    lines = [
        "(in-package :isa.a64)",
        "(defvar *a64opt-cpu* (make-a64))",
        "(defun a64opt-run-elf ()",
        "  (let ((cpu *a64opt-cpu*))",
        "    (host-wmem-reserve 39)",
    ]
    for vaddr, data in segs:
        pad = (-len(data)) & 3
        words = struct.unpack(f"<{(len(data) + pad) // 4}I", data + b"\0" * pad)
        lines.append("    (let ((v (vector " + " ".join(f"#x{w:08x}" for w in words) + ")))")
        lines.append(f"      (dotimes (i (length v)) (with-isa (a64) (set-mem 32 (+ #x{vaddr:x} (* 4 i)) (aref v i)))))")
    lines.extend([
        "    (setf (aref (a64-x cpu) 31) #x04000000)",
        f"    (setf (a64-pc cpu) #x{e_entry:x})",
        "    (let ((steps 0) (done nil) (rc 99))",
        "      (loop while (and (not done) (< steps 500000)) do",
        "        (a64-step cpu)",
        "        (setq steps (+ steps 1))",
        "        (let ((exc (a64-exc cpu)))",
        "          (when (/= exc 0)",
        "            (cond",
        "              ((= exc +exc-syscall+)",
        "               (let ((nr (aref (a64-x cpu) 8))",
        "                     (a0 (aref (a64-x cpu) 0))",
        "                     (a1 (aref (a64-x cpu) 1))",
        "                     (a2 (aref (a64-x cpu) 2)))",
        "                 (cond",
        "                   ((= nr 64)",
        "                    (dotimes (k a2)",
        "                      (with-isa (a64) (write-char (code-char (mem 8 (+ a1 k))))))",
        "                    (setf (aref (a64-x cpu) 0) a2",
        "                          (a64-exc cpu) 0",
        "                          (a64-pc cpu) (wrap 64 (+ (a64-pc cpu) 4))))",
        "                   ((or (= nr 93) (= nr 94))",
        "                    (setq rc a0 done t))",
        "                   (t",
        "                    (error \"a64opt-run-elf: unhandled syscall ~D\" nr)))))",
        "              (t",
        "               (error \"a64opt-run-elf: exception ~D at pc #x~X\" exc (a64-pc cpu)))))))",
        "      (when (or (not done) (/= rc 0))",
        "        (error \"a64opt-run-elf: failed done=~A rc=~D steps=~D\" done rc steps)))))",
        "(a64opt-run-elf)",
    ])
    with open(out_path, "w", encoding="utf-8") as f:
        f.write("\n".join(lines) + "\n")


if __name__ == "__main__":
    if len(sys.argv) == 4 and sys.argv[1] == "--emit-eval":
        emit_eval(sys.argv[2], sys.argv[3])
    else:
        main()
