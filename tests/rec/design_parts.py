#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""design_parts.py - Condition 3 per-processor gate for #6703 ("The design's second half").

Reads the repository's own machine/ISA/recompiler declarations (never a hardcoded processor list)
to discover every recompiled guest processor family, determines which parts of the #6703 table
apply to each processor, and verifies every active (part, guest) pair by translating small
synthetic programs through `ctil --eval` (no kit build, no C compile, no title run).

Missing (part, guest) pairs are tracked in the shrinking-only allowlist
`tests/rec/design-parts-left.txt` (exact ratchet discipline of tools/ci/check-no-hardcode.py):
  - RED if an active (unlisted) guest processor fails its live translation proof;
  - RED if a new guest processor is declared without passing or being explicitly listed;
  - RED if a listed guest now passes (forces shrinking design-parts-left.txt).

Usage:
  design_parts.py [--root ROOT] [--ctil PATH] [--manifest JSON] [--part PART] [--update]
"""

from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
import sys
import tempfile
from pathlib import Path

LEFT_REL = 'tests/rec/design-parts-left.txt'

XSPE_REC_RE = re.compile(r'XSPE_MACHINE_REC\s+([^)\n#]+)')
STANDALONE_REC_RE = re.compile(r'\(define-rec-emitters\s+:([a-z0-9_-]+)', re.I)
ROLE_FLAGS_RE = re.compile(r':role\s+:flags\b', re.I)
LIVE_FLAGS_RE = re.compile(r':live-flags\b', re.I)
PREFIX_EXIT_RE = re.compile(r'\(define-rec-prefix-(?:run|exit)\b', re.I)
FIELDS_BACKWARD_RE = re.compile(r'\(define-rec-fields-backward\b|\(define-rec-sets-guest\b|\(define-rec-guest\b', re.I)
EXIT_1HOP_RE = re.compile(r'define-rec-flag-exit-1hop|rec-fields-exit-live', re.I)

# Map a discovered XSPE_MACHINE_REC / src/rec guest family name to its src/isa/ subdirectory.
# Only families whose ISA directory name differs from the family name need a mapping; any new
# family under src/isa/<family>/ is discovered automatically without editing this table.
ISA_DIR_ALIASES = {
    'a32': 'arm/a32',
    'a64': 'arm/a64',
}


def strip_lisp_comments(text: str) -> str:
    out = []
    for line in text.splitlines():
        if ';' in line:
            in_str = False
            esc = False
            cut = len(line)
            for idx, ch in enumerate(line):
                if in_str:
                    if esc:
                        esc = False
                    elif ch == '\\':
                        esc = True
                    elif ch == '"':
                        in_str = False
                elif ch == '"':
                    in_str = True
                elif ch == ';':
                    cut = idx
                    break
            line = line[:cut]
        out.append(line)
    return '\n'.join(out)


def discover_guests(root: Path) -> dict[str, dict]:
    """Discover every recompiler guest family from machine.cmake and src/rec/*.lisp declarations."""
    guests: dict[str, dict] = {}

    for mc in sorted((root / 'src' / 'sys').rglob('machine.cmake')):
        text = mc.read_text(encoding='utf-8', errors='replace')
        for raw_line in text.splitlines():
            line = raw_line.split('#', 1)[0]
            m = XSPE_REC_RE.search(line)
            if not m:
                continue
            for tok in m.group(1).strip().strip('"').split():
                g = tok.strip().lower()
                if not g or g.startswith('$'):
                    continue
                guests.setdefault(g, {'sources': set()})['sources'].add(
                    str(mc.relative_to(root)).replace(os.sep, '/')
                )

    # Also discover standalone secondary recompilers in src/rec/*.lisp (e.g. vu.lisp)
    rec_dir = root / 'src' / 'rec'
    for lf in sorted(rec_dir.glob('*.lisp')):
        stem = lf.stem.lower()
        if stem in guests:
            continue
        isa_candidate = root / 'src' / 'isa' / stem
        if not isa_candidate.is_dir():
            continue
        text = strip_lisp_comments(lf.read_text(encoding='utf-8', errors='replace'))
        if STANDALONE_REC_RE.search(text):
            guests.setdefault(stem, {'sources': set()})['sources'].add(
                str(lf.relative_to(root)).replace(os.sep, '/')
            )

    for g, info in guests.items():
        isa_rel = ISA_DIR_ALIASES.get(g, g)
        isa_dir = root / 'src' / 'isa' / isa_rel
        rec_file = root / 'src' / 'rec' / f'{g}.lisp'

        isa_text = ''
        if isa_dir.is_dir():
            for lf in sorted(isa_dir.rglob('*.lisp')):
                isa_text += '\n' + strip_lisp_comments(lf.read_text(encoding='utf-8', errors='replace'))

        rec_text = ''
        if rec_file.is_file():
            rec_text = strip_lisp_comments(rec_file.read_text(encoding='utf-8', errors='replace'))

        has_role_flags = bool(ROLE_FLAGS_RE.search(isa_text))
        has_live_flags = bool(LIVE_FLAGS_RE.search(isa_text) or LIVE_FLAGS_RE.search(rec_text))
        has_custom_dead = '*rec-dead-fields*' in rec_text
        uses_prefix_exit = bool(PREFIX_EXIT_RE.search(rec_text))
        # m68k declares define-rec-prefix-run inside define-rec-m68k-machine (in src/rec/m68k.lisp)
        has_backward = bool(FIELDS_BACKWARD_RE.search(rec_text)) or has_custom_dead
        has_1hop_decl = bool(EXIT_1HOP_RE.search(rec_text)) or bool(
            re.search(r'\(define-rec-(?:sets-)?guest\b', rec_text, re.I)
        )

        info.update({
            'isa_dir': str(isa_dir.relative_to(root)).replace(os.sep, '/') if isa_dir.is_dir() else None,
            'rec_file': str(rec_file.relative_to(root)).replace(os.sep, '/') if rec_file.is_file() else None,
            'has_flags': has_role_flags or has_live_flags or has_custom_dead,
            'uses_prefix_exit': uses_prefix_exit,
            'has_backward_decl': has_backward,
            'has_1hop_decl': has_1hop_decl,
        })

    return guests


def read_allowlist(root: Path) -> dict[tuple[str, str], str]:
    path = root / LEFT_REL
    entries: dict[tuple[str, str], str] = {}
    if not path.is_file():
        return entries
    for lineno, raw in enumerate(path.read_text(encoding='utf-8').splitlines(), 1):
        code, _, comment = raw.partition('#')
        s = code.strip()
        if not s:
            continue
        parts = s.split()
        if len(parts) != 2:
            raise ValueError(f'{LEFT_REL}:{lineno}: expected "PART GUEST", got {raw!r}')
        key = (parts[0], parts[1])
        if key in entries:
            raise ValueError(f'{LEFT_REL}:{lineno}: duplicate entry {key}')
        entries[key] = comment.strip()
    return entries


def write_allowlist(root: Path, entries: dict[tuple[str, str], str]) -> None:
    path = root / LEFT_REL
    lines = [
        '# Shrinking allowlist for #6703 design parts across all guest processors (tests/rec/design_parts.py).',
        '# Format: PART GUEST # reason',
        '# Entries may only shrink: the test fails if an unlisted guest lacks a part, if a part that was on',
        '# regresses, or if a listed guest now passes (remove its line or run design_parts.py --update).',
    ]
    for (part, guest) in sorted(entries):
        reason = entries[(part, guest)]
        suffix = f' # {reason}' if reason else ''
        lines.append(f'{part} {guest}{suffix}')
    path.write_text('\n'.join(lines) + '\n', encoding='utf-8', newline='\n')


# ---- Live ctil --eval probe programs (dead-state: intra-block + 1-hop past exit + live-out) ----

A64_DEAD_STATE_PLANS = r'''
(in-package :isel)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *dp-a64-plans*
    (car (auto-pair-plans "design-parts a64 -> x86-64" 'isa.a64::a64 (isel-host :x86)
                          :names '("ADDS-ADDSUB-IMM-32" "B-UNCOND" "B-COND" "CSEL-32")
                          :strategy :best :narrow-scalar t)))
  (defun a64-x86-tilings () *dp-a64-plans*))
'''

A64_DEAD_STATE_PROBE = r'''
(in-package :rec)
(defconstant +dp-org+ #x8000000)
(let ((ok t))
  ;; 1. Intra-block overwrite: adds w0,w1,#1; adds w2,w3,#2; b .
  (rec-reset)
  (setq *rec-field-dead* 0)
  (wmem-write 32 +dp-org+ #x31000420)
  (wmem-write 32 (+ +dp-org+ 4) #x31000862)
  (wmem-write 32 (+ +dp-org+ 8) #x14000000)
  (rec-translate +dp-org+)
  (unless (and (= (aref *rec-dead-fields-at* 0) #xF) (> *rec-field-dead* 0))
    (format t "FAIL a64 intra-block dead=~X field-dead=~D~%" (aref *rec-dead-fields-at* 0) *rec-field-dead*)
    (setq ok nil))

  ;; 2. 1-hop past-exit overwrite: adds w0,w1,#1; b +0x20 -> adds w2,w3,#2; b .
  (rec-reset)
  (setq *rec-field-dead* 0)
  (wmem-write 32 +dp-org+ #x31000420)
  (wmem-write 32 (+ +dp-org+ 4) #x14000007) ; +4 + 28 = +0x20
  (wmem-write 32 (+ +dp-org+ #x20) #x31000862)
  (wmem-write 32 (+ +dp-org+ #x24) #x14000000)
  (rec-translate +dp-org+)
  (unless (and (= (aref *rec-dead-fields-at* 0) #xF) (> *rec-field-dead* 0) (/= *rec-blk-tr-span* 0))
    (format t "FAIL a64 1-hop dead=~X field-dead=~D span=~X~%" (aref *rec-dead-fields-at* 0) *rec-field-dead* *rec-blk-tr-span*)
    (setq ok nil))

  ;; 3. Live-out reader in 1-hop successor: adds w0,w1,#1; b +0x20 -> csel w4,w5,w6,eq; b .
  (rec-reset)
  (wmem-write 32 +dp-org+ #x31000420)
  (wmem-write 32 (+ +dp-org+ 4) #x14000007)
  (wmem-write 32 (+ +dp-org+ #x20) #x1A8600A4) ; csel w4, w5, w6, eq (reads Z = bit 2)
  (wmem-write 32 (+ +dp-org+ #x24) #x14000000)
  (rec-translate +dp-org+)
  (unless (= (logand (aref *rec-dead-fields-at* 0) 4) 0)
    (format t "FAIL a64 live-out dead=~X (Z must stay live)~%" (aref *rec-dead-fields-at* 0))
    (setq ok nil))

  (if ok
      (format t "PASS dead-state a64~%")
      (host-exit-status 1)))
'''

PPC_DEAD_STATE_PLANS = r'''
(in-package :isel)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *dp-ppc-plans*
    (car (auto-pair-plans "design-parts ppc -> x86-64" 'isa.ppc::ppu (isel-host :x86)
                          :names '(isa.ppc::cmpi isa.ppc::b isa.ppc::bc)
                          :strategy :best :narrow-scalar t)))
  (defun ppu-x86-tilings () *dp-ppc-plans*))
'''

PPC_DEAD_STATE_PROBE = r'''
(in-package :rec)
(defun lv2-syscall (cpu) (declare (type ppu cpu) (ignore cpu)) nil)
(defun hle-trap (cpu index) (declare (type ppu cpu) (ignore index)) (setf (ppu-npc cpu) (ppu-lr cpu)))
(defconstant +dp-org+ #x10000)
(let ((ok t))
  ;; 1. Intra-block overwrite: cmpwi cr0,r3,0; cmpwi cr0,r4,1; b .
  (rec-reset)
  (setq *rec-field-dead* 0)
  (mem-write 32 +dp-org+ #x2C030000 :be)
  (mem-write 32 (+ +dp-org+ 4) #x2C040001 :be)
  (mem-write 32 (+ +dp-org+ 8) #x48000000 :be)
  (rec-translate +dp-org+)
  (unless (and (= (logand (aref *rec-dead-fields-at* 0) #xF0000000) #xF0000000) (> *rec-field-dead* 0))
    (format t "FAIL ppc intra-block dead=~X field-dead=~D~%" (aref *rec-dead-fields-at* 0) *rec-field-dead*)
    (setq ok nil))

  ;; 2. 1-hop past-exit overwrite: cmpwi cr0,r3,0; b +0x1C (+0x20) -> cmpwi cr0,r4,1; b .
  (rec-reset)
  (setq *rec-field-dead* 0)
  (mem-write 32 +dp-org+ #x2C030000 :be)
  (mem-write 32 (+ +dp-org+ 4) #x4800001C :be) ; +4 + 0x1C = +0x20
  (mem-write 32 (+ +dp-org+ #x20) #x2C040001 :be)
  (mem-write 32 (+ +dp-org+ #x24) #x48000000 :be)
  (rec-translate +dp-org+)
  (unless (and (= (logand (aref *rec-dead-fields-at* 0) #xF0000000) #xF0000000)
               (> *rec-field-dead* 0) (/= *rec-blk-tr-span* 0))
    (format t "FAIL ppc 1-hop dead=~X field-dead=~D span=~X~%" (aref *rec-dead-fields-at* 0) *rec-field-dead* *rec-blk-tr-span*)
    (setq ok nil))

  ;; 3. Live-out reader in 1-hop successor: cmpwi cr0,r3,0; b +0x1C -> beq +8; b .
  (rec-reset)
  (mem-write 32 +dp-org+ #x2C030000 :be)
  (mem-write 32 (+ +dp-org+ 4) #x4800001C :be)
  (mem-write 32 (+ +dp-org+ #x20) #x41820008 :be) ; beq +8 (reads CR0.EQ = bit 29 = #x20000000)
  (mem-write 32 (+ +dp-org+ #x24) #x48000000 :be)
  (rec-translate +dp-org+)
  (unless (= (logand (aref *rec-dead-fields-at* 0) #x20000000) 0)
    (format t "FAIL ppc live-out dead=~X (CR0.EQ must stay live)~%" (aref *rec-dead-fields-at* 0))
    (setq ok nil))

  (if ok
      (format t "PASS dead-state ppc~%")
      (host-exit-status 1)))
'''

A32_DEAD_STATE_PLANS = r'''
(in-package :isel)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *dp-a32-plans*
    (car (auto-pair-plans "design-parts a32 -> x86-64" 'isa.a32::a32 (isel-host :x86)
                          :names '(isa.a32::cmp-i-a1 isa.a32::add-i-a1 isa.a32::b-a1)
                          :strategy :best :narrow-scalar t)))
  (defun a32-x86-tilings () *dp-a32-plans*)
  (defun t16-x86-tilings () nil)
  (defun t32-x86-tilings () nil))
'''

A32_DEAD_STATE_PROBE = r'''
(in-package :rec)
(defconstant +dp-org+ #x10000)
(let ((ok t))
  ;; 1. Intra-block overwrite: cmp r0,#1; cmp r0,#2; b .
  (rec-reset)
  (setq *rec-field-dead* 0)
  (mem-write 32 +dp-org+ #xE3500001 :le)
  (mem-write 32 (+ +dp-org+ 4) #xE3500002 :le)
  (mem-write 32 (+ +dp-org+ 8) #xEAFFFFFE :le)
  (rec-translate-key +dp-org+ +dp-org+)
  (unless (and (= (logand (aref *rec-dead-fields-at* 0) #xF0000000) #xF0000000) (> *rec-field-dead* 0))
    (format t "FAIL a32 intra-block dead=~X field-dead=~D~%" (aref *rec-dead-fields-at* 0) *rec-field-dead*)
    (setq ok nil))

  ;; 2. 1-hop past-exit overwrite: cmp r0,#1; b +0x20 -> cmp r0,#2; b .
  ;; At +4, ARM PC = +4 + 8 = +12; imm24=5 -> +12 + 20 = +32 (+0x20)
  (rec-reset)
  (setq *rec-field-dead* 0)
  (mem-write 32 +dp-org+ #xE3500001 :le)
  (mem-write 32 (+ +dp-org+ 4) #xEA000005 :le)
  (mem-write 32 (+ +dp-org+ #x20) #xE3500002 :le)
  (mem-write 32 (+ +dp-org+ #x24) #xEAFFFFFE :le)
  (rec-translate-key +dp-org+ +dp-org+)
  (unless (and (= (logand (aref *rec-dead-fields-at* 0) #xF0000000) #xF0000000)
               (> *rec-field-dead* 0) (/= *rec-blk-tr-span* 0))
    (format t "FAIL a32 1-hop dead=~X field-dead=~D span=~X~%" (aref *rec-dead-fields-at* 0) *rec-field-dead* *rec-blk-tr-span*)
    (setq ok nil))

  ;; 3. Live-out reader in 1-hop successor: cmp r0,#1; b +0x20 -> addeq r1,r1,#1; cmp r0,#2; b .
  (rec-reset)
  (mem-write 32 +dp-org+ #xE3500001 :le)
  (mem-write 32 (+ +dp-org+ 4) #xEA000005 :le)
  (mem-write 32 (+ +dp-org+ #x20) #x02811001 :le) ; addeq reads Z (bit 30 = #x40000000)
  (mem-write 32 (+ +dp-org+ #x24) #xE3500002 :le)
  (mem-write 32 (+ +dp-org+ #x28) #xEAFFFFFE :le)
  (rec-translate-key +dp-org+ +dp-org+)
  (unless (= (logand (aref *rec-dead-fields-at* 0) #x40000000) 0)
    (format t "FAIL a32 live-out dead=~X (Z must stay live)~%" (aref *rec-dead-fields-at* 0))
    (setq ok nil))

  (if ok
      (format t "PASS dead-state a32~%")
      (host-exit-status 1)))
'''

SH_DEAD_STATE_PLANS = r'''
(in-package :isel)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *dp-sh-plans*
    (car (auto-pair-plans "design-parts sh4 -> x86-64" 'isa.sh::sh4 (isel-host :x86)
                          :names '(isa.sh::cmp-eq.m.n isa.sh::bt.d isa.sh::bra.d isa.sh::nop isa.sh::mov.l.atm.n)
                          :strategy :best :narrow-scalar t)))
  (defun sh-x86-tilings () *dp-sh-plans*))
'''

SH_DEAD_STATE_PROBE = r'''
(in-package :rec)
(defconstant +dp-org+ #x10000)
(defparameter *dp-sh-mem* (make-array #x200 :element-type 'u16 :initial-element #x0009))
(defun rec-fetch (addr)
  (declare (type u64 addr))
  (let ((off (ash (logand (- addr +dp-org+) #x3FE) -1)))
    (declare (type u32 off))
    (aref *dp-sh-mem* off)))
(defun rec-step-address (insn) (declare (type u32 insn) (ignore insn)) 0)
(defun dp-sh-put (off w)
  (setf (aref *dp-sh-mem* (ash off -1)) w))
(let ((ok t))
  ;; Encodings: cmp/eq r1,r0 = #x3010, cmp/eq r2,r0 = #x3020, nop = #x0009,
  ;; bra disp12 = #xA000 | (disp12 & #xFFF), target = pc + 4 + 2*sext12(disp12)
  ;; bt  disp8  = #x8900 | (disp8 & #xFF)
  ;; 1. Intra-block overwrite: cmp/eq r1,r0; cmp/eq r2,r0; bra -2; nop
  (rec-reset)
  (setq *rec-field-dead* 0)
  (dp-sh-put 0 #x3010)
  (dp-sh-put 2 #x3020)
  (dp-sh-put 4 #xAFFE) ; bra to +4 (pc+4 - 4 = +4)
  (dp-sh-put 6 #x0009)
  (rec-translate-key +dp-org+ +dp-org+)
  (unless (and (= (logand (aref *rec-dead-fields-at* 0) 1) 1) (> *rec-field-dead* 0))
    (format t "FAIL sh intra-block dead=~X field-dead=~D~%" (aref *rec-dead-fields-at* 0) *rec-field-dead*)
    (setq ok nil))

  ;; 2. 1-hop past-exit overwrite: cmp/eq r1,r0; bra +0x20; nop -> at +0x20: cmp/eq r2,r0; bra -2; nop
  ;; At pc=+2, target = +2 + 4 + 2*disp = +0x20 => 2*disp = 0x1A => disp = #x00D
  (rec-reset)
  (setq *rec-field-dead* 0)
  (dp-sh-put 0 #x3010)
  (dp-sh-put 2 #xA00D)
  (dp-sh-put 4 #x0009)
  (dp-sh-put #x20 #x3020)
  (dp-sh-put #x22 #xAFFE)
  (dp-sh-put #x24 #x0009)
  (rec-translate-key +dp-org+ +dp-org+)
  (unless (and (= (logand (aref *rec-dead-fields-at* 0) 1) 1)
               (> *rec-field-dead* 0) (/= *rec-blk-tr-span* 0))
    (format t "FAIL sh 1-hop dead=~X field-dead=~D span=~X~%" (aref *rec-dead-fields-at* 0) *rec-field-dead* *rec-blk-tr-span*)
    (setq ok nil))

  ;; 3. Live-out reader in 1-hop successor: cmp/eq r1,r0; bra +0x20; nop -> at +0x20: bt +0; nop
  (rec-reset)
  (dp-sh-put 0 #x3010)
  (dp-sh-put 2 #xA00D)
  (dp-sh-put 4 #x0009)
  (dp-sh-put #x20 #x8900) ; bt +0 (reads SR.T = bit 0)
  (dp-sh-put #x22 #x0009)
  (rec-translate-key +dp-org+ +dp-org+)
  (unless (= (logand (aref *rec-dead-fields-at* 0) 1) 0)
    (format t "FAIL sh live-out dead=~X (SR.T must stay live)~%" (aref *rec-dead-fields-at* 0))
    (setq ok nil))

  ;; 4. Guarded memory load barrier (mov.l @r4,r2 = #x6242): cmp/eq r1,r0; mov.l @r4,r2; cmp/eq r2,r0; bra -2; nop
  ;;    A guarded load may fault (Address Error / TLB) or exit mid-block saving SR->SSR, so SR.T before it stays live.
  (rec-reset)
  (dp-sh-put 0 #x3010)
  (dp-sh-put 2 #x6242) ; mov.l @r4, r2
  (dp-sh-put 4 #x3020)
  (dp-sh-put 6 #xAFFE)
  (dp-sh-put 8 #x0009)
  (rec-translate-key +dp-org+ +dp-org+)
  (unless (= (logand (aref *rec-dead-fields-at* 0) 1) 0)
    (format t "FAIL sh guarded-barrier dead=~X (SR.T must stay live before guarded load)~%" (aref *rec-dead-fields-at* 0))
    (setq ok nil))

  (if ok
      (format t "PASS dead-state sh~%")
      (host-exit-status 1)))
'''

DEAD_STATE_PROBES = {
    'a64': (A64_DEAD_STATE_PLANS, A64_DEAD_STATE_PROBE),
    'ppc': (PPC_DEAD_STATE_PLANS, PPC_DEAD_STATE_PROBE),
    'a32': (A32_DEAD_STATE_PLANS, A32_DEAD_STATE_PROBE),
    'sh': (SH_DEAD_STATE_PLANS, SH_DEAD_STATE_PROBE),
}


def run_ctil_probe(ctil: str, guest: str, pre_files: list[str], plans_src: str, post_files: list[str],
                   probe_src: str, extra_opts: list[str], cache_args: list[str],
                   probe_dir: Path | None) -> tuple[bool, str]:
    if probe_dir is not None:
        probe_dir.mkdir(parents=True, exist_ok=True)
        p_plans = probe_dir / f'{guest}_plans.lisp'
        p_probe = probe_dir / f'{guest}_probe.lisp'
        p_plans.write_text(plans_src, encoding='utf-8')
        p_probe.write_text(probe_src, encoding='utf-8')
        cmd = [ctil, *extra_opts, '--eval', *cache_args, *pre_files, str(p_plans), *post_files, str(p_probe)]
        res = subprocess.run(cmd, capture_output=True, text=True, timeout=180)
        out = (res.stdout or '') + (res.stderr or '')
        return res.returncode == 0, out.strip()
    with tempfile.TemporaryDirectory(prefix='xspe-dp-') as td:
        tdp = Path(td)
        p_plans = tdp / 'dp_plans.lisp'
        p_probe = tdp / 'dp_probe.lisp'
        p_plans.write_text(plans_src, encoding='utf-8')
        p_probe.write_text(probe_src, encoding='utf-8')
        cmd = [ctil, *extra_opts, '--eval', *cache_args, *pre_files, str(p_plans), *post_files, str(p_probe)]
        res = subprocess.run(cmd, capture_output=True, text=True, timeout=180)
        out = (res.stdout or '') + (res.stderr or '')
        return res.returncode == 0, out.strip()


def check_dead_state(guests: dict[str, dict], manifest: dict | None, ctil: str | None,
                     extra_opts: list[str], allowlist: dict[tuple[str, str], str],
                     probe_dir: Path | None) -> tuple[list[str], set[tuple[str, str]]]:
    """Check Row 1 ('dead-state': intra-block + 1-hop past-exit) across every discovered guest."""
    errors: list[str] = []
    missing: set[tuple[str, str]] = set()
    cache_args = list(manifest.get('ctil_cache_args', [])) if manifest else []

    for g in sorted(guests):
        info = guests[g]
        if not info['has_flags']:
            print(f'  dead-state {g:6s}: n/a (no declared :role :flags / :live-flags)')
            continue

        key = ('dead-state', g)
        if g not in DEAD_STATE_PROBES:
            # Guest declares flags and has no live probe yet.
            # If its declarations already claim both backward liveness and 1-hop without prefix-exit,
            # force the author to add a live probe instead of keeping it on the allowlist.
            if info['has_backward_decl'] and info['has_1hop_decl'] and not info['uses_prefix_exit']:
                errors.append(
                    f'dead-state/{g}: declarations show backward+1-hop liveness is wired, '
                    f'but no live ctil translation probe exists in tests/rec/design_parts.py'
                )
            else:
                missing.add(key)
                status = 'allowlisted' if key in allowlist else 'MISSING'
                why = allowlist.get(key, 'unlisted flag-bearing guest without dead-state + 1-hop')
                print(f'  dead-state {g:6s}: {status} ({why})')
            continue

        # Live translation proof via ctil --eval
        if not ctil or not manifest or g not in manifest:
            if not ctil:
                print(f'  dead-state {g:6s}: decl-only (no --ctil given)')
            else:
                errors.append(f'dead-state/{g}: missing manifest entry for live ctil probe')
            continue

        entry = manifest[g]
        plans_src, probe_src = DEAD_STATE_PROBES[g]
        ok, out = run_ctil_probe(ctil, g, entry['pre'], plans_src, entry['post'], probe_src,
                                 extra_opts, cache_args, probe_dir)
        if ok:
            print(f'  dead-state {g:6s}: PASS (intra-block + 1-hop + live-out verified via ctil)')
        else:
            missing.add(key)
            errors.append(f'dead-state/{g}: live ctil translation probe FAILED:\n{out}')
            print(f'  dead-state {g:6s}: FAIL')

    return errors, missing


PARTS = {
    'dead-state': check_dead_state,
}


def main(argv: list[str]) -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument('--root', default=str(Path(__file__).resolve().parents[2]))
    ap.add_argument('--ctil', default=None, help='Path to built ctil binary')
    ap.add_argument('--manifest', default=None, help='Path to CMake-generated guest file-list JSON')
    ap.add_argument('--ctil-opts', default=None, help='Optional @rsp file or extra ctil option')
    ap.add_argument('--part', action='append', choices=sorted(PARTS), help='Check only selected part(s)')
    ap.add_argument('--update', action='store_true', help='Shrink design-parts-left.txt (never grows)')
    args = ap.parse_args(argv)

    root = Path(args.root).resolve()
    guests = discover_guests(root)
    allowlist = read_allowlist(root)
    manifest_path = Path(args.manifest).resolve() if args.manifest else None
    manifest = json.loads(manifest_path.read_text(encoding='utf-8')) if manifest_path else None
    probe_dir = (manifest_path.parent / 'dp_probes') if manifest_path else None
    extra_opts = [args.ctil_opts] if args.ctil_opts else []

    selected = args.part or sorted(PARTS)
    print(f'design_parts: discovered {len(guests)} recompiler guest families: {", ".join(sorted(guests))}')

    all_errors: list[str] = []
    all_missing: set[tuple[str, str]] = set()
    for part in selected:
        errs, miss = PARTS[part](guests, manifest, args.ctil, extra_opts, allowlist, probe_dir)
        all_errors.extend(errs)
        all_missing.update(miss)

    relevant_allow = {k: v for k, v in allowlist.items() if k[0] in selected}

    if args.update:
        grew = sorted(all_missing - set(relevant_allow))
        if grew:
            for part, g in grew:
                print(f'design_parts: --update refuses to add {part} {g} (allowlist may only shrink)', file=sys.stderr)
            return 1
        new_allow = {k: v for k, v in allowlist.items() if k[0] not in selected or k in all_missing}
        write_allowlist(root, new_allow)
        print(f'design_parts: updated {LEFT_REL} ({len(new_allow)} entries left)')
        return 0

    for part, g in sorted(all_missing - set(relevant_allow)):
        all_errors.append(
            f'{part}/{g}: missing part not listed in {LEFT_REL} (new processor or regression)'
        )
    for part, g in sorted(set(relevant_allow) - all_missing):
        all_errors.append(
            f'{part}/{g}: listed in {LEFT_REL} but no longer missing (remove entry or run --update)'
        )

    if all_errors:
        for e in all_errors:
            print(f'ERROR: {e}', file=sys.stderr)
        return 1

    print(f'design_parts: OK ({len(relevant_allow)} allowlisted remaining)')
    return 0


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
