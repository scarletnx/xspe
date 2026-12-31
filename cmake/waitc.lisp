;;;; waitc.lisp - <build>/gen/waitgen.h: host CPU wait/hint instructions in C via STEP-INSN-C.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun waitc-isa-specs (pkg-name isa-name insn-names)
  (let* ((p (find-package pkg-name))
         (isa-sym (and p (find-symbol isa-name p)))
         (info (and isa-sym (gethash isa-sym *isas*))))
    (when info
      (loop for n in insn-names
            for sym = (find-symbol n p)
            when (and sym (gethash sym (isa-insns-by-name info)))
              collect (list isa-sym sym)))))

(defun waitc-write-h ()
  (let* ((x86-specs (waitc-isa-specs "ISA.X86" "X86" '("PAUSE" "MONITORX" "MWAITX" "TPAUSE")))
         (a64-specs (waitc-isa-specs "ISA.A64" "A64" '("YIELD" "WFE" "WFET")))
         (specs (append x86-specs a64-specs))
         (wfet-sym (let ((p (find-package "ISA.A64"))) (and p (find-symbol "WFET" p)))))
    (format t "/* waitgen.h - host CPU wait/hint helpers from DEFINSN via STEP-INSN-C (cmake/waitc.lisp). GENERATED. */~%")
    ;; the instructions are those of the machine that made this file: a compiler for another one (a runtime
    ;; cross-built in this tree) reads nothing here and takes waitspin.h's own for its target
    (format t "#if ~{~A~^ || ~}~%"
            (or (append (when x86-specs '("defined(__x86_64__) || defined(__i386__)"))
                        (when a64-specs '("defined(__aarch64__)")))
                '("0")))
    (format t "#ifndef CTIL_WAITGEN_H~%#define CTIL_WAITGEN_H 1~%")
    (format t "#define CTIL_WAITGEN_HAS_WFET ~D~%"
            (if (and wfet-sym (find wfet-sym a64-specs :key #'second)) 1 0))
    (format t "#ifdef CTIL_STEP_ASM~%#define CTIL_WAIT_STEP_ASM CTIL_STEP_ASM~%#else~%")
    (format t "#if defined(__GNUC__) && !defined(__xspe_cc__) && (defined(__x86_64__) || defined(__aarch64__)) && !defined(__AARCH64EB__)~%")
    (format t "#define CTIL_WAIT_STEP_ASM 1~%#else~%#define CTIL_WAIT_STEP_ASM 0~%#endif~%#endif~%")
    (format t "#if CTIL_WAIT_STEP_ASM && defined(__aarch64__) && !defined(CTIL_STEP_WORD)~%")
    (format t "#define CTIL_STEP_WORD(w) \\~%")
    (format t "\".ifndef .Lstep_v31\\n.irp n,0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31\\n\" \\~%")
    (format t "\".set .Lstep_v\\\\n, \\\\n\\n.set .Lstep_x\\\\n, \\\\n\\n.endr\\n.endif\\n.inst \" w~%#endif~%")
    (format t "#if CTIL_WAIT_STEP_ASM~%")
    (dolist (s specs) (format t "~A" (step-insn-c (first s) (second s))))
    (format t "#else~%")
    (dolist (s specs) (format t "~A" (step-insn-c-none (first s) (second s))))
    (format t "#endif~%#endif~%#endif~%")))

(waitc-write-h)
