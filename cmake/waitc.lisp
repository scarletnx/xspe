;;;; waitc.lisp - <build>/gen/waitgen.h: host CPU wait/hint instructions in C via STEP-INSN-C.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun waitc-isa-specs (pkg-name isa-name insn-names)
  (let* ((p (find-package pkg-name))
         (isa-sym (and p (find-symbol isa-name p))))
    (when (and isa-sym (gethash isa-sym *isas*))
      (loop for n in insn-names
            for sym = (find-symbol n p)
            when sym collect (list isa-sym sym)))))

(defun waitc-write-h ()
  (let ((specs (append (waitc-isa-specs "ISA.X86" "X86" '("PAUSE" "MONITORX" "MWAITX" "TPAUSE"))
                       (waitc-isa-specs "ISA.A64" "A64" '("YIELD" "WFE" "WFET")))))
    (format t "/* waitgen.h - host CPU wait/hint helpers from DEFINSN via STEP-INSN-C (cmake/waitc.lisp). GENERATED. */~%")
    (format t "#ifndef CTIL_WAITGEN_H~%#define CTIL_WAITGEN_H 1~%")
    (format t "#ifdef CTIL_STEP_ASM~%#define CTIL_WAIT_STEP_ASM CTIL_STEP_ASM~%#else~%")
    (format t "#if defined(__GNUC__) && !defined(__xspe_cc__) && (defined(__x86_64__) || defined(__aarch64__)) && !defined(__AARCH64EB__)~%")
    (format t "#define CTIL_WAIT_STEP_ASM 1~%#else~%#define CTIL_WAIT_STEP_ASM 0~%#endif~%#endif~%")
    (format t "#if CTIL_WAIT_STEP_ASM && defined(__aarch64__) && !defined(CTIL_STEP_WORD)~%")
    (format t "#define CTIL_STEP_WORD(w) \\~%")
    (format t "\t\".ifndef .Lstep_v31\\n.irp n,0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31\\n\" \\~%")
    (format t "\t\".set .Lstep_v\\\\n, \\\\n\\n.set .Lstep_x\\\\n, \\\\n\\n.endr\\n.endif\\n.inst \" w~%#endif~%")
    (format t "#if CTIL_WAIT_STEP_ASM~%")
    (dolist (s specs) (format t "~A" (step-insn-c (first s) (second s))))
    (format t "#else~%")
    (dolist (s specs) (format t "~A" (step-insn-c-none (first s) (second s))))
    (format t "#endif~%#endif~%")))

(waitc-write-h)
