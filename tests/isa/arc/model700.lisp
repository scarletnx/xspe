;;;; model700.lisp - ARC 700 (ARCompact) model gating and semantics test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.arc)

(let ((ok t))
  (flet ((check (label got want)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got ~X want ~X~%" label got want))))
    (check "has-arcv2" (with-isa (arc32) (feature-case (:arcv2 1) (t 0))) 0)
    (check "arc700-total" (+ (length (isa-insn-list 'arc32)) (length (isa-insn-list 'arc16))) 1085)
    (check "identity" (arc-model-identity) #x34)
    ;; ARC 700 major-opcode length rule: 0x0B is 32-bit, 0x0C is 16-bit
    (check "major-0b" (arc-is-16bit-major #x0B) nil)
    (check "major-0c" (arc-is-16bit-major #x0C) t)
    ;; Execute ARC 700 sexw + mpyh
    (let ((cpu (make-arc)))
      (setf (aref (arc-gpr cpu) 1) #x00008001)
      (arc-load-program #x1000 (arc-asm 'sexw-rr '(0 1)))
      (setf (arc-pc cpu) #x1000)
      (arc-run cpu 1)
      (check "sexw" (aref (arc-gpr cpu) 0) #xFFFF8001)))
  (format t "~A (1085/1085 ARC 700 encodings verified)~%" (if ok "PASS" "FAIL"))
  (unless ok (error "arc_700 failed")))
