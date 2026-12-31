;;;; vax.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/vax.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: vax vax780

(in-package :isa.vax)
;; an instruction here is an opcode and its operands' specifiers ([VAXARM], "Operand specifiers"): 5n register n, En
;; memory at n and a displacement of 4 bytes, 8F an immediate, 6n memory at n; 0 to 63 stand for themselves.
;; Its opcode is the pattern's high byte
(core::mop-solve "vax" :stop (vax-stop cpu) :isas (vax780) :make make-vax :step vax780-step :word 32 :order :le
  :file (vax-r cpu) :data (0 1 2) :addr (3 4) :regw 4
  :only ("movl" "movb" "movzbl" "addl2" "subl2" "bisl2" "bicl2" "xorl2" "mcoml" "ashl" "extzv" "jmp")
  :fields (lambda (i)
            (let ((n (symbol-name (insn-name i))))
              (cond ((string= n "ASHL") '((n 16 6) (src 32 4) (dst 36 4)))
                    ((string= n "EXTZV") '((n 16 6) (size 24 6) (src 32 4) (dst 36 4)))
                    ((string= n "JMP") '((at 16 8)))
                    (t '((s1 16 8) (s2 24 8))))))
  :fix ((s1 #x50 #x51 #x52 #x53 #x54 #xE3 #xE4 #x8F) (s2 #x50 #x51 #x52 #x53 #x54 #xE3 #xE4) (at #x60 #x61 #x62 #x63 #x64))
  :units (lambda (isa w)
           (declare (ignore isa))
           (let* ((op (ldb (byte 8 8) w)) (x (find op *vax-encodings* :key #'third)) (ty (vax-operands (fourth x))))
             (flet ((spec (s bytes)
                      (cons s (cond ((= s #x8F) (cons 1 (make-list (- bytes 1) :initial-element 0)))
                                    ((= (ash s -4) 14) (list 0 0 0 0)))))
                    (reg (at) (+ #x50 (ldb (byte 4 at) w))))
               (cons op (case op
                          (#x78 (list (ldb (byte 6 16) w) (reg 32) (reg 36)))
                          (#xEF (list (ldb (byte 6 16) w) (ldb (byte 6 24) w) (reg 32) (reg 36)))
                          (#x17 (list (ldb (byte 8 16) w)))
                          (t (append (spec (ldb (byte 8 16) w) (third (first ty))) (spec (ldb (byte 8 24) w) 4)))))))))
