;;;; i386.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/i386.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: x86/ia32 i386

(in-package :isa.i386)
;; an instruction's word has no place for a memory operand: bit 70, VVVV's, which 32-bit mode's forms leave 0, says that
;; r/m is memory at [rm + 0], the displacement of 4 bytes
(core::mop-solve "i386" :isas (i386) :make make-i386 :step i386-step :word 32 :order :le :file (i386-gprs cpu)
  :data (0 1 2) :addr (5 7) :more (3 6 4) :regw 5
  :only ("mov.r32.r/m32" "mov.r/m32.r32" "mov.r32.imm32" "mov.r/m8.r8" "movzx.r32.r/m8" "movsx.r32.r/m8"
         "add.r32.r/m32" "sub.r32.r/m32" "and.r32.r/m32" "or.r32.r/m32" "xor.r32.r/m32"
         "add.r/m32.imm32" "or.r/m32.imm32" "xor.r/m32.imm32" "shl.r/m32.imm8" "shr.r/m32.imm8" "jmp.r/m32")
  :exc (i386-fault cpu)
  ;; the decoded instruction at A goes: the code there is another each time
  :start (lambda (cpu a) (setf (aref *ic-pc* (logand #xFFFF (logxor a (ash a -16)))) 0 (i386-eip cpu) a))
  :fields (lambda (i)
            ;; the ModRM byte: 0 none, 1 to 8 a digit, 9 a register; the immediate: its bytes
            (let* ((e (x86f-enc (i386-form (insn-name i)))) (modrm (i386e modrm e)))
              (append (when (= modrm 9) '((reg 60 3))) '((rm 65 3)) (when (/= modrm 0) '((mem 70 1)))
                      (when (/= (i386e imm e) 0) '((imm 75 8)))))) :units (lambda (isa w)
           (declare (ignore isa))
           (let* ((form (position (ldb (byte 60 0) w) *i386-enc*)) (reg (ldb (byte 3 60) w)) (rm (ldb (byte 3 65) w))
                  (imm (ldb (byte 64 75) w)))
             (flet ((bytes (disp)
                      (let ((buf (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
                        (loop for i below (if (logbitp 70 w)
                                              (i386-emit-mem buf 0 form reg rm 8 1 disp imm)
                                              (i386-emit buf 0 form reg rm imm))
                              collect (aref buf i)))))
               ;; a displacement of 0 would have no bytes: what differs with two others is it
               (mapcar (lambda (a b) (if (= a b) a 0)) (bytes #x100) (bytes #x200))))))
