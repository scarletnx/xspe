;;;; ps2x86m.lisp - the PS2's VU1 on x86-64: its host register map.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; VU1 (src/isa/vu: a pair of an upper and a lower instruction, 8 bytes, at
;;;; a time) is a second guest of the PS2 build on x86-64, beside the R5900
;;;; (mipsx86m.lisp's :mips); its glue is ps2x86.lisp. The roles a block's
;;;; trampolines use are the R5900's (the guests of a build share them: the
;;;; scratch registers less the host's frame pointer where it holds the
;;;; guest's stack, mipsx86m.lisp); its registers are 128 bits (VF, ACC) or
;;;; 16 (VI), none held in a host register across a block: it has no aliases.

(in-package :rec)

(defmacro define-vu1-x86-regmap ()
  (let ((sh (and (regmap-stack-host :x86-64) (intern (string-upcase (regmap-stack-host :x86-64)) :rec))))
    `(define-regmap :vu1
         ((:membase r9)
          (:context r10)
          (:vec-scratch xmm0 xmm1 xmm2 xmm3 xmm4 xmm5 xmm6 xmm7 xmm8 xmm9 xmm10 xmm11 xmm12 xmm13 xmm14 xmm15)
          (:vec-alias)
          (:scratch rax rcx rdx rsi rdi r8 ,@(remove sh '(rbx rbp) :test #'string-equal))
          (:pc-bits 32))
       :state isa.vu::vu)))

(define-vu1-x86-regmap)
