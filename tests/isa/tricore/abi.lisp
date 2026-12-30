;;;; abi.lisp - Infineon TriCore EABI calling convention tests (src/isa/tricore/abi.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tricore)

(defvar *abi-fails* 0)

(defun same (label got want)
  (unless (equal got want)
    (incf *abi-fails*)
    (format t "FAIL ~A: got ~S, want ~S~%" label got want)))

(same "has-ptr-args" (core:abi-has-ptr-p 'tricore-eabi :args) t)
(same "has-ptr-res" (core:abi-has-ptr-p 'tricore-eabi :results) t)
(same "args-int" (core:abi-args 'tricore-eabi :int) '("D4" "D5" "D6" "D7"))
(same "args-ptr" (core:abi-args 'tricore-eabi :ptr) '("A4" "A5" "A6" "A7"))
(same "arg-nums-int" (core:abi-arg-numbers 'tricore-eabi :int) '(4 5 6 7))
(same "arg-nums-ptr" (core:abi-arg-numbers 'tricore-eabi :ptr) '(20 21 22 23))
(same "res-int" (core:abi-results 'tricore-eabi :int) '("D2" "D3"))
(same "res-ptr" (core:abi-results 'tricore-eabi :ptr) '("A2"))
(same "res-nums-int" (core:abi-result-numbers 'tricore-eabi :int) '(2 3))
(same "res-nums-ptr" (core:abi-result-numbers 'tricore-eabi :ptr) '(18))
(same "struct-result" (core:abi 'tricore-eabi :struct-result) "A4")
(same "struct-result-num" (core:abi-reg-number 'tricore-eabi (core:abi 'tricore-eabi :struct-result)) 20)
(same "sp" (core:abi 'tricore-eabi :sp) "A10")
(same "fp" (core:abi 'tricore-eabi :fp) "A14")
(same "link" (core:abi 'tricore-eabi :link) "A11")

;; Independent integer (D4-D7) and pointer (A4-A7) argument counters, plus stack overflow
(same "layout-mixed"
      (core:hook-layout :tricore-eabi
                        '((i0 :u32) (p0 :addr) (i1 :u32) (p1 :addr)
                          (i2 :u32) (p2 :addr) (i3 :u32) (p3 :addr)
                          (i4 :u32) (p4 :addr)))
      '((:r 0) (:p 0) (:r 1) (:p 1) (:r 2) (:p 2) (:r 3) (:p 3) (:stack 0) (:stack 4)))

;; 64-bit integer aligns to even pair E6 (D6:D7); later 32-bit arg back-fills D5 ([TCEABI] 2.2)
(same "layout-u64-align"
      (core:hook-layout :tricore-eabi '((i0 :u32) (p0 :addr) (q :u64) (p1 :addr) (i1 :u32)))
      '((:r 0) (:p 0) (:rr 2) (:p 1) (:r 1)))

;; Second 64-bit integer spills to stack while leaving unused odd D5 free for a later 32-bit arg
(same "layout-u64-spill-backfill"
      (core:hook-layout :tricore-eabi '((i0 :u32) (q0 :u64) (q1 :u64) (i1 :u32) (i2 :u32)))
      '((:r 0) (:rr 2) (:stack 0) (:r 1) (:stack 8)))

;; Exhausting A4-A7 spills the 5th pointer without consuming D4
(same "layout-ptr-spill"
      (core:hook-layout :tricore-eabi '((p0 :addr) (p1 :addr) (p2 :addr) (p3 :addr) (p4 :addr) (i0 :u32)))
      '((:p 0) (:p 1) (:p 2) (:p 3) (:stack 0) (:r 0)))

;; Results and clobbers: D2 / D2:D3 for integers, A2 for pointers
(same "ret-void" (core:hook-ret-place :tricore-eabi :void) nil)
(same "ret-u32" (core:hook-ret-place :tricore-eabi :u32) '(:r 0))
(same "ret-u64" (core:hook-ret-place :tricore-eabi :u64) '(:rr 0))
(same "ret-addr" (core:hook-ret-place :tricore-eabi :addr) '(:p 0))
(same "clob-void" (core:hook-clobbers "tc" :tricore-eabi '(:ret :void)) nil)
(same "clob-u32" (core:hook-clobbers "tc" :tricore-eabi '(:ret :u32)) '("D2"))
(same "clob-u64" (core:hook-clobbers "tc" :tricore-eabi '(:ret :u64)) '("D2" "D3"))
(same "clob-addr" (core:hook-clobbers "tc" :tricore-eabi '(:ret :addr)) '("A2"))

;; Solver ABI facts expose the separate pointer argument/result registers
(let ((sf (core:solver-infer-abi-facts 'tricore-eabi)))
  (same "solver-ptr-args" (getf sf :ptr-arg-regs) '("A4" "A5" "A6" "A7"))
  (same "solver-ptr-cnt" (getf sf :ptr-arg-count) 4)
  (same "solver-ptr-res" (getf sf :ptr-ret-regs) '("A2")))

(when (> *abi-fails* 0)
  (error "tricore_abi: ~D checks failed" *abi-fails*))
(format t "PASS tricore_abi~%")
