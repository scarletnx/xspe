;;;; abi_ptr.lisp - DEFABI :ptr register class, fallback to :int, hook layout, ABI bridge, and solver facts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defvar *abi-ptr-fails* 0)

(defun abi-ptr-check (label got want)
  (unless (equal got want)
    (incf *abi-ptr-fails*)
    (format t "FAIL ~A: got ~S, want ~S~%" label got want)))

;; 1. Non-split ABIs omit :ptr and fall back to :int for pointer args/results
(dolist (name '(sysv-x86-64 aapcs64 aapcs32 ppc32-eabi))
  (abi-ptr-check (format nil "~(~A~)-no-sep-args" name) (abi-has-ptr-p name :args) nil)
  (abi-ptr-check (format nil "~(~A~)-no-sep-res" name) (abi-has-ptr-p name :results) nil)
  (abi-ptr-check (format nil "~(~A~)-ptr-args-eq-int" name) (abi-args name :ptr) (abi-args name :int))
  (abi-ptr-check (format nil "~(~A~)-ptr-res-eq-int" name) (abi-results name :ptr) (abi-results name :int)))

(abi-ptr-check "none-ptr-args" (abi-args 'none :ptr) nil)
(abi-ptr-check "none-ptr-res" (abi-results 'none :ptr) nil)
(abi-ptr-check "aapcs64-hook-layout" (hook-layout :aapcs64 '((i0 :u32) (p0 :addr) (i1 :u32))) '((:x 0) (:x 1) (:x 2)))
(abi-ptr-check "aapcs64-hook-ret" (hook-ret-place :aapcs64 :addr) '(:x 0))
(abi-ptr-check "aapcs64-clobbers-addr" (hook-clobbers "t" :aapcs64 '(:ret :addr)) '("X0"))

;; 2. Synthetic split data/address ABI with custom :hook-layout tags
(defabi-isa split-synth
  :gprs ("D0" "D1" "D2" "D3" "A0" "A1" "A2" "A3" "SP" "LR"))

(defabi split-synth-abi :isa split-synth :ref "synthetic"
  :word-bits 32 :u64-arg-align t
  :hook-layout (:int-tag :d :pair-tag :e :ptr-tag :a)
  :sp "SP" :grows :down :align 8 :red-zone 0 :link "LR"
  :args (:int ("D2" "D3") :ptr ("A2" "A3"))
  :results (:int ("D0" "D1") :ptr ("A0"))
  :struct-result "A2")

(abi-ptr-check "synth-has-ptr-args" (abi-has-ptr-p 'split-synth-abi :args) t)
(abi-ptr-check "synth-has-ptr-res" (abi-has-ptr-p 'split-synth-abi :results) t)
(abi-ptr-check "synth-int-nums" (abi-arg-numbers 'split-synth-abi :int) '(2 3))
(abi-ptr-check "synth-ptr-nums" (abi-arg-numbers 'split-synth-abi :ptr) '(6 7))
(abi-ptr-check "synth-res-ptr-num" (abi-result-numbers 'split-synth-abi :ptr) '(4))

(abi-ptr-check "synth-hook-layout"
               (hook-layout :split-synth-abi '((i0 :u32) (p0 :addr) (i1 :u32) (i2 :u32) (p1 :addr) (p2 :addr)))
               '((:d 0) (:a 0) (:d 1) (:stack 0) (:a 1) (:stack 4)))
(abi-ptr-check "synth-hook-ret-int" (hook-ret-place :split-synth-abi :u32) '(:d 0))
(abi-ptr-check "synth-hook-ret-u64" (hook-ret-place :split-synth-abi :u64) '(:e 0))
(abi-ptr-check "synth-hook-ret-addr" (hook-ret-place :split-synth-abi :addr) '(:a 0))
(abi-ptr-check "synth-clobbers-addr" (hook-clobbers "t" :split-synth-abi '(:ret :addr)) '("A0"))

;; 3. Explicit empty :ptr () means pointers pass on the stack without consuming :int registers
(defabi split-stack-ptr :isa split-synth :ref "synthetic"
  :word-bits 32
  :sp "SP" :grows :down :align 8 :red-zone 0 :link "LR"
  :args (:int ("D2" "D3") :ptr ())
  :results (:int ("D0") :ptr ("A0")))

(abi-ptr-check "stack-ptr-has-ptr" (abi-has-ptr-p 'split-stack-ptr :args) t)
(abi-ptr-check "stack-ptr-regs" (abi-args 'split-stack-ptr :ptr) nil)
(abi-ptr-check "stack-ptr-layout"
               (hook-layout :split-stack-ptr '((p0 :addr) (i0 :u32) (p1 :addr) (i1 :u32)))
               '((:stack 0) (:r 0) (:stack 4) (:r 1)))

;; 4. ABI bridge and solver facts for :ptr
(let ((br (plan-abi-bridge 'split-synth-abi 'aapcs64 '(:int :ptr :int :ptr) :ret :ptr)))
  (abi-ptr-check "bridge-int-moves" (getf br :int-moves)
                 '((:move 0 2) (:move 1 6) (:move 2 3) (:move 3 7)))
  (abi-ptr-check "bridge-ret" (getf br :ret)
                 '(:kind :ptr :src (:int-reg 0) :dst (:int-reg 4) :struct-result-reg 6)))

;; Reverse ABI bridge (aapcs64 -> split-synth-abi) exercises d-use-ptr, pointer spill past A2-A3, and :ret :ptr
(let ((br (plan-abi-bridge 'aapcs64 'split-synth-abi '(:int :ptr :ptr :ptr :int) :ret :ptr)))
  (abi-ptr-check "rev-bridge-int-moves" (getf br :int-moves)
                 '((:move 6 1) (:move 7 2) (:move 2 0) (:move 3 4)))
  (abi-ptr-check "rev-bridge-spills" (getf br :spills)
                 '((:spill 3 :ptr (:int-reg 3) 0 1)))
  (abi-ptr-check "rev-bridge-stack-words" (getf br :stack-words) 1)
  (abi-ptr-check "rev-bridge-stack-pad" (getf br :stack-pad) 4)
  (abi-ptr-check "rev-bridge-ret" (getf br :ret)
                 '(:kind :ptr :src (:int-reg 4) :dst (:int-reg 0) :struct-result-reg nil)))

(let ((sf (solver-infer-abi-facts 'split-synth-abi))
      (sf-plain (solver-infer-abi-facts 'aapcs64)))
  (abi-ptr-check "solver-ptr-arg-regs" (getf sf :ptr-arg-regs) '("A2" "A3"))
  (abi-ptr-check "solver-ptr-arg-count" (getf sf :ptr-arg-count) 2)
  (abi-ptr-check "solver-ptr-ret-regs" (getf sf :ptr-ret-regs) '("A0"))
  (abi-ptr-check "solver-plain-ptr-regs" (getf sf-plain :ptr-arg-regs) nil)
  (abi-ptr-check "solver-plain-ptr-count" (getf sf-plain :ptr-arg-count) 0))

(when (> *abi-ptr-fails* 0)
  (error "core_abi_ptr: ~D checks failed" *abi-ptr-fails*))
(format t "PASS core_abi_ptr~%")
