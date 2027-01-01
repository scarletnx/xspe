;;;; frame_eval.lisp - guest-neutral DEFINE-REC-LIVENESS (PPC, A64) and shared frame-planner tests (#6700).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

;; Mock emitter globals for standalone frame-planner unit tests (no emit.lisp needed)
(defconstant +no-reg+ 255)
(defconstant +rec-nscratch+ 6)
(defparameter *rec-nalias* 3)
(defparameter *rec-scratch* (make-array 6 :element-type '(unsigned-byte 8) :initial-contents '(10 11 12 13 14 15)))
(defparameter *rec-aot-plan* (make-array 16 :element-type '(unsigned-byte 16) :initial-element 65535))
(defparameter *rec-aot-extra-n* 0)
(defparameter *rec-aot-extra-gpr* (make-array 8 :element-type '(unsigned-byte 16) :initial-element 65535))
(defparameter *rec-aot-extra-reg* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 255))
(defparameter *rec-aot-extra-idx* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 255))

;; Instantiate DEFINE-REC-LIVENESS on two real non-CBC ISAs: PowerPC PPU (SPR link) and A64 (GPR link)
(define-rec-liveness ppc-lv 'isa.ppc::ppu 'core::ppc64-elf :word-type u32 :reg-words 1)
(define-rec-liveness a64-lv 'isa.a64::a64 'core::aapcs64 :word-type u32 :reg-words 1)

(defun test-ppc-liveness ()
  ;; addi r3, r4, 16: op=14, rt=3, ra=4, si=16 -> next, reads r4, writes r3
  (let* ((w-addi (logior (ash 14 26) (ash 3 21) (ash 4 16) 16))
         (k-addi (ppc-lv-insn w-addi)))
    (assert (> k-addi 0))
    (assert (= (ppc-lv-flow k-addi) 0))
    (ppc-lv-uses k-addi w-addi)
    (assert (= (aref *ppc-lv-bits* 0) (ash 1 4)))
    (ppc-lv-defs k-addi w-addi)
    (assert (= (aref *ppc-lv-bits* 0) (ash 1 3))))
  ;; ori r5, r6, 1: op=24, rs=6, ra=5, ui=1 -> next, reads r6, writes r5
  (let* ((w-ori (logior (ash 24 26) (ash 6 21) (ash 5 16) 1))
         (k-ori (ppc-lv-insn w-ori)))
    (assert (> k-ori 0))
    (assert (= (ppc-lv-flow k-ori) 0))
    (ppc-lv-uses k-ori w-ori)
    (assert (= (aref *ppc-lv-bits* 0) (ash 1 6)))
    (ppc-lv-defs k-ori w-ori)
    (assert (= (aref *ppc-lv-bits* 0) (ash 1 5))))
  ;; PPC64-ELF ABI live sets (link is SPR LR, handled safely without error)
  (ppc-lv-abi-bits 1)
  (let ((call-bits (aref *ppc-lv-bits* 0)))
    (assert (logbitp 1 call-bits))     ; sp (r1)
    (assert (logbitp 2 call-bits))     ; toc (r2)
    (assert (logbitp 3 call-bits))     ; arg0 (r3)
    (assert (logbitp 10 call-bits))    ; arg7 (r10)
    (assert (logbitp 14 call-bits))    ; callee-saved (r14)
    (assert (not (logbitp 0 call-bits)))
    (assert (not (logbitp 11 call-bits))))
  (ppc-lv-abi-bits 2)
  (let ((ret-bits (aref *ppc-lv-bits* 0)))
    (assert (logbitp 1 ret-bits))      ; sp (r1)
    (assert (logbitp 3 ret-bits))      ; result (r3)
    (assert (logbitp 14 ret-bits))     ; callee-saved (r14)
    (assert (not (logbitp 4 ret-bits)))
    (assert (not (logbitp 10 ret-bits))))
  (format t "ppc-liveness: OK~%"))

(defun test-a64-liveness ()
  ;; orr x2, x3, x4: 0xAA040062 -> next, reads x3 & x4, writes x2
  (let* ((w-orr #xAA040062)
         (k-orr (a64-lv-insn w-orr)))
    (assert (> k-orr 0))
    (assert (= (a64-lv-flow k-orr) 0))
    (a64-lv-uses k-orr w-orr)
    (assert (= (aref *a64-lv-bits* 0) (logior (ash 1 3) (ash 1 4))))
    (a64-lv-defs k-orr w-orr)
    (assert (= (aref *a64-lv-bits* 0) (ash 1 2))))
  ;; b +16: 0x14000004 -> jump to pc + 16
  (let* ((w-b #x14000004)
         (k-b (a64-lv-insn w-b)))
    (assert (> k-b 0))
    (assert (= (a64-lv-flow k-b) 1))
    (assert (= (a64-lv-target k-b #x1000 w-b) #x1010)))
  ;; AAPCS64 ABI live sets (link is GPR x30)
  (a64-lv-abi-bits 1)
  (let ((call-bits (aref *a64-lv-bits* 0)))
    (assert (logbitp 0 call-bits))     ; x0
    (assert (logbitp 7 call-bits))     ; x7
    (assert (logbitp 18 call-bits))    ; platform reserved (x18)
    (assert (logbitp 19 call-bits))    ; callee-saved
    (assert (logbitp 30 call-bits))    ; link (x30)
    (assert (not (logbitp 9 call-bits))))
  (a64-lv-abi-bits 2)
  (let ((ret-bits (aref *a64-lv-bits* 0)))
    (assert (logbitp 0 ret-bits))      ; x0
    (assert (logbitp 19 ret-bits))     ; callee-saved
    (assert (not (logbitp 9 ret-bits)))
    (assert (not (logbitp 30 ret-bits))))
  (format t "a64-liveness: OK~%"))

(defun test-frame-planner ()
  (let ((plan (make-array 16 :element-type '(unsigned-byte 16) :initial-element 65535))
        (wts (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
        (cwts (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)))
    ;; Plain assignment: 5 planned GPRs across 3 host aliases + 2 borrowed scratch regs
    (dotimes (i 5) (setf (aref plan i) (+ 10 i)))
    (rec-frame-plan-clear)
    (rec-frame-assign-plain plan 5 2)
    (assert (and (= (aref *rec-aot-plan* 0) 10)
                 (= (aref *rec-aot-plan* 1) 11)
                 (= (aref *rec-aot-plan* 2) 12)
                 (= *rec-aot-extra-n* 2)
                 (= (aref *rec-aot-extra-gpr* 0) 13)
                 (= (aref *rec-aot-extra-idx* 0) 5)
                 (= (aref *rec-aot-extra-reg* 0) 15)
                 (= (aref *rec-aot-extra-gpr* 1) 14)
                 (= (aref *rec-aot-extra-idx* 1) 4)
                 (= (aref *rec-aot-extra-reg* 1) 14)))
    ;; Partitioned assignment: sp-slot=1 (slot 0 pinned to 31), callee-saved [19..29):
    ;; plan = [5 (vol), 20 (cs), 21 (cs), 22 (cs, wts<=cwts: skip), 23 (cs, wts>cwts: spill to extra), 6 (vol)]
    (setf (aref plan 0) 5 (aref plan 1) 20 (aref plan 2) 21
          (aref plan 3) 22 (aref plan 4) 23 (aref plan 5) 6)
    (setf (aref wts 22) 10 (aref cwts 22) 20
          (aref wts 23) 30 (aref cwts 23) 10)
    (rec-frame-plan-clear)
    (setf (aref *rec-aot-plan* 0) 31)
    (rec-frame-assign-partitioned plan 6 2 1 19 29 wts cwts)
    (assert (and (= (aref *rec-aot-plan* 0) 31)     ; pinned sp
                 (= (aref *rec-aot-plan* 1) 20)     ; callee-saved -> host callee-saved
                 (= (aref *rec-aot-plan* 2) 21)     ; callee-saved -> host callee-saved
                 (= *rec-aot-extra-n* 2)
                 (= (aref *rec-aot-extra-gpr* 0) 23) ; profitable callee-saved overflow
                 (= (aref *rec-aot-extra-gpr* 1) 5))) ; volatile -> caller-saved extra
    (format t "frame-planner: OK~%")))

(test-ppc-liveness)
(test-a64-liveness)
(test-frame-planner)
