;;;; state.lisp - architectural state of the C-SKY ABIv1/ABIv2 processor family.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; General registers: 32 x 32-bit (ABIv1 uses r0..r15 with r0=SP, r15=LR;
;;;; ABIv2 uses r0..r31 with r14=SP, r15=LR).
;;;; Control registers: bank 0 cr0..cr31 (cr0=PSR, cr1=VBR, cr2=EPSR, cr3=FPSR,
;;;; cr4=EPC, cr5=FPC), plus FCR/FESR in bank 2 and USP in bank 1 stored in a
;;;; flat 64-entry control register file (bank 0 -> 0..31, bank 1..3 -> mapped).
;;;; Floating-point registers: 32 x 64-bit (fr0..fr15 on CK810 FPUv2, fr0..fr31
;;;; on CK860 FPUv3). Single precision occupies the low 32 bits of each register.
;;;;
;;;; PSR layout (cr0):
;;;;   bit 31: S  (supervisor mode)
;;;;   bit  8: EE (exception enable)
;;;;   bit  6: IE (interrupt enable)
;;;;   bit  4: FE (fast interrupt enable)
;;;;   bit  1: AF (alternate register file, ABIv1)
;;;;   bit  0: C  (condition / carry bit)

(in-package :isa.csky)

(defconstant +exc-reset+       1)
(defconstant +exc-misaligned+  2)
(defconstant +exc-access+      3)
(defconstant +exc-div-zero+    4)
(defconstant +exc-illegal+     5)
(defconstant +exc-priv+        6)
(defconstant +exc-bkpt+        8)
(defconstant +exc-float+      30)
(defconstant +exc-trap0+      16)
(defconstant +exc-trap1+      17)
(defconstant +exc-trap2+      18)
(defconstant +exc-trap3+      19)
(defconstant +exc-irq+        32)
(defconstant +exc-refused+   255)

;; Reasons of a refusal (README, "Refused")
(defconstant +refused-undescribed+ 1)
(defconstant +refused-coprocessor+ 2)  ; the coprocessor's designer defines it
(defconstant +refused-unsourced+   3)  ; no public definition
(defconstant +refused-trust+       4)  ; needs the second world of the trusted execution extension

(defconstant +cr-psr+  0)
(defconstant +cr-vbr+  1)
(defconstant +cr-epsr+ 2)
(defconstant +cr-fpsr+ 3)
(defconstant +cr-epc+  4)
(defconstant +cr-fpc+  5)

(defstruct (csky-cpu (:conc-name csky-))
  (r       (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
           :type (simple-array (unsigned-byte 32) (32)))
  (cr      (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
           :type (simple-array (unsigned-byte 32) (64)))
  (fr      (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0)
           :type (simple-array (unsigned-byte 64) (32)))
  (hi      0 :type (unsigned-byte 32))
  (lo      0 :type (unsigned-byte 32))
  (hi-guard 0 :type (unsigned-byte 32))
  (lo-guard 0 :type (unsigned-byte 32))
  (v       0 :type (unsigned-byte 32))
  ;; SCE: a bit for each following instruction, the next one lowest, 1 to execute it, under a 1 that ends the
  ;; list; 1 is none left. SCE-BK is the list an exception interrupted
  (sce     1 :type (unsigned-byte 32))
  (sce-bk  1 :type (unsigned-byte 32))
  (pc      0 :type (unsigned-byte 32))
  (npc     0 :type (unsigned-byte 32))
  (mem     (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)
           :type (simple-array (unsigned-byte 8) (4096)))
  (mem-size 4096 :type (unsigned-byte 32))
  (ex-valid 0 :type (unsigned-byte 8))
  (ex-addr  0 :type (unsigned-byte 32))
  (exc     0 :type (unsigned-byte 32))
  (stop    0 :type (unsigned-byte 8))
  (refused 0 :type (unsigned-byte 32))
  (irq     0 :type (unsigned-byte 8))
  (ivec    0 :type (unsigned-byte 32)))

(defregs csky-cpu
  (r  :count 32 :width 32 :role :gpr  :slot csky-r)
  (cr :count 64 :width 32 :role :sys  :slot csky-cr)
  (fr :count 32 :width 64 :role :fpr  :slot csky-fr)
  (hi :width 32 :role :sys :slot csky-hi)
  (lo :width 32 :role :sys :slot csky-lo)
  (hi-guard :width 32 :role :sys :slot csky-hi-guard)
  (lo-guard :width 32 :role :sys :slot csky-lo-guard)
  (v :width 32 :role :sys :slot csky-v)
  (sce :width 32 :role :sys :slot csky-sce)
  (sce-bk :width 32 :role :sys :slot csky-sce-bk))

(defcontrol csky-cpu
  :pc (csky-pc cpu)
  :npc (csky-npc cpu)
  :addr-width 32
  :insn-bytes :variable
  :rel-base :pc)

(defexceptions csky-cpu
  :place (csky-exc cpu)
  :exit (return-from csky-sem 0)
  :kinds ((:reset      +exc-reset+)
          (:misaligned +exc-misaligned+)
          (:access     +exc-access+)
          (:div-zero   +exc-div-zero+)
          (:illegal    +exc-illegal+)
          (:priv       +exc-priv+)
          (:bkpt       +exc-bkpt+)
          (:float      +exc-float+)
          (:trap0      +exc-trap0+)
          (:trap1      +exc-trap1+)
          (:trap2      +exc-trap2+)
          (:trap3      +exc-trap3+)
          (:irq        +exc-irq+)
          (:refused    +exc-refused+)))

(defmem csky-cpu :order :le :addr-width 32)

;;; ---- convenience accessors & memory helpers ----

(defun csky-psr  (cpu) (declare (type csky-cpu cpu)) (aref (csky-cr cpu) +cr-psr+))
(defun csky-vbr  (cpu) (declare (type csky-cpu cpu)) (aref (csky-cr cpu) +cr-vbr+))
(defun csky-epsr (cpu) (declare (type csky-cpu cpu)) (aref (csky-cr cpu) +cr-epsr+))
(defun csky-fpsr (cpu) (declare (type csky-cpu cpu)) (aref (csky-cr cpu) +cr-fpsr+))
(defun csky-epc  (cpu) (declare (type csky-cpu cpu)) (aref (csky-cr cpu) +cr-epc+))
(defun csky-fpc  (cpu) (declare (type csky-cpu cpu)) (aref (csky-cr cpu) +cr-fpc+))
(defun csky-c-bit (cpu) (declare (type csky-cpu cpu)) (logand (aref (csky-cr cpu) +cr-psr+) 1))

(defmacro cbit () `(logand (reg cr +cr-psr+) 1))
(defmacro set-cbit (cond-form)
  `(let ((v (if ,cond-form 1 0)))
     (set-reg cr +cr-psr+ (logior (logand (reg cr +cr-psr+) #xFFFFFFFE) v))))

(defmacro sp-idx () `(model-value :sp-reg))

(defun cr-flat-idx (bank regno)
  "Map (bank, regno) to flat index in 0..63."
  (declare (type (unsigned-byte 32) bank regno))
  (cond
    ((= bank 0) (logand regno #x1f))
    ((= bank 1) (if (= regno 14) 32 (logior 32 (logand regno #x0f))))
    ((= bank 2) (+ 48 (logand regno #x07)))
    (t (+ 56 (logand regno #x07)))))

(defmacro refuse (code)
  `(progn (setf (csky-refused cpu) ,code) (raise :refused)))

;;; ---- raw little-endian byte/halfword/word memory access ----

(defun csky-mem-r8 (cpu addr)
  (declare (type csky-cpu cpu) (type (unsigned-byte 32) addr))
  (let ((a (logand addr (1- (csky-mem-size cpu)))))
    (aref (csky-mem cpu) a)))

(defun csky-mem-w8 (cpu addr val)
  (declare (type csky-cpu cpu) (type (unsigned-byte 32) addr val))
  (let ((a (logand addr (1- (csky-mem-size cpu)))))
    (setf (aref (csky-mem cpu) a) (logand val #xff))
    0))

(defun csky-mem-r16 (cpu addr)
  (declare (type csky-cpu cpu) (type (unsigned-byte 32) addr))
  (logior (csky-mem-r8 cpu addr)
          (ash (csky-mem-r8 cpu (wrap 32 (+ addr 1))) 8)))

(defun csky-mem-w16 (cpu addr val)
  (declare (type csky-cpu cpu) (type (unsigned-byte 32) addr val))
  (csky-mem-w8 cpu addr (logand val #xff))
  (csky-mem-w8 cpu (wrap 32 (+ addr 1)) (logand (ash val -8) #xff))
  0)

(defun csky-mem-r32 (cpu addr)
  (declare (type csky-cpu cpu) (type (unsigned-byte 32) addr))
  (logior (csky-mem-r16 cpu addr)
          (ash (csky-mem-r16 cpu (wrap 32 (+ addr 2))) 16)))

(defun csky-mem-w32 (cpu addr val)
  (declare (type csky-cpu cpu) (type (unsigned-byte 32) addr val))
  (csky-mem-w16 cpu addr (logand val #xffff))
  (csky-mem-w16 cpu (wrap 32 (+ addr 2)) (logand (ash val -16) #xffff))
  0)

(defcskyfn rd8 (addr)
  (csky-mem-r8 cpu addr))

(defcskyfn rd16 (addr)
  (when (/= (logand addr 1) 0) (raise :misaligned))
  (csky-mem-r16 cpu addr))

(defcskyfn rd32 (addr)
  (when (/= (logand addr 3) 0) (raise :misaligned))
  (csky-mem-r32 cpu addr))

(defcskyfn wr8 (addr val)
  (csky-mem-w8 cpu addr val))

(defcskyfn wr16 (addr val)
  (when (/= (logand addr 1) 0) (raise :misaligned))
  (csky-mem-w16 cpu addr val))

(defcskyfn wr32 (addr val)
  (when (/= (logand addr 3) 0) (raise :misaligned))
  (csky-mem-w32 cpu addr val))

(defun csky-load-program (cpu base words)
  "Write halfwords (u16) or words (:w32 u32) sequentially into CPU memory from BASE."
  (declare (type csky-cpu cpu) (type (unsigned-byte 32) base))
  (let ((addr base))
    (dolist (item words)
      (cond
        ((consp item)
         ;; 32-bit C-SKY instruction: high 16-bit halfword at addr, low 16-bit halfword at addr+2
         (let ((w (second item)))
           (csky-mem-w16 cpu addr (ldb (byte 16 16) w))
           (csky-mem-w16 cpu (+ addr 2) (ldb (byte 16 0) w))
           (incf addr 4)))
        (t
         (csky-mem-w16 cpu addr (logand item #xffff))
         (incf addr 2))))
    addr))
