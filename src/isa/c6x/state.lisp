;;;; state.lisp - architectural state of the TI TMS320C6000 (C6x) VLIW DSP family.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Dual register files: A0..A31 (side 0) and B0..B31 (side 1).
;;;; 64-bit / 40-bit register pairs occupy (odd:even) where even = (r & ~1) holds
;;;; bits 31..0 and odd = (r & ~1) + 1 holds bits 63..32 (or bits 39..32 in the
;;;; low 8 bits for 40-bit long integers).
;;;;
;;;; Control registers (32 entries indexed by 5-bit CR address from
;;;; include/opcode/tic6x-control-registers.h):
;;;;   0x00 AMR, 0x01 CSR, 0x02 IFR/ISR, 0x03 ICR, 0x04 IER, 0x05 ISTP,
;;;;   0x06 IRP, 0x07 NRP, 0x0A TSCL, 0x0B TSCH, 0x0D ILC, 0x0E RILC, 0x0F REP,
;;;;   0x12 FADCR, 0x13 FAUCR, 0x14 FMCR, 0x18 GFPGFR, 0x1A TSR, 0x1B ITSR, 0x1C NTSR.

(in-package :isa.c6x)

(defconstant +cr-amr+    #x00)
(defconstant +cr-csr+    #x01)
(defconstant +cr-ifr+    #x02)
(defconstant +cr-icr+    #x03)
(defconstant +cr-ier+    #x04)
(defconstant +cr-istp+   #x05)
(defconstant +cr-irp+    #x06)
(defconstant +cr-nrp+    #x07)
(defconstant +cr-tscl+   #x0a)
(defconstant +cr-tsch+   #x0b)
(defconstant +cr-ilc+    #x0d)
(defconstant +cr-rilc+   #x0e)
(defconstant +cr-rep+    #x0f)
(defconstant +cr-fadcr+  #x12)
(defconstant +cr-faucr+  #x13)
(defconstant +cr-fmcr+   #x14)
(defconstant +cr-ssr+    #x15)
(defconstant +cr-gplya+  #x16)
(defconstant +cr-gplyb+  #x17)
(defconstant +cr-gfpgfr+ #x18)
(defconstant +cr-tsr+    #x1a)
(defconstant +cr-itsr+   #x1b)
(defconstant +cr-ntsr+   #x1c)

(defconstant +exc-illegal+    1)
(defconstant +exc-misaligned+ 2)
(defconstant +exc-swe+        3)
(defconstant +exc-swenr+      4)
(defconstant +exc-refused+  255)

(defconstant +refused-undescribed+ 1)
(defconstant +refused-gf-size+     2)   ; GMPY4 with a field smaller than GF(2^8)

(defstruct (c6x-cpu (:conc-name c6x-))
  (a        (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (32)))
  (b        (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (32)))
  (cr       (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (32)))
  (pc       0 :type (unsigned-byte 32))
  (npc      0 :type (unsigned-byte 32))
  (mem      (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)
            :type (simple-array (unsigned-byte 8) (4096)))
  (mem-size 4096 :type (unsigned-byte 32))
  (ll-valid 0 :type (unsigned-byte 8))
  (ll-addr  0 :type (unsigned-byte 32))
  (exc      0 :type (unsigned-byte 32))
  (stop     0 :type (unsigned-byte 8))
  (refused  0 :type (unsigned-byte 32)))

(defregs c6x-cpu
  (a  :count 32 :width 32 :role :gpr :slot c6x-a)
  (b  :count 32 :width 32 :role :gpr :slot c6x-b)
  (cr :count 32 :width 32 :role :sys :slot c6x-cr))

(defcontrol c6x-cpu
  :pc (c6x-pc cpu)
  :npc (c6x-npc cpu)
  :addr-width 32
  :insn-bytes 4
  :rel-base :pc)

(defexceptions c6x-cpu
  :place (c6x-exc cpu)
  :exit (return-from c6x-sem 0)
  :kinds ((:illegal    +exc-illegal+)
          (:misaligned +exc-misaligned+)
          (:swe        +exc-swe+)
          (:swenr      +exc-swenr+)
          (:refused    +exc-refused+)))

(defmem c6x-cpu :order :le :addr-width 32)

(defmacro refuse (code)
  `(progn (setf (c6x-refused cpu) ,code) (raise :refused)))

;;; ---- Register file helpers (side 0 = A, side 1 = B) ----

(defc6xfn get-rf ((side (unsigned-byte 32)) (idx (unsigned-byte 32)))
  (let ((i (logand idx (model-value :reg-mask))))
    (if (= (logand side 1) 0) (reg a i) (reg b i))))

(defc6xfn set-rf ((side (unsigned-byte 32)) (idx (unsigned-byte 32)) (val (unsigned-byte 32)))
  (let ((i (logand idx (model-value :reg-mask))))
    (if (= (logand side 1) 0) (set-reg a i val) (set-reg b i val)))
  0)

(defc6xfn (get-rf64 (unsigned-byte 64)) ((side (unsigned-byte 32)) (idx (unsigned-byte 32)))
  (let* ((even (logand idx (logand (model-value :reg-mask) #x1e)))
         (odd (+ even 1))
         (lo (if (= (logand side 1) 0) (reg a even) (reg b even)))
         (hi (if (= (logand side 1) 0) (reg a odd) (reg b odd))))
    (logior lo (ash (the (unsigned-byte 64) hi) 32))))

(defc6xfn set-rf64 ((side (unsigned-byte 32)) (idx (unsigned-byte 32)) (val (unsigned-byte 64)))
  (let* ((even (logand idx (logand (model-value :reg-mask) #x1e)))
         (odd (+ even 1))
         (lo (ldb (byte 32 0) val))
         (hi (ldb (byte 32 32) val)))
    (if (= (logand side 1) 0)
        (progn (set-reg a even lo) (set-reg a odd hi))
        (progn (set-reg b even lo) (set-reg b odd hi))))
  0)

;; 40-bit long register pair: low 32 bits in even reg, bits 39..32 in low 8 bits of odd reg
(defc6xfn (get-rf40 (unsigned-byte 64)) ((side (unsigned-byte 32)) (idx (unsigned-byte 32)))
  (let* ((even (logand idx (logand (model-value :reg-mask) #x1e)))
         (odd (+ even 1))
         (lo (if (= (logand side 1) 0) (reg a even) (reg b even)))
         (hi (logand (if (= (logand side 1) 0) (reg a odd) (reg b odd)) #xff)))
    (logior lo (ash (the (unsigned-byte 64) hi) 32))))

(defc6xfn set-rf40 ((side (unsigned-byte 32)) (idx (unsigned-byte 32)) (val (unsigned-byte 64)))
  (let* ((even (logand idx (logand (model-value :reg-mask) #x1e)))
         (odd (+ even 1))
         (lo (ldb (byte 32 0) val))
         (hi (ldb (byte 8 32) val)))
    (if (= (logand side 1) 0)
        (progn (set-reg a even lo) (set-reg a odd hi))
        (progn (set-reg b even lo) (set-reg b odd hi))))
  0)

(defmacro rf (side idx) `(mcall get-rf ,side ,idx))
(defmacro set-rf! (side idx val) `(mcall set-rf ,side ,idx ,val))
(defmacro rf64 (side idx) `(mcall get-rf64 ,side ,idx))
(defmacro set-rf64! (side idx val) `(mcall set-rf64 ,side ,idx ,val))
(defmacro rf40 (side idx) `(mcall get-rf40 ,side ,idx))
(defmacro set-rf40! (side idx val) `(mcall set-rf40 ,side ,idx ,val))
(defmacro xside (s x) `(logxor ,s ,x))

;; CSR.SAT (bit 9) sticky saturation flag
(defmacro set-sat! ()
  `(set-reg cr +cr-csr+ (logior (reg cr +cr-csr+) #x200)))

;;; ---- Predication test (creg:3, z:1) ----

(defun c6x-pred-ok (cpu creg z)
  "Return 1 if instruction predicate (CREG, Z) is true, else 0."
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) creg z))
  (cond
    ((= creg 0) (if (= z 0) 1 0))
    ((= creg 7) 0)
    (t
     (let ((v (case creg
                (1 (aref (c6x-b cpu) 0))
                (2 (aref (c6x-b cpu) 1))
                (3 (aref (c6x-b cpu) 2))
                (4 (aref (c6x-a cpu) 1))
                (5 (aref (c6x-a cpu) 2))
                (t (aref (c6x-a cpu) 0)))))
       (if (= z 0)
           (if (/= v 0) 1 0)
           (if (= v 0) 1 0))))))

;;; ---- Little-endian flat memory helpers ----

(defun c6x-mem-r8 (cpu addr)
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) addr))
  (aref (c6x-mem cpu) (logand addr (1- (c6x-mem-size cpu)))))

(defun c6x-mem-w8 (cpu addr val)
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) addr val))
  (setf (aref (c6x-mem cpu) (logand addr (1- (c6x-mem-size cpu)))) (logand val #xff))
  0)

(defun c6x-mem-r16 (cpu addr)
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) addr))
  (logior (c6x-mem-r8 cpu addr)
          (ash (c6x-mem-r8 cpu (wrap 32 (+ addr 1))) 8)))

(defun c6x-mem-w16 (cpu addr val)
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) addr val))
  (c6x-mem-w8 cpu addr (logand val #xff))
  (c6x-mem-w8 cpu (wrap 32 (+ addr 1)) (logand (ash val -8) #xff))
  0)

(defun c6x-mem-r32 (cpu addr)
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) addr))
  (logior (c6x-mem-r16 cpu addr)
          (ash (c6x-mem-r16 cpu (wrap 32 (+ addr 2))) 16)))

(defun c6x-mem-w32 (cpu addr val)
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) addr val))
  (c6x-mem-w16 cpu addr (logand val #xffff))
  (c6x-mem-w16 cpu (wrap 32 (+ addr 2)) (logand (ash val -16) #xffff))
  0)

(defc6xfn rd8 (addr) (c6x-mem-r8 cpu addr))
(defc6xfn rd16 (addr) (when (/= (logand addr 1) 0) (raise :misaligned)) (c6x-mem-r16 cpu addr))
(defc6xfn rd32 (addr) (when (/= (logand addr 3) 0) (raise :misaligned)) (c6x-mem-r32 cpu addr))
(defc6xfn wr8 (addr val) (c6x-mem-w8 cpu addr val))
(defc6xfn wr16 (addr val) (when (/= (logand addr 1) 0) (raise :misaligned)) (c6x-mem-w16 cpu addr val))
(defc6xfn wr32 (addr val) (when (/= (logand addr 3) 0) (raise :misaligned)) (c6x-mem-w32 cpu addr val))

(defun c6x-load-program (cpu base words)
  "Write 32-bit instruction words sequentially into CPU memory from BASE."
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) base))
  (let ((addr base))
    (dolist (w words)
      (c6x-mem-w32 cpu addr (logand w #xFFFFFFFF))
      (incf addr 4))
    addr))
