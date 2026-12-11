;;;; state.lisp - RV64's architected state and the accessors every semantics body uses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [RVUNPRIV] chapters 2, 4, 7, 8, 9, 11 and 12: 32 integer registers x0-x31
;;;; of XLEN = 64 bits ("x0 is hardwired with all bits equal to 0"), 32
;;;; floating-point registers f0-f31 of FLEN = 64 bits (single-precision
;;;; values NaN-boxed with ones in bits 63:32), fcsr (frm in [7:5], fflags in
;;;; [4:0]), LR/SC reservation state, 4096 CSR slots, and the pc.

(in-package :isa.rv64)

(defisa rv64 :width 32 :endian :little :state rv64
  :doc "RISC-V RV64G (I, M, A, F, D, Zicsr, Zifencei)")

(defstruct (rv64 (:conc-name rv64-))
  (x (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (32)))
  (f (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (32)))
  (fcsr 0 :type (unsigned-byte 32))     ; [7:5] frm, [4:0] fflags (NV DZ OF UF NX)
  (lr-valid 0 :type (unsigned-byte 8))  ; 1 when an LR reservation is held
  (lr-addr 0 :type (unsigned-byte 64))  ; reserved address
  (csr (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (4096)))
  (pc 0 :type (unsigned-byte 64))       ; the instruction being executed
  (npc 0 :type (unsigned-byte 64))      ; the next one (a taken branch writes it)
  (exc 0 :type (unsigned-byte 8)))      ; a pending exception, polled by the run loop

;;; pending exceptions (rv64-exc)
(defconstant +exc-none+ 0)
(defconstant +exc-illegal+ 1)           ; no instruction of the description has this encoding
(defconstant +exc-ecall+ 2)             ; ECALL environment call
(defconstant +exc-ebreak+ 3)            ; EBREAK breakpoint
(defexceptions rv64 :place (rv64-exc cpu)
  :kinds ((:illegal +exc-illegal+) (:ecall +exc-ecall+) (:ebreak +exc-ebreak+)))

(defregs rv64
  (gpr :count 32 :width 64 :zero 0 :role :gpr :slot rv64-x)
  (fpr :count 32 :width 64 :role :fpr :slot rv64-f))
(defcontrol rv64 :pc (rv64-pc cpu) :npc (rv64-npc cpu) :addr-width 64 :insn-bytes 4 :rel-base :pc)
(defmem rv64 :order :le :addr-width 64)

;; an N-bit access at address A for code outside an instruction (loaders, tests)
(defmacro rv-load (n a) `(with-isa (rv64) (mem ,n ,a)))
(defmacro rv-store (n a v) `(with-isa (rv64) (set-mem ,n ,a ,v)))

;;; immediates ([RVUNPRIV] 2.3, "Immediate Encoding Variants"): each is
;;; spelled from the encoding's fields, as riscv-opcodes names them
;; I-type: imm[11:0] in imm12
(defmacro i-imm () `(sext 12 imm12))
;; S-type: imm[11:5] in imm12hi, imm[4:0] in imm12lo
(defmacro s-imm () `(sext 12 (logior (ash imm12hi 5) imm12lo)))
;; B-type: imm[12|10:5] in bimm12hi, imm[4:1|11] in bimm12lo; imm[0] = 0
(defmacro b-imm ()
  `(sext 13 (logior (ash (bit-at bimm12hi 6) 12) (ash (bit-at bimm12lo 0) 11)
                    (ash (bit-field bimm12hi 0 6) 5) (ash (bit-field bimm12lo 1 4) 1))))
;; U-type: imm[31:12] in imm20, sign-extended from 32 bits to 64 ([RVUNPRIV] 4.2.1)
(defmacro u-imm () `(sext 32 (ash imm20 12)))
;; J-type: imm[20|10:1|11|19:12] in jimm20; imm[0] = 0
(defmacro j-imm ()
  `(sext 21 (logior (ash (bit-at jimm20 19) 20) (ash (bit-field jimm20 0 8) 12)
                    (ash (bit-at jimm20 8) 11) (ash (bit-field jimm20 9 10) 1))))

;;; ---- floating-point helpers ([RVUNPRIV] ch. 11, 12) -----------------------

(defconstant +rv-f32-qnan+ #x7FC00000)
(defconstant +rv-f64-qnan+ #x7FF8000000000000)

(defun rv-unbox-f32 (v)
  "Unbox a single-precision value from a 64-bit FP register ([RVUNPRIV] 12.2):
   valid when upper 32 bits are all 1s, else canonical single-precision qNaN."
  (declare (type (unsigned-byte 64) v))
  (if (= (bit-field v 32 32) #xFFFFFFFF)
      (wrap 32 v)
      +rv-f32-qnan+))

(defun rv-box-f32 (v)
  "NaN-box a 32-bit single-precision value into a 64-bit FP register."
  (declare (type (unsigned-byte 32) v))
  (logior #xFFFFFFFF00000000 (wrap 32 v)))

(defun rv-rm-code (cpu rm)
  "Resolve RISC-V rounding mode RM (0..7; 7 = dynamic fcsr.frm) to core's code
   (0=:rne 1=:rna 2=:rtz 3=:rup 4=:rdn), or 255 when reserved."
  (declare (type rv64 cpu) (type (unsigned-byte 8) rm))
  (let ((eff (if (= rm 7) (bit-field (rv64-fcsr cpu) 5 3) rm)))
    (case eff
      (0 0)  ; RNE -> :rne
      (1 2)  ; RTZ -> :rtz
      (2 4)  ; RDN -> :rdn
      (3 3)  ; RUP -> :rup
      (4 1)  ; RMM -> :rna
      (t 255))))

(defun rv-accrue-fflags (cpu cflags)
  "OR core float flags (bit0=NV bit1=DZ bit2=OF bit3=UF bit4=NX) into
   rv64-fcsr[4:0] (RISC-V bit order: bit4=NV bit3=DZ bit2=OF bit1=UF bit0=NX)."
  (declare (type rv64 cpu) (type (unsigned-byte 8) cflags))
  (let ((rv (logior (if (/= (logand cflags 1) 0) #x10 0)
                    (if (/= (logand cflags 2) 0) #x08 0)
                    (if (/= (logand cflags 4) 0) #x04 0)
                    (if (/= (logand cflags 8) 0) #x02 0)
                    (if (/= (logand cflags 16) 0) #x01 0))))
    (setf (rv64-fcsr cpu) (logior (rv64-fcsr cpu) rv))
    nil))

;;; ---- CSR accessors ([RVUNPRIV] ch. 9, 11.2) -------------------------------

(defun rv-csr-read (cpu idx)
  (declare (type rv64 cpu) (type (unsigned-byte 16) idx))
  (case idx
    (#x001 (bit-field (rv64-fcsr cpu) 0 5))
    (#x002 (bit-field (rv64-fcsr cpu) 5 3))
    (#x003 (bit-field (rv64-fcsr cpu) 0 8))
    (t (aref (rv64-csr cpu) (wrap 12 idx)))))

(defun rv-csr-write (cpu idx val)
  (declare (type rv64 cpu) (type (unsigned-byte 16) idx) (type (unsigned-byte 64) val))
  (case idx
    (#x001 (setf (rv64-fcsr cpu) (logior (logand (rv64-fcsr cpu) #xE0) (bit-field val 0 5))))
    (#x002 (setf (rv64-fcsr cpu) (logior (logand (rv64-fcsr cpu) #x1F) (ash (bit-field val 0 3) 5))))
    (#x003 (setf (rv64-fcsr cpu) (bit-field val 0 8)))
    (t (setf (aref (rv64-csr cpu) (wrap 12 idx)) (wrap 64 val))))
  nil)
