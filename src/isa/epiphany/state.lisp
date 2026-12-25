;;;; state.lisp - Adapteva Epiphany architectural state, special registers, flags and helpers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 64 unified 32-bit GPRs r0..r63 (r11=fp, r13=sp, r14=lr; also single-precision FPU regs).
;;;; Four special-register banks accessed by movts / movfs:
;;;;   core[0..16]: config(0), status(1), pc(2), debug(3), iab(4), lc(5), ls(6), le(7),
;;;;                iret(8), imask(9), ilat(10), ilatst(11), ilatcl(12), ipend(13),
;;;;                ctimer0(14), ctimer1(15), fstatus(16)
;;;;   dma[0..15]:  DMA0/DMA1 configuration, stride, count, src/dst, status
;;;;   memr[0..3]:  memconfig, memstatus, memprotect, memreserve
;;;;   mesh[0..3]:  meshconfig, coreid, meshmulticast, swreset
;;;;
;;;; STATUS bits:
;;;;   0=CAI, 1=GIDIS, 2=KM, 3=SFLAG(wand),
;;;;   4=AZ, 5=AN, 6=AC, 7=AV (integer ALU flags),
;;;;   8=BZ, 9=BN, 10=BV, 11=BC (FPU / IALU2 flags),
;;;;   12=AVS, 13=BIS, 14=BVS, 15=BUS (sticky overflow/invalid/underflow),
;;;;   16..17=EXCAUSE
;;;;
;;;; CONFIG bits:
;;;;   0=TRM (0=round-nearest-even, 1=truncate/round-toward-zero),
;;;;   1=INVEXCEN, 2=OVFEXCEN, 3=UNEXCEN, 17..19=ARITHMODE (0=float, 4=signed int32)

(in-package :isa.epiphany)

(defstruct (epiphany (:conc-name ep-))
  (r (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (cr (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (dma (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (memr (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (mesh (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (pc 0 :type (unsigned-byte 32))
  (npc 0 :type (unsigned-byte 32))
  (config 0 :type (unsigned-byte 32))
  (status 1 :type (unsigned-byte 32))
  (exc 0 :type (unsigned-byte 16))
  (trap-num 0 :type (unsigned-byte 8))
  (stop 0 :type (unsigned-byte 8)))

(defconstant +exc-illegal+ 1)
(defconstant +exc-swi+ 2)
(defconstant +exc-trap+ 3)
(defconstant +exc-bkpt+ 4)
(defconstant +exc-mbkpt+ 5)
(defconstant +exc-idle+ 6)
(defconstant +exc-unimpl+ 7)

(defregs epiphany
  (r :count 64 :width 32 :role :gpr :slot ep-r :doc "64 unified 32-bit GPR / single-precision FPU registers")
  (status :width 32 :slot ep-status
          :fields ((cai 0) (gidis 1) (km 2) (sflag 3)
                   (az 4) (an 5) (ac 6) (av 7)
                   (bz 8) (bn 9) (bv 10) (bc 11)
                   (avs 12) (bis 13) (bvs 14) (bus 15)
                   (excause 16 2)))
  (config :width 32 :slot ep-config
          :fields ((trm 0) (invexcen 1) (ovfexcen 2) (unexcen 3)
                   (arithmode 17 3))))

(defcontrol epiphany
  :pc (ep-pc cpu) :npc (ep-npc cpu)
  :addr-width 32 :insn-bytes 2 :rel-base :pc)

(defmem epiphany :order :le :addr-width 32)

(defexceptions epiphany :place (ep-exc cpu)
  :exit (return-from ep-sem 0)
  :kinds ((:illegal +exc-illegal+)
          (:swi +exc-swi+)
          (:trap +exc-trap+)
          (:bkpt +exc-bkpt+)
          (:mbkpt +exc-mbkpt+)
          (:idle +exc-idle+)
          (:unimpl +exc-unimpl+)))

(define-model-family epiphany)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ep-models () (family-models 'epiphany :cpu))
  (defun ep-model-isa (m) (model-isa-of m (intern (symbol-name m) :isa.epiphany)))
  (defun ep-sym (m suffix)
    (intern (concatenate 'string (symbol-name m) "-" (symbol-name suffix)) :isa.epiphany)))

;;; ---- register & special-register bank helpers ----------------------------------------

(defmacro gpr (idx) `(reg r (logand ,idx 63)))
(defmacro set-gpr (idx val) `(set-reg r (logand ,idx 63) (wrap 32 ,val)))

(defun ep-read-cr (cpu bank idx)
  "read special register IDX in BANK (0=core, 1=dma, 2=mem, 3=mesh)"
  (declare (type epiphany cpu) (type u8 bank idx))
  (case bank
    (0 (case (logand idx 31)
         (0 (ep-config cpu))
         (1 (logior (ep-status cpu) 1))
         (2 (ep-pc cpu))
         (t (aref (ep-cr cpu) (logand idx 31)))))
    (1 (aref (ep-dma cpu) (logand idx 15)))
    (2 (aref (ep-memr cpu) (logand idx 3)))
    (3 (aref (ep-mesh cpu) (logand idx 3)))
    (t 0)))

(defun ep-write-cr (cpu bank idx val)
  "write VAL to special register IDX in BANK (0=core, 1=dma, 2=mem, 3=mesh)"
  (declare (type epiphany cpu) (type u8 bank idx) (type u32 val))
  (let ((v (wrap 32 val)))
    (case bank
      (0 (let ((k (logand idx 31)))
           (declare (type u8 k))
           (case k
             (0 (setf (ep-config cpu) v))
             (1 (setf (ep-status cpu) (logior v 1)))
             (2 (setf (ep-npc cpu) v))
             (11 (setf (aref (ep-cr cpu) 10) (logior (aref (ep-cr cpu) 10) v))) ; ilatst
             (12 (setf (aref (ep-cr cpu) 10) (logand (aref (ep-cr cpu) 10) (wrap 32 (lognot v))))) ; ilatcl
             (t (setf (aref (ep-cr cpu) k) v)))))
      (1 (setf (aref (ep-dma cpu) (logand idx 15)) v))
      (2 (setf (aref (ep-memr cpu) (logand idx 3)) v))
      (3 (setf (aref (ep-mesh cpu) (logand idx 3)) v))))
  0)

;;; ---- STATUS flag & condition code helpers --------------------------------------------

(defun ep-set-iflags (cpu z n c v)
  "update integer flags AZ/AN/AC/AV and sticky AVS"
  (declare (type epiphany cpu) (type u8 z n c v))
  (let* ((st (ep-status cpu))
         (avs (logior (bit-at st 12) (logand v 1))))
    (declare (type u32 st) (type u8 avs))
    (setf (ep-status cpu)
          (logior (logand st #xFFFFEF0F)
                  (ash (logand z 1) 4)
                  (ash (logand n 1) 5)
                  (ash (logand c 1) 6)
                  (ash (logand v 1) 7)
                  (ash avs 12))))
  0)

(defun ep-set-bflags (cpu z n v inv unf)
  "update FPU/IALU2 flags BZ/BN/BV and sticky BIS/BVS/BUS"
  (declare (type epiphany cpu) (type u8 z n v inv unf))
  (let* ((st (ep-status cpu))
         (bis (logior (bit-at st 13) (logand inv 1)))
         (bvs (logior (bit-at st 14) (logand v 1)))
         (bus (logior (bit-at st 15) (logand unf 1))))
    (declare (type u32 st) (type u8 bis bvs bus))
    (setf (ep-status cpu)
          (logior (logand st #xFFFF18FF)
                  (ash (logand z 1) 8)
                  (ash (logand n 1) 9)
                  (ash (logand v 1) 10)
                  (ash bis 13)
                  (ash bvs 14)
                  (ash bus 15))))
  0)

(defun ep-add32 (cpu a b)
  (declare (type epiphany cpu) (type u32 a b))
  (let* ((s (+ (wrap 64 a) (wrap 64 b)))
         (r (wrap 32 s))
         (z (if (= r 0) 1 0))
         (n (bit-at r 31))
         (c (if (> s #xFFFFFFFF) 1 0))
         (v (bit-at (logand (lognot (logxor a b)) (logxor a r)) 31)))
    (declare (type u64 s) (type u32 r) (type u8 z n c v))
    (ep-set-iflags cpu z n c v)
    r))

(defun ep-sub32 (cpu a b)
  "compute A - B; Epiphany AC = NOT-borrow (1 when a >= b)"
  (declare (type epiphany cpu) (type u32 a b))
  (let* ((r (wrap 32 (- (wrap 64 a) (wrap 64 b))))
         (z (if (= r 0) 1 0))
         (n (bit-at r 31))
         (c (if (>= (wrap 64 a) (wrap 64 b)) 1 0))
         (v (bit-at (logand (logxor a b) (logxor a r)) 31)))
    (declare (type u32 r) (type u8 z n c v))
    (ep-set-iflags cpu z n c v)
    r))

(defun ep-cond-p (cpu cc)
  "evaluate Epiphany 4-bit condition code CC (0..14):
   0=eq, 1=ne, 2=gtu, 3=gteu, 4=lteu, 5=ltu, 6=gt, 7=gte, 8=lt, 9=lte,
   10=beq, 11=bne, 12=blt, 13=blte, 14=b(always)"
  (declare (type epiphany cpu) (type u8 cc))
  (let* ((st (ep-status cpu))
         (az (bit-at st 4)) (an (bit-at st 5)) (ac (bit-at st 6)) (av (bit-at st 7))
         (bz (bit-at st 8)) (bn (bit-at st 9)))
    (declare (type u32 st) (type u8 az an ac av bz bn))
    (case cc
      (0 (= az 1))                                ; eq
      (1 (= az 0))                                ; ne
      (2 (and (= ac 1) (= az 0)))                 ; gtu
      (3 (= ac 1))                                ; gteu
      (4 (or (= ac 0) (= az 1)))                  ; lteu
      (5 (= ac 0))                                ; ltu
      (6 (and (= az 0) (= an av)))                ; gt
      (7 (= an av))                               ; gte
      (8 (/= an av))                              ; lt
      (9 (or (= az 1) (/= an av)))                ; lte
      (10 (= bz 1))                               ; beq (FPU/B)
      (11 (= bz 0))                               ; bne (FPU/B)
      (12 (and (= bn 1) (= bz 0)))                ; blt (FPU/B)
      (13 (or (= bn 1) (= bz 1)))                 ; blte (FPU/B)
      (14 t)                                      ; b (unconditional)
      (t nil))))

(defun ep-bitr32 (v)
  "reverse all 32 bits of V"
  (declare (type u32 v))
  (let* ((x (logior (logand (ash v -1) #x55555555)
                    (wrap 32 (ash (logand v #x55555555) 1))))
         (y (logior (logand (ash x -2) #x33333333)
                    (wrap 32 (ash (logand x #x33333333) 2))))
         (z (logior (logand (ash y -4) #x0F0F0F0F)
                    (wrap 32 (ash (logand y #x0F0F0F0F) 4))))
         (w (logior (logand (ash z -8) #x00FF00FF)
                    (wrap 32 (ash (logand z #x00FF00FF) 8)))))
    (declare (type u32 x y z w))
    (logior (ash w -16) (wrap 32 (ash w 16)))))
