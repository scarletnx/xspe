;;;; dsp.lisp - C-SKY DSP: the HI and LO accumulators of CK807 and CK810, and CK860's MULSW and MVTC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; HI and LO are 32 bits each, with a 32-bit guard above each (HI-GUARD,
;;;; LO-GUARD) and one overflow bit V (DCSR.V). The 32 x 32 forms use {HI, LO}
;;;; as one 64-bit accumulator and clear the guards. The 16-bit forms and the
;;;; 16 x 32 ones, which keep the product's bits 47..16, accumulate in
;;;; {LO-GUARD, LO}; the V... forms do so in both halves at once. V is 1 when
;;;; the sum does not fit its accumulator without the guard.
;;;; Meanings from C-SKY's QEMU [CSKY-QEMU, target/csky/translate_v1.c MULU to
;;;; VMULSWS] and GCC's patterns [CSKY-GCC, csky_insn_dsp.md]. QEMU's ABIv2
;;;; front leaves V and the guards of the 32 x 32 forms alone and shifts a
;;;; negative scalar 16 x 32 product logically; here every form is as in the
;;;; ABIv1 front and in the vector forms.

(in-package :isa.csky)

(defmacro dsp-pair (hi lo) `(logior ,lo (ash (the (unsigned-byte 64) ,hi) 32)))

(defmacro set-dsp-pair (hi lo v)
  `(let ((w (wrap 64 ,v)))
     (declare (type (unsigned-byte 64) w))
     (setf ,lo (ldb (byte 32 0) w) ,hi (ldb (byte 32 32) w))))

(defmacro set-dsp-half (hi lo v)
  "write the 64-bit V to {HI, LO}; the value is 1 if it does not fit LO's 32 bits, signed"
  `(let ((s ,v))
     (declare (type (unsigned-byte 64) s))
     (set-dsp-pair ,hi ,lo s)
     (if (= (wrap 64 (sext 32 (ldb (byte 32 0) s))) s) 0 1)))

;; 32 x 32 bits, in the 64 bits of {HI, LO}
(defmacro def-dsp-wide (&rest rows)
  `(progn
     ,@(loop for (name signed op) in rows
             for a = (if signed '(sext 32 (reg r o0)) '(reg r o0))
             for b = (if signed '(sext 32 (reg r o1)) '(reg r o1))
             collect
             `(defcsky ,name (:doc ,(csky-enc-rec-syntax (find-csky-enc name)))
                (let* ((p (wrap 64 (* ,a ,b)))
                       (old (dsp-pair (csky-hi cpu) (csky-lo cpu)))
                       (new ,(ecase op (:set 'p) (:add '(wrap 64 (+ old p))) (:sub '(wrap 64 (- old p))))))
                  (declare (type (unsigned-byte 64) p old new) (ignorable old))
                  (set-dsp-pair (csky-hi cpu) (csky-lo cpu) new)
                  (setf (csky-hi-guard cpu) 0 (csky-lo-guard cpu) 0
                        (csky-v cpu)
                        ,(ecase op
                           (:set 0)
                           (:add (if signed
                                     '(ldb (byte 1 63) (logand (logxor p new) (logxor old new)))
                                     '(if (< new old) 1 0)))
                           (:sub (if signed
                                     '(ldb (byte 1 63) (logand (logxor old p) (logxor old new)))
                                     '(if (< old p) 1 0))))))))))
(def-dsp-wide
  (mulu.32 nil :set) (mulua.32 nil :add) (mulus.32 nil :sub)
  (muls.32 t :set) (mulsa.32 t :add) (mulss.32 t :sub))

;; The product of a half of rx (the low one, or the high one with SHIFT 16) with the same half of ry (:H), or with
;; all of ry and the low 16 bits of the product dropped (:W), sign-extended to 64 bits
(defmacro dsp-product (kind shift)
  `(wrap 64 ,(ecase kind
               (:h `(* (sext 16 (ldb (byte 16 ,shift) (reg r o0))) (sext 16 (ldb (byte 16 ,shift) (reg r o1)))))
               (:w `(ash (* (sext 16 (ldb (byte 16 ,shift) (reg r o0))) (sext 32 (reg r o1))) -16)))))

(defmacro def-dsp-half (&rest rows)
  "(NAME KIND OP BOTH): accumulate the low product in LO and, with BOTH, the high one in HI"
  `(progn
     ,@(loop for (name kind op both) in rows
             for sum = (lambda (guard acc shift)
                         (let ((p `(dsp-product ,kind ,shift)))
                           (ecase op
                             (:set p)
                             (:add `(wrap 64 (+ (dsp-pair ,guard ,acc) ,p)))
                             (:sub `(wrap 64 (- (dsp-pair ,guard ,acc) ,p))))))
             for lo = `(set-dsp-half (csky-lo-guard cpu) (csky-lo cpu)
                                     ,(funcall sum '(csky-lo-guard cpu) '(csky-lo cpu) 0))
             for hi = `(set-dsp-half (csky-hi-guard cpu) (csky-hi cpu)
                                     ,(funcall sum '(csky-hi-guard cpu) '(csky-hi cpu) 16))
             collect
             `(defcsky ,name (:doc ,(csky-enc-rec-syntax (find-csky-enc name)))
                ,(if both
                     `(let* ((vl ,lo) (vh ,hi)) (setf (csky-v cpu) (logior vl vh)))
                     `(let ((vl ,lo)) (setf (csky-v cpu) vl)))))))
(def-dsp-half
  (mulsha.32 :h :add nil) (mulshs.32 :h :sub nil)
  (mulswa.32 :w :add nil) (mulsws.32 :w :sub nil)
  (vmulsh.32 :h :set t) (vmulsha.32 :h :add t) (vmulshs.32 :h :sub t)
  (vmulsw.32 :w :set t) (vmulswa.32 :w :add t) (vmulsws.32 :w :sub t))

(defcsky mulsw.32 (:doc "mulsw rz, rx, ry")
  (set-reg r o0 (wrap 32 (ash (* (sext 16 (ldb (byte 16 0) (reg r o1))) (sext 32 (reg r o2))) -16))))

(defcsky mfhi.32 (:doc "mfhi rz") (set-reg r o0 (csky-hi cpu)))
(defcsky mflo.32 (:doc "mflo rz") (set-reg r o0 (csky-lo cpu)))
(defcsky mfhis.32 (:doc "mfhis rz (the guard after an overflow)")
  (set-reg r o0 (if (= (csky-v cpu) 1) (csky-hi-guard cpu) (csky-hi cpu))))
(defcsky mflos.32 (:doc "mflos rz (the guard after an overflow)")
  (set-reg r o0 (if (= (csky-v cpu) 1) (csky-lo-guard cpu) (csky-lo cpu))))
(defcsky mthi.32 (:doc "mthi rx")
  (let ((x (wrap 64 (sext 32 (reg r o0)))))
    (set-dsp-pair (csky-hi-guard cpu) (csky-hi cpu) x)
    (setf (csky-v cpu) 0)))
(defcsky mtlo.32 (:doc "mtlo rx")
  (let ((x (wrap 64 (sext 32 (reg r o0)))))
    (set-dsp-pair (csky-lo-guard cpu) (csky-lo cpu) x)
    (setf (csky-v cpu) 0)))
(defcsky mvtc.32 (:doc "mvtc (C <- V)") (set-cbit (= (csky-v cpu) 1)))

;; MULA.U32, MULA.S32 and MULALL.S16.S of the 803S/860: binutils has the encodings, no public source the meaning
(defcsky mula.u32.32 (:doc "mula.u32: refused, no public definition") (refuse +refused-unsourced+))
(defcsky mula.s32.32 (:doc "mula.s32: refused, no public definition") (refuse +refused-unsourced+))
(defcsky mulall.s16.s.32 (:doc "mulall.s16.s: refused, no public definition") (refuse +refused-unsourced+))
