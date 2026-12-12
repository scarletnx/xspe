;;;; fpu.lisp - NS32081 / NS32381 IEEE 754 floating-point instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Uses core's IEEE 754 primitives (src/core/float.lisp) on bit patterns.
;;;; FSR rounding mode RM (bits 8..7): 0=RNE, 1=RTZ, 2=RUP, 3=RDN.

(in-package :isa.ns32k)

(defun ns32k-fpu-rm (cpu)
  "map NS32081/NS32381 FSR.RM (bits 8..7) to core rounding mode code (0=:rne, 2=:rtz, 3=:rup, 4=:rdn)"
  (declare (type ns32k-cpu cpu))
  (let ((rm (logand (ash (ns32k-fsr cpu) -7) 3)))
    (cond ((= rm 0) 0)
          ((= rm 1) 2)
          ((= rm 2) 3)
          (t        4))))

(defun ns32k-fpu-cmp-f (cpu a b)
  "set PSR N/Z/L for CMPF src1, src2"
  (declare (type ns32k-cpu cpu) (type (unsigned-byte 32) a b))
  (let ((eqp (feq :f32 a b))
        (ltp (flt :f32 a b)))
    (ns32k-set-flag cpu +psr-z+ eqp)
    (ns32k-set-flag cpu +psr-n+ ltp)
    (ns32k-set-flag cpu +psr-l+ 0)))

(defun ns32k-fpu-cmp-l (cpu a b)
  "set PSR N/Z/L for CMPL src1, src2"
  (declare (type ns32k-cpu cpu) (type (unsigned-byte 64) a b))
  (let ((eqp (feq :f64 a b))
        (ltp (flt :f64 a b)))
    (ns32k-set-flag cpu +psr-z+ eqp)
    (ns32k-set-flag cpu +psr-n+ ltp)
    (ns32k-set-flag cpu +psr-l+ 0)))

;;; ---- Single precision (F, 32-bit) ----

(defns32k movf ()
  (ns32k-prep2 cpu g1 4 1 g2 4 1)
  (ns32k-op-write64 cpu 1 4 (ns32k-op-read64 cpu 0 4 0) 0))

(defns32k negf ()
  (ns32k-prep2 cpu g1 4 1 g2 4 1)
  (let ((a (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 0 4 0) #xFFFFFFFF))))
    (ns32k-op-write64 cpu 1 4 (the (unsigned-byte 64) (fneg :f32 a)) 0)))

(defns32k absf ()
  (ns32k-prep2 cpu g1 4 1 g2 4 1)
  (let ((a (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 0 4 0) #xFFFFFFFF))))
    (ns32k-op-write64 cpu 1 4 (the (unsigned-byte 64) (fabs :f32 a)) 0)))

(defns32k addf ()
  (ns32k-prep2 cpu g1 4 1 g2 4 1)
  (let ((s (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 0 4 0) #xFFFFFFFF)))
        (d (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 1 4 1) #xFFFFFFFF)))
        (rm (ns32k-fpu-rm cpu)))
    (ns32k-op-write64 cpu 1 4 (the (unsigned-byte 64) (fadd :f32 rm d s)) 1)))

(defns32k subf ()
  (ns32k-prep2 cpu g1 4 1 g2 4 1)
  (let ((s (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 0 4 0) #xFFFFFFFF)))
        (d (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 1 4 1) #xFFFFFFFF)))
        (rm (ns32k-fpu-rm cpu)))
    (ns32k-op-write64 cpu 1 4 (the (unsigned-byte 64) (fsub :f32 rm d s)) 1)))

(defns32k mulf ()
  (ns32k-prep2 cpu g1 4 1 g2 4 1)
  (let ((s (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 0 4 0) #xFFFFFFFF)))
        (d (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 1 4 1) #xFFFFFFFF)))
        (rm (ns32k-fpu-rm cpu)))
    (ns32k-op-write64 cpu 1 4 (the (unsigned-byte 64) (fmul :f32 rm d s)) 1)))

(defns32k divf ()
  (ns32k-prep2 cpu g1 4 1 g2 4 1)
  (let ((s (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 0 4 0) #xFFFFFFFF)))
        (d (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 1 4 1) #xFFFFFFFF)))
        (rm (ns32k-fpu-rm cpu)))
    (ns32k-op-write64 cpu 1 4 (the (unsigned-byte 64) (fdiv :f32 rm d s)) 1)))

(defns32k cmpf ()
  (ns32k-prep2 cpu g1 4 1 g2 4 1)
  (let ((s1 (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 0 4 0) #xFFFFFFFF)))
        (s2 (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 1 4 0) #xFFFFFFFF))))
    (ns32k-fpu-cmp-f cpu s1 s2)))

;;; ---- Double precision (L, 64-bit) ----

(defns32k movl ()
  (ns32k-prep2 cpu g1 8 1 g2 8 1)
  (ns32k-op-write64 cpu 1 8 (ns32k-op-read64 cpu 0 8 0) 0))

(defns32k negl ()
  (ns32k-prep2 cpu g1 8 1 g2 8 1)
  (ns32k-op-write64 cpu 1 8 (fneg :f64 (ns32k-op-read64 cpu 0 8 0)) 0))

(defns32k absl ()
  (ns32k-prep2 cpu g1 8 1 g2 8 1)
  (ns32k-op-write64 cpu 1 8 (fabs :f64 (ns32k-op-read64 cpu 0 8 0)) 0))

(defns32k addl ()
  (ns32k-prep2 cpu g1 8 1 g2 8 1)
  (let ((s (ns32k-op-read64 cpu 0 8 0))
        (d (ns32k-op-read64 cpu 1 8 1))
        (rm (ns32k-fpu-rm cpu)))
    (ns32k-op-write64 cpu 1 8 (fadd :f64 rm d s) 1)))

(defns32k subl ()
  (ns32k-prep2 cpu g1 8 1 g2 8 1)
  (let ((s (ns32k-op-read64 cpu 0 8 0))
        (d (ns32k-op-read64 cpu 1 8 1))
        (rm (ns32k-fpu-rm cpu)))
    (ns32k-op-write64 cpu 1 8 (fsub :f64 rm d s) 1)))

(defns32k mull ()
  (ns32k-prep2 cpu g1 8 1 g2 8 1)
  (let ((s (ns32k-op-read64 cpu 0 8 0))
        (d (ns32k-op-read64 cpu 1 8 1))
        (rm (ns32k-fpu-rm cpu)))
    (ns32k-op-write64 cpu 1 8 (fmul :f64 rm d s) 1)))

(defns32k divl ()
  (ns32k-prep2 cpu g1 8 1 g2 8 1)
  (let ((s (ns32k-op-read64 cpu 0 8 0))
        (d (ns32k-op-read64 cpu 1 8 1))
        (rm (ns32k-fpu-rm cpu)))
    (ns32k-op-write64 cpu 1 8 (fdiv :f64 rm d s) 1)))

(defns32k cmpl ()
  (ns32k-prep2 cpu g1 8 1 g2 8 1)
  (let ((s1 (ns32k-op-read64 cpu 0 8 0))
        (s2 (ns32k-op-read64 cpu 1 8 0)))
    (ns32k-fpu-cmp-l cpu s1 s2)))

;;; ---- Integer <-> Float and Single <-> Double conversions ----

(defns32k movfl ()
  (ns32k-prep2 cpu g1 4 1 g2 8 1)
  (let ((a (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 0 4 0) #xFFFFFFFF))))
    (ns32k-op-write64 cpu 1 8 (fcvt :f64 :f32 (ns32k-fpu-rm cpu) a) 0)))

(defns32k movlf ()
  (ns32k-prep2 cpu g1 8 1 g2 4 1)
  (let ((a (ns32k-op-read64 cpu 0 8 0)))
    (ns32k-op-write64 cpu 1 4 (the (unsigned-byte 64) (fcvt :f32 :f64 (ns32k-fpu-rm cpu) a)) 0)))

(defmacro def-ns32k-int-to-flt ()
  `(progn
     ,@(loop for (isfx isz) in '(("B" 1) ("W" 2) ("D" 4))
             append
             (loop for (fsfx fsz fmt) in '(("F" 4 :f32) ("L" 8 :f64))
                   for nm = (intern (concatenate 'string "MOV" isfx fsfx) :isa.ns32k)
                   collect `(defns32k ,nm ()
                              (ns32k-prep2 cpu g1 ,isz 0 g2 ,fsz 1)
                              (let ((iv (ns32k-to-signed (ns32k-op-read32 cpu 0 ,isz 0) ,isz)))
                                (ns32k-op-write64 cpu 1 ,fsz
                                  (the (unsigned-byte 64) (int-to-f ,fmt (ns32k-fpu-rm cpu) iv)) 0)))))))
(def-ns32k-int-to-flt)

(defmacro def-ns32k-flt-to-int ()
  `(progn
     ,@(loop for (op rm) in '(("ROUND" :rne) ("TRUNC" :rtz) ("FLOOR" :rdn))
             append
             (loop for (fsfx fsz fmt) in '(("F" 4 :f32) ("L" 8 :f64))
                   append
                   (loop for (isfx isz lo hi) in
                         '(("B" 1 -128 127) ("W" 2 -32768 32767) ("D" 4 -2147483648 2147483647))
                         for nm = (intern (concatenate 'string op fsfx isfx) :isa.ns32k)
                         collect `(defns32k ,nm ()
                                    (ns32k-prep2 cpu g1 ,fsz 1 g2 ,isz 0)
                                    (let* ((fv (ns32k-op-read64 cpu 0 ,fsz 0))
                                           (iv (fcvt-to-int ,fmt ,rm
                                                 ,(if (= fsz 4) '(the (unsigned-byte 32) (logand fv #xFFFFFFFF)) 'fv)
                                                 ,lo ,hi)))
                                      (ns32k-op-write32 cpu 1 ,isz
                                        (logand (the (unsigned-byte 32) (logand iv #xFFFFFFFF))
                                                (ns32k-size-mask ,isz))
                                        0))))))))
(def-ns32k-flt-to-int)

;;; ---- FSR load/store ----

(defns32k lfsr ()
  (ns32k-prep1 cpu g1 4 0)
  (setf (ns32k-fsr cpu) (ns32k-op-read32 cpu 0 4 0)))

(defns32k sfsr ()
  (ns32k-prep1 cpu g2 4 0)
  (ns32k-op-write32 cpu 0 4 (ns32k-fsr cpu) 0))

;;; ---- NS32381 (NS32532) FPU extensions: dot, poly, scalb, logb ----

(defns32k dotf (:models (:ns32532))
  ;; F0 = F0 + src1 * src2
  (ns32k-prep2 cpu g1 4 1 g2 4 1)
  (let* ((a (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 0 4 0) #xFFFFFFFF)))
         (b (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 1 4 0) #xFFFFFFFF)))
         (f0 (the (unsigned-byte 32) (logand (aref (ns32k-f cpu) 0) #xFFFFFFFF)))
         (rm (ns32k-fpu-rm cpu))
         (prod (fmul :f32 rm a b))
         (res (fadd :f32 rm f0 prod)))
    (setf (aref (ns32k-f cpu) 0)
          (logior (logand (aref (ns32k-f cpu) 0) #xFFFFFFFF00000000) res))))

(defns32k dotl (:models (:ns32532))
  (ns32k-prep2 cpu g1 8 1 g2 8 1)
  (let* ((a (ns32k-op-read64 cpu 0 8 0))
         (b (ns32k-op-read64 cpu 1 8 0))
         (f0 (aref (ns32k-f cpu) 0))
         (rm (ns32k-fpu-rm cpu))
         (prod (fmul :f64 rm a b)))
    (setf (aref (ns32k-f cpu) 0) (fadd :f64 rm f0 prod))))

(defns32k polyf (:models (:ns32532))
  ;; F0 = F0 * src1 + src2
  (ns32k-prep2 cpu g1 4 1 g2 4 1)
  (let* ((a (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 0 4 0) #xFFFFFFFF)))
         (b (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 1 4 0) #xFFFFFFFF)))
         (f0 (the (unsigned-byte 32) (logand (aref (ns32k-f cpu) 0) #xFFFFFFFF)))
         (rm (ns32k-fpu-rm cpu))
         (prod (fmul :f32 rm f0 a))
         (res (fadd :f32 rm prod b)))
    (setf (aref (ns32k-f cpu) 0)
          (logior (logand (aref (ns32k-f cpu) 0) #xFFFFFFFF00000000) res))))

(defns32k polyl (:models (:ns32532))
  (ns32k-prep2 cpu g1 8 1 g2 8 1)
  (let* ((a (ns32k-op-read64 cpu 0 8 0))
         (b (ns32k-op-read64 cpu 1 8 0))
         (f0 (aref (ns32k-f cpu) 0))
         (rm (ns32k-fpu-rm cpu))
         (prod (fmul :f64 rm f0 a)))
    (setf (aref (ns32k-f cpu) 0) (fadd :f64 rm prod b))))

(defns32k scalbf (:models (:ns32532))
  ;; dest = dest * 2^(trunc(src))
  (ns32k-prep2 cpu g1 4 1 g2 4 1)
  (let* ((s (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 0 4 0) #xFFFFFFFF)))
         (d (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 1 4 1) #xFFFFFFFF)))
         (rm (ns32k-fpu-rm cpu)))
    (cond ((or (fnan-p :f32 s) (fnan-p :f32 d))
           (ns32k-op-write64 cpu 1 4 (the (unsigned-byte 64) (fdefault-nan :f32)) 1))
          ((or (fzero-p :f32 d) (finf-p :f32 d))
           (ns32k-op-write64 cpu 1 4 (the (unsigned-byte 64) d) 1))
          (t
           (let* ((n (fcvt-to-int :f32 :rtz s -1024 1024))
                  (res (fround-parts :f32 rm (fsign :f32 d) (+ (funit-exp :f32 d) n) (fsig :f32 d))))
             (ns32k-op-write64 cpu 1 4 (the (unsigned-byte 64) res) 1))))))

(defns32k scalbl (:models (:ns32532))
  (ns32k-prep2 cpu g1 8 1 g2 8 1)
  (let* ((s (ns32k-op-read64 cpu 0 8 0))
         (d (ns32k-op-read64 cpu 1 8 1))
         (rm (ns32k-fpu-rm cpu)))
    (cond ((or (fnan-p :f64 s) (fnan-p :f64 d))
           (ns32k-op-write64 cpu 1 8 (fdefault-nan :f64) 1))
          ((or (fzero-p :f64 d) (finf-p :f64 d))
           (ns32k-op-write64 cpu 1 8 d 1))
          (t
           (let* ((n (fcvt-to-int :f64 :rtz s -4096 4096))
                  (res (fround-parts :f64 rm (fsign :f64 d) (+ (funit-exp :f64 d) n) (fsig :f64 d))))
             (ns32k-op-write64 cpu 1 8 res 1))))))

(defns32k logbf (:models (:ns32532))
  (ns32k-prep2 cpu g1 4 1 g2 4 1)
  (let ((s (the (unsigned-byte 32) (logand (ns32k-op-read64 cpu 0 4 0) #xFFFFFFFF)))
        (rm (ns32k-fpu-rm cpu)))
    (cond ((fnan-p :f32 s)
           (ns32k-op-write64 cpu 1 4 (the (unsigned-byte 64) (fdefault-nan :f32)) 0))
          ((fzero-p :f32 s)
           (ns32k-op-write64 cpu 1 4 (the (unsigned-byte 64) (finfinity :f32 1)) 0))
          ((finf-p :f32 s)
           (ns32k-op-write64 cpu 1 4 (the (unsigned-byte 64) (finfinity :f32 0)) 0))
          (t
           (let* ((exp (+ (funit-exp :f32 s) 23))
                  (res (int-to-f :f32 rm exp)))
             (ns32k-op-write64 cpu 1 4 (the (unsigned-byte 64) res) 0))))))

(defns32k logbl (:models (:ns32532))
  (ns32k-prep2 cpu g1 8 1 g2 8 1)
  (let ((s (ns32k-op-read64 cpu 0 8 0))
        (rm (ns32k-fpu-rm cpu)))
    (cond ((fnan-p :f64 s)
           (ns32k-op-write64 cpu 1 8 (fdefault-nan :f64) 0))
          ((fzero-p :f64 s)
           (ns32k-op-write64 cpu 1 8 (finfinity :f64 1) 0))
          ((finf-p :f64 s)
           (ns32k-op-write64 cpu 1 8 (finfinity :f64 0) 0))
          (t
           (let* ((exp (+ (funit-exp :f64 s) 52))
                  (res (int-to-f :f64 rm exp)))
             (ns32k-op-write64 cpu 1 8 res 0))))))
