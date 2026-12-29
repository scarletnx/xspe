;;;; float.lisp - the floating-point registers: access, the check of their numbers, loads, stores and transfers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Short (32-bit) floats occupy the upper half (IBM bits 0..31 = LSB 32..63)
;;;; of a 64-bit FPR, preserving the lower half on writes. Long (64-bit) floats
;;;; occupy the full 64-bit FPR.

(in-package :isa.s390)

(defmacro f32 (r) `(bit-field (reg fpr ,r) 32 32))
(defmacro set-f32 (r v)
  (let ((rv (gensym "R")) (vv (gensym "V")))
    `(let ((,rv ,r) (,vv (wrap 32 ,v)))
       (set-reg fpr ,rv (logior (ash ,vv 32) (wrap 32 (reg fpr ,rv)))))))
(defmacro f64 (r) `(reg fpr ,r))
(defmacro set-f64 (r v) `(set-reg fpr ,r (wrap 64 ,v)))

;;; ---- Which registers there are ----------------------------------------------

;; S/360 to S/370-XA have FPR 0, 2, 4 and 6 (an extended operand names 0 or 4): another number is a specification
;; exception, which suppresses [S370POP] 9-2. ESA/390 and z/Architecture have all 16 while the AFP-register-control
;; bit, bit 45 of CR0, is one; while it is zero the other twelve are a data exception, DXC 1. An extended operand names
;; 0, 1, 4, 5, 8, 9, 12 or 13, else a specification exception ([ZPOP] 9-9, 9-10, 6-17).
(defmacro hfp-reg (r)
  `(feature-case
     (:esa390 (when (and (/= (logand ,r 9) 0) (not (afp-on))) (data-exception 1)))
     (t (when (/= (logand ,r 9) 0) (raise :specification)))))
(defmacro hfp-xreg (r)
  `(feature-case
     (:esa390 (when (/= (logand ,r 2) 0) (raise :specification))
              (when (and (/= (logand ,r 9) 0) (not (afp-on))) (data-exception 1)))
     (t (when (/= (logand ,r 11) 0) (raise :specification)))))

;;; ---- FPR loads, stores and register transfers ------------------------------

(defs390 ld   (:since :s360)   (:doc "Load FP (64)") (hfp-reg r1) (set-f64 r1 (mem 64 (ea-xbd x2 b1 d1))))
(defs390 ldy  (:since :zarch)  (:doc "Load FP (64, long disp)") (hfp-reg r1) (set-f64 r1 (mem 64 (ea-xby x2 b1 dl dh))))
(defs390 le   (:since :s360)   (:doc "Load FP (32)") (hfp-reg r1) (set-f32 r1 (mem 32 (ea-xbd x2 b1 d1))))
(defs390 ley  (:since :zarch)  (:doc "Load FP (32, long disp)") (hfp-reg r1) (set-f32 r1 (mem 32 (ea-xby x2 b1 dl dh))))
(defs390 std  (:since :s360)   (:doc "Store FP (64)") (hfp-reg r1) (set-mem 64 (ea-xbd x2 b1 d1) (f64 r1)))
(defs390 stdy (:since :zarch)  (:doc "Store FP (64, long disp)") (hfp-reg r1) (set-mem 64 (ea-xby x2 b1 dl dh) (f64 r1)))
(defs390 ste  (:since :s360)   (:doc "Store FP (32)") (hfp-reg r1) (set-mem 32 (ea-xbd x2 b1 d1) (f32 r1)))
(defs390 stey (:since :zarch)  (:doc "Store FP (32, long disp)") (hfp-reg r1) (set-mem 32 (ea-xby x2 b1 dl dh) (f32 r1)))
(defs390 ldr  (:since :s360)   (:doc "Load FP Register (64)") (hfp-reg r1) (hfp-reg r2) (set-f64 r1 (f64 r2)))
(defs390 ler  (:since :s360)   (:doc "Load FP Register (32)") (hfp-reg r1) (hfp-reg r2) (set-f32 r1 (f32 r2)))
(defs390 lzer (:since :esa390) (:doc "Load Zero (32)") (hfp-reg r1) (set-f32 r1 0))
(defs390 lzdr (:since :esa390) (:doc "Load Zero (64)") (hfp-reg r1) (set-f64 r1 0))
(defs390 ldgr (:since :zarch)  (:doc "Load FPR from GPR (64)") (hfp-reg r1) (set-f64 r1 (g64 r2)))
(defs390 lgdr (:since :zarch)  (:doc "Load GPR from FPR (64)") (hfp-reg r2) (set-g64 r1 (f64 r2)))
