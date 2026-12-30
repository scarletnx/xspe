;;;; fpmode.lisp - AArch32 VFP float modes declared (src/core/fmode.lisp): where FPSCR's rules leave IEEE 754.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The rules are armfp.lisp's (the pseudocode's FPProcessNaNs, FPUnpack, FPRoundBase, Arm ARM J1.2);
;;;; this says them as data, for isel. One mode, :fpscr, on both A32 and T32: FPSCR's fields select
;;;; its variants (Len/Stride scalar mode 0, RMode the rounding, FZ flush to zero, DN default NaN,
;;;; AHP alternative half precision).

(in-package :isa.a32)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defmacro def-a32-float-mode (isa)
    `(deffloat-mode ,isa :fpscr
       :formats (:f32 :f64)
       :control (fpscr (len 16 3) (stride 20 2) (rmode 22 2) (fz 24 1) (dn 25 1) (ahp 26 1)) :reset 0
       :rounding (:rne :rup :rdn :rtz :field (22 2) :codes (:rne :rup :rdn :rtz))
       ;; FPProcessNaNs: the first signalling NaN in operand order quieted, else the first quiet NaN
       :nan-rule :snan-first
       ;; FPDefaultNaN: sign 0, the exponent's ones, the fraction's top bit: the core's
       :default-nan :core
       :dn (25)
       :snan :quieted
       ;; FPUnpack with FZ: a subnormal operand is a zero of its sign, IDC set; FPRound with FZ: a result
       ;; tiny before rounding is a zero of its sign, UFC alone
       :daz (24) :daz-flag :idc
       :ftz (24) :ftz-tiny :before
       :tininess :before
       ;; FPSCR's cumulative flags; no traps (Arm ARM J1.2 / armfp.lisp)
       :exceptions (:slot fpscr :sticky ((:invalid 0) (:divzero 1) (:overflow 2) (:underflow 3) (:inexact 4)
                                         (:denormal 7))
                    :traps nil)
       :inf-nan :ieee
       :denormals :ieee
       :fused t
       ;; FPMulAdd's NaNs (FPProcessNaNs3): the addend's first, then the factors'; and a quiet NaN addend with
       ;; infinity times zero is the default NaN (IOC), not that addend
       :fma-nan-order (:addend :first :second)
       :fma-qnan-addend-invalid t)))

(def-a32-float-mode a32)
(def-a32-float-mode t32)
