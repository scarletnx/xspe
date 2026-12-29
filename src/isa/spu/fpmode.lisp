;;;; fpmode.lisp - the SPU's float modes declared (src/core/fmode.lisp): where they leave IEEE 754.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The rules are float.lisp's ([SPUISA] 9.1 and 9.2); this says them as data, for isel. The single's
;;;; extended range first: src/isel/hostmode.lisp takes it for the mode of a host's float unit under which an
;;;; ordinary lane is that unit's own operation.

(in-package :isa.spu)

;; 9.1: every result truncated; a denormal operand is a zero and a result under Smin +0, as every zero is; no
;; infinity and no NaN, exponent 255 one more binade, Smax past it. The FPSCR's slice K keeps OVF, UNF and DIFF
;; (float.lisp's +s-ovf+ and the others): DIFF where IEEE 754 would give another result
(deffloat-mode spu :single
  :formats (:f32)
  :rounding :rtz
  :inf-nan :extended
  :nan-rule :none
  :default-nan nil
  :denormals :none
  :daz t :ftz t :ftz-tiny :before :zero :positive
  :exceptions (:slot fpscr :sticky ((:different 0) (:underflow 1) (:overflow 2)) :slices 32 :traps nil)
  :fused t)

;; 9.2: IEEE 754 but for a denormal operand, a zero of its sign (the Cell's), and a NaN result, the default NaN;
;; Table 9-5 has a flag beside IEEE 754's for a NaN operand and one for a denormal one (float.lisp's +d-nan+, +d-denorm+);
;; the rounding of each slice from the FPSCR (DP-RM: slice 0's bits 106 and 107, slice 1's 104 and 105)
(deffloat-mode spu :double
  :formats (:f64)
  :control (fpscr (rn0 106 2) (rn1 104 2))
  :rounding (:rne :rtz :rup :rdn :field (106 2) :codes (:rne :rtz :rup :rdn))
  :inf-nan :ieee
  :nan-rule :default
  :default-nan :core
  :denormals :ieee
  :daz t :daz-flag :denormal :ftz nil
  :tininess :before
  :exceptions (:slot fpscr :sticky ((:overflow 13) (:underflow 12) (:inexact 11) (:invalid 10) (:nan 9) (:denormal 8))
               :slices 32 :traps nil)
  :fused t)
