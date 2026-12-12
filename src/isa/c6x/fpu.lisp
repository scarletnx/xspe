;;;; fpu.lisp - TI C67x / C674x IEEE 754 single and double floating-point instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Single-precision floats occupy a single 32-bit register; double-precision
;;;; floats occupy an aligned odd:even register pair (even = bits 31..0, odd = bits 63..32).
;;;; IEEE 754 operations delegate to core's primitives (src/core/float.lisp).

(in-package :isa.c6x)

(defc6x addsp.l (:doc "addsp.L src1, xsrc2, dst")
  (set-rf! s dst (fadd :f32 :rne (rf s src1) (rf (xside s x) src2))))
(defc6x addsp.s (:doc "addsp.S src1, xsrc2, dst (C674x)")
  (set-rf! s dst (fadd :f32 :rne (rf s src1) (rf (xside s x) src2))))

(defc6x subsp.l_sp_xsp_sp (:doc "subsp.L src1, xsrc2, dst")
  (set-rf! s dst (fsub :f32 :rne (rf s src1) (rf (xside s x) src2))))
(defc6x subsp.l_xsp_sp_sp (:doc "subsp.L xsrc1, src2, dst")
  (set-rf! s dst (fsub :f32 :rne (rf (xside s x) src1) (rf s src2))))
(defc6x subsp.s_sp_xsp_sp (:doc "subsp.S src1, xsrc2, dst (C674x)")
  (set-rf! s dst (fsub :f32 :rne (rf s src1) (rf (xside s x) src2))))
(defc6x subsp.s_xsp_sp_sp (:doc "subsp.S xsrc1, src2, dst (C674x)")
  (set-rf! s dst (fsub :f32 :rne (rf (xside s x) src1) (rf s src2))))

(defc6x mpysp.m (:doc "mpysp.M src1, xsrc2, dst")
  (set-rf! s dst (fmul :f32 :rne (rf s src1) (rf (xside s x) src2))))

(defc6x abssp.s (:doc "abssp.S xsrc2, dst")
  (set-rf! s dst (logand (rf (xside s x) src2) #x7FFFFFFF)))

(defc6x rcpsp.s (:doc "rcpsp.S xsrc2, dst (1.0f / x)")
  (set-rf! s dst (fdiv :f32 :rne #x3F800000 (rf (xside s x) src2))))

(defc6x rsqrsp.s (:doc "rsqrsp.S xsrc2, dst (1.0f / sqrt(x))")
  (set-rf! s dst (fdiv :f32 :rne #x3F800000 (fsqrt :f32 :rne (rf (xside s x) src2)))))

(defc6x cmpeqsp.s (:doc "cmpeqsp.S src1, xsrc2, dst")
  (set-rf! s dst (if (feq :f32 (rf s src1) (rf (xside s x) src2)) 1 0)))
(defc6x cmpgtsp.s (:doc "cmpgtsp.S src1, xsrc2, dst")
  (set-rf! s dst (if (flt :f32 (rf (xside s x) src2) (rf s src1)) 1 0)))
(defc6x cmpltsp.s (:doc "cmpltsp.S src1, xsrc2, dst")
  (set-rf! s dst (if (flt :f32 (rf s src1) (rf (xside s x) src2)) 1 0)))

;; Double precision (odd:even pairs)
(defc6x adddp.l (:doc "adddp.L src1_64, xsrc2_64, dst64")
  (set-rf64! s dst (fadd :f64 :rne (rf64 s src1) (rf64 (xside s x) src2))))
(defc6x adddp.s (:doc "adddp.S src1_64, xsrc2_64, dst64 (C674x)")
  (set-rf64! s dst (fadd :f64 :rne (rf64 s src1) (rf64 (xside s x) src2))))

(defc6x subdp.l_dp_xdp_dp (:doc "subdp.L src1_64, xsrc2_64, dst64")
  (set-rf64! s dst (fsub :f64 :rne (rf64 s src1) (rf64 (xside s x) src2))))
(defc6x subdp.l_xdp_dp_dp (:doc "subdp.L xsrc1_64, src2_64, dst64")
  (set-rf64! s dst (fsub :f64 :rne (rf64 (xside s x) src1) (rf64 s src2))))
(defc6x subdp.s_dp_xdp_dp (:doc "subdp.S src1_64, xsrc2_64, dst64 (C674x)")
  (set-rf64! s dst (fsub :f64 :rne (rf64 s src1) (rf64 (xside s x) src2))))
(defc6x subdp.s_xdp_dp_dp (:doc "subdp.S xsrc1_64, src2_64, dst64 (C674x)")
  (set-rf64! s dst (fsub :f64 :rne (rf64 (xside s x) src1) (rf64 s src2))))

(defc6x mpydp.m (:doc "mpydp.M src1_64, xsrc2_64, dst64")
  (set-rf64! s dst (fmul :f64 :rne (rf64 s src1) (rf64 (xside s x) src2))))

(defc6x mpyspdp.m (:doc "mpyspdp.M src1_sp, xsrc2_dp, dst64")
  (set-rf64! s dst (fmul :f64 :rne (fcvt :f64 :f32 :rne (rf s src1)) (rf64 (xside s x) src2))))

(defc6x mpysp2dp.m (:doc "mpysp2dp.M src1_sp, xsrc2_sp, dst64")
  (set-rf64! s dst (fmul :f64 :rne (fcvt :f64 :f32 :rne (rf s src1))
                                   (fcvt :f64 :f32 :rne (rf (xside s x) src2)))))

(defc6x absdp.s (:doc "absdp.S src2:src1, dst64")
  (let ((v (logior (rf s src1) (ash (the (unsigned-byte 64) (rf s src2)) 32))))
    (set-rf64! s dst (logand v #x7FFFFFFFFFFFFFFF))))

(defc6x rcpdp.s (:doc "rcpdp.S src2:src1, dst64 (1.0d / x)")
  (let ((v (logior (rf s src1) (ash (the (unsigned-byte 64) (rf s src2)) 32))))
    (set-rf64! s dst (fdiv :f64 :rne #x3FF0000000000000 v))))

(defc6x rsqrdp.s (:doc "rsqrdp.S src2:src1, dst64 (1.0d / sqrt(x))")
  (let ((v (logior (rf s src1) (ash (the (unsigned-byte 64) (rf s src2)) 32))))
    (set-rf64! s dst (fdiv :f64 :rne #x3FF0000000000000 (fsqrt :f64 :rne v)))))

(defc6x cmpeqdp.s (:doc "cmpeqdp.S src1_64, xsrc2_64, dst")
  (set-rf! s dst (if (feq :f64 (rf64 s src1) (rf64 (xside s x) src2)) 1 0)))
(defc6x cmpgtdp.s (:doc "cmpgtdp.S src1_64, xsrc2_64, dst")
  (set-rf! s dst (if (flt :f64 (rf64 (xside s x) src2) (rf64 s src1)) 1 0)))
(defc6x cmpltdp.s (:doc "cmpltdp.S src1_64, xsrc2_64, dst")
  (set-rf! s dst (if (flt :f64 (rf64 s src1) (rf64 (xside s x) src2)) 1 0)))

;; Conversions
(defc6x intsp.l (:doc "intsp.L xsrc2, dst")
  (set-rf! s dst (int-to-f :f32 :rne (sext 32 (rf (xside s x) src2)))))
(defc6x intspu.l (:doc "intspu.L xsrc2, dst")
  (set-rf! s dst (int-to-f :f32 :rne (rf (xside s x) src2))))
(defc6x intdp.l (:doc "intdp.L xsrc2, dst64")
  (set-rf64! s dst (int-to-f :f64 :rne (sext 32 (rf (xside s x) src2)))))
(defc6x intdpu.l (:doc "intdpu.L xsrc2, dst64")
  (set-rf64! s dst (int-to-f :f64 :rne (rf (xside s x) src2))))

(defc6x spint.l (:doc "spint.L xsrc2, dst (round to nearest)")
  (let ((v (rf (xside s x) src2)))
    (set-rf! s dst (if (fnan-p :f32 v) #x7FFFFFFF (wrap 32 (fcvt-to-int :f32 :rne v -2147483648 2147483647))))))
(defc6x sptrunc.l (:doc "sptrunc.L xsrc2, dst (truncate toward zero)")
  (let ((v (rf (xside s x) src2)))
    (set-rf! s dst (if (fnan-p :f32 v) #x7FFFFFFF (wrap 32 (fcvt-to-int :f32 :rtz v -2147483648 2147483647))))))

(defc6x dpint.l (:doc "dpint.L src2:src1, dst (round to nearest)")
  (let ((v (logior (rf s src1) (ash (the (unsigned-byte 64) (rf s src2)) 32))))
    (set-rf! s dst (if (fnan-p :f64 v) #x7FFFFFFF (wrap 32 (fcvt-to-int :f64 :rne v -2147483648 2147483647))))))
(defc6x dptrunc.l (:doc "dptrunc.L src2:src1, dst (truncate toward zero)")
  (let ((v (logior (rf s src1) (ash (the (unsigned-byte 64) (rf s src2)) 32))))
    (set-rf! s dst (if (fnan-p :f64 v) #x7FFFFFFF (wrap 32 (fcvt-to-int :f64 :rtz v -2147483648 2147483647))))))

(defc6x spdp.s (:doc "spdp.S xsrc2, dst64")
  (set-rf64! s dst (fcvt :f64 :f32 :rne (rf (xside s x) src2))))
(defc6x dpsp.l (:doc "dpsp.L src2:src1, dst")
  (let ((v (logior (rf s src1) (ash (the (unsigned-byte 64) (rf s src2)) 32))))
    (set-rf! s dst (fcvt :f32 :f64 :rne v))))
