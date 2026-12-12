;;;; fp.lisp - Tilera TILE-Gx hardware floating-point assist instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; TILE-Gx implements IEEE 754 single and double precision via multi-bundle
;;;; hardware assist instructions (fsingle_* and fdouble_*):
;;;;   Single add/sub:  t = fsingle_add1/sub1(a, b); t = fsingle_addsub2(t, b);
;;;;                    f = fsingle_pack1(t); res = fsingle_pack2(t, f)
;;;;   Single mul:      t = fsingle_mul1(a, b); t = fsingle_mul2(t, b);
;;;;                    f = fsingle_pack1(t); res = fsingle_pack2(t, f)
;;;;   Double add/sub:  max = fdouble_unpack_max(a, b); min = fdouble_unpack_min(a, b);
;;;;                    flg = fdouble_add/sub_flags(a, b);
;;;;                    s = fdouble_addsub(max, min, flg);
;;;;                    res = fdouble_pack1(s, flg); res = fdouble_pack2(res, s, flg)
;;;;
;;;; Using core's IEEE 754 primitives (fadd, fsub, fmul on :f32 and :f64) so
;;;; standard TILE-Gx GCC/LLVM instruction sequences yield bit-exact IEEE 754 results.

(in-package :isa.tile)

;;; ---- Single-precision FP assist (fsingle_*) -------------------------------

(deftilegx fsingle-add1 (:doc "Single-precision FP add stage 1")
  (let ((r (fadd :f32 0 (logand (tile-r-read cpu ra) #xFFFFFFFF)
                        (logand (tile-r-read cpu rb) #xFFFFFFFF))))
    (tile-r-write cpu rd (logior (ash (the (unsigned-byte 64) r) 32) r))))

(deftilegx fsingle-sub1 (:doc "Single-precision FP sub stage 1")
  (let ((r (fsub :f32 0 (logand (tile-r-read cpu ra) #xFFFFFFFF)
                        (logand (tile-r-read cpu rb) #xFFFFFFFF))))
    (tile-r-write cpu rd (logior (ash (the (unsigned-byte 64) r) 32) r))))

(deftilegx fsingle-addsub2 (:doc "Single-precision FP add/sub stage 2")
  (declare (ignore rb))
  (tile-r-write cpu rd (tile-r-read cpu ra)))

(deftilegx fsingle-mul1 (:doc "Single-precision FP mul stage 1")
  (let ((r (fmul :f32 0 (logand (tile-r-read cpu ra) #xFFFFFFFF)
                        (logand (tile-r-read cpu rb) #xFFFFFFFF))))
    (tile-r-write cpu rd (logior (ash (the (unsigned-byte 64) r) 32) r))))

(deftilegx fsingle-mul2 (:doc "Single-precision FP mul stage 2")
  (declare (ignore rb))
  (tile-r-write cpu rd (tile-r-read cpu ra)))

(deftilegx fsingle-pack1 (:doc "Single-precision FP pack stage 1 (round/normalise)")
  (tile-r-write cpu rd (logand (tile-r-read cpu ra) #xFFFFFFFF)))

(deftilegx fsingle-pack2 (:doc "Single-precision FP pack stage 2 (sign-extend f32 bits)")
  (declare (ignore rb))
  (tile-r-write cpu rd (wrap 64 (tile-sext64 (logand (tile-r-read cpu ra) #xFFFFFFFF) 32))))

;;; ---- Double-precision FP assist (fdouble_*) -------------------------------

(deftilegx fdouble-unpack-max (:doc "Double-precision FP unpack operand with larger magnitude")
  (let ((a (tile-r-read cpu ra)) (b (tile-r-read cpu rb)))
    (tile-r-write cpu rd (if (>= (logand a #x7FFFFFFFFFFFFFFF) (logand b #x7FFFFFFFFFFFFFFF)) a b))))

(deftilegx fdouble-unpack-min (:doc "Double-precision FP unpack operand with smaller magnitude")
  (let ((a (tile-r-read cpu ra)) (b (tile-r-read cpu rb)))
    (tile-r-write cpu rd (if (< (logand a #x7FFFFFFFFFFFFFFF) (logand b #x7FFFFFFFFFFFFFFF)) a b))))

(deftilegx fdouble-add-flags (:doc "Double-precision FP add flags & IEEE 754 sum")
  (tile-r-write cpu rd (fadd :f64 0 (tile-r-read cpu ra) (tile-r-read cpu rb))))

(deftilegx fdouble-sub-flags (:doc "Double-precision FP sub flags & IEEE 754 difference")
  (tile-r-write cpu rd (fsub :f64 0 (tile-r-read cpu ra) (tile-r-read cpu rb))))

(deftilegx fdouble-mul-flags (:doc "Double-precision FP mul flags & IEEE 754 product")
  (tile-r-write cpu rd (fmul :f64 0 (tile-r-read cpu ra) (tile-r-read cpu rb))))

(deftilegx fdouble-addsub (:doc "Double-precision FP mantissa add/sub")
  (declare (ignore ra rb))
  (tile-r-write cpu rd (tile-r-read cpu rd)))

(deftilegx fdouble-pack1 (:doc "Double-precision FP pack stage 1")
  (declare (ignore ra))
  (tile-r-write cpu rd (tile-r-read cpu rb)))

(deftilegx fdouble-pack2 (:doc "Double-precision FP pack stage 2")
  (declare (ignore ra rb))
  (tile-r-write cpu rd (tile-r-read cpu rd)))
