;;;; fpu.lisp - OpenRISC 1000 ORFPX32 (single) and ORFPX64A32 (double) IEEE 754 semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [OR1KARCH] chapter 16 (ORFPX32 / ORFPX64A32) using core's IEEE 754 primitives
;;;; (src/core/float.lisp). All 44 floating-point instructions (22 single + 22 double).

(in-package :isa.or1k)

;;; ---- ORFPX32 single-precision arithmetic and conversions ------------------

(defor1k lf-add-s (:asm "lf.add.s" rd ra rb) (:doc "FP Add Single")
  (let ((rm (or1k-fp-rm cpu)) (a (reg gpr ra)) (b (reg gpr rb)))
    (or1k-fp-accrue cpu (fflags fadd :f32 rm a b))
    (set-reg gpr rd (fadd :f32 rm a b))))

(defor1k lf-sub-s (:asm "lf.sub.s" rd ra rb) (:doc "FP Subtract Single")
  (let ((rm (or1k-fp-rm cpu)) (a (reg gpr ra)) (b (reg gpr rb)))
    (or1k-fp-accrue cpu (fflags fsub :f32 rm a b))
    (set-reg gpr rd (fsub :f32 rm a b))))

(defor1k lf-mul-s (:asm "lf.mul.s" rd ra rb) (:doc "FP Multiply Single")
  (let ((rm (or1k-fp-rm cpu)) (a (reg gpr ra)) (b (reg gpr rb)))
    (or1k-fp-accrue cpu (fflags fmul :f32 rm a b))
    (set-reg gpr rd (fmul :f32 rm a b))))

(defor1k lf-div-s (:asm "lf.div.s" rd ra rb) (:doc "FP Divide Single")
  (let ((rm (or1k-fp-rm cpu)) (a (reg gpr ra)) (b (reg gpr rb)))
    (or1k-fp-accrue cpu (fflags fdiv :f32 rm a b))
    (set-reg gpr rd (fdiv :f32 rm a b))))

(defor1k lf-rem-s (:asm "lf.rem.s" rd ra rb) (:doc "FP Remainder Single")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (or1k-fp-accrue cpu (fflags frem :f32 a b))
    (set-reg gpr rd (frem :f32 a b))))

(defor1k lf-madd-s (:asm "lf.madd.s" rd ra rb) (:doc "FP Multiply-Add Single (rD += rA * rB)")
  (let ((rm (or1k-fp-rm cpu)) (a (reg gpr ra)) (b (reg gpr rb)) (c (reg gpr rd)))
    (or1k-fp-accrue cpu (fflags ffma :f32 rm a b c))
    (set-reg gpr rd (ffma :f32 rm a b c))))

(defor1k lf-itof-s (:asm "lf.itof.s" rd ra) (:doc "Convert Signed Int32 to Single")
  (let ((rm (or1k-fp-rm cpu)) (v (sext 32 (reg gpr ra))))
    (or1k-fp-accrue cpu (fflags int-to-f :f32 rm v))
    (set-reg gpr rd (int-to-f :f32 rm v))))

(defor1k lf-ftoi-s (:asm "lf.ftoi.s" rd ra) (:doc "Convert Single to Signed Int32")
  (let ((rm (or1k-fp-rm cpu)) (a (reg gpr ra)))
    (if (fnan-p :f32 a)
        (progn (or1k-fp-accrue cpu 1)
               (set-reg gpr rd #x80000000))
        (progn (or1k-fp-accrue cpu (fflags fcvt-to-int :f32 rm a -2147483648 2147483647))
               (set-reg gpr rd (wrap 32 (fcvt-to-int :f32 rm a -2147483648 2147483647)))))))

;;; ---- ORFPX32 single-precision comparisons (write SR.F) --------------------

(defor1k lf-sfeq-s (:asm "lf.sfeq.s" ra rb) (:doc "FP Set Flag if Equal Single")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (or1k-fp-accrue cpu (fflags feq :f32 a b))
    (set-reg-field sr f (feq :f32 a b))))

(defor1k lf-sfne-s (:asm "lf.sfne.s" ra rb) (:doc "FP Set Flag if Not Equal Single")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (or1k-fp-accrue cpu (fflags feq :f32 a b))
    (set-reg-field sr f (logand (logxor 1 (feq :f32 a b)) (logxor 1 (funord :f32 a b))))))

(defor1k lf-sfgt-s (:asm "lf.sfgt.s" ra rb) (:doc "FP Set Flag if Greater Than Single")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (when (/= (fcmp-signals :f32 :lt b a) 0) (or1k-fp-accrue cpu 1))
    (set-reg-field sr f (flt :f32 b a))))

(defor1k lf-sfge-s (:asm "lf.sfge.s" ra rb) (:doc "FP Set Flag if Greater or Equal Single")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (when (/= (fcmp-signals :f32 :le b a) 0) (or1k-fp-accrue cpu 1))
    (set-reg-field sr f (fle :f32 b a))))

(defor1k lf-sflt-s (:asm "lf.sflt.s" ra rb) (:doc "FP Set Flag if Less Than Single")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (when (/= (fcmp-signals :f32 :lt a b) 0) (or1k-fp-accrue cpu 1))
    (set-reg-field sr f (flt :f32 a b))))

(defor1k lf-sfle-s (:asm "lf.sfle.s" ra rb) (:doc "FP Set Flag if Less or Equal Single")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (when (/= (fcmp-signals :f32 :le a b) 0) (or1k-fp-accrue cpu 1))
    (set-reg-field sr f (fle :f32 a b))))

(defor1k lf-sfueq-s (:asm "lf.sfueq.s" ra rb) (:doc "FP Set Flag if Unordered or Equal Single")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (set-reg-field sr f (logior (funord :f32 a b) (feq :f32 a b)))))

(defor1k lf-sfune-s (:asm "lf.sfune.s" ra rb) (:doc "FP Set Flag if Unordered or Not Equal Single")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (set-reg-field sr f (logxor 1 (feq :f32 a b)))))

(defor1k lf-sfugt-s (:asm "lf.sfugt.s" ra rb) (:doc "FP Set Flag if Unordered or Greater Single")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (set-reg-field sr f (logior (funord :f32 a b) (flt :f32 b a)))))

(defor1k lf-sfuge-s (:asm "lf.sfuge.s" ra rb) (:doc "FP Set Flag if Unordered or Greater/Equal Single")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (set-reg-field sr f (logior (funord :f32 a b) (fle :f32 b a)))))

(defor1k lf-sfult-s (:asm "lf.sfult.s" ra rb) (:doc "FP Set Flag if Unordered or Less Single")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (set-reg-field sr f (logior (funord :f32 a b) (flt :f32 a b)))))

(defor1k lf-sfule-s (:asm "lf.sfule.s" ra rb) (:doc "FP Set Flag if Unordered or Less/Equal Single")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (set-reg-field sr f (logior (funord :f32 a b) (fle :f32 a b)))))

(defor1k lf-sfun-s (:asm "lf.sfun.s" ra rb) (:doc "FP Set Flag if Unordered Single")
  (set-reg-field sr f (funord :f32 (reg gpr ra) (reg gpr rb))))

(defor1k lf-cust1-s (:asm "lf.cust1.s" ra rb) (:doc "FP Custom Single")
  (declare (ignore ra rb))
  (raise :cust))

;;; ---- ORFPX64A32 double-precision arithmetic and conversions ---------------

(defor1k lf-add-d32 (:asm "lf.add.d" (dp rd rdoff) (dp ra raoff) (dp rb rboff)) (:doc "FP Add Double")
  (let ((rm (or1k-fp-rm cpu)) (a (or1k-dreg-read cpu ra raoff)) (b (or1k-dreg-read cpu rb rboff)))
    (or1k-fp-accrue cpu (fflags fadd :f64 rm a b))
    (or1k-dreg-write cpu rd rdoff (fadd :f64 rm a b))))

(defor1k lf-sub-d32 (:asm "lf.sub.d" (dp rd rdoff) (dp ra raoff) (dp rb rboff)) (:doc "FP Subtract Double")
  (let ((rm (or1k-fp-rm cpu)) (a (or1k-dreg-read cpu ra raoff)) (b (or1k-dreg-read cpu rb rboff)))
    (or1k-fp-accrue cpu (fflags fsub :f64 rm a b))
    (or1k-dreg-write cpu rd rdoff (fsub :f64 rm a b))))

(defor1k lf-mul-d32 (:asm "lf.mul.d" (dp rd rdoff) (dp ra raoff) (dp rb rboff)) (:doc "FP Multiply Double")
  (let ((rm (or1k-fp-rm cpu)) (a (or1k-dreg-read cpu ra raoff)) (b (or1k-dreg-read cpu rb rboff)))
    (or1k-fp-accrue cpu (fflags fmul :f64 rm a b))
    (or1k-dreg-write cpu rd rdoff (fmul :f64 rm a b))))

(defor1k lf-div-d32 (:asm "lf.div.d" (dp rd rdoff) (dp ra raoff) (dp rb rboff)) (:doc "FP Divide Double")
  (let ((rm (or1k-fp-rm cpu)) (a (or1k-dreg-read cpu ra raoff)) (b (or1k-dreg-read cpu rb rboff)))
    (or1k-fp-accrue cpu (fflags fdiv :f64 rm a b))
    (or1k-dreg-write cpu rd rdoff (fdiv :f64 rm a b))))

(defor1k lf-rem-d32 (:asm "lf.rem.d" (dp rd rdoff) (dp ra raoff) (dp rb rboff)) (:doc "FP Remainder Double")
  (let ((a (or1k-dreg-read cpu ra raoff)) (b (or1k-dreg-read cpu rb rboff)))
    (or1k-fp-accrue cpu (fflags frem :f64 a b))
    (or1k-dreg-write cpu rd rdoff (frem :f64 a b))))

(defor1k lf-madd-d32 (:asm "lf.madd.d" (dp rd rdoff) (dp ra raoff) (dp rb rboff)) (:doc "FP Multiply-Add Double")
  (let ((rm (or1k-fp-rm cpu)) (a (or1k-dreg-read cpu ra raoff))
        (b (or1k-dreg-read cpu rb rboff)) (c (or1k-dreg-read cpu rd rdoff)))
    (or1k-fp-accrue cpu (fflags ffma :f64 rm a b c))
    (or1k-dreg-write cpu rd rdoff (ffma :f64 rm a b c))))

(defor1k lf-itof-d32 (:asm "lf.itof.d" (dp rd rdoff) (dp ra raoff)) (:doc "Convert Signed Int64 Pair to Double")
  (let ((rm (or1k-fp-rm cpu)) (v (sext 64 (or1k-dreg-read cpu ra raoff))))
    (or1k-fp-accrue cpu (fflags int-to-f :f64 rm v))
    (or1k-dreg-write cpu rd rdoff (int-to-f :f64 rm v))))

(defor1k lf-ftoi-d32 (:asm "lf.ftoi.d" (dp rd rdoff) (dp ra raoff)) (:doc "Convert Double to Signed Int64 Pair")
  (let ((rm (or1k-fp-rm cpu)) (a (or1k-dreg-read cpu ra raoff)))
    (if (fnan-p :f64 a)
        (progn (or1k-fp-accrue cpu 1)
               (or1k-dreg-write cpu rd rdoff #x8000000000000000))
        (progn (or1k-fp-accrue cpu (fflags fcvt-to-int :f64 rm a -9223372036854775808 9223372036854775807))
               (or1k-dreg-write cpu rd rdoff
                                (wrap 64 (fcvt-to-int :f64 rm a -9223372036854775808 9223372036854775807)))))))

;;; ---- ORFPX64A32 double-precision comparisons (write SR.F) -----------------

(defor1k lf-sfeq-d32 (:asm "lf.sfeq.d" (dp ra raoff) (dp rb rboff)) (:doc "FP Set Flag if Equal Double")
  (let ((a (or1k-dreg-read cpu ra raoff)) (b (or1k-dreg-read cpu rb rboff)))
    (or1k-fp-accrue cpu (fflags feq :f64 a b))
    (set-reg-field sr f (feq :f64 a b))))

(defor1k lf-sfne-d32 (:asm "lf.sfne.d" (dp ra raoff) (dp rb rboff)) (:doc "FP Set Flag if Not Equal Double")
  (let ((a (or1k-dreg-read cpu ra raoff)) (b (or1k-dreg-read cpu rb rboff)))
    (or1k-fp-accrue cpu (fflags feq :f64 a b))
    (set-reg-field sr f (logand (logxor 1 (feq :f64 a b)) (logxor 1 (funord :f64 a b))))))

(defor1k lf-sfgt-d32 (:asm "lf.sfgt.d" (dp ra raoff) (dp rb rboff)) (:doc "FP Set Flag if Greater Than Double")
  (let ((a (or1k-dreg-read cpu ra raoff)) (b (or1k-dreg-read cpu rb rboff)))
    (when (/= (fcmp-signals :f64 :lt b a) 0) (or1k-fp-accrue cpu 1))
    (set-reg-field sr f (flt :f64 b a))))

(defor1k lf-sfge-d32 (:asm "lf.sfge.d" (dp ra raoff) (dp rb rboff)) (:doc "FP Set Flag if Greater or Equal Double")
  (let ((a (or1k-dreg-read cpu ra raoff)) (b (or1k-dreg-read cpu rb rboff)))
    (when (/= (fcmp-signals :f64 :le b a) 0) (or1k-fp-accrue cpu 1))
    (set-reg-field sr f (fle :f64 b a))))

(defor1k lf-sflt-d32 (:asm "lf.sflt.d" (dp ra raoff) (dp rb rboff)) (:doc "FP Set Flag if Less Than Double")
  (let ((a (or1k-dreg-read cpu ra raoff)) (b (or1k-dreg-read cpu rb rboff)))
    (when (/= (fcmp-signals :f64 :lt a b) 0) (or1k-fp-accrue cpu 1))
    (set-reg-field sr f (flt :f64 a b))))

(defor1k lf-sfle-d32 (:asm "lf.sfle.d" (dp ra raoff) (dp rb rboff)) (:doc "FP Set Flag if Less or Equal Double")
  (let ((a (or1k-dreg-read cpu ra raoff)) (b (or1k-dreg-read cpu rb rboff)))
    (when (/= (fcmp-signals :f64 :le a b) 0) (or1k-fp-accrue cpu 1))
    (set-reg-field sr f (fle :f64 a b))))

(defor1k lf-sfueq-d32 (:asm "lf.sfueq.d" (dp ra raoff) (dp rb rboff)) (:doc "FP Set Flag if Unordered or Equal Double")
  (let ((a (or1k-dreg-read cpu ra raoff)) (b (or1k-dreg-read cpu rb rboff)))
    (set-reg-field sr f (logior (funord :f64 a b) (feq :f64 a b)))))

(defor1k lf-sfune-d32 (:asm "lf.sfune.d" (dp ra raoff) (dp rb rboff)) (:doc "FP Set Flag if Unordered or Not Equal Double")
  (let ((a (or1k-dreg-read cpu ra raoff)) (b (or1k-dreg-read cpu rb rboff)))
    (set-reg-field sr f (logxor 1 (feq :f64 a b)))))

(defor1k lf-sfugt-d32 (:asm "lf.sfugt.d" (dp ra raoff) (dp rb rboff)) (:doc "FP Set Flag if Unordered or Greater Double")
  (let ((a (or1k-dreg-read cpu ra raoff)) (b (or1k-dreg-read cpu rb rboff)))
    (set-reg-field sr f (logior (funord :f64 a b) (flt :f64 b a)))))

(defor1k lf-sfuge-d32 (:asm "lf.sfuge.d" (dp ra raoff) (dp rb rboff)) (:doc "FP Set Flag if Unordered or Greater/Equal Double")
  (let ((a (or1k-dreg-read cpu ra raoff)) (b (or1k-dreg-read cpu rb rboff)))
    (set-reg-field sr f (logior (funord :f64 a b) (fle :f64 b a)))))

(defor1k lf-sfult-d32 (:asm "lf.sfult.d" (dp ra raoff) (dp rb rboff)) (:doc "FP Set Flag if Unordered or Less Double")
  (let ((a (or1k-dreg-read cpu ra raoff)) (b (or1k-dreg-read cpu rb rboff)))
    (set-reg-field sr f (logior (funord :f64 a b) (flt :f64 a b)))))

(defor1k lf-sfule-d32 (:asm "lf.sfule.d" (dp ra raoff) (dp rb rboff)) (:doc "FP Set Flag if Unordered or Less/Equal Double")
  (let ((a (or1k-dreg-read cpu ra raoff)) (b (or1k-dreg-read cpu rb rboff)))
    (set-reg-field sr f (logior (funord :f64 a b) (fle :f64 a b)))))

(defor1k lf-sfun-d32 (:asm "lf.sfun.d" (dp ra raoff) (dp rb rboff)) (:doc "FP Set Flag if Unordered Double")
  (set-reg-field sr f (funord :f64 (or1k-dreg-read cpu ra raoff) (or1k-dreg-read cpu rb rboff))))

(defor1k lf-cust1-d32 (:asm "lf.cust1.d" (dp ra raoff) (dp rb rboff)) (:doc "FP Custom Double")
  (declare (ignore ra raoff rb rboff))
  (raise :cust))
