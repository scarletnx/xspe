;;;; dsp.lisp - NDS32 V3 DSP extension: SIMD, 64-bit and fractional arithmetic, loop registers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [RVP-0911], Andes's proposal of this extension for RISC-V, has an operation
;;;; for each name; [GCC-NDS32] nds32-dspext.md agrees and gives the order of the
;;;; operands and of the register pairs. A saturation sets PSW.OV and nothing here
;;;; clears it. Lane 0 is bits 15:0 (7:0) of a register in both endiannesses.

(in-package :isa.nds32)

;;; ---- Lanes and saturation -------------------------------------------------

(defun nds-ssat (cpu n v)
  "V clamped to N bits signed, setting PSW.OV when it was outside"
  (declare (type nds32 cpu) (type (unsigned-byte 8) n) (type (signed-byte 64) v))
  (let* ((hi (- (ash 1 (- n 1)) 1))
         (lo (- (- hi) 1)))
    (cond ((> v hi) (nds-set-ov cpu) hi)
          ((< v lo) (nds-set-ov cpu) lo)
          (t v))))

(defun nds-usat (cpu n v)
  "V clamped to N bits unsigned, setting PSW.OV when it was outside"
  (declare (type nds32 cpu) (type (unsigned-byte 8) n) (type (signed-byte 64) v))
  (let ((hi (- (ash 1 n) 1)))
    (cond ((> v hi) (nds-set-ov cpu) hi)
          ((< v 0) (nds-set-ov cpu) 0)
          (t v))))

(defmacro nds-lane (signed-p n i x)
  "lane I (a literal) of N bits of X"
  `(,(if signed-p 'sext 'wrap) ,n (ldb (byte ,n ,(* n i)) ,x)))

(defmacro nds-h0 (x) `(nds-lane t 16 0 ,x))
(defmacro nds-h1 (x) `(nds-lane t 16 1 ,x))

(defmacro define-nds-simd (name signed-p n ((x y) &optional (rb '(reg gpr rb))) value doc)
  "rt's lanes of N bits = VALUE of the lanes X of ra and Y of RB"
  `(defnds ,name (:doc ,doc)
     (let ((a (reg gpr ra)) (b ,rb))
       (declare (ignorable b))
       (set-reg gpr rt
                (logior ,@(loop for i below (/ 32 n)
                                collect `(let ((,x (nds-lane ,signed-p ,n ,i a))
                                               ,@(when y `((,y (nds-lane ,signed-p ,n ,i b)))))
                                           (ash (wrap ,n ,value) ,(* n i)))))))))

;;; ---- Add and subtract: five kinds, straight, crossed and by word ----------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun nds-fit (kind n v)
    "V, an exact sum or difference of N-bit lanes, as KIND leaves it"
    (ecase kind
      (:wrap v)
      (:k `(nds-ssat cpu ,n ,v))
      (:uk `(nds-usat cpu ,n ,v))
      ((:r :ur) `(ash ,v -1)))))

(defmacro define-nds-addsub (kind signed-p (add16 sub16 cras16 crsa16 add8 sub8) doc)
  `(progn
     (define-nds-simd ,add16 ,signed-p 16 ((x y)) ,(nds-fit kind 16 '(+ x y)) ,(format nil "16-bit Add, ~A" doc))
     (define-nds-simd ,sub16 ,signed-p 16 ((x y)) ,(nds-fit kind 16 '(- x y)) ,(format nil "16-bit Subtract, ~A" doc))
     (define-nds-simd ,add8 ,signed-p 8 ((x y)) ,(nds-fit kind 8 '(+ x y)) ,(format nil "8-bit Add, ~A" doc))
     (define-nds-simd ,sub8 ,signed-p 8 ((x y)) ,(nds-fit kind 8 '(- x y)) ,(format nil "8-bit Subtract, ~A" doc))
     ,@(loop for (name top bottom what) in `((,cras16 + - "Cross Add and Subtract") (,crsa16 - + "Cross Subtract and Add"))
             collect
             `(defnds ,name (:doc ,(format nil "16-bit ~A, ~A" what doc))
                (let ((a (reg gpr ra)) (b (reg gpr rb)))
                  (let ((h1 (,top (nds-lane ,signed-p 16 1 a) (nds-lane ,signed-p 16 0 b)))
                        (h0 (,bottom (nds-lane ,signed-p 16 0 a) (nds-lane ,signed-p 16 1 b))))
                    (set-reg gpr rt (logior (ash (wrap 16 ,(nds-fit kind 16 'h1)) 16)
                                            (wrap 16 ,(nds-fit kind 16 'h0))))))))))

(define-nds-addsub :wrap nil (add16 sub16 cras16 crsa16 add8 sub8) "Modular")
(define-nds-addsub :k t (kadd16 ksub16 kcras16 kcrsa16 kadd8 ksub8) "Signed Saturating")
;; [RVP-0911]'s UKCRSA16 tests the sum only when the difference fits; GCC's
;; pattern saturates each half by itself, as every sibling does, and so does this.
(define-nds-addsub :uk nil (ukadd16 uksub16 ukcras16 ukcrsa16 ukadd8 uksub8) "Unsigned Saturating")
(define-nds-addsub :r t (radd16 rsub16 rcras16 rcrsa16 radd8 rsub8) "Signed Halving")
(define-nds-addsub :ur nil (uradd16 ursub16 urcras16 urcrsa16 uradd8 ursub8) "Unsigned Halving")

(defmacro define-nds-halving-word (name op signed-p doc)
  `(defnds ,name (:doc ,doc)
     (set-reg gpr rt (wrap 32 (ash (,op ,(if signed-p '(sext 32 (reg gpr ra)) '(reg gpr ra))
                                        ,(if signed-p '(sext 32 (reg gpr rb)) '(reg gpr rb)))
                                   -1)))))

(define-nds-halving-word raddw + t "32-bit Add, Signed Halving")
(define-nds-halving-word rsubw - t "32-bit Subtract, Signed Halving")
(define-nds-halving-word uraddw + nil "32-bit Add, Unsigned Halving")
(define-nds-halving-word ursubw - nil "32-bit Subtract, Unsigned Halving")

;;; ---- 64-bit add and subtract on register pairs ----------------------------

(defun nds-add64 (cpu a b)
  "A + B signed, saturating"
  (declare (type nds32 cpu) (type (unsigned-byte 64) a b))
  (let ((s (wrap 64 (+ a b))))
    (if (/= (bit-at (logand (logxor a s) (logxor b s)) 63) 0)
        (progn (nds-set-ov cpu)
               (if (/= (bit-at a 63) 0) #x8000000000000000 #x7FFFFFFFFFFFFFFF))
        s)))

(defun nds-sub64 (cpu a b)
  "A - B signed, saturating"
  (declare (type nds32 cpu) (type (unsigned-byte 64) a b))
  (let ((d (wrap 64 (- a b))))
    (if (/= (bit-at (logand (logxor a b) (logxor a d)) 63) 0)
        (progn (nds-set-ov cpu)
               (if (/= (bit-at a 63) 0) #x8000000000000000 #x7FFFFFFFFFFFFFFF))
        d)))

(defun nds-uadd64 (cpu a b)
  "A + B unsigned, saturating"
  (declare (type nds32 cpu) (type (unsigned-byte 64) a b))
  (let ((s (wrap 64 (+ a b))))
    (if (< s a) (progn (nds-set-ov cpu) #xFFFFFFFFFFFFFFFF) s)))

(defun nds-usub64 (cpu a b)
  "A - B unsigned, saturating"
  (declare (type nds32 cpu) (type (unsigned-byte 64) a b))
  (if (< a b) (progn (nds-set-ov cpu) 0) (wrap 64 (- a b))))

(defmacro define-nds-pair-op (name value doc)
  "rt's pair = VALUE of the pairs A of ra and B of rb"
  `(defnds ,name (:doc ,doc)
     (let ((a (nds-pair-read cpu ra)) (b (nds-pair-read cpu rb)))
       (declare (type (unsigned-byte 64) a b))
       (nds-pair-write cpu rt ,value))))

(define-nds-pair-op add64 (wrap 64 (+ a b)) "64-bit Add")
(define-nds-pair-op sub64 (wrap 64 (- a b)) "64-bit Subtract")
(define-nds-pair-op kadd64 (nds-add64 cpu a b) "64-bit Add, Signed Saturating")
(define-nds-pair-op ksub64 (nds-sub64 cpu a b) "64-bit Subtract, Signed Saturating")
(define-nds-pair-op ukadd64 (nds-uadd64 cpu a b) "64-bit Add, Unsigned Saturating")
(define-nds-pair-op uksub64 (nds-usub64 cpu a b) "64-bit Subtract, Unsigned Saturating")
;; Half of a 65-bit sum or difference: the halves', and the bits shifted out carry
;; when both are 1, borrow when only the subtrahend's is.
(define-nds-pair-op radd64
  (wrap 64 (+ (ash (sext 64 a) -1) (ash (sext 64 b) -1) (logand a b 1))) "64-bit Add, Signed Halving")
(define-nds-pair-op rsub64
  (wrap 64 (- (ash (sext 64 a) -1) (ash (sext 64 b) -1) (logand (logxor a 1) b 1))) "64-bit Subtract, Signed Halving")
(define-nds-pair-op uradd64
  (wrap 64 (+ (ash a -1) (ash b -1) (logand a b 1))) "64-bit Add, Unsigned Halving")
(define-nds-pair-op ursub64
  (wrap 64 (- (ash a -1) (ash b -1) (logand (logxor a 1) b 1))) "64-bit Subtract, Unsigned Halving")

;;; ---- 32 x 32 multiply with a 64-bit accumulator ---------------------------

(defmacro define-nds-mac64 (name signed-p value doc)
  "rt's pair = VALUE of it, ACC, and P the 64-bit product of ra and rb"
  `(defnds ,name (:doc ,doc)
     (let ((acc (nds-pair-read cpu rt))
           (p (wrap 64 ,(if signed-p
                            '(* (sext 32 (reg gpr ra)) (sext 32 (reg gpr rb)))
                            '(* (reg gpr ra) (reg gpr rb))))))
       (declare (type (unsigned-byte 64) acc p))
       (nds-pair-write cpu rt ,value))))

(define-nds-mac64 smar64 t (wrap 64 (+ acc p)) "Signed Multiply and Add to 64 Bits")
(define-nds-mac64 umar64 nil (wrap 64 (+ acc p)) "Unsigned Multiply and Add to 64 Bits")
(define-nds-mac64 smsr64 t (wrap 64 (- acc p)) "Signed Multiply and Subtract from 64 Bits")
(define-nds-mac64 umsr64 nil (wrap 64 (- acc p)) "Unsigned Multiply and Subtract from 64 Bits")
(define-nds-mac64 kmar64 t (nds-add64 cpu acc p) "Signed Multiply and Saturating Add to 64 Bits")
(define-nds-mac64 ukmar64 nil (nds-uadd64 cpu acc p) "Unsigned Multiply and Saturating Add to 64 Bits")
(define-nds-mac64 kmsr64 t (nds-sub64 cpu acc p) "Signed Multiply and Saturating Subtract from 64 Bits")
(define-nds-mac64 ukmsr64 nil (nds-usub64 cpu acc p) "Unsigned Multiply and Saturating Subtract from 64 Bits")

;;; ---- 16 x 16 multiplies ---------------------------------------------------
;;; TT, BB, TB and BT are the products of ra's and rb's halves, ra's named first.

(defmacro with-nds-products (&body body)
  `(let* ((a (reg gpr ra)) (b (reg gpr rb))
          (tt (* (nds-h1 a) (nds-h1 b))) (bb (* (nds-h0 a) (nds-h0 b)))
          (tb (* (nds-h1 a) (nds-h0 b))) (bt (* (nds-h0 a) (nds-h1 b))))
     (declare (ignorable tt bb tb bt))
     ,@body))

(defmacro define-nds-dots (&rest rows)
  "(NAME VALUE DOC): rt = VALUE, which a set of the products always fits"
  `(progn ,@(loop for (name value doc) in rows
                  collect `(defnds ,name (:doc ,doc)
                             (with-nds-products (set-reg gpr rt (wrap 32 ,value)))))))

(define-nds-dots
  (smbb bb "Signed Multiply Bottom x Bottom")
  (smbt bt "Signed Multiply Bottom x Top")
  (smtt tt "Signed Multiply Top x Top")
  (smds (- tt bb) "Signed Multiply Two Halves and Subtract")
  (smdrs (- bb tt) "Signed Multiply Two Halves and Reverse Subtract")
  (smxds (- tb bt) "Signed Crossed Multiply Two Halves and Subtract")
  (kmda (nds-ssat cpu 32 (+ tt bb)) "Signed Multiply Two Halves and Add, Saturating")
  (kmxda (nds-ssat cpu 32 (+ tb bt)) "Signed Crossed Multiply Two Halves and Add, Saturating"))

(defmacro define-nds-dots-acc (&rest rows)
  "(NAME VALUE DOC): rt = rt + VALUE, saturating"
  `(progn ,@(loop for (name value doc) in rows
                  collect `(defnds ,name (:doc ,(format nil "~A, Saturating" doc))
                             (with-nds-products
                               (set-reg gpr rt (wrap 32 (nds-ssat cpu 32 (+ (sext 32 (reg gpr rt)) ,value)))))))))

(define-nds-dots-acc
  (kmabb bb "Signed Multiply Bottom x Bottom and Add")
  (kmabt bt "Signed Multiply Bottom x Top and Add")
  (kmatt tt "Signed Multiply Top x Top and Add")
  (kmada (+ tt bb) "Signed Multiply Two Halves and Two Adds")
  (kmaxda (+ tb bt) "Signed Crossed Multiply Two Halves and Two Adds")
  (kmads (- tt bb) "Signed Multiply Two Halves, Subtract and Add")
  (kmadrs (- bb tt) "Signed Multiply Two Halves, Reverse Subtract and Add")
  (kmaxds (- tb bt) "Signed Crossed Multiply Two Halves, Subtract and Add")
  (kmsda (- (+ tt bb)) "Signed Multiply Two Halves and Two Subtracts")
  (kmsxda (- (+ tb bt)) "Signed Crossed Multiply Two Halves and Two Subtracts"))

(defmacro define-nds-dots-64 (&rest rows)
  "(NAME VALUE DOC): rt's pair = itself + VALUE, modular"
  `(progn ,@(loop for (name value doc) in rows
                  collect `(defnds ,name (:doc ,(format nil "~A 64 Bits" doc))
                             (with-nds-products
                               (nds-pair-write cpu rt (wrap 64 (+ (nds-pair-read cpu rt) ,value))))))))

(define-nds-dots-64
  (smalbb bb "Signed Multiply Bottom x Bottom and Add")
  (smalbt bt "Signed Multiply Bottom x Top and Add")
  (smaltt tt "Signed Multiply Top x Top and Add")
  (smalda (+ tt bb) "Signed Multiply Two Halves and Two Adds")
  (smalxda (+ tb bt) "Signed Crossed Multiply Two Halves and Two Adds")
  (smalds (- tt bb) "Signed Multiply Two Halves, Subtract and Add")
  (smaldrs (- bb tt) "Signed Multiply Two Halves, Reverse Subtract and Add")
  (smalxds (- tb bt) "Signed Crossed Multiply Two Halves, Subtract and Add")
  (smslda (- (+ tt bb)) "Signed Multiply Two Halves and Two Subtracts from")
  (smslxda (- (+ tb bt)) "Signed Crossed Multiply Two Halves and Two Subtracts from"))

(defnds smal (:doc "Signed Multiply rb's Halves and Add to ra's 64 Bits")
  (let ((b (reg gpr rb)))
    (nds-pair-write cpu rt (wrap 64 (+ (nds-pair-read cpu ra) (* (nds-h1 b) (nds-h0 b)))))))

(defmacro define-nds-mul16 (name signed-p crossed-p doc)
  "rt's pair = the product with ra's top half in the high word, with its bottom half in the low"
  `(defnds ,name (:doc ,doc)
     (let ((a (reg gpr ra)) (b (reg gpr rb)))
       (nds-pair-write cpu rt
                       (logior (ash (wrap 32 (* (nds-lane ,signed-p 16 1 a) (nds-lane ,signed-p 16 ,(if crossed-p 0 1) b))) 32)
                               (wrap 32 (* (nds-lane ,signed-p 16 0 a) (nds-lane ,signed-p 16 ,(if crossed-p 1 0) b))))))))

(define-nds-mul16 smul16 t nil "16-bit Signed Multiply to a Pair")
(define-nds-mul16 smulx16 t t "16-bit Signed Crossed Multiply to a Pair")
(define-nds-mul16 umul16 nil nil "16-bit Unsigned Multiply to a Pair")
(define-nds-mul16 umulx16 nil t "16-bit Unsigned Crossed Multiply to a Pair")

;; Q15 x Q15 to Q15: only -1 x -1 saturates.
(defnds khm16 (:doc "16-bit Signed Saturating Q15 Multiply")
  (with-nds-products
    (set-reg gpr rt (logior (ash (wrap 16 (nds-ssat cpu 16 (ash tt -15))) 16)
                            (wrap 16 (nds-ssat cpu 16 (ash bb -15)))))))

(defnds khmx16 (:doc "16-bit Signed Saturating Crossed Q15 Multiply")
  (with-nds-products
    (set-reg gpr rt (logior (ash (wrap 16 (nds-ssat cpu 16 (ash tb -15))) 16)
                            (wrap 16 (nds-ssat cpu 16 (ash bt -15)))))))

;;; ---- 32 x 32 and 32 x 16 multiplies that keep the high word ---------------
;;; Each has a form that rounds (.u): half of the last place kept is added first.

(defmacro define-nds-high-mul (row &rest more)
  "((NAME NAME.U) FACTOR SHIFT USE DOC): P = ra x FACTOR of rb >> SHIFT, rt = USE of P"
  (let ((rows (cons row more)))
    `(progn
       ,@(loop for (names factor shift use doc) in rows
               append (loop for name in names
                            for round in '(nil t)
                            collect `(defnds ,name (:doc ,(format nil "~A~:[~;, Rounding~]" doc round))
                                       (let* ((b (reg gpr rb))
                                              (p (ash (+ (* (sext 32 (reg gpr ra)) ,factor)
                                                         ,(if round (ash 1 (1- shift)) 0))
                                                      ,(- shift))))
                                         (set-reg gpr rt (wrap 32 ,use)))))))))

(define-nds-high-mul
  ((smmul smmul.u) (sext 32 b) 32 p "Signed Multiply, High Word")
  ((kmmac kmmac.u) (sext 32 b) 32 (nds-ssat cpu 32 (+ (sext 32 (reg gpr rt)) p)) "Signed Multiply, High Word, Saturating Add")
  ((kmmsb kmmsb.u) (sext 32 b) 32 (nds-ssat cpu 32 (- (sext 32 (reg gpr rt)) p)) "Signed Multiply, High Word, Saturating Subtract")
  ;; Q31 x Q31 to Q31: only -1 x -1 saturates
  ((kwmmul kwmmul.u) (sext 32 b) 31 (nds-ssat cpu 32 p) "Signed Saturating Q31 Multiply")
  ((smmwb smmwb.u) (nds-h0 b) 16 p "Signed Multiply Word x Bottom Half, High Word")
  ((smmwt smmwt.u) (nds-h1 b) 16 p "Signed Multiply Word x Top Half, High Word")
  ((kmmawb kmmawb.u) (nds-h0 b) 16 (nds-ssat cpu 32 (+ (sext 32 (reg gpr rt)) p)) "Signed Multiply Word x Bottom Half, High Word, Saturating Add")
  ((kmmawt kmmawt.u) (nds-h1 b) 16 (nds-ssat cpu 32 (+ (sext 32 (reg gpr rt)) p)) "Signed Multiply Word x Top Half, High Word, Saturating Add"))

;;; ---- Shifts ---------------------------------------------------------------

(defun nds-round-shr (v n)
  "V >> N, the last bit shifted out added; V for N = 0"
  (declare (type (signed-byte 64) v) (type (unsigned-byte 8) n))
  (if (= n 0) v (ash (+ v (ash 1 (- n 1))) (- n))))

(defmacro define-nds-shifts16 (&rest rows)
  "(NAME IMM-NAME SIGNED-P VALUE DOC): each half X by S, rb's low 4 bits or ib4u"
  `(progn
     ,@(loop for (name imm signed-p value doc) in rows
             append `(,@(when name `((define-nds-simd ,name ,signed-p 16 ((x nil) (logand (reg gpr rb) 15))
                                       (let ((s b)) ,value) ,doc)))
                      (define-nds-simd ,imm ,signed-p 16 ((x nil) ib4u) (let ((s b)) ,value)
                                       ,(format nil "~A Immediate" doc))))))

(define-nds-shifts16
  (sra16 srai16 t (ash x (- s)) "16-bit Shift Right Arithmetic")
  (sra16.u srai16.u t (nds-round-shr x s) "16-bit Rounding Shift Right Arithmetic")
  (srl16 srli16 nil (ash x (- s)) "16-bit Shift Right Logical")
  (srl16.u srli16.u nil (nds-round-shr x s) "16-bit Rounding Shift Right Logical")
  (sll16 slli16 nil (ash x s) "16-bit Shift Left Logical")
  (nil kslli16 t (nds-ssat cpu 16 (ash x s)) "16-bit Saturating Shift Left"))

;; A negative count shifts right, and -16 as far as -15.
(define-nds-simd kslra16 t 16 ((x nil) (sext 5 (logand (reg gpr rb) 31)))
  (if (< b 0) (ash x (- (min (- b) 15))) (nds-ssat cpu 16 (ash x (max b 0))))
  "16-bit Saturating Shift Left or Shift Right Arithmetic")
(define-nds-simd kslra16.u t 16 ((x nil) (sext 5 (logand (reg gpr rb) 31)))
  (if (< b 0) (nds-round-shr x (min (- b) 15)) (nds-ssat cpu 16 (ash x (max b 0))))
  "16-bit Saturating Shift Left or Rounding Shift Right Arithmetic")

(defnds sra.u (:doc "Rounding Shift Right Arithmetic")
  (set-reg gpr rt (wrap 32 (nds-round-shr (sext 32 (reg gpr ra)) (logand (reg gpr rb) 31)))))
(defnds srai.u (:doc "Rounding Shift Right Arithmetic Immediate")
  (set-reg gpr rt (wrap 32 (nds-round-shr (sext 32 (reg gpr ra)) ib5u))))
(defnds kslli (:doc "Saturating Shift Left Immediate")
  (set-reg gpr rt (wrap 32 (nds-ssat cpu 32 (ash (sext 32 (reg gpr ra)) ib5u)))))

;;; ---- Compare, minimum, maximum, clip, absolute value ----------------------

(defmacro define-nds-lanes (&rest rows)
  "(NAME SIGNED-P N VALUE DOC): VALUE of the lanes X and Y"
  `(progn ,@(loop for (name signed-p n value doc) in rows
                  collect `(define-nds-simd ,name ,signed-p ,n ((x y)) ,value ,doc))))

(define-nds-lanes
  (cmpeq16 nil 16 (if (= x y) #xFFFF 0) "16-bit Compare Equal")
  (cmpeq8 nil 8 (if (= x y) #xFF 0) "8-bit Compare Equal")
  (scmplt16 t 16 (if (< x y) #xFFFF 0) "16-bit Signed Compare Less Than")
  (scmplt8 t 8 (if (< x y) #xFF 0) "8-bit Signed Compare Less Than")
  (scmple16 t 16 (if (<= x y) #xFFFF 0) "16-bit Signed Compare Less or Equal")
  (scmple8 t 8 (if (<= x y) #xFF 0) "8-bit Signed Compare Less or Equal")
  (ucmplt16 nil 16 (if (< x y) #xFFFF 0) "16-bit Unsigned Compare Less Than")
  (ucmplt8 nil 8 (if (< x y) #xFF 0) "8-bit Unsigned Compare Less Than")
  (ucmple16 nil 16 (if (<= x y) #xFFFF 0) "16-bit Unsigned Compare Less or Equal")
  (ucmple8 nil 8 (if (<= x y) #xFF 0) "8-bit Unsigned Compare Less or Equal")
  (smax16 t 16 (max x y) "16-bit Signed Maximum")
  (smax8 t 8 (max x y) "8-bit Signed Maximum")
  (smin16 t 16 (min x y) "16-bit Signed Minimum")
  (smin8 t 8 (min x y) "8-bit Signed Minimum")
  (umax16 nil 16 (max x y) "16-bit Unsigned Maximum")
  (umax8 nil 8 (max x y) "8-bit Unsigned Maximum")
  (umin16 nil 16 (min x y) "16-bit Unsigned Minimum")
  (umin8 nil 8 (min x y) "8-bit Unsigned Minimum"))

(define-nds-simd sclip16 t 16 ((x nil) ib4u) (nds-ssat cpu (+ b 1) x) "16-bit Clip to [-2^imm, 2^imm - 1]")
(define-nds-simd uclip16 t 16 ((x nil) ib4u) (nds-usat cpu b x) "16-bit Clip to [0, 2^imm - 1]")
(define-nds-simd kabs16 t 16 ((x nil) 0) (nds-ssat cpu 16 (abs x)) "16-bit Saturating Absolute Value")
(define-nds-simd kabs8 t 8 ((x nil) 0) (nds-ssat cpu 8 (abs x)) "8-bit Saturating Absolute Value")

;;; ---- Pack, unpack, pick, extract ------------------------------------------

(defmacro define-nds-unpack (&rest rows)
  "(SIGNED UNSIGNED HIGH LOW): the bytes HIGH and LOW of ra, extended, are rt's halves"
  `(progn
     ,@(loop for (signed unsigned high low) in rows
             append (loop for name in (list signed unsigned)
                          for signed-p in '(t nil)
                          collect `(defnds ,name (:doc ,(format nil "~:[Zero~;Sign~]-Extend Bytes ~D and ~D to Halves" signed-p high low))
                                     (let ((a (reg gpr ra)))
                                       (set-reg gpr rt (logior (ash (wrap 16 (nds-lane ,signed-p 8 ,high a)) 16)
                                                               (wrap 16 (nds-lane ,signed-p 8 ,low a))))))))))

(define-nds-unpack
  (sunpkd810 zunpkd810 1 0) (sunpkd820 zunpkd820 2 0)
  (sunpkd830 zunpkd830 3 0) (sunpkd831 zunpkd831 3 1))

(defmacro define-nds-pack (&rest rows)
  "(NAME HIGH LOW): half HIGH of ra over half LOW of rb"
  `(progn ,@(loop for (name high low) in rows
                  collect `(defnds ,name (:doc ,(format nil "Pack Half ~D of ra over Half ~D of rb" high low))
                             (set-reg gpr rt (logior (ash (nds-lane nil 16 ,high (reg gpr ra)) 16)
                                                     (nds-lane nil 16 ,low (reg gpr rb))))))))

(define-nds-pack (pkbb16 0 0) (pkbt16 0 1) (pktb16 1 0) (pktt16 1 1))

(defnds insb (:doc "Insert Byte 0 of ra at Byte ib2u of rt")
  (let ((p (* 8 ib2u)))
    (set-reg gpr rt (logior (logand (reg gpr rt) (logxor (ash #xFF p) #xFFFFFFFF))
                            (ash (wrap 8 (reg gpr ra)) p)))))

(defnds bpick (:doc "Pick ra's Bits where rd's are 1, rb's where they are 0")
  (let ((c (reg gpr rd)))
    (set-reg gpr rt (logior (logand (reg gpr ra) c)
                            (logand (reg gpr rb) (logxor c #xFFFFFFFF))))))

(defnds wext (:doc "Extract a Word of ra's 64 Bits from Bit rb[4:0]")
  (set-reg gpr rt (wrap 32 (ash (nds-pair-read cpu ra) (- (logand (reg gpr rb) 31))))))
(defnds wexti (:doc "Extract a Word of ra's 64 Bits from Bit ib5u")
  (set-reg gpr rt (wrap 32 (ash (nds-pair-read cpu ra) (- ib5u)))))

(defun nds-reverse-bits (v msb)
  "bits MSB..0 of V in the other order, zeros above them"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) msb))
  (let ((r 0))
    (declare (type (unsigned-byte 32) r))
    (dotimes (i 32)
      (when (<= i msb) (setf r (logior (wrap 32 (ash r 1)) (bit-at v i)))))
    r))

(defnds bitrev (:doc "Reverse Bits rb[4:0]..0")
  (set-reg gpr rt (nds-reverse-bits (reg gpr ra) (logand (reg gpr rb) 31))))
(defnds bitrevi (:doc "Reverse Bits ib5u..0")
  (set-reg gpr rt (nds-reverse-bits (reg gpr ra) ib5u)))

;;; ---- Hardware loop registers ----------------------------------------------
;;; The operand is PC-relative as a branch's ([BINUTILS] ATTR_PCREL).

(defnds mtlbi (:doc "LB = PC + the Offset")
  (setf (aref (nds32-usr cpu) +usr-lb+) (wrap 32 (+ (nds32-pc cpu) (ash (sext 16 i16s1) 1)))))
(defnds mtlei (:doc "LE = PC + the Offset")
  (setf (aref (nds32-usr cpu) +usr-le+) (wrap 32 (+ (nds32-pc cpu) (ash (sext 16 i16s1) 1)))))
