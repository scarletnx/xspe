;;;; vecnnp.lisp - z/Architecture conversions of the neural-network data type, and NNPA's query function.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [ZPOP] chapter 26 ("Specialized-Function-Assist Instructions"; the
;;;; conversions 26-144 to 26-148, NNPA 26-62 to 26-68) and figure 24-4,
;;;; whose note 3 gives these conversions to the type one rounding, to
;;;; nearest with ties away from zero.
;;;;
;;;; NNP-data-type 1 is the 16-bit DLFloat of [DLFLOAT]: a sign, a 6-bit
;;;; exponent with the bias 31 and 9 fraction bits. An exponent and fraction
;;;; of zeros are a zero, and there are no subnormals: with any other fraction
;;;; the exponent 0 is as normal as the rest. All ones are the one nonnumeric
;;;; value, NaN or infinity, of either sign.
;;;;
;;;; A type code that is reserved is an IEEE-inexact exception of element 0
;;;; and nothing else; inexactness of the conversion itself is not recognized
;;;; (9-20).

(in-package :isa.s390)

(defmacro nnp-each ((i count) types (&key (vix i) w) word)
  "V1 made of the elements WORD (bfp128.lisp's), of W bits, for each I below COUNT when TYPES holds. Bit 16 of a
   halfword's word: the result is not public (refused by name)"
  `(if ,types
       (let ((r 0) (fl 0))
         (declare (type (unsigned-byte 128) r) (type (unsigned-byte 6) fl))
         (dotimes (,i ,count)
           (let* ((x ,word) (f (logand (bfp-flags x) 47)))
             (declare (type (unsigned-byte 256) x) (type (unsigned-byte 6) f))
             (bfp-trap f ,vix)
             ,@(when (= w 16) '((when (= (bit-at x 16) 1) (refuse +refused-nnp-tiny+))))
             (setq fl (logior fl f) r (set-lane-be ,w r ,i (wrap ,w x)))))
         (bfp-set-flags fl)
         (vout r1 r))
       (progn (bfp-trap 16 0) (bfp-set-flags 16))))

(defun nnp-to-short (a)
  "the word of the NNP number A as a short BFP number: exact; the nonnumeric value is the default NaN, invalid"
  (declare (type (unsigned-byte 16) a))
  (let ((m (logand a #x7FFF)))
    (declare (type (unsigned-byte 15) m))
    (cond ((= m #x7FFF) (bfp-invalid 2))
          ((= m 0) (bfp-word (ash a 16) 0))
          ;; the exponents' biases are 31 and 127, the fractions 9 and 23 bits
          (t (bfp-word (logior (ash (bit-at a 15) 31) (ash (+ m (ash 96 9)) 14)) 0)))))

(defun nnp-from-short (a)
  "the word of the short BFP number A as an NNP number. The least is 1 1/512 x 2^-31: below its half the result is a
   zero with underflow; from the half up the manual does not say (bit 16)"
  (declare (type (unsigned-byte 32) a))
  (let ((m (logand a #x7FFFFFFF)) (sign (ash (bit-at a 31) 15)))
    (declare (type (unsigned-byte 31) m) (type (unsigned-byte 16) sign))
    (cond ((>= m #x7F800000) (bfp-word (logior sign #x7FFF) 1))
          ((= m 0) (bfp-word sign 0))
          ((< m #x2F804000) (bfp-word sign 40))
          ((< m #x30004000) (bfp-word (ash 1 16) 40))
          (t (let ((r (- (ash (+ m #x2000) -14) (ash 96 9))))
               (declare (type (unsigned-byte 17) r))
               (if (>= r #x7FFF) (bfp-word (logior sign #x7FFF) 4) (bfp-word (logior sign r) 0)))))))

(def-vector vclfnh "Vector FP Convert and Lengthen from NNP High"
  (let ((a (vin r2)))
    (declare (type (unsigned-byte 128) a))
    (nnp-each (i 4) (and (= m7 2) (= m6 0)) (:w 32) (nnp-to-short (lane-be 16 a i)))))
(def-vector vclfnl "Vector FP Convert and Lengthen from NNP Low"
  (let ((a (vin r2)))
    (declare (type (unsigned-byte 128) a))
    (nnp-each (i 4) (and (= m7 2) (= m6 0)) (:w 32 :vix (+ i 4)) (nnp-to-short (lane-be 16 a (+ i 4))))))
(def-vector vcrnf "Vector FP Convert and Round to NNP"
  (let ((a (vin r2)) (b (vin r3)))
    (declare (type (unsigned-byte 128) a b))
    (nnp-each (i 8) (and (= m7 0) (= m6 2)) (:w 16) (nnp-from-short (el2 32 a b i)))))

;; BFP tiny is binary16. Its numbers all fit the NNP type; the other way overflows and underflows, rounded as the FPC
;; says, for no instruction field says otherwise
(def-vector vcfn "Vector FP Convert from NNP"
  (let ((a (vin r2)) (rm (fpc-mode)))
    (declare (type (unsigned-byte 128) a) (type (unsigned-byte 3) rm))
    (nnp-each (i 8) (and (= m7 1) (= m6 0)) (:w 16)
      (let* ((h (lane-be 16 a i)) (s (wrap 32 (nnp-to-short h))))
        (declare (type (unsigned-byte 16) h) (type (unsigned-byte 32) s))
        (if (= (logand h #x7FFF) #x7FFF)
            (bfp-word #x7E00 1)
            (bfp-core 16 :f16 rm fcvt :f16 :f32 mode s))))))
(def-vector vcnf "Vector FP Convert to NNP"
  (let ((a (vin r2)))
    (declare (type (unsigned-byte 128) a))
    (nnp-each (i 8) (and (= m7 0) (= m6 1)) (:w 16) (nnp-from-short (fcvt :f32 :f16 0 (lane-be 16 a i))))))

;;; ---- NEURAL NETWORK PROCESSING ASSIST ---------------------------------------------------------

(defun nnpa-assigned-p (fc)
  "1 for the function codes of figure 26-43 other than the query"
  (declare (type (unsigned-byte 8) fc))
  (case fc
    ((16 17 18 19 20 21 32 33 34 35 49 50 51 52 53 64 65 66 67 80 81 96 97 112 113 114 115 240 241) 1)
    (t 0)))

;; not one of the vector forms: a 4-byte instruction, its operands GR0 (the function in bits 56-63) and GR1 (the
;; parameter block, on a doubleword). Function 0 stores what is installed: itself, and the conversions above from and
;; to BFP tiny and short. The tensor functions are refused by name; a code the manual does not assign is its response
;; 0002 with condition code 1
(defs390 nnpa (:since :zarch) (:doc "Neural Network Processing Assist [ZPOP] 26-62")
  (let ((fc (wrap 8 (g64 0))) (a (s390-mask-addr cpu (g64 1))))
    (declare (type (unsigned-byte 8) fc) (type (unsigned-byte 64) a))
    (cond ((= (nnpa-assigned-p fc) 1) (refuse +refused-nnpa+))
          ((/= fc 0)
           (set-g64 0 (logior (logand (g64 0) #x0000FFFFFFFFFFFF) (ash 2 48)))
           (set-cc 1))
          (t (spec-unless (= (logand a 7) 0))
             (with-ar 1
               (probe-store a 256)
               (dotimes (k 32)
                 (set-mem 64 (dec-addr a (* 8 k)) (case k (0 (ash 1 63)) (9 (ash #x6000 48)) (t 0)))))
             (set-cc 0)))))
