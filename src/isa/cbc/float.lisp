;;;; float.lisp - the C bitcode's floating point: binary32 and binary64 in the integer registers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What C's float and double do ([C23] 6.5, Annex F), on core's IEEE
;;;; primitives (docs/float.md). A float value is its bits in a register: a
;;;; binary32 zero-extended from 32 bits, a binary64 the 64. The width code
;;;; is 2 for binary32 and 3 for binary64; codes 0 and 1 are no instruction.
;;;; Each result is rounded to nearest, ties to even (C's mode, with no
;;;; FENV_ACCESS); no instruction records an exception, and none traps.
;;;;
;;;; Where C leaves the bits open the bitcode fixes them, so that the
;;;; interpreter and every recompiler agree (the maintainer's choices, #214):
;;;;
;;;; * A NaN result is the first source that is a NaN, quieted, else the
;;;;   default NaN with its sign set: x86's SSE rule, CBC-NAN below and
;;;;   nowhere else. A host whose FPU gives other NaNs (the VAX has none,
;;;;   the Alpha and ARM their own default NaN) gets the same bits with a
;;;;   fix-up of its own, in its pair: never a change here.
;;;; * A conversion to an integer is toward zero and saturates; a NaN gives
;;;;   0. C leaves both undefined (6.3.1.4).

(in-package :isa.cbc)

;; THE NaN rule of the bitcode, for OP (fadd fsub fmul fdiv fsqrt) of FMT on the sources A and B (B nil
;; for fsqrt), variables: the first source that is a NaN, quieted; else the default NaN with its sign set
;; (x86's indefinite) where the operation is invalid (IEEE 754 7.2: infinities of opposite signs added or
;; of one sign subtracted, a zero times an infinity, 0 / 0 and an infinity over one, the root of a number
;; below zero, -infinity too); else the primitive, rounded to nearest even. With no NaN source an IEEE
;; result is a NaN exactly where its operation is invalid, so this is "a NaN result is the default NaN",
;; written as tests of the sources, as x86's exact rule is (src/isel/x86vec.lisp, X86-EXACT-FP-BODY): a
;; plan's proof then never reads the primitive's result where it is a NaN. The tests are nested IFs, as
;; the isel front writes a guest's value (its symexec expands AND and OR), so that the exact tiles match
(defmacro cbc-nan (fmt op a &optional b)
  (let ((nan (if (eq fmt :f32) #xFFC00000 #xFFF8000000000000)))
    (if (eq op 'fsqrt)
        `(if (fnan-p ,fmt ,a) (fquiet ,fmt ,a)
             (if (if (= (fsign ,fmt ,a) 1) (not (fzero-p ,fmt ,a)) nil) ,nan (fsqrt ,fmt :rne ,a)))
        `(if (fnan-p ,fmt ,a) (fquiet ,fmt ,a)
             (if (fnan-p ,fmt ,b) (fquiet ,fmt ,b)
                 (if ,(ecase op
                        (fadd `(if (finf-p ,fmt ,a) (if (finf-p ,fmt ,b) (/= (fsign ,fmt ,a) (fsign ,fmt ,b)) nil) nil))
                        (fsub `(if (finf-p ,fmt ,a) (if (finf-p ,fmt ,b) (= (fsign ,fmt ,a) (fsign ,fmt ,b)) nil) nil))
                        ;; an infinity is no zero: each second test only where the first's operand was neither
                        (fmul `(if (finf-p ,fmt ,a) (fzero-p ,fmt ,b) (if (fzero-p ,fmt ,a) (finf-p ,fmt ,b) nil)))
                        (fdiv `(if (finf-p ,fmt ,a) (finf-p ,fmt ,b) (if (fzero-p ,fmt ,a) (fzero-p ,fmt ,b) nil))))
                     ,nan
                     (,op ,fmt :rne ,a ,b)))))))

;; (defcbcf name op shape (:asm "name" ...) (:doc ...) body...): the instruction for binary32 and binary64,
;; NAME32 and NAME64, with W bound to the width in bits and FMT to the format (:f32, :f64) in the body
(defmacro defcbcf (name op shape (asm-key mnemonic &rest operands) doc &body body)
  (declare (ignore asm-key))
  `(progn
     ,@(loop for (bits code fmt) in '((32 2 :f32) (64 3 :f64))
             collect `(definsn cbc ,(cbc-width-name name bits) ,(cbc-shape shape op code)
                        (:asm ,(format nil "~A~D" mnemonic bits) ,@operands)
                        ,doc
                        ,@(subst fmt 'fmt (subst bits 'w body))))))

;;; ---- arithmetic ([C23] 6.5.5, 6.5.6; F.3): correctly rounded --------------------------------

(defcbcf fadd #x40 :dab (:asm "fadd" rd ra rb) (:doc "Add")
  (let ((a (src w ra)) (b (src w rb)))
    (dst w (cbc-nan fmt fadd a b))))
(defcbcf fsub #x41 :dab (:asm "fsub" rd ra rb) (:doc "Subtract")
  (let ((a (src w ra)) (b (src w rb)))
    (dst w (cbc-nan fmt fsub a b))))
(defcbcf fmul #x42 :dab (:asm "fmul" rd ra rb) (:doc "Multiply")
  (let ((a (src w ra)) (b (src w rb)))
    (dst w (cbc-nan fmt fmul a b))))
(defcbcf fdiv #x43 :dab (:asm "fdiv" rd ra rb) (:doc "Divide")
  (let ((a (src w ra)) (b (src w rb)))
    (dst w (cbc-nan fmt fdiv a b))))
;; sqrt and sqrtf (7.12.7.10; F.10.4.10): IEEE's squareRoot
(defcbcf fsqrt #x44 :da (:asm "fsqrt" rd ra) (:doc "Square root")
  (let ((a (src w ra)))
    (dst w (cbc-nan fmt fsqrt a))))

;;; ---- comparisons (6.5.8, 6.5.9; F.9.3): 1 or 0, a NaN unordered --------------------------------

(defcbcf feq #x48 :dab (:asm "feq" rd ra rb) (:doc "Equal: 0 where either is a NaN")
  (set-reg gpr rd (feq fmt (src w ra) (src w rb))))
(defcbcf fne #x49 :dab (:asm "fne" rd ra rb) (:doc "Not equal: 1 where either is a NaN")
  (set-reg gpr rd (- 1 (feq fmt (src w ra) (src w rb)))))
(defcbcf flt #x4A :dab (:asm "flt" rd ra rb) (:doc "Less than: 0 where either is a NaN")
  (set-reg gpr rd (flt fmt (src w ra) (src w rb))))
(defcbcf fle #x4B :dab (:asm "fle" rd ra rb) (:doc "Less than or equal: 0 where either is a NaN")
  (set-reg gpr rd (fle fmt (src w ra) (src w rb))))

;;; ---- conversions (6.3.1.4, 6.3.1.5; F.4, F.5) ------------------------------------------------

;; the other format's value in ra to this one, rounded; a NaN keeps its sign and the high bits of its
;; payload, quieted (as CVTSD2SS and CVTSS2SD do), the default NaN's bits written as the number they are, as
;; a host's form spells them once its own macros are expanded
(defmacro cbc-fcvt (bits)
  (let* ((to (if (= bits 64) :f64 :f32)) (from (if (= bits 64) :f32 :f64)) (fb (if (= bits 64) 32 64))
         (fm (second (float-format from))) (tm (second (float-format to))))
    `(let ((a (src ,fb ra)))
       (dst ,bits (if (fnan-p ,from a)
                      (logior ,(macroexpand-1 `(fdefault-nan ,to)) (ash (fsign ,from a) ,(float-sign-bit to))
                              ,(if (> tm fm)
                                   `(ash (bit-field a 0 ,fm) ,(- tm fm))
                                   `(bit-field a ,(- fm tm) ,tm)))
                      (fcvt ,to ,from :rne a))))))
(defcbcf fcvt #x4C :da (:asm "fcvt" rd ra) (:doc "From the other format: fcvt64 widens a binary32, fcvt32 rounds a binary64")
  (cbc-fcvt w))

;; from a 64-bit integer: a narrower one is extended first, as its type says
(defcbcf itof #x4D :da (:asm "itof" rd ra) (:doc "From a signed 64-bit integer")
  (dst w (int-to-f fmt :rne (ssrc 64 ra))))
(defcbcf utof #x4E :da (:asm "utof" rd ra) (:doc "From an unsigned 64-bit integer")
  (dst w (int-to-f fmt :rne (src 64 ra))))
;; to a 64-bit integer, toward zero, saturated, a NaN 0; a narrower one is its low bits
(defcbcf ftoi #x4F :da (:asm "ftoi" rd ra) (:doc "To a signed 64-bit integer: toward zero, saturated, a NaN 0")
  (set-reg gpr rd (wrap 64 (fcvt-to-int fmt :rtz (src w ra) -9223372036854775808 9223372036854775807))))
(defcbcf ftou #x50 :da (:asm "ftou" rd ra) (:doc "To an unsigned 64-bit integer: toward zero, saturated, a NaN 0")
  (set-reg gpr rd (fcvt-to-int fmt :rtz (src w ra) 0 18446744073709551615)))
