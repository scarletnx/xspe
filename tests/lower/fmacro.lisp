;;;; fmacro.lisp - an IEEE primitive that a description's own macro expands to is lowered as the primitive
;; ctil expanded a macro call to its last expansion in one go, past CORE's FMUL, FADD and the others: a
;; description that wrote (fmul :f64 :rne ...) inside its own macro (the EE's exact double forms,
;; src/isa/mips/eefloat.lisp) got the reference's integer rounding (ieee-mul) and not the host's
;; multiply. The values as the reference's (lower_fmacro); in the C the host's operations and none of
;; the reference's (lower_fmacro_c). tests/CMakeLists.txt.
(in-package :core)

(defmacro fm-widen (x0)
  "the double of the single X0, a zero for a zero exponent (a LET and an IF, as the EE's)"
  (let ((x (gensym "X")))
    `(let ((,x ,x0))
       (if (= (ldb (byte 8 23) ,x) 0)
           (ash (ldb (byte 1 31) ,x) 63)
           (logior (ash (ldb (byte 1 31) ,x) 63) (ash (+ (ldb (byte 8 23) ,x) 896) 52)
                   (ash (ldb (byte 23 0) ,x) 29))))))

(defmacro fm-mul (a b) `(fmul :f64 :rne (fm-widen ,a) (fm-widen ,b)))
(defmacro fm-add (a b) `(fadd :f64 :rne (fm-widen ,a) (fm-widen ,b)))
(defmacro fm-sub (a b) `(fsub :f64 :rne (fm-widen ,a) (fm-widen ,b)))

(defun fm-line (name a b)
  (declare (type (unsigned-byte 32) a b))
  (host-write-string name)
  (host-write-string " ")
  (host-write-hex (fm-mul a b) 16)
  (host-write-string " ")
  (host-write-hex (fm-add a b) 16)
  (host-write-string " ")
  (host-write-hex (fm-sub a b) 16)
  (host-newline))

(define-entry main "main" ()
  ;; 1.5 and -2.5; 3 and 2^-149's exponent field 0 (a zero); the largest single and 2
  (mem-write 32 #x1000 #x3FC00000)
  (mem-write 32 #x1004 #xC0200000)
  (mem-write 32 #x1008 #x40400000)
  (mem-write 32 #x100C #x00000001)
  (mem-write 32 #x1010 #x7F7FFFFF)
  (mem-write 32 #x1014 #x40000000)
  (fm-line "a" (mem-read 32 #x1000) (mem-read 32 #x1004))
  (fm-line "b" (mem-read 32 #x1008) (mem-read 32 #x100C))
  (fm-line "c" (mem-read 32 #x1010) (mem-read 32 #x1014))
  0)
