;; lowered after basic.lisp, under two collection schedules (tests/gcnames.cmake): a function whose parameter
;; and local are gensyms, made when the macro is expanded; and keywords as values, each the same number in the function
;; that gives it and in those that ask for it, though a macro between them makes garbage enough for a collection

(in-package :core)

(defmacro define-sum-twice (name)
  (let ((x (gensym "X")) (s (gensym "S")))
    `(defun ,name (,x)
       (declare (type (unsigned-byte 16) ,x))
       (let ((,s (+ ,x ,x)))
         (host-write-dec ,s)
         (host-newline)
         ,s))))

(defun fmt-edge-check (x)
  (declare (type (unsigned-byte 16) x))
  (let ((neg (the (signed-byte 64) -1))
        (hex (the (unsigned-byte 64) #x10))
        (wide (the (unsigned-byte 64) #xffffffffffffffff)))
    (+ x (- neg neg) (- hex hex) (- wide wide))))

(defun single-pass-check (x)
  "Non-recursive let/let* with constant init: exercises store_seed and single-pass lower_spec."
  (declare (type (unsigned-byte 16) x))
  (let ((k 0))
    (let* ((a (+ x k)) (b (+ a (fmt-edge-check 0))))
      b)))

(defmacro after-garbage (x)
  (let ((l nil)) (dotimes (i 20000) (push i l)) (if l x 0)))
(defvar *gcnames-n* 2)
(declaim (type (unsigned-byte 32) *gcnames-n*))
(defun which-key (n)
  (declare (type (unsigned-byte 32) n))
  (cond ((= n 0) :first) ((= n 1) :second) ((= n 2) :third) (t :fourth)))
(defun first-key-p (n) (declare (type (unsigned-byte 32) n)) (if (eq (which-key n) :first) (after-garbage 1) 0))
(defun second-key-p (n) (declare (type (unsigned-byte 32) n)) (if (eq (which-key n) :second) (after-garbage 2) 0))
(defun third-key-p (n) (declare (type (unsigned-byte 32) n)) (if (eq (which-key n) :third) (after-garbage 3) 0))
(defun key-check ()
  (+ (first-key-p *gcnames-n*) (second-key-p *gcnames-n*) (third-key-p *gcnames-n*)))

(define-sum-twice sum-twice)
(define-entry gcnames "gcnames" () (+ (sum-twice (single-pass-check 21)) (key-check)))
