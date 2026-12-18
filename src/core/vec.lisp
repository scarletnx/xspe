;;;; vec.lisp - 128-bit vector values and their lanes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A vector register value is a v128, an (unsigned-byte 128); a v256 (a ymm)
;;;; and a v512 (a zmm, ctil's <prefix>_u512) are the wider classes, integers
;;;; as wide: their bit operations are also the GF(2) maps a solver reads
;;;; (LOGXOR is addition, LOGAND with a constant a projection). Lanes are
;;;; numbered big-endian, as both Cell manuals do: lane 0 of width w is the
;;;; most significant w bits. Lane-wise operations are written with VMAP or
;;;; VLANES: those are the canonical forms that ctil matches against host
;;;; vector operations (x86 SSE/AVX, SPIR-V vector ops), so write a lane-wise
;;;; operation with them rather than with hand-made shifts.

(in-package :core)

(deftype v128 () '(unsigned-byte 128))
(deftype v256 () '(unsigned-byte 256))
(deftype v512 () '(unsigned-byte 512))

;; lane i (0 = most significant) of width w of the v128 v
(defmacro lane (w v i)
  `(ldb (byte ,w (* ,w (- ,(1- (floor 128 w)) ,i))) ,v))

;; v with lane i of width w replaced by x (truncated to w bits)
(defmacro set-lane (w v i x)
  `(dpb ,x (byte ,w (* ,w (- ,(1- (floor 128 w)) ,i))) ,v))

;; (vlanes w (i) expr): the v128 whose lane i (width w) is (wrap w expr)
(defmacro vlanes (w (i) expr)
  `(logior ,@(loop for k below (floor 128 w)
                   collect `(ash (ldb (byte ,w 0) (let ((,i ,k)) (declare (ignorable ,i)) ,expr))
                                 ,(* w (- (floor 128 w) 1 k))))))

;; (vmap w (lambda (a b ...) expr) va vb ...): apply expr lane-wise; each
;; argument is bound to the lane value as (unsigned-byte w)
(defmacro vmap (w fn &rest vectors)
  (unless (and (consp fn) (eq (car fn) 'lambda))
    (error "VMAP wants a literal (lambda ...), got ~S" fn))
  (let ((vars (loop for v in vectors collect (gensym "V")))
        (i (gensym "I")))
    `(let ,(mapcar #'list vars vectors)
       (vlanes ,w (,i)
         (let ,(mapcar (lambda (p v) `(,p (lane ,w ,v ,i))) (cadr fn) vars)
           (declare (type (unsigned-byte ,w) ,@(cadr fn)))
           ,@(cddr fn))))))

;; splat: x in every lane of width w
(defmacro vsplat (w x)
  (let ((v (gensym "V")) (i (gensym "I")))
    `(let ((,v ,x)) (vlanes ,w (,i) ,v))))

;;; ---- the lane numbering (docs/norm.md, topic 5) ----------------------------------
;;;
;;; The canonical numbering is LSB-0: lane 0 is the least significant W
;;; bits, as the core numbers bits, whatever the vector's total width (128,
;;; 256, a 64-bit half). Big-endian element numbering (PowerPC VMX, the SPU,
;;; the kit's SPIR-V composites) is a view of it with the total width given.
;;; LANE, SET-LANE and VLANES above number big-endian: deprecated spellings
;;; of the -BE forms, until every ISA spells its lanes with -LE or -BE; then
;;; they become the canonical names.

;; lane i (LSB-0) of width w of v
(defmacro lane-le (w v i) `(ldb (byte ,w (* ,w ,i)) ,v))

;; v with lane i (LSB-0) of width w replaced by x (truncated to w bits)
(defmacro set-lane-le (w v i x) `(dpb ,x (byte ,w (* ,w ,i)) ,v))

;; (vlanes-le w n (i) expr): the n-lane vector whose lane i (LSB-0) is (wrap w expr)
(defmacro vlanes-le (w n (i) expr)
  `(logior ,@(loop for k below n
                   collect `(ash (ldb (byte ,w 0) (let ((,i ,k)) (declare (ignorable ,i)) ,expr))
                                 ,(* w k)))))

;; element i of width w, numbered from the most significant, of a TOTAL-bit v
(defmacro lane-be (w v i &optional (total 128))
  `(lane-le ,w ,v (- ,(1- (floor total w)) ,i)))

(defmacro set-lane-be (w v i x &optional (total 128))
  `(set-lane-le ,w ,v (- ,(1- (floor total w)) ,i) ,x))

;; (vlanes-be w (i) expr &optional total): element i (from the most significant) is (wrap w expr)
(defmacro vlanes-be (w (i) expr &optional (total 128))
  (let ((n (floor total w)) (k (gensym "K")))
    `(vlanes-le ,w ,n (,k) (let ((,i (- ,(1- n) ,k))) (declare (ignorable ,i)) ,expr))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun vext-form (kind v w x h)
    "Expression widening the 128/W lanes of width V from slice H of X to width W (KIND :z or :s)."
    (let* ((n (floor 128 w))
           (s (if (eql h 0) x `(ash ,x ,(- (* h n v)))))
           (acc 0))
      (dotimes (k n)
        (let* ((elt (if (= k 0) (if (eq kind :s) s `(wrap ,v ,s)) `(bit-field ,s ,(* k v) ,v)))
               (ext (if (eq kind :s) `(sext ,v ,elt) elt)))
          (setq acc `(dpb ,ext (byte ,w ,(* k w)) ,acc))))
      `(wrap 128 (dpb ,acc (byte 128 0) 0))))

  (defun lane-sub-kind (v w js)
    "Classify narrower sub-lane index list JS (V -> W): (:packed . off), (:half . h), or nil."
    (let ((n (floor 128 w)))
      (when (and (< v w) (zerop (mod w v)) (= (length js) n) (every #'integerp js))
        (let ((off (mod (* (first js) v) w))
              (h (and (zerop (mod (first js) n)) (floor (first js) n))))
          (cond ((loop for j in js for k from 0
                       always (and (= (floor (* j v) w) k) (= (mod (* j v) w) off)))
                 (cons :packed off))
                ((and h (<= 0 h) (<= (* (1+ h) n v) 128)
                      (loop for j in js for k from 0 always (= j (+ k (* h n)))))
                 (cons :half h)))))))

  (defun iota-p (a w)
    "-> :be or :le when A is the 128-bit vector of lane indices of width W in that numbering"
    (let ((n (floor 128 w)) (be 0) (le 0))
      (dotimes (k n) (setq be (logior be (ash k (* w (- n 1 k)))) le (logior le (ash k (* w k)))))
      (cond ((eql a be) :be) ((eql a le) :le) (t nil))))

  (defun lane-as-field (x)
    "X, a lane at a constant index ((lane-le 32 R 3)), as the bit field it is; X itself otherwise"
    (if (and (consp x) (eq (car x) 'lane-le) (integerp (second x)) (integerp (fourth x)))
        `(bit-field ,(third x) ,(* (second x) (fourth x)) ,(second x))
        x))

  (defun narrowing-vlanes-vmap (expr &optional (pkg *package*))
    "If EXPR is a 64-bit narrowing (vlanes-le w n (e) body) with w*n = 64 reading
     (lane-le 2w R e), return (values src-vmap w n) where src-vmap computes the
     body in 2w-bit lanes; else nil."
    (let ((expr (if (and (consp expr) (eq (car expr) 'wrap) (eql (second expr) 128))
                    (third expr)
                    expr)))
      (when (and (consp expr) (eq (car expr) 'vlanes-le) (= (length expr) 5)
                 (member (second expr) '(8 16 32)) (integerp (third expr))
                 (= (* (second expr) (third expr)) 64)
                 (consp (fourth expr)) (= (length (fourth expr)) 1)
                 (symbolp (car (fourth expr))))
        (let* ((w (second expr)) (n (third expr)) (e (car (fourth expr)))
               (body (fifth expr)) (w2 (* 2 w)) (regs nil) (params nil))
          (labels ((walk (x)
                     (cond ((eq x e) (values nil nil))
                           ((or (atom x) (eq (car x) 'quote)) (values x t))
                           ((and (eq (car x) 'lane-le) (= (length x) 4) (eql (second x) w2)
                                 (or (eq (fourth x) e) (equal (fourth x) `(+ ,e 0)))
                                 (not (mentions-form-p (third x) e)))
                            (let ((pos (position (third x) regs :test #'equal)))
                              (unless pos
                                (setq pos (length regs))
                                (setq regs (nconc regs (list (third x)))
                                      params (nconc params (list (intern (format nil "%NL~D" pos) pkg)))))
                              (values (nth pos params) t)))
                           (t (let ((args nil))
                                (dolist (a (cdr x) (values (cons (car x) (nreverse args)) t))
                                  (multiple-value-bind (r ok) (walk a)
                                    (unless ok (return-from walk (values nil nil)))
                                    (push r args))))))))
            (multiple-value-bind (rw ok) (walk body)
              (when (and ok regs (<= (length regs) 4))
                (let ((src (if (symbolp rw)
                               (first regs)
                               (let ((inner (if (and (consp rw) (eq (car rw) 'ash) (= (length rw) 3)
                                                     (integerp (third rw)) (<= (- w) (third rw) 0))
                                                (let ((arg (second rw)))
                                                  (when (and (consp arg) (eq (car arg) '+) (= (length arg) 3)
                                                             (consp (second arg)) (member (car (second arg)) '(+ -)))
                                                    (setq arg `(+ (wrap ,w2 ,(second arg)) ,(third arg))))
                                                  `(wrap ,w2 (ash (wrap ,w2 ,arg) ,(third rw))))
                                                (if (and (consp rw) (eq (car rw) 'satu) (eql (second rw) w))
                                                    `(wrap ,w2 (wrap ,w ,rw))
                                                    `(wrap ,w2 ,rw)))))
                                 `(vmap ,w2 (lambda ,params ,inner) ,@regs)))))
                  (values src w n))))))))))

;; (vext kind v w x h): widen the 128/W lanes of width V from slice H of X to width W (:z or :s)
(defmacro vext (kind v w x h) (vext-form kind v w x h))
