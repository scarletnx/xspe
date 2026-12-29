;;;; fielduse.lisp - what an instruction does with some bits of a register, from its description
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An instruction that records how its operation went (a class, a rounding, a sticky exception) writes a
;;;; register whole, though it changes a few of its bits and passes the others on. Three questions about such a
;;;; write, each answered from its value alone ((place . value) of the instruction's writes, a register's old
;;;; value a leaf (:slot NAME)), so that no list of instructions says it:
;;;;   FIELD-USE       which bits of the register the instruction reads, and which it overwrites whatever they were
;;;;   BITS-KEPT-P     does a bit that was 1 stay 1 (a sticky one)?
;;;;   FIELD-DEAD-WRITE  the write without what sets some bits, which stay as they were: right where a later
;;;;                   instruction of the block overwrites them before one reads them
;;;; The first two err on the side of a use: what no rule here follows depends on every bit of its operands and
;;;; keeps none. The third is a candidate that the pair's proof and samples check.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun bit-ones (n) (1- (ash 1 n)))

  (defun bit-place (x)
    "the (width . place) of a field's form X, ((bit-at V P), (bit-field V P W), (ldb (byte W P) V) or (dpb N (byte W P) V)),
     nil where they are no numbers"
    (flet ((at (w p) (let ((w (fp-flag-const w)) (p (fp-flag-const p))) (and w p (cons w p))))
           (byte-p (b) (and (consp b) (eq (car b) 'byte))))
      (case (car x)
        (bit-at (at 1 (third x)))
        (bit-field (at (fourth x) (third x)))
        (ldb (and (byte-p (second x)) (at (second (second x)) (third (second x)))))
        (dpb (and (byte-p (third x)) (at (second (third x)) (third (third x))))))))

  (defun bit-wants (x mask)
    "((operand . bits) ...): the bits of X's operands that the bits MASK of its value can depend on"
    (let ((all (lognot 0)) (a (cdr x)) (at (and (member (car x) '(bit-at bit-field ldb dpb)) (bit-place x))))
      (flet ((each (xs m) (mapcar (lambda (y) (cons y m)) xs))
             (cut (y) (list (cons y (ash (logand mask (bit-ones (car at))) (cdr at))))))
        (cond ((= mask 0) nil)
              ((member (car x) '(logior logxor lognot)) (each a mask))
              ((eq (car x) 'logand) (each a (reduce #'logand (mapcar (lambda (y) (or (fp-flag-const y) all)) a) :initial-value mask)))
              ((and (eq (car x) 'if) (= (length a) 3)) (cons (cons (first a) all) (each (rest a) mask)))
              ((and (eq (car x) 'wrap) (integerp (first a))) (each (rest a) (logand mask (bit-ones (first a)))))
              ((and at (member (car x) '(bit-at bit-field))) (cut (first a)))
              ((and at (eq (car x) 'ldb)) (cut (second a)))
              ((and at (eq (car x) 'dpb))
               (list (cons (first a) (logand (ash mask (- (cdr at))) (bit-ones (car at))))
                     (cons (third a) (logandc2 mask (ash (bit-ones (car at)) (cdr at))))))
              ((and (eq (car x) 'ash) (fp-flag-const (second a))) (each (list (first a)) (ash mask (- (fp-flag-const (second a))))))
              (t (each a all))))))

  (defun bits-from (x leaf mask)
    "the bits of the register LEAF, (:slot NAME), that the bits MASK of the value X can depend on"
    (let ((seen (make-hash-table :test 'eq)) (out 0))
      (labels ((visit (x mask)
                 (cond ((or (= mask 0) (atom x) (eq (car x) 'quote)) nil)
                       ((and (eq (car x) :slot) (same-name-p (second x) (second leaf))) (setq out (logior out mask)))
                       ((/= (logandc2 mask (gethash x seen 0)) 0)
                        (setf (gethash x seen) (logior mask (gethash x seen 0)))
                        (loop for (y . m) in (bit-wants x mask) do (visit y m))))))
        (visit x mask)
        out)))

  (defun bits-only (x mask)
    "X without what sets no bit of MASK: the same value in those bits"
    (let ((memo (make-hash-table :test 'eq)))
      (labels ((only (x mask)
                 (if (or (atom x) (member (car x) '(quote :slot)))
                     x
                     (let ((hit (assoc mask (gethash x memo))))
                       (if hit (cdr hit) (let ((v (only1 x mask))) (push (cons mask v) (gethash x memo)) v)))))
               (only1 (x mask)
                 (cond ((and (eq (car x) 'dpb) (bit-place x))
                        (destructuring-bind ((new . in) (old . out)) (bit-wants x mask)
                          (if (= in 0) (only old out) `(dpb ,(only new in) ,(third x) ,(only old out)))))
                       ((eq (car x) 'logior)
                        (let ((ks (remove 0 (mapcar (lambda (y) (only y mask)) (cdr x))))) (if (cdr ks) (cons 'logior ks) (or (car ks) 0))))
                       ((and (eq (car x) 'if) (= (length x) 4))
                        (let ((p (only (third x) mask)) (q (only (fourth x) mask))) (if (equal p q) p `(if ,(second x) ,p ,q))))
                       ((and (eq (car x) 'ash) (fp-flag-const (third x)))
                        (let ((y (only (second x) (ash mask (- (fp-flag-const (third x))))))) (if (eql y 0) 0 `(ash ,y ,(third x)))))
                       ((and (eq (car x) 'b2i) (not (logbitp 0 mask))) 0) ; a test's 0 or 1 has one bit
                       (t x))))
        (only x mask))))

  (defun bits-known (x leaf ones)
    "(ones . zeros), masks: the bits of the value X that are 1, and those that are 0, wherever the bits ONES of LEAF are 1"
    (let ((memo (make-hash-table :test 'eq)) (all (lognot 0)))
      (labels ((both (r op1 op0) (cons (reduce op1 (mapcar #'car r)) (reduce op0 (mapcar #'cdr r))))
               (cut (r w p) (cons (logand (ash (car r) (- p)) (bit-ones w)) (logior (ash (cdr r) (- p)) (lognot (bit-ones w)))))
               (truth (c)
                 (cond ((atom c) (cond ((null c) :false) ((eq c t) :true)))
                       ((eq (car c) 'not) (case (truth (second c)) (:true :false) (:false :true)))
                       ((and (member (car c) '(= /=)) (= (length c) 3))
                        (let* ((a (value (second c))) (b (value (third c)))
                               (same (cond ((/= 0 (logior (logand (car a) (cdr b)) (logand (cdr a) (car b)))) nil)
                                           ((= all (logior (car a) (cdr a)) (logior (car b) (cdr b))) t)
                                           (t :unknown))))
                          (unless (eq same :unknown) (if (eq same (eq (car c) '=)) :true :false))))))
               (value (x)
                 (let ((n (fp-flag-const x)))
                   (cond (n (cons n (lognot n)))
                         ((or (atom x) (eq (car x) 'quote)) (cons 0 0))
                         ((and (eq (car x) :slot) (same-name-p (second x) (second leaf))) (cons ones 0))
                         ((gethash x memo))
                         (t (setf (gethash x memo) (value1 x (cdr x)))))))
               (value1 (x a)
                 (let ((at (and (member (car x) '(bit-at bit-field ldb dpb)) (bit-place x))))
                   (cond ((eq (car x) 'logior) (both (mapcar #'value a) #'logior #'logand))
                         ((eq (car x) 'logand) (both (mapcar #'value a) #'logand #'logior))
                         ((eq (car x) 'lognot) (let ((r (value (first a)))) (cons (cdr r) (car r))))
                         ((and (eq (car x) 'if) (= (length a) 3))
                          (case (truth (first a))
                            (:true (value (second a))) (:false (value (third a)))
                            (t (both (mapcar #'value (rest a)) #'logand #'logand))))
                         ((eq (car x) 'b2i) (case (truth (first a)) (:true (cons 1 -2)) (:false (cons 0 -1)) (t (cons 0 -2))))
                         ((and (eq (car x) 'wrap) (integerp (first a))) (cut (value (second a)) (first a) 0))
                         ((and at (member (car x) '(bit-at bit-field))) (cut (value (first a)) (car at) (cdr at)))
                         ((and at (eq (car x) 'ldb)) (cut (value (second a)) (car at) (cdr at)))
                         ((and at (eq (car x) 'dpb))
                          (let* ((n (cut (value (first a)) (car at) 0)) (o (value (third a))) (hole (ash (bit-ones (car at)) (cdr at))))
                            (flet ((put (n o) (logior (logand hole (ash n (cdr at))) (logandc2 o hole)))) (cons (put (car n) (car o)) (put (cdr n) (cdr o))))))
                         ((and (eq (car x) 'ash) (fp-flag-const (second a)))
                          (let ((r (value (first a))) (n (fp-flag-const (second a))))
                            (cons (ash (car r) n) (logior (ash (cdr r) n) (if (> n 0) (bit-ones n) 0)))))
                         (t (cons 0 0))))))
        (value x))))

  (defun slot-write-p (w slot) (and (eq (caar w) :slot) (same-name-p (second (car w)) slot)))

  (defun field-use (writes slot mask)
    "-> (values reads overwrites) of an instruction's WRITES ((place . value) ...): those of the bits MASK of the register SLOT that
     anything but themselves can depend on, and those that it sets whatever they were"
    (let ((leaf (list :slot slot)) (reads 0) (over 0))
      (dolist (w writes (values reads over))
        (setq reads (logior reads (logand mask (bits-from (cdr w) leaf (if (slot-write-p w slot) (lognot mask) (lognot 0))))))
        (when (slot-write-p w slot)
          (dotimes (b (integer-length mask))
            (when (and (logbitp b mask) (= (logand mask (bits-from (cdr w) leaf (ash 1 b))) 0)) (setq over (logior over (ash 1 b)))))))))

  (defun bits-kept-p (writes slot mask)
    "do the bits MASK of SLOT, each 1 before, stay so through an instruction's WRITES?"
    (every (lambda (w) (or (not (slot-write-p w slot)) (= (logandc2 mask (car (bits-known (cdr w) (list :slot slot) mask))) 0))) writes))

  (defun field-dead-write (w mask &optional exact)
    "W, a write (place . value) of a register, with its bits MASK as they were. EXACT: spelled as that says, for the proof;
     else without what set them, which is the same where the value passes the register's other bits on"
    (cons (car w)
          (if exact
              `(logior (logand ,(cdr w) ,(lognot mask)) (logand (:slot ,(second (car w))) ,mask))
              (bits-only (cdr w) (lognot mask))))))
