;;;; bytecontrol.lisp - a byte shuffle whose control is a register: each of its 256 bytes as a gather and a constant.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest's shuffle by a register (the SPU's SHUFB, VMX's VPERM, PSHUFB, TBL) says for each control byte which byte of
;;;; one or two registers the lane takes, or which constant. Its text is a choice behind a choice, and a cover that takes
;;;; the text as it stands pays for every test. The lane has one input of 8 bits beside what it moves, so the map is
;;;; read here as it is: for each value of the control byte its byte of a register or its number (BYTE-CONTROL-CODES),
;;;; and written again as few parts:
;;;;  - each register's gather, whose index is the control byte with bits turned round, 0 where the index's top bit is
;;;;    set, which most hosts' byte gather gives for nothing (isel/permute.lisp);
;;;;  - of two registers the choice by one bit of the control byte, as it is or moved to the top of its lane, where a
;;;;    host's blend reads it;
;;;;  - the numbers, a function of the control byte alone (isel/bytefn.lisp's lookups), or'ed in: 0 where a register is read.
;;;; What is written is another spelling for the cover (VOCABULARY-ALTERNATIVES), proved with the plan as any is.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(byte-control-forms byte-control-codes))

  (defun byte-control-code (x c v)
    "what lane X of the control byte named C is where that byte is V: a number, (R . k), byte K of the value R, or nil"
    (labels ((known (e) (let ((y (subst v c e))) (and (not (free-symbols-p y)) (plain-calls-p y) (list (eval y)))))
             (walk (x)
               (cond ((integerp x) (logand x 255))
                     ((atom x) (and (eq x c) v))
                     ((and (eq (car x) 'if) (= (length x) 4))
                      (let ((test (known (second x)))) (and test (walk (if (first test) (third x) (fourth x))))))
                     ((and (eq (car x) 'wrap) (eql (second x) 8) (= (length x) 3)) (walk (third x)))
                     ((and (eq (car x) 'lane-le) (eql (second x) 8) (= (length x) 4) (not (integerp (third x))) (not (free-mention-p (third x) (list c))))
                      (let ((k (first (known (fourth x))))) (and (integerp k) (<= 0 k 15) (cons (third x) k))))
                     (t (let ((k (first (known x)))) (and (integerp k) (logand k 255)))))))
      (walk x)))

  (defun byte-control-codes (body c)
    "BYTE-CONTROL-CODE of BODY for each value of C; nil where one has none, or BODY moves no byte by C"
    (when (dag-some (lambda (x) (and (consp x) (eq (car x) 'lane-le) (= (length x) 4) (free-mention-p (fourth x) (list c)))) body)
      (loop for v below 256 for k = (byte-control-code body c v) unless k do (return nil) collect k)))

  (defun byte-control-steps (values c)
    "the function of the byte C whose 256 values are VALUES, as tests of its order"
    (labels ((from (at)
               (let* ((k (nth at values)) (next (position-if (lambda (x) (/= x k)) values :start at)))
                 (if next `(if (< ,c ,next) ,k ,(from next)) k))))
      (from 0)))

  (defun byte-control-own (p)
    "P, (8 (l) body (index vector)), a map over its lanes' places that reads one register at the lane's own place, as the
     map over that register that it is; any other P as it stands"
    (let* ((l (first (second p))) (at (case (iota-p (first (fourth p)) 8) (:le l) (:be `(- 15 ,l)))))
      (if (null at)
          p
          (let ((body (lane-normal (third p))) (read nil))
            (dag-some (lambda (x) (and (consp x) (eq (car x) 'lane-le) (eql (second x) 8) (equal (fourth x) at) (= (length x) 4)
                                       (not (free-mention-p (third x) (list l))) (setq read x)))
                      body)
            (let ((own (if read (subst 'own read body :test #'equal) body)))
              (if (free-mention-p own (list l)) p (list 8 '(own) own (list (third read)))))))))

  (defun byte-control-forms (expr)
    "EXPR, a lane map of the bytes of one control register, each a byte of one or two other registers at a place that
     the control byte gives or a number, in the parts said above: one form, or two that choose the register each its way;
     nil for another, or where no such parts give it"
    (let* ((p (vmap-parts expr)) (p (and p (eql (first p) 8) (= (length (second p)) 1) (= (length (fourth p)) 1) (byte-control-own p))))
      (when (and p (not (integerp (first (fourth p)))))
        (let* ((c (first (second p))) (ctl (first (fourth p))) (codes (byte-control-codes (lane-normal (third p)) c))
               (regs (remove-duplicates (loop for k in codes when (consp k) collect (car k)) :test #'equal)))
          (when (<= 1 (length regs) 2)
            (flet ((all (test) (loop for k in codes for v from 0 always (funcall test k v)))
                   (splat (n) `(vsplat 8 ,n)))
              (let* ((turn (find-if (lambda (m) (all (lambda (k v) (or (atom k) (= (logand (logxor v m) 15) (cdr k)))))) (loop for m below 16 collect m)))
                     (moves (every #'consp codes))
                     ;; the bit that makes the gather 0: set where a number stands
                     (top (find-if (lambda (top) (all (lambda (k v) (eq (atom k) (logbitp 7 (logxor v top)))))) '(0 #x80)))
                     (bit (and (cdr regs)
                               (find-if (lambda (b) (all (lambda (k v) (or (atom k) (eq (equal (car k) (second regs)) (logbitp b v))))))
                                        '(7 6 5 4 3 2 1 0))))
                     (back (and (cdr regs) (null bit)
                                (find-if (lambda (b) (all (lambda (k v) (or (atom k) (eq (equal (car k) (first regs)) (logbitp b v))))))
                                         '(7 6 5 4 3 2 1 0)))))
                (when back (setq bit back regs (reverse regs)))
                (when (and turn (or moves top) (or bit (null (cdr regs))))
                  (let* ((m (logior turn (or top 0)))
                         (index (cond (top (if (= m 0) ctl `(logxor ,ctl ,(splat m))))
                                      ((= m 15) `(logand (logxor ,ctl ,(1- (ash 1 128))) ,(splat 15)))
                                      (t `(logand ,(if (= m 0) ctl `(logxor ,ctl ,(splat m))) ,(splat 15)))))
                         (gathers (mapcar (lambda (r) `(vmap 8 (lambda (i) (if (logbitp 7 i) 0 (lane-le 8 ,r (logand i 15)))) ,index)) regs))
                         (choices (cond ((null bit) gathers)
                                        (t (cons `(vmap 8 (lambda (x y s) (if (logbitp ,bit s) y x)) ,@gathers ,ctl)
                                                 (and (< bit 7)
                                                      `((vmap 8 (lambda (x y s) (if (logbitp 7 s) y x)) ,@gathers
                                                              (vmap 16 (lambda (h) (wrap 16 (ash h ,(- 7 bit)))) ,ctl))))))))
                         (numbers (mapcar (lambda (k) (if (consp k) 0 k)) codes)))
                    (cond ((some #'plusp numbers)
                           (mapcar (lambda (bytes) `(logior (vmap 8 (lambda (c) ,(byte-control-steps numbers 'c)) ,ctl) ,bytes)) choices))
                          ;; one gather as it stands is this form already
                          ((and (null bit) (or (= m 0) (and moves (= turn 0)))) nil)
                          (t choices))))))))))))
