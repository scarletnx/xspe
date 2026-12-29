;;;; fielduse.lisp - what an instruction does with some bits of a register (src/core/fielduse.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each answer is held against the instruction run for every value of an eight-bit register ST and of its two inputs: a
;;;; bit said to be unread changes nothing else, one said to be set is the same whatever it was, one said to stay set
;;;; does, and the write without some bits differs in none of the others and leaves those as they were. A second list
;;;; says what is expected, so that an analysis which gives up is seen too.

(in-package :core)

(defconstant +st-sticky+ 3)

(defun st-run (form st a c)
  "FORM's value with ST in the register, A and C the inputs"
  (eval (subst (= c 1) '(c-p) (subst a '(a-in) (subst st '(:slot st) form :test #'equal) :test #'equal) :test #'equal)))

(defun st-check (name writes mask expect)
  (multiple-value-bind (reads sets) (field-use writes 'st mask)
    (let* ((kept (loop for b below 8 when (bits-kept-p writes 'st (ash 1 b)) sum (ash 1 b)))
           (w (find-if (lambda (w) (slot-write-p w 'st)) writes))
           (less (and w (field-dead-write w mask))) (exact (and w (field-dead-write w mask t))) (got (list reads sets kept (and w (not (equal less w))))))
      (format t "~A: reads ~2,'0X sets ~2,'0X keeps ~2,'0X~:[~; ~A~]~%" name reads sets kept (fourth got) less)
      (unless (equal got expect) (error "~A: ~S, not ~S" name got expect))
      (dotimes (st 256)
        (dotimes (a 4)
          (dotimes (c 2)
            (flet ((v (form st) (st-run form st a c)))
              (dotimes (b 8)
                (let* ((bit (ash 1 b)) (other (logxor st bit)))
                  (when (and (logtest bit mask) (not (logtest bit reads)))
                    (dolist (x writes)
                      (unless (= 0 (logandc2 (logxor (v (cdr x) st) (v (cdr x) other)) (if (eq x w) mask 0)))
                        (error "~A: bit ~D of ~2,'0X is read into ~S" name b st (car x)))))
                  (when (and (logtest bit sets) (logtest bit (logxor (v (cdr w) st) (v (cdr w) other))))
                    (error "~A: bit ~D of ~2,'0X is not set whatever it was" name b st))
                  (when (and w (logtest bit kept) (logtest bit st) (not (logtest bit (v (cdr w) st))))
                    (error "~A: bit ~D of ~2,'0X does not stay" name b st))))
              (when w
                (unless (= (v (cdr exact) st) (logior (logandc2 (v (cdr w) st) mask) (logand st mask))) (error "~A: ~S at ~2,'0X" name exact st))
                (unless (= 0 (logandc2 (logxor (v (cdr less) st) (v (cdr w) st)) mask)) (error "~A: ~S at ~2,'0X" name less st))))))))))

;; an operation: its class in bits 4 to 6 (two bits and a test), a sticky bit 3, its summary 7 where 3 is new
(let ((op '((:slot st 8) . (dpb (logior (a-in) (ash (b2i (c-p)) 2)) (byte 3 4)
                                (if (= (bit-at (:slot st) +st-sticky+) 0)
                                    (logior (:slot st) (ash (b2i (c-p)) +st-sticky+) (ash (b2i (c-p)) 7))
                                    (:slot st))))))
  (st-check "operation" (list '((:gpr d) . (a-in)) op) #x70 '(0 #x70 #x8F t))
  ;; its result by a mode in bit 0, which is no bit of the class
  (st-check "operation by mode" (list '((:gpr d) . (if (= (bit-field (:slot st) 0 1) 1) (a-in) 0)) op) #x70 '(0 #x70 #x8F t))
  ;; a bit asked for that the result does read
  (st-check "operation, the mode too" (list '((:gpr d) . (if (= (bit-field (:slot st) 0 1) 1) (a-in) 0)) op) #x71 '(1 #x70 #x8F t)))
;; two of the three bits are set, the third passes; under a condition none is
(st-check "part" '(((:slot st 8) . (dpb (a-in) (byte 2 4) (:slot st)))) #x70 '(0 #x30 #xCF t))
(st-check "under a condition" '(((:slot st 8) . (if (c-p) (dpb (a-in) (byte 2 4) (:slot st)) (:slot st)))) #x70 '(0 0 #xCF t))
;; readers: into a register, into another bit of ST itself, and by a function that no rule follows
(st-check "move from" '(((:gpr d) . (wrap 8 (:slot st)))) #x70 '(#x70 0 #xFF nil))
(st-check "field to another" '(((:slot st 8) . (dpb (bit-field (:slot st) 4 2) (byte 2 0) (:slot st)))) #x70 '(#x30 0 #xFC nil))
(st-check "sum" '(((:slot st 8) . (logand #xFF (+ (:slot st) 1)))) #x70 '(#x70 0 0 nil))
(st-check "none" '(((:gpr d) . (a-in))) #x70 '(0 0 #xFF nil))
