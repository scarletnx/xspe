;; the low w bits of a mask read each operand's low w bits (VOCABULARY-ALTERNATIVES, :i64): an operand already
;; wrapped to w bits or fewer stays as it is, whatever UWIDTH answers of it, so the rule's own spelling gives no
;; new one. #781: in the x86 lane cover a whole register is a 128-bit leaf (*x86-whole-leaves*), a wrapped one
;; too, and each spelling wrapped it once more, a cover 509 levels deep that ran out of stack. Here a leaf hook
;; answers 128 for a register A however wrapped, as that one did
(in-package :isel)
(defun reg-a-p (x) (or (equal x '(:reg a)) (and (consp x) (some #'reg-a-p (cdr x)))))
(defun wrapped-twice-p (x)
  (and (consp x)
       (or (and (eq (car x) 'wrap) (consp (third x)) (eq (car (third x)) 'wrap))
           (some #'wrapped-twice-p (cdr x)))))
(let ((*print-pretty* nil)
      (*uwidth-leaf* (lambda (x) (and (consp x) (eq (car x) 'wrap) (reg-a-p x) 128)))
      (e0 '(wrap 64 (logand (:reg a) (:reg b)))))
  (format t "alternatives of ~S:~%~{  ~S~%~}" e0 (vocabulary-alternatives e0 :i64))
  ;; every spelling of every spelling, ten rounds deep: the set closes, and no operand is wrapped twice
  (let ((seen (list e0)) (front (list e0)) (rounds 0))
    (loop while (and front (< rounds 10))
          do (incf rounds)
             (let ((next nil))
               (dolist (e front)
                 (dolist (a (vocabulary-alternatives e :i64))
                   (unless (member a seen :test #'equal)
                     (push a seen)
                     (push a next))))
               (setq front next)))
    (format t "spellings ~D, closed after ~D rounds: ~A; an operand wrapped twice: ~A~%"
            (length seen) rounds (null front) (and (some #'wrapped-twice-p seen) t))))
