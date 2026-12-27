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
;; the wrap of a mask by a value known at translation, known to fit the wrap's bits, is that mask (it needs no zero
;; extension after it: the PowerPC's aligned addresses were AND r/m32, imm8 and then MOV r32, r32); the wrap of a
;; wider one is not, and a mask by a register has no such spelling. Each spelling has the value of the first one on
;; edge operands
(let* ((*print-pretty* nil)
       (vals (list 0 1 #xFFFF #x10000 #x80000000 #xFFFFFFFF #x100000000 #xFFFFFFFFFFFFFFF0 (1- (ash 1 64)))))
  (loop for (w word) in '((32 (logand (wrap 32 (:reg b)) #xFFFFFFF0)) (48 (logand (wrap 32 (:reg b)) #xFFFFFFF0))
                          (16 (logand (wrap 32 (:reg b)) #xFFFFFFF0)) (32 (logand (wrap 32 (:reg b)) (:reg c))))
        do (let* ((e (list 'wrap w word)) (alts (vocabulary-alternatives e :i64)))
      (format t "~S: its operand alone ~A, each spelling the same value ~A~%" e
              (and (member word alts :test #'equal) t)
              (every (lambda (a)
                       (every (lambda (b)
                                (every (lambda (c)
                                         (let ((regs (list (cons '(:reg b) b) (cons '(:reg c) c))))
                                           (eql (eval (sublis regs a :test #'equal)) (eval (sublis regs e :test #'equal)))))
                                       vals))
                              vals))
                     alts)))))
