;;;; floatvec.lisp - scalar float forms on the vector registers (src/rec/guest.lisp, FLOATS-IN-VECTORS): plans as isel gives
;;;; them, on general registers, and what the emitter is written from. A plan prints as its forms' names, an operand as its
;;;; register: of a form's name what comes before the operands, without the V of its AVX spelling.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :rec)

(defun fv-show (p)
  (let ((low (and (consp p) (eq (car p) :op) (eq (third p) :v128)
                  (loop for c in (cddddr p)
                        when (and (not (integerp (second c))) (equal p (float-move 32 :v128 :v128 c))) return c))))
    (cond ((null p) 'none)
          (low (list 'low32 (fv-show low)))       ; the forms for it differ with the processor that the build is for
          ((eq (car p) :leaf) (if (consp (second p)) (car (last (second p))) (second p)))
          ((eq (car p) :static) (list* 'if (second p) (mapcar #'fv-show (cddr p))))
          (t (let* ((op (second p)) (s (symbol-name (if (consp op) (second op) op))))
               (cons (intern (string-left-trim "V" (subseq s 0 (position #\. s)))) (mapcar #'fv-show (cddddr p))))))))

(defun fv-op (op &rest kids)
  ;; a build for a processor with AVX has a move's V spelling alone
  (let ((tl (or (isel::x86-tile-of op)
                (isel::x86-tile-of (setq op (find-symbol (concatenate 'string "V" (symbol-name op)) :isa.x86)))
                (error "no x86 tile ~S" op))))
    (list* :op op (getf tl :rkind) (getf tl :okinds) kids)))

(defun fv-v (n) `(:leaf (:rf v ,n)))
(defun fv-low (w n) (fv-op (if (= w 64) 'isa.x86::movq.r64/m64.xmm 'isa.x86::movd.r32/m32.xmm) (fv-v n)))
(defun fv-up (w p) (fv-op (if (= w 64) 'isa.x86::movq.xmm.r64/m64 'isa.x86::movd.xmm.r32/m32) p))
(defun fv-sum (w a b) (fv-op (if (= w 64) '(:xmm isa.x86::addsd.xmm.xmm/m64) '(:xmm isa.x86::addss.xmm.xmm/m32)) a b))

(defun fv-say (what &rest writes)
  (format t "~A:~%" what)
  (let ((after (floats-in-vectors writes)))
    (loop for (target . p) in writes for (nil . q) in after
          do (format t "  ~(~S~)~%    from ~(~A~)~%    to   ~(~A~)~%" target (fv-show p) (fv-show q)))
    after))

;; how many low bits a move takes, from where to where, zeros above them
(loop for (w from to) in '((64 :i64 :v128) (32 :i64 :v128) (64 :v128 :i64) (32 :v128 :i64) (64 :v128 :v128) (32 :v128 :v128))
      do (format t "the low ~D bits from ~(~A~) to ~(~A~): ~(~A~)~%" w from to (fv-show (float-move w from to (fv-v 'n)))))

(let* ((d (fv-sum 64 (fv-low 64 'n) (fv-low 64 'm))) (s (fv-sum 32 (fv-low 32 'n) (fv-low 32 'm))))
  (fv-say "a sum of doubles, zeros above it" (cons '(:rf v d) (fv-up 64 d)))
  (fv-say "a sum of singles" (cons '(:rf v d) (fv-up 32 s)))
  (let ((after (fv-say "its bits are read by a test too"
                       (cons '(:rf v d) (fv-up 64 d))
                       (cons '(:trap) (fv-op 'isa.x86::shr.r/m64.imm8 d '(:leaf 52))))))
    ;; the move to a general register is of the sum that the other plan has, not of one worked out again
    (flet ((sum (p) (loop until (equal (getf (isel::x86-tile-of (second p)) :rkind) :none)
                          when (search "ADDSD" (symbol-name (second p))) return p do (setq p (fifth p)))))
      (format t "one sum for both: ~A~%" (and (eq (sum (cdr (first after))) (sum (cdr (second after)))) t))))
  (fv-say "the sum of a sum" (cons '(:rf v d) (fv-up 64 (fv-sum 64 d (fv-low 64 'a)))))
  (fv-say "an operand that a general register has" (cons '(:rf v d) (fv-up 64 (fv-sum 64 (fv-low 64 'n) '(:leaf (:reg x))))))
  (fv-say "an operand that a field chooses"
          (cons '(:rf v d) (fv-up 64 (fv-sum 64 (list :static '(= q 0) (fv-low 64 'n) (fv-low 64 'm)) (fv-low 64 'm)))))
  (fv-say "single or double by a field" (cons '(:rf v d) (list :static '(= sz 0) (fv-up 32 s) (fv-up 64 d))))
  (let* ((flags (find-if (lambda (tl) (and (consp (getf tl :op)) (eq (car (getf tl :op)) :fpflags) (null (cddr (getf tl :op)))
                                           (search "ADDSD" (symbol-name (second (getf tl :op))))))
                         (isel::x86-flag-tiles))))
    (fv-say "the flags that a sum raises"
            (cons '(:trap) (list :op (getf flags :op) :i64 '(:i64 :i64) (fv-low 64 'n) (fv-low 64 'm)))))
  ;; what one test chooses twice, and each choice has the sum: a part that they share only in variants of their own
  (let ((value (cons '(:rf v d) (list :static '(= sz 0) (fv-up 32 s) (fv-up 64 d))))
        (trap (cons '(:trap) (list :static '(= sz 0) s (fv-op 'isa.x86::shr.r/m64.imm8 d '(:leaf 52))))))
    (format t "the test that two choices on one sum meet: ~(~A~), one choice alone: ~(~A~)~%"
            (writes-twice-static-test (list value trap)) (writes-twice-static-test (list value))))
  (fv-say "no float form: as it was" (cons '(:gpr d) (fv-op 'isa.x86::shr.r/m64.imm8 (fv-low 64 'n) '(:leaf 52)))))
