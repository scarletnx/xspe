;;;; modekey.lisp - the number of a guest's mode in the form a host makes fastest (src/core/modekey.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The registers here have 6 bits, so what isel proves with SAT is found by trying every value of both, and the form
;;;; that is chosen is held against the rule in its own words: one number for each of the values that count, the same one
;;;; whatever the others are, 0 for the start's. The host's prices are made up: what a form costs decides which is taken.

(in-package :core)

(defun mk-value (x regs)
  "expression X's value (a test's: true or false) where REGS ((slot . value) ...) are the registers"
  (cond ((atom x) x)
        ((eq (car x) :slot) (cdr (assoc (second x) regs)))
        (t (let ((v (mapcar (lambda (y) (mk-value y regs)) (cdr x))))
             (case (car x)
               (logand (reduce #'logand v))
               (logior (reduce #'logior v))
               (logxor (reduce #'logxor v))
               (lognot (lognot (first v)))
               (ash (ash (first v) (second v)))
               (wrap (ldb (byte (first v) 0) (second v)))
               (= (= (first v) (second v)))
               (and (every #'identity v))
               (t (error "mk-value: no ~S" (car x))))))))

(defun mk-each (parts fn)
  "call FN on each ((slot . value) ...) of PARTS' registers whose constant bits are what they are"
  (labels ((walk (ps regs)
             (if (null ps)
                 (funcall fn regs)
                 (destructuring-bind (slot width care const start) (first ps)
                   (declare (ignore care))
                   (dotimes (v (ash 1 width))
                     (when (= (logand v const) (logand start const)) (walk (rest ps) (acons slot v regs))))))))
    (walk parts nil)))

(defun mk-price (x prices)
  "the sum of PRICES ((op . price) ...) of X's operations; nil when one has none"
  (cond ((or (atom x) (eq (car x) :slot)) 0)
        (t (let ((own (cdr (assoc (car x) prices))) (args (mapcar (lambda (y) (mk-price y prices)) (cdr x))))
             (and own (every #'identity args) (+ own (reduce #'+ args)))))))

(defun mk-same-p (parts a b &optional assume)
  "are A and B equal for all values of PARTS' registers where ASSUME, a test, holds?"
  (let ((same t))
    (mk-each parts (lambda (regs)
                     (when (and (or (null assume) (mk-value assume regs)) (/= (mk-value a regs) (mk-value b regs)))
                       (setq same nil))))
    same))

(defun mk-key (what parts bits prices expect)
  "the form for PARTS below 2^BITS at PRICES is EXPECT, and a key"
  (multiple-value-bind (form places price)
      (mode-key-form parts bits (lambda (x) (mk-price x prices))
                     (lambda (a b assume) (mk-same-p parts a b assume)))
    (unless (equal form expect) (error "~A: ~S and not ~S" what form expect))
    (when form
      (let ((of (make-hash-table :test 'equal)) (seen (make-hash-table)))
        (mk-each parts
                 (lambda (regs)
                   (let* ((k (mk-value form regs))
                          (counts (loop for (slot nil care nil start) in parts
                                        collect (logxor (logand care start) (logand care (cdr (assoc slot regs))))))
                          (had (gethash counts of)))
                     (when (and had (/= had k)) (error "~A: two numbers, ~D and ~D, for ~S" what had k counts))
                     (when (and (null had) (gethash k seen)) (error "~A: ~D is ~S's and ~S's number" what k counts (gethash k seen)))
                     (unless (eq (= k 0) (every #'zerop counts)) (error "~A: ~D for ~S" what k counts))
                     (unless (< -1 k (ash 1 bits)) (error "~A: ~D is not below 2^~D" what k bits))
                     (loop for (slot mask shift) in places
                           unless (= (logand (ash k (- shift)) mask)
                                     (logand mask (logxor (cdr (assoc slot regs)) (fifth (assoc slot parts)))))
                             do (error "~A: ~S's bits ~X are not at ~D in ~X" what slot mask shift k))
                     (setf (gethash counts of) k (gethash k seen) counts)))))
      (format t "~A: ~S, ~D~%" what form price))))

(let ((plain '((logand . 10) (logior . 10) (logxor . 10) (ash . 10) (lognot . 10)))
      (andn '((logand . 10) (logior . 10) (logxor . 10) (ash . 10) (lognot . 0))))
  (mk-key "one register" '((a 6 #b000011 0 0)) 6 plain '(logand (:slot a) 3))
  (mk-key "two, apart as they are" '((a 6 #b000011 0 0) (b 6 #b010000 0 0)) 6 plain
          '(logior (logand (:slot a) 3) (logand (:slot b) 16)))
  ;; the start's bits: turned at the end, or in the part where that costs nothing
  (mk-key "a start that is not 0" '((a 6 #b000011 0 0) (b 6 #b010000 0 #b010001)) 6 plain
          '(logxor (logior (logand (:slot a) 3) (logand (:slot b) 16)) 16))
  (mk-key "the same with an AND of a complement" '((a 6 #b000011 0 0) (b 6 #b010000 0 #b010001)) 6 andn
          '(logior (logand (:slot a) 3) (logand (lognot (:slot b)) 16)))
  ;; what the hardware holds constant may stay in: no AND, and a LOGXOR takes the ones out where it is the cheaper
  (mk-key "all the rest 0" '((a 6 #b000011 #b111100 0)) 6 plain '(:slot a))
  (mk-key "all the rest constant, one of them 1" '((a 6 #b000011 #b111100 #b100000)) 6 '((logand . 10) (logxor . 5)) '(logxor (:slot a) 32))
  (mk-key "some of the rest constant" '((a 6 #b000011 #b001100 0)) 6 plain '(logand (:slot a) 3))
  ;; two registers with one constant 1 in the same place: joined it is one 1 still
  (mk-key "a 1 that both hold" '((a 6 #b000011 #b111100 #b100000) (b 6 #b001100 #b110011 #b100000)) 6 '((logior . 1) (logxor . 1) (logand . 10))
          '(logxor (logior (:slot a) (:slot b)) 32))
  ;; a constant that a shift would put past the key's bits stays out
  (mk-key "a constant out of the key" '((a 6 #b000011 0 0) (b 6 #b000011 #b111100 #b110000)) 4 '((logior . 1) (logxor . 1) (ash . 1) (logand . 2))
          '(logior (logand (:slot a) 3) (ash (logand (:slot b) 3) 2)))
  (mk-key "no register" nil 6 plain 0)
  ;; two registers' bits in one place: one of them moves
  (mk-key "one place" '((a 6 #b000011 0 0) (b 6 #b000110 0 0)) 4 plain
          '(logior (logand (:slot a) 3) (ash (logand (:slot b) 6) 1)))
  ;; and no farther than the key has bits: what lies apart in a register comes together
  (mk-key "no room whole" '((a 6 #b100001 0 0) (b 6 #b000001 0 0)) 3 plain
          '(logior (logior (logand (:slot a) 1) (ash (logand (:slot a) 32) -4)) (ash (logand (:slot b) 1) 2)))
  (mk-key "more bits than the key" '((a 6 #b111111 0 0) (b 6 #b000001 0 0)) 6 plain nil)
  (mk-key "an operation that the host has not" '((a 6 #b000011 0 1)) 6 '((logand . 1)) nil))

;; a form that is no key is refused, whatever its price: here all that it is given are said to hold but one
(let* ((parts '((a 6 #b000011 0 0) (b 6 #b010000 0 0))) (claims 0))
  (mode-key-form parts 6 (constantly 1) (lambda (a b assume) (declare (ignore a b assume)) (incf claims) t))
  (dotimes (k claims)
    (let ((n -1))
      (when (mode-key-form parts 6 (constantly 1) (lambda (a b assume) (declare (ignore a b assume)) (/= (incf n) k)))
        (error "a form whose claim ~D of ~D is not proved is taken" k claims))))
  (format t "~D claims, each needed~%" claims))
;; and each claim refutes what it is there for, which the four others let pass: a part's bits lost, the other's, a bit that
;; does not count, a number that is not 0 at the start, one past the key's bits
(let* ((parts '((a 6 #b000011 0 0) (b 6 #b010000 0 #b010000))) (places '((a 3 0) (b 16 0)))
       (key '(logxor (logior (logand (:slot a) 3) (logand (:slot b) 16)) 16)))
  (flet ((refuted (form) (loop for (a . b) in (mode-key-claims form places parts 5) for k from 0 unless (mk-same-p parts a b) collect k)))
    (when (refuted key) (error "claims ~S of a key do not hold" (refuted key)))
    (loop for form in `((logxor (logior (logand (:slot a) 1) (logand (:slot b) 16)) 16)
                        (logand (:slot a) 3)
                        (logxor (logior (logand (:slot a) 7) (logand (:slot b) 16)) 16)
                        (logxor ,key 8)
                        (logior ,key (ash (logand (:slot a) 1) 5)))
          for k from 0
          unless (equal (refuted form) (list k)) do (error "~S: claims ~S refute it, not ~D alone" form (refuted form) k))
    (format t "5 forms that are no key, each refuted by its own claim~%")))
(format t "core_modekey ok~%")
