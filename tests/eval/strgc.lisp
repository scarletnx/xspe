;; SPDX-License-Identifier: GPL-3.0-or-later
;; a string made from storage that only the call making it still reads (FORMAT NIL's stream: #806), under
;; CTIL_GC_STRESS=1 (eval_strgc_gc), where every allocation collects: making the string may free that storage,
;; so the characters are copied first. Each string is read back to the integer it prints
(let ((bad 0) (n 0))
  (dotimes (i 6)
    (dolist (x (list (- (ash 1 (+ 40 (* i 80))) 12345) (- 7 (ash 1 (+ 40 (* i 80))))))
      (dolist (r '(2 10 16))
        (incf n)
        (let ((s (case r (2 (format nil "~B" x)) (10 (format nil "~D" x)) (t (format nil "~X" x)))))
          (unless (eql (parse-integer s :radix r) x) (incf bad))))))
  (format t "~D integers printed by FORMAT NIL and read back: ~D differ~%" n bad))
