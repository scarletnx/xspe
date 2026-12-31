;;;; chosenloads.lisp - loads that the fields choose, each by a test of its own (core's CHOSEN-LOADS), over AArch32.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; How many each instruction has, those with more than one by name; and GUEST-PLANS of one of each table's with more
;;;; than the front splits on: refused by that number, with no step of a search. A store's choices are the front's.
(in-package :isel)

(defun chosen (isa insn)
  (let ((*field-widths* (guest-field-widths isa insn)) (*pure-fns* (guest-readers isa)))
    (chosen-loads isa (insn-canon insn)
                        (lambda (x vars) (let ((*field-widths* (append vars *field-widths*))) (static-p x))))))

(dolist (isa '(isa.a32::a32 isa.a32::t32 isa.a32::t16))
  (let ((counts (mapcar (lambda (i) (cons (insn-name i) (chosen isa i))) (isa-insn-list isa))))
    (format t "~(~A~): one chosen load ~A~%" isa (if (find 1 counts :key #'cdr) "in some" "in none"))
    (dolist (c counts) (when (> (cdr c) 1) (format t "  ~(~A~) ~D~%" (car c) (cdr c))))))

(let ((h (isel-host :x86)))
  (with-isel-host (h)
    (dolist (q '((isa.a32::a32 isa.a32::ldmda-a1) (isa.a32::t32 isa.a32::ldm-t2) (isa.a32::t16 isa.a32::pop-t1)))
      (let ((start core::*effort-used*))
        (multiple-value-bind (plans refusals) (guest-plans (first q) h :names (cdr q))
          (when (or plans (/= core::*effort-used* start)) (error "~A: ~S, ~D steps" (second q) plans (- core::*effort-used* start)))
          (format t "~(~A~): ~A~%" (second q) (second (first refusals))))))
    (unless (= (chosen 'isa.a32::a32 (find-insn 'isa.a32::a32 'isa.a32::stm-a1)) 0) (error "stm-a1 has a load"))))
