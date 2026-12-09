;;;; c60c60.lisp - CDC 60-bit guests on a CDC 60-bit host (each model on itself, the 6600's code on the 865), covered and verified.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As p11p11.lisp: INSN-PAIR-TILINGS (the tree cover and the search's
;;;; strategies, the e-graph among them) covers each guest instruction's
;;;; X result with the host model's tiles, VERIFY-INSN-PAIR runs the guest's
;;;; interpreter and the plan on random state.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(c60-c60-tilings verify-c60 print-c60-c60))

  (defun c60-c60-tilings (guest host)
    ;; the pair reads the 6600 whole: its A and B files, RA and FL, the jumps' next pc, its floating point
    ;; (symexec.lisp's *SX-STATE-VIEW*), here and in VERIFY-C60 and PRINT-C60-C60
    (let ((*sx-state-view* t))
      (insn-pair-tilings guest (c60-host host) :uwidth t)))

  (defun verify-c60 (guest host name plan dest traps samples)
    (let ((*sx-state-view* t))
      (verify-insn-pair guest (c60-host host) name plan dest traps samples :files (operand-files guest)
                        :slots (guest-slots guest))))

  (defun print-c60-c60 (guest host &optional (samples 0))
    "every plan of GUEST on HOST (model ISAs), verified on SAMPLES random inputs and proved"
    (let ((*sx-state-view* t))
      (let* ((ts (c60-c60-tilings guest host)) (*print-pretty* nil)
             (proofs (prove-insn-pair guest (c60-host host) ts)))
        (format t "~(~A -> ~A~): ~D ~(~A~) tiles (prices: the 6600's unit times)~%"
                guest host (length (c60-tiles host)) host)
        (dolist (x ts)
          (when (second x)
            (format t "~(~A~) [~D]~{ ~(~A~)~}~@[ when~{ ~(~A~)~}~]~@[ verified ~A~] ~(~A~)~%"
                    (first x) (second x)
                    ;; an instruction of several results: each one's plan, one host instruction for all
                    (if (eq (fourth x) :writes)
                        (loop for (tg . p) in (cdr (third x)) append (cons tg (plan-ssa p)))
                        (plan-ssa (third x)))
                    (fifth x)
                    (and (> samples 0)
                         (format nil "~D/~D" (verify-c60 guest host (first x) (third x) (fourth x) (sixth x) samples)
                                 samples))
                    (second (find (first x) proofs :key #'first)))))
        (format t "~(~A~): ~D instructions with results (X, A or B registers, or a store), ~D covered~%"
                guest (length ts) (count-if #'second ts))
        (format t "not covered:~{ ~(~A~)~}~%" (mapcar #'first (remove-if #'second ts)))
        (format t "~D others: no results to cover~{ ~(~A~)~}~%"
                (count-if-not (lambda (i) (find (insn-name i) ts :key #'first)) (isa-insn-list guest))
                (mapcar #'insn-name (remove-if (lambda (i) (find (insn-name i) ts :key #'first)) (isa-insn-list guest))))))))
