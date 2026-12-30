;;;; follow.lisp - one guest instruction, from its word to the computer (tools/follow.py).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after the files of a tests/isel test and the facts *F-ISA* (the guest's ISA) and *F-NAME* (the instruction).
;;;; It prints lines that start with a tag: WORD, ASM.

(in-package :isel)

(defun f-insn () (find-insn *f-isa* (find-symbol *f-name* (symbol-package *f-isa*))))

(defun f-word ()
  "the word with registers 3, 4, 5, ... in the order the assembly text writes them"
  (let* ((i (f-insn)) (word (insn-match i)) (k 2) (words nil))
    (dolist (operand (rest (insn-asm i)))
      (let ((field (assoc operand (insn-fields i))))
        (unless field (error "follow: the operand ~S of ~A is no plain register field" operand *f-name*))
        (incf k)
        (setf word (logior word (ash k (second field))))
        (push (format nil "r~D" k) words)))
    (format t "WORD ~8,'0X~%" word)
    (format t "ASM ~A ~{~A~^, ~}~%" (first (insn-asm i)) (reverse words))
    word))
