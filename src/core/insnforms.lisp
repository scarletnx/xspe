;;;; insnforms.lisp - the forms of an instruction, each value of its flags and modes together, that no case of it takes yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A search makes an instruction's cases from its plainest form, one field changed at a time (isel's GUEST-FRONT). A
;;;; form that takes two changes together may be in none of them: a flag that is undefined alone and has a meaning beside
;;;; another one, a register's special value under a mode that is not the first. Which fields tell the forms apart is not
;;;; written down anywhere: the cases' own guards name them. So the forms are asked by those fields, and again when a new
;;;; case names one more.
;;;;
;;;; A form is its assumptions, ((field . value) ...), as GUEST-COMBINED-ASSUMPTIONS makes them too (isa.lisp).

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +form-bits+ 10
    "the most bits of flags and mode fields whose values ASK-UNTAKEN-FORMS asks together")

  (defun single-changes (insn base specials thresholds split-registers)
    "BASE, INSN's plainest form, and BASE with one field changed: a flag set, a register field at each constant
     that INSN tests it against (SPECIALS, ((field k ...) ...)) and on the other side of each of its THRESHOLDS
     (likewise), a mode field at each other mode of its register field; and the two fields of each of
     SPLIT-REGISTERS, (((high shift low) k ...) ...), at each constant that their register is tested against"
    (let* ((singles
             (cons base
                   (loop for a in base
                         append (cond ((guest-flag-field-p insn (car a))
                                       (list (cons (cons (car a) 1) (remove a base))))
                                      ((guest-mode-field-p insn (car a))
                                       (loop for k in (guest-mode-field-modes insn (car a))
                                             unless (= k (cdr a))
                                               collect (cons (cons (car a) k) (remove a base))))
                                      (t
                                       (let* ((ks (cdr (assoc (car a) specials)))
                                              (ts (loop for tk in (cdr (assoc (car a) thresholds))
                                                        for alt = (if (< (cdr a) tk) tk (1- tk))
                                                        unless (or (= alt (cdr a)) (member alt ks))
                                                          collect alt)))
                                         (loop for k in (remove-duplicates (append ks ts))
                                               collect (cons (cons (car a) k) (remove a base)))))))))
           (splits nil))
      (dolist (sp split-registers)
        (destructuring-bind ((hi shift lo) . ks) sp
          (let ((bh (assoc hi base)) (bl (assoc lo base))
                (wh (third (find hi (insn-fields insn) :key #'first)))
                (wl (third (find lo (insn-fields insn) :key #'first))))
            (when (and bh bl (integerp wh) (integerp wl))
              (dolist (k ks)
                (let ((kh (ash k (- shift)))
                      (kl (ldb (byte shift 0) k)))
                  (when (and (< -1 kh (ash 1 wh)) (< -1 kl (ash 1 wl))
                             (not (and (eql (cdr bh) kh) (eql (cdr bl) kl))))
                    (let ((cand (cons (cons hi kh) (cons (cons lo kl) (remove bh (remove bl base))))))
                      (unless (or (member cand singles :test #'equal)
                                  (member cand splits :test #'equal))
                        (push cand splits))))))))))
      (append singles (nreverse splits) (regs-zero-pair-assumptions base specials))))

  (defun form-fields (insn base tests)
    "the fields of INSN, flags and modes that BASE gives a value, that TESTS read; all of them where TESTS is nil"
    (remove-if-not (lambda (f) (and (assoc (first f) base)
                                    (or (guest-flag-field-p insn (first f)) (guest-mode-field-p insn (first f)))
                                    (or (null tests) (mentions-form-p tests (first f)))))
                   (insn-fields insn)))

  (defun insn-forms (fields singles)
    "the forms of an instruction: each value of FIELDS together, with ordinary registers (the first of SINGLES,
     the plainest form and each change alone) and with each change of registers alone that SINGLES has"
    (let* ((base (first singles)) (out nil)
           (registers (loop for s in (rest singles)
                            for d = (set-difference s base :test #'equal)
                            unless (some (lambda (a) (assoc (car a) fields)) d) collect d)))
      (dotimes (k (ash 1 (reduce #'+ fields :key #'third)) (nreverse out))
        (let* ((pos 0)
               (form (loop for f in fields
                           collect (cons (first f) (ldb (byte (third f) pos) k))
                           do (incf pos (third f)))))
          (dolist (d (cons nil registers))
            (let ((changes (append d form)))
              (push (append changes (remove-if (lambda (a) (assoc (car a) changes)) base)) out)))))))

  (defun ask-untaken-forms (insn singles tests taken ask)
    "ASK called with each form of INSN (INSN-FORMS of SINGLES) that TAKEN, a function of a form, does not say a case
     takes: until ASK returns true, or no field is left that TESTS, a function without arguments (the cases' guards
     so far), names and that was not asked. The value: nil, or how many bits the fields have where they are more than
     +FORM-BITS+ and were not asked"
    (let ((asked nil))
      (loop
        (let* ((fields (form-fields insn (first singles) (funcall tests)))
               (bits (reduce #'+ fields :key #'third)))
          (cond ((subsetp fields asked) (return nil))
                ((> bits +form-bits+) (return bits)))
          (setq asked fields)
          (dolist (form (insn-forms fields singles))
            (unless (funcall taken form)
              (when (funcall ask form) (return-from ask-untaken-forms nil)))))))))
