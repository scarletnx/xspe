;;;; verifyseed.lisp - VERIFY-GUEST-VARIANT with its samples seeded from the instruction's name, for
;;;; the tests that print what was verified: the samples then do not depend on what drew from RND
;;;; before (the instructions checked earlier, or a machine's own search), and a count is the same
;;;; on every machine. And one instruction's plan asked as another's, which a proof has to refute
(in-package :isel)

(defun verify-guest-sampled (isa host name v samples &rest keys)
  (let ((*seed* (guest-sample-seed name)))
    (apply #'verify-guest-variant isa host name v samples keys)))

(defun verify-guest-wide-sampled (isa host name v samples wide pairs tries &rest keys)
  (let ((*seed* (guest-sample-seed name)))
    (apply #'verify-guest-wide-variant isa host name v samples wide pairs tries keys)))

(defun variant-as (isa host name v)
  "the status of V, a variant of another instruction, against the meaning of NAME, asked where both are defined: a
   form that NAME alone leaves undefined is a guard here too. Without it PROVE-GUEST-VARIANT does not ask at all
   (:unsupported), and a plan that does something else would not be seen"
  (with-isel-host (host)
    (let* ((insn (find-insn isa name)) (*field-widths* (guest-field-widths isa insn)))
      (multiple-value-bind (effects static) (guest-effects isa insn (fourth v) :host host :memory-model #'identity)
        (car (prove-guest-variant isa host name
                                  (list* (first v) (append (second v) (if (eq effects :fail) nil static)) (cddr v))))))))
