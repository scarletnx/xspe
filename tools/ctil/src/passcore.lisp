;;;; passcore.lisp - the engine of the lowering's passes in Lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ctil's lowering calls these entries through the engine table (tools/ctil/c/passhost.c), with the function being
;;;; lowered known to the host. btil lowers this engine as it does the others, so ctil2 has it: the engines of the next
;;;; stage are lowered by the same passes as ctil's own.

(in-package :ctil)

(define-engine-entry passcore pas-loop "loop" (form)
  "the form that the loop FORM, a DOTIMES of COMMON-LISP, is lowered as, or ABSENT for the loop itself"
  (declare (type u32 form))
  (pass-names-ready)
  (let ((r (unswitch-rewrite form)))
    (declare (type u32 r))
    (when (= r +absent+) (setq r (be-loop-rewrite form)))
    (when (= r +absent+) (setq r (copy-rewrite form)))
    (when (= r +absent+) (setq r (fission-rewrite form)))
    (when (= r +absent+) (setq r (widen-rewrite form)))
    r))

#+ctil (%engine 'passcore)
