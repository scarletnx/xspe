;;;; audio.lisp - NDS32 audio extension: 129 encodings refused by name.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [BINUTILS] gives the names (AMADD, AMULT, ALA, ASA ...), the operands and the
;;;; numbers of the registers (I0-I7, MOD, M1-M7, CBB, CBE, CB_CTL, SHFT_CTL), but
;;;; no public source gives what they do: GCC has the option and no pattern,
;;;; [GDB-NDS32] none of them. They decode and stop with :refused.

(in-package :isa.nds32)

(defmacro define-nds-refused (ext)
  `(progn
     ,@(loop for e in (nds-extension-encodings ext)
             collect `(defnds ,(first e) (:doc ,(format nil "~A: refused, no public description" (first e)))
                        (raise :refused)))))

(define-nds-refused :audio)
