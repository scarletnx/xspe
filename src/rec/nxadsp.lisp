;;;; nxadsp.lisp - the Switch's audio DSP recompiled in lle runs: a kit's second recompiler, beside the A57's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The ADSP is a Cortex-A9 (src/sys/nx/adsp), the main cores are A64's (docs/rec.md, "Two recompilers in one kit").

(in-package :rec)

(define-a32-system-blocks :sys.nx.adsp sys.nx.adsp::lle-blocks sys.nx.adsp::*adsp*)

(defun sys.nx.adsp::lle-blocks-say ()
  (host-write-string "nx adsp: ")
  (rec-say-blocks)
  (host-write-string "), ")
  (rec-say-chains)
  (host-write-string "), dropped for a store to their page's code ") (host-write-udec *rec-sys-dropped*)
  (host-newline)
  (rec-say-region-waits)
  nil)
