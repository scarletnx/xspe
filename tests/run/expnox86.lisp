;;;; expnox86.lisp - explore.lisp loaded without package ISA.X86 (e.g. ARM64/Android host).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :run)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (when (find-package :isa.x86)
    (error "expnox86: expected package ISA.X86 to be absent"))
  (when (explore-host-dis-p)
    (error "expnox86: expected explore-host-dis-p to be nil without ISA.X86")))

(defun check-explore-nox86 ()
  "XDIS-LEN and XDIS-TEXT lower cleanly without ISA.X86."
  (let ((len (xdis-len 0)))
    (declare (type u32 len))
    (xdis-text 0)
    (host-write-string "run_expnox86: len=")
    (host-write-udec len)
    (host-newline)
    nil))

(define-entry main "main" ()
  (check-explore-nox86)
  nil)
