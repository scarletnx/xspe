;;;; pixelrun.lisp - loaded after pixel.lisp: its judges run, an instruction at a time on one pixel.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rdp)

;; tests/grv/run.lisp calls it by this name
(define-entry isel::main "main" ()
  (let ((bad (+ (rdp-attributes-judge) (rdp-pixel-judge))) (refused (rdpx-refused *p*)))
    (declare (type u32 bad refused))
    (host-write-string "words without a rule: ") (host-write-udec refused) (host-newline)
    (if (= (+ bad refused) 0) 0 1)))
#-ctil (isel::main)
