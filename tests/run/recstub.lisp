;;;; recstub.lisp - :rec package loaded without CPU recompiler definitions (e.g. LV2 grvspurt).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :run)

(defun check-rec-stub ()
  "REC-RESET-IF-ANY, REC-SAY-SUMMARY and REC-SUMMARY-IF-ANY expand to nothing when :REC has no CPU functions."
  (rec-reset-if-any)
  (rec-say-summary)
  (rec-summary-if-any)
  (host-write-string "run_recstub: ok")
  (host-newline)
  nil)

(define-entry main "main" ()
  (check-rec-stub)
  nil)
