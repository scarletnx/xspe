;;;; a32procrec.lisp - nx_a32proc_rec: a32proc.lisp's program under A32's recompiler (src/rec/a32.lisp,
;;;; a32rec.lisp), on one host thread: the checks that nx_a32proc makes of the interpreter's run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(define-entry main "main" ()
  (setq *rec-enabled* 1)
  (os.horizon.kernel::a32proc-tests)
  (host-write-string "failures: ")
  (host-write-udec os.horizon.kernel::*fail*)
  (host-newline)
  (host-write-string "native instructions ran: ")
  (host-write-udec (if (> (rec-ran-native) 0) 1 0))
  (host-newline)
  (if (= os.horizon.kernel::*fail* 0) 0 1))
