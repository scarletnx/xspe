;;;; evalfull.lisp - writes ~100 KiB to stdout, for full-disk / EPIPE tests (ctil_eval_full, ctil_eval_cache_full).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(let ((line "0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789abcdefghijklmnopqrstuvwxyzAB"))
  (dotimes (i 1000)
    (write-string line)
    (terpri)))
