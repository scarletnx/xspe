;;;; filefull.lisp - writes ~100 KiB via with-open-file, for full-disk close check (ctil_file_full).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(let ((out (%setting "OUT"))
      (line "0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789abcdefghijklmnopqrstuvwxyzAB"))
  (with-open-file (s out :direction :output :if-exists :supersede)
    (dotimes (i 1000)
      (write-string line s)
      (terpri s))))
