;;;; stdio.lisp - what GNU's C library adds to the streams of <stdio.h> ([MAN-STDIO-EXT]): a layer over src/lib/libc/stdio.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :libc)

;; <stdio_ext.h>: the bytes that were written to the stream and not yet to its file
(defcfun "__fpending" ((f (* "FILE"))) "size_t" (:clause "GNU")
  (when (-> f writing) (return (cast "size_t" (-> f len))))
  (return 0))
