;;;; stdio.lisp - what POSIX ([POSIX]) adds to ISO C's <stdio.h>: a layer over src/lib/libc/stdio.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :libc)

(defcfun "fdopen" ((fd :int) (m (const (* :char)))) (* "FILE") (:clause "POSIX")
  (let ((flags :int) (oflags :int) (f (* "FILE")))
    (when (< fd 0)
      (setf errno "EBADF")
      (return 0))
    (when (< (__lc-mode m (addr flags) (addr oflags)) 0) (return 0))
    (setf f (malloc (sizeof "FILE")))
    (when f (__lc-link f fd flags))
    (return f)))

(defcfun "fileno" ((f (* "FILE"))) :int (:clause "POSIX")
  (return (-> f fd)))

(defcfun "fseeko" ((f (* "FILE")) (o "off_t") (whence :int)) :int (:clause "POSIX")
  (return (fseek f (cast :long o) whence)))

(defcfun "ftello" ((f (* "FILE"))) "off_t" (:clause "POSIX")
  (return (cast "off_t" (ftell f))))
