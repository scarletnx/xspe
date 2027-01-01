;;;; string.lisp - LV2-specific <string.h> additions over src/lib/libc/string.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :libc)

(deflibc "explicit_bzero" ((s :obj) (n :size)) :void (:clause "BSD explicit_bzero" :os :lv2)
  (vfill-bytes s 0 n)
  (ret))
