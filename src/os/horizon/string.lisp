;;;; string.lisp - Horizon's <string.h> additions over src/lib/libc/string.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Shared between xcc's Horizon/LV2 libc overlays (tools/xcc/srcs.cmake) and Horizon's HLE hooks
;;;; (src/os/horizon/nn/files.cmake + libcstr.lisp): one declarative definition for both.
;;;; Uses copy-bytes and vfill-bytes so Horizon HLE keeps 32-byte-per-turn nn-memcpy-fwd / nn-memset
;;;; while xcc lowers them to memcpy and a non-elidable volatile fill.

(in-package :libc)

(deflibc "stpcpy" ((d :str) (s :str)) :str (:clause "POSIX stpcpy" :os (:horizon :lv2))
  (let ((n (lc-strlen s)))
    (declare (type libc-size n))
    (copy-bytes d s (+ n 1))
    (p+ d n)))

(deflibc "strlcpy" ((d :str) (s :str) (n :size)) :size (:clause "BSD strlcpy" :os (:horizon :lv2))
  (let ((len (lc-strlen s)) (k 0))
    (declare (type libc-size len k))
    (when (/= n 0)
      (setq k (if (< len (- n 1)) len (- n 1)))
      (when (> k 0) (copy-bytes d s k))
      (set-uc d k 0))
    len))

(deflibc "strlcat" ((d :str) (s :str) (n :size)) :size (:clause "BSD strlcat" :os (:horizon :lv2))
  (let ((had (lc-strnlen d n)))
    (declare (type libc-size had))
    (if (= had n)
        (+ n (lc-strlen s))
        (+ had (lc-strlcpy (p+ d had) s (- n had))))))

;; C11 Annex K memset_s: writes min(destsz, n) bytes without elision; returns EINVAL (22) if d is NULL or n > destsz
(deflibc "memset_s" ((d :obj) (destsz :size) (c :int) (n :size)) :int (:clause "C11 K.3.7.4.1" :os :horizon)
  (let ((lim destsz))
    (declare (type libc-size lim))
    (when (nullp d) (ret 22))
    (when (< n lim) (setq lim n))
    (vfill-bytes d c lim)
    (if (> n destsz) 22 0)))
