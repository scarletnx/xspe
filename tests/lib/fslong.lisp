;;;; fslong.lisp - a host error no guest code has, said with its errno once (tools/ctil/resolute/unix/unix.c, fs_error).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Lowered only (lower_lib_fslong, its fs root a folder of the test's own): a mkdir of a 300-letter name is the
;;;; host's ENAMETOOLONG, which reaches the guest as EIO (-5) and is said once with the system's words.

(in-package :lib)

(defhost host-fs-mkdir ((path u32) (len u32)) s32 0)

(define-entry main "main" ()
  (let ((n (put-literal #x1000 "/dev_hdd0/xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx")))
    (declare (type u32 n))
    (host-write-string "mkdir of a 300-letter name: ") (host-write-dec (host-fs-mkdir #x1000 n)) (host-newline)
    (host-write-string "again: ") (host-write-dec (host-fs-mkdir #x1000 n)) (host-newline)))
