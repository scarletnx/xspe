;;;; nxa32.lisp - the Switch's A32 programs recompiled: the kit's second recompiler (docs/rec.md, "Two recompilers in one
;;;; kit"), beside the A64's and the main one for such a program (sys/nx/main.lisp sets rec-kit:*main*).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after a32.lisp, in the second recompiler's package.

(in-package :rec)

(defmacro define-nx-a32-run ()
  (let* ((kernel (find-package :os.horizon.kernel))
         (run (and kernel (find-symbol "OS-RUN-ARM" kernel)))
         (gone (and kernel (find-symbol "OS-ARM-CODE-GONE" kernel))))
    (when (and run (fboundp run))
      `(progn
         (defun ,run (arm max)
           (declare (type arm arm) (type u32 max))
           (when (/= *rec-stale* 0) (rec-drop-stale))
           (if (= *rec-enabled* 0)
               (arm-run arm 0 max)
               (rec-run arm #xFFFFFFFFFFFFFFFF max))) ; no stop: the blocks link
         ;; every block goes: an A32 block's key holds the state it was made in beside its address
         (defun ,gone (a size)
           (declare (type u64 a size) (ignore a size))
           (unless (= *rec-enabled* 0) (rec-code-gone))
           nil)))))
(define-nx-a32-run)
