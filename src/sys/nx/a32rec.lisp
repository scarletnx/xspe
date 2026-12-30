;;;; a32rec.lisp - the Switch's A32 programs recompiled: what its kernel asks of the kit's second recompiler, A32's
;;;; (docs/rec.md, "Two recompilers in one kit"), which is the main one for such a program (main.lisp sets
;;;; rec-kit:*main*).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; In that recompiler's package, loaded after src/rec/a32.lisp.

(in-package :rec)

(defmacro define-nx-a32-run ()
  (let* ((kernel (find-package :os.horizon.kernel))
         (run (and kernel (find-symbol "OS-RUN-ARM" kernel)))
         (gone (and kernel (find-symbol "OS-ARM-CODE-GONE" kernel)))
         (summary (and kernel (find-symbol "OS-ARM-SAY-SUMMARY" kernel))))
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
           nil)
         ;; the machine's (rec-say-summary) knows the first recompiler alone
         (defun ,summary ()
           (when (/= (rec-ran) 0)
             (host-write-string "run: a32 blocks ") (host-write-udec *rec-blocks*)
             (host-write-string ", entered ") (host-write-udec (rec-entered))
             (host-write-string ", native ") (host-write-udec *rec-native*)
             (host-write-string ", interpreted ") (host-write-udec *rec-fallback*) (host-newline)
             (host-write-string "run: a32 instructions in blocks ") (host-write-udec (rec-ran))
             (host-write-string ", native ") (host-write-udec (rec-ran-native)) (host-newline)
             (rec-say-region-waits)
             (rec-say-interp-top10))
           nil)))))
(define-nx-a32-run)
