;;;; sm53floatfb.lisp - a Maxwell program that no exact host takes gets hle's float policy, and only that one.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The hosts are an exact build's (src/sys/nx/gpuvk-sm53.lisp), the modes those of a device that declares neither
;;;; denormal mode. .FTZ is exact there in software; a multiply that keeps denormals and one that rounds toward zero
;;;; are not. RELAXED counts the operations that hle's policy took.

(in-package :isel)

(define-spv-translator sm53floatfb :isa isa.nvsass::sm53
  :hosts (:spv-float-flush-fma :spv-float-fma :spv-float-flush-any-fma :spv-float-any-fma)
  :device-modes (:nan-preserve :fma :fma64)
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :combine isa.nvsass::*sm53-modifier-sets*
  :names (isa.nvsass::exit isa.nvsass::fmul-r))

(let ((x (make-sm53floatfb-xl)))
  (flet ((run (name &rest items)
           (let* ((words (isa.nvsass:sm53-program (append items '((exit))))) (n (length words)))
             (dotimes (i n) (setf (aref (sm53floatfb-code x) i) (aref words i)))
             (let ((m (sm53floatfb-translate x n 0 1)))
               (format t "~A: ok=~D why=~D relaxed=~D~%" name (if (> m 0) 1 0)
                       (sm53floatfb-why x) (sm53floatfb-relaxed x))))))
    (run "fmul.ftz" '(fmul-r :rd 4 :ra 6 :rb 7 :fmz 1))
    (run "fmul" '(fmul-r :rd 4 :ra 6 :rb 7 :fmz 0))
    (run "fmul.ftz.rz" '(fmul-r :rd 4 :ra 6 :rb 7 :fmz 1 :rnd 3))
    (run "fmul.ftz, fmul" '(fmul-r :rd 4 :ra 6 :rb 7 :fmz 1) '(fmul-r :rd 5 :ra 6 :rb 4 :fmz 0))
    (run "fmul.ftz again" '(fmul-r :rd 4 :ra 6 :rb 7 :fmz 1))))
