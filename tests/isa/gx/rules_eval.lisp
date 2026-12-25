;;;; rules_eval.lisp - run rules.lisp's main and verify DEFISA GX-TEX/GX-PIXEL/GX-COPY insn-fn vs executor parity.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.gx)

(main)

(defvar *rseed* 1)
(defun rbits ()
  (setq *rseed* (ldb (byte 64 0) (+ (* *rseed* 6364136223846793005) 1442695040888963407)))
  (logxor *rseed* (ash *rseed* -33)))

(defun check-isa-agree (isa make-fn snap-fn exec-fn)
  (let ((bits (isa-word-bits (find-isa isa))) (differ nil) (n 0))
    (dolist (i (isa-insn-list isa))
      (dotimes (k 8)
        (let* ((a (funcall make-fn)) (b (funcall make-fn))
               (word (logior (insn-match i) (logandc2 (ldb (byte bits 0) (rbits)) (insn-mask i)))))
          (funcall exec-fn a word)
          (funcall (insn-fn i) b word)
          (incf n)
          (unless (equal (funcall snap-fn a) (funcall snap-fn b))
            (pushnew (insn-name i) differ)))))
    (format t "~(~A~): ~D instructions, ~D words: ~:[~(~S~) differ~;the same states~]~%"
            isa (length (isa-insn-list isa)) n (null differ) differ)))

(defun mk-tex ()
  (let ((s (make-gx-tex-regs)))
    (setf (gxt-w s) 16 (gxt-x s) 5 (gxt-y s) 3 (gxt-raw0 s) #x5A3C (gxt-raw1 s) #xC3A5
          (gxt-t00 s) #x11223344 (gxt-t10 s) #x55667788 (gxt-t01 s) #x99AABBCC (gxt-t11 s) #xDDEEFF00
          (gxt-fu s) 37 (gxt-fv s) 91 (gxt-coord s) (wrap 32 -5) (gxt-size s) 8)
    s))
(defun snap-tex (s) (list (gxt-out s)))

(defun mk-pix ()
  (let ((s (make-gx-pixel-regs)))
    (setf (gxp-a s) 120 (gxp-b s) 210 (gxp-c s) 90 (gxp-d s) (wrap 32 -30)
          (gxp-src s) #x4080C0E0 (gxp-dst s) #x2060A0D0 (gxp-old s) #x10203040
          (gxp-p0 s) 1 (gxp-p1 s) 0 (gxp-dalpha s) #x77 (gxp-out s) #x336699CC)
    s))
(defun snap-pix (s) (list (gxp-out s)))

(defun mk-copy ()
  (let ((s (make-gx-copy-regs)))
    (setf (gxc-p0 s) #xAA5533FF (gxc-p1 s) #x2288CCFF (gxc-p2 s) #x446688FF (gxc-z s) #x654321
          (gxc-w0 s) 16 (gxc-w1 s) 32 (gxc-w2 s) 16
          (gxc-dest s) #x2000 (gxc-stride s) 8 (gxc-tx s) 7 (gxc-ty s) 5)
    s))
(defun snap-copy (s) (list (gxc-out s)))

(check-isa-agree 'gx-tex #'mk-tex #'snap-tex #'gx-tex-step)
(check-isa-agree 'gx-pixel #'mk-pix #'snap-pix #'gx-pixel-step)
(check-isa-agree 'gx-copy #'mk-copy #'snap-copy #'gx-copy-step)
