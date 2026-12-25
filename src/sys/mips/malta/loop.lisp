;;;; loop.lisp - MIPS Boards VR4300 execution step and frame loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.malta)

(defconstant +frame-insns+ 100000)

(defun malta-step ()
  (when (vr4300-interrupt-p *cpu*)
    (vr4300-take-interrupt *cpu*))
  (vr4300-step *cpu*)
  (vr4300-count *cpu* 2)
  (setq *ticks* (+ *ticks* 1) *insns* (+ *insns* 1))
  (let ((exc (mips-exc *cpu*)))
    (declare (type u8 exc))
    (when (/= exc 0)
      (if (= exc +exc-unsupported+)
          (progn
            (say 0 "malta: unsupported instruction at pc " (hex (mips-pc *cpu*) 8))
            (setq *stop-why* +stop-fault+))
          (vr4300-take-exception *cpu*))))
  nil)

(defun malta-run-frame ()
  (dotimes (i +frame-insns+)
    (when (/= *stop-why* +stop-none+) (return))
    (malta-step)
    (when (= (logand i #x3FF) #x3FF)
      (mips-tick)))
  (setq *frames* (+ *frames* 1))
  *stop-why*)
