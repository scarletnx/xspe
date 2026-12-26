;;;; y2r_plant.lisp - the Y2R pixel's executor with a fault at one of its instructions, for y2r_random.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pica)

(define-executor j-y2r-step y2rpx :illegal y2r-illegal)

;; *J-FAULT*: 0 none, 1 the instruction *J-TARGET* left out, 2 the value it writes bent, 3-5 a turned pixel taken from a
;; line off, from the other half of the tile, from the next tile
(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*j-fault* *j-target*)))
(declaim (type u32 *j-fault*) (type u64 *j-target*))
(defvar *j-fault* 0)
(defvar *j-target* 0)

(defun y2rpx-step (cpu insn)
  (declare (type y2px cpu) (type (unsigned-byte 40) insn))
  (let ((mine (= insn *j-target*))
        (stage (ldb (byte 8 32) insn)))
    (declare (type boolean mine) (type u32 stage))
    (unless (and mine (= *j-fault* 1))
      (j-y2r-step cpu insn)
      (when (and mine (= *j-fault* 2))
        (case stage
          (0 (setf (y2px-rgb cpu) (logxor (y2px-rgb cpu) #x00080000)))
          (1 (setf (y2px-value cpu) (logxor (y2px-value cpu) #x40)))
          (2 (setf (y2px-from cpu) (logxor (y2px-from cpu) 1)))
          (t (setf (y2px-to cpu) (logxor (y2px-to cpu) 1)))))
      (when (= stage 2)
        (case *j-fault*
          (3 (setf (y2px-from cpu) (wrap 32 (+ (y2px-from cpu) 8))))
          (4 (setf (y2px-from cpu) (wrap 32 (+ (y2px-from cpu) 32))))
          (5 (setf (y2px-from cpu) (wrap 32 (+ (y2px-from cpu) 64)))))))
    nil))
