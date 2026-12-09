;;;; grvfk.lisp - tests/grv/kernels.lisp's float kernels through grvadreno.lisp on the guest Adreno, judged by fkref.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A line per kernel (fkref.lisp's), then "grvfk: PASS" when every lane of every kernel is the flushed meaning.
;;;; grvkdev.lisp prints the same lines on a device.

(in-package :present)

(declaim (type (simple-array (unsigned-byte 32) (64)) *afk-consts*))
(defvar *afk-consts* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))

(grvk-fops)
(let ((fails 0))
  (dotimes (k +grvk-fkinds+)
    (grvk-build-float k)
    (let ((n (isel::grvadreno-compile)))
      (if (= n 0)
          (progn (grvk-fsay k) (format t ": refused, why ~D~%" isel::*grvadreno-why*) (incf fails))
          (let ((mem (make-array #x2000 :initial-element 0)) (code (make-array n)))
            (dotimes (i n) (setf (aref code i) (aref isel::*ad-code* i)))
            (dolist (d (isa.adreno::ir3-check-delays code n))
              (grvk-fsay k)
              (format t ": word ~D reads word ~D's result ~D slots after it, not 6~%" (first d) (second d) (third d))
              (incf fails))
            (dotimes (w +grvk-flanes+)
              (setf (aref mem (+ #x400 w)) (aref *grvk-fops* (* 3 w))
                    (aref mem (+ #x800 w)) (aref *grvk-fops* (+ (* 3 w) 1))
                    (aref mem (+ #xC00 w)) (aref *grvk-fops* (+ (* 3 w) 2))))
            (dotimes (i 64) (setf (aref *afk-consts* i) 0))
            (setf (aref *afk-consts* 0) #x100 (aref *afk-consts* 1) +grvk-flanes+ (aref *afk-consts* 2) #x1000
                  (aref *afk-consts* 3) #x2000 (aref *afk-consts* 4) #x3000 (aref *afk-consts* 5) #x4000)
            (if (= (isa.adreno::ir3-exec code n (ceiling +grvk-flanes+ 64) 64 *afk-consts* mem (vector 0 0 0 0)) 0)
                (progn (grvk-fsay k) (format t ": the guest stopped~%") (incf fails))
                (progn (dotimes (w +grvk-flanes+) (setf (aref *afk-got* w) (aref mem (+ #x1000 w))))
                       (when (= (afk-line k) 0) (incf fails))))))))
  (format t "grvfk: ~A~%" (if (= fails 0) "PASS" "FAIL")))
