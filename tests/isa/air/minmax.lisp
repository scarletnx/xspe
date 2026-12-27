;;;; minmax.lisp - air.fmin and air.fmax on the device against departures.lisp (air_minmax).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every pair of the special values, run by tests/isel/airgpu.cmake: a harness kernel takes A in slot 0 and B in
;;;; slot 1 and stores the scalar fmin and fmax and the v4f32 ones in slots 0 to 3. The reference is the departure's
;;;; body, compared bit for bit.

(in-package :isa.air)

(defmacro define-minmax-ref (name op)
  "NAME: the function that the departure of OP on the M5 gives"
  (let ((d (find-departure 'isa.air op :chip 'apple-m5)))
    (unless d (error "no departure of ~A" op))
    `(defun ,name ,(getf d :params) (declare (type u32 ,@(getf d :params))) ,(getf d :gives))))
(define-minmax-ref minmax-min "air.fmin")
(define-minmax-ref minmax-max "air.fmax")

(defparameter *minmax-values*
  ;; zeros, ones, the normal range's ends, infinities, quiet and signaling NaNs of both signs, subnormals
  '(#x00000000 #x80000000 #x3F800000 #xBF800000 #x40000000 #xC0000000 #x00800000 #x80800000 #x7F7FFFFF #xFF7FFFFF
    #x7F800000 #xFF800000 #x7FC00000 #x7FC00001 #x7FC00002 #xFFC00003 #x7F800001 #x7F800002 #xFF800003 #x3F7FFFFF
    #x00000001 #x80000001 #x007FFFFF #x807FFFFF))

(defun build-minmax-kernel (sh)
  (ais-begin-compute-harness sh)
  (let* ((a (ais-harness-load sh 0)) (b (ais-harness-load sh 1)))
    (dotimes (k 2)
      (let ((v (ais-undef sh +aty-v4f32+)) (scalar (if (= k 0) +ax-fmin-f32+ +ax-fmax-f32+)))
        (dotimes (c 4)
          (let ((at (ais-const-i32 sh c)))
            (setq v (ais-insertelt sh +aty-v4f32+ v
                                   (ais-call sh scalar +aty-f32+ 2 (ais-extractelt sh +aty-f32+ a at)
                                             (ais-extractelt sh +aty-f32+ b at) 0 0)
                                   at))))
        (ais-harness-store sh k v)
        (ais-harness-store sh (+ k 2)
                           (ais-call sh (if (= k 0) +ax-fmin-v4f32+ +ax-fmax-v4f32+) +aty-v4f32+ 2 a b 0 0)))))
  (ais-ret sh 0))

(let* ((sh (make-air-shader)) (n (length *minmax-values*)) (groups (ceiling (* n n) 4))
       (in (make-array (* groups 256) :element-type '(unsigned-byte 32) :initial-element 0))
       (want (make-array (* groups 256) :element-type '(unsigned-byte 32) :initial-element 0)) (i 0))
  (build-minmax-kernel sh)
  (isel::gpu-air-write-module "minmax" sh)
  (dolist (a *minmax-values*)
    (dolist (b *minmax-values*)
      (let ((at (+ (* 256 (floor i 4)) (mod i 4))))
        (setf (aref in at) a (aref in (+ at 4)) b)
        (dotimes (k 4)
          (setf (aref want (+ at 128 (* 4 k))) (if (evenp k) (minmax-min a b) (minmax-max a b)))))
      (setq i (+ i 1))))
  (isel::gpu-air-write-u32s "minmax" "in" in (length in))
  (isel::gpu-air-write-u32s "minmax" "want" want (length want))
  (isel::file-out-text "cases" (format nil "minmax ~D F -1 0~%" groups)))
