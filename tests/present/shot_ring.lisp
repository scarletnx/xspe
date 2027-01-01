;;;; shot_ring.lisp - present-shot drains pending raster-ring frames before host-scr-dump
;;;; (src/present/vdhosts.lisp, #6484). Without present-ring-shows, host-scr-dump sees no
;;;; shown frame and returns -2 on :raster-ring t presenters (sw, am, i9).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *shot-shown* 0)
(defparameter *shot-drained* 0)
(defparameter *shot-dumped* nil)

(setf (symbol-function 'host-scr-open)
      (lambda (w h mode)
        (declare (ignore w h mode))
        0))

(setf (symbol-function 'host-scr-close)
      (lambda () nil))

(setf (symbol-function 'host-scr-show)
      (lambda (w h)
        (declare (ignore w h))
        (setq *shot-shown* 1)
        nil))

(setf (symbol-function 'host-scr-dump)
      (lambda (path)
        (push path *shot-dumped*)
        (if (= *shot-shown* 1) 0 -2)))

(setf (symbol-function 'present-ring-shows)
      (lambda ()
        (setq *shot-drained* (+ *shot-drained* 1))
        (host-scr-show 64 64)
        nil))

(defun shot-ring-check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun shot-ring-main ()
  ;; Closed presenter returns -1 without draining or dumping.
  (shot-ring-check "closed returns -1" (present-shot "closed.ppm") -1)
  (shot-ring-check "closed does not drain" *shot-drained* 0)
  (shot-ring-check "closed does not dump" *shot-dumped* nil)

  ;; Open offscreen presenter with an undrained raster-ring frame: present-shot must drain
  ;; via present-ring-shows before host-scr-dump so host-scr-dump sees the shown frame.
  (shot-ring-check "open offscreen" (present-open 64 64 2) 0)
  (setq *shot-shown* 0 *shot-drained* 0 *shot-dumped* nil)
  (shot-ring-check "shot drains pending ring and succeeds" (present-shot "ring.ppm") 0)
  (shot-ring-check "ring-shows called once" *shot-drained* 1)
  (shot-ring-check "dump received path" *shot-dumped* '("ring.ppm"))
  (present-close)
  nil)

(shot-ring-main)
