;;;; rsxzpass_sw.lisp - RSX ZPASS occlusion queries + SET_RENDER_ENABLE on software rasterizer (#5256).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :present-rsxzpass-sw
  (:use :cl :core :rsxzpass))

(in-package :present-rsxzpass-sw)

(defparameter *bad* 0)

(defun want (label got expected)
  (unless (equal got expected) (incf *bad*))
  (format t "~:[WRONG~;ok   ~] ~A: ~A~@[, not ~A~]~%"
          (equal got expected) label got (and (not (equal got expected)) expected)))

(defun probe-rgb (x y)
  (let ((v (present:present-sw-surface-pixel #xC0000000 x y)))
    (format nil "~8,'0X"
            (logior (ash (ldb (byte 8 0) v) 24) (ash (ldb (byte 8 8) v) 16)
                    (ash (ldb (byte 8 16) v) 8) (ldb (byte 8 24) v)))))

(present:present-open +w+ +h+ 2)
(let ((draws (zpass-run))
      (prev-t 0))
  ;; 1 occluder + 4 batch queries + 2 cond queries + 1 passing cond draw (1 skipped) = 8 draws
  (want "rsx draws (1 skipped by SET_RENDER_ENABLE)" draws 8)
  (let ((expected '(64 0 32 96 0 0 64)))
    (loop for exp in expected for i from 0 do
      (let ((tm (zpass-report-time +report-local+ i))
            (vl (zpass-report-val +report-local+ i))
            (pd (zpass-report-pad +report-local+ i)))
        (want (format nil "local report ~D value" i) vl exp)
        (want (format nil "local report ~D pad" i) pd 0)
        (want (format nil "local report ~D time monotonic" i) (> tm prev-t) t)
        (setq prev-t tm)))
    ;; NV0039 main-memory copy of the first 5 reports must match local reports byte-for-byte
    (dotimes (i 5)
      (want (format nil "nv0039 copy ~D time matches" i)
            (= (zpass-report-time +report-copy+ i) (zpass-report-time +report-local+ i)) t)
      (want (format nil "nv0039 copy ~D value matches" i)
            (zpass-report-val +report-copy+ i) (nth i expected))
      (want (format nil "nv0039 copy ~D pad" i)
            (zpass-report-pad +report-copy+ i) 0)))
  ;; Framebuffer pixels verify colour-mask-0 boxes left occluder red, skipped blue left clear, drawn green landed
  (want "clear/skipped-cond (4,4)" (probe-rgb 4 4) "204080FF")
  (want "occluder (16,16)" (probe-rgb 16 16) "FF0000FF")
  (want "passed-cond (28,28)" (probe-rgb 28 28) "00FF00FF"))
(want "idle, spin, blocked and texture release" (zpass-stops) 15)
(want "told on the way" (zpass-fill) 2)
(want "rollover" (zpass-drain) 1)
(present:present-close)
(format t "~D wrong~%" *bad*)
(when (> *bad* 0) (error "present_rsxzpass_sw: ~D wrong" *bad*))
