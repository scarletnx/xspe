;;;; gxcardstub.lisp - non-rasterizer stub for src/sys/nds/gxcard.lisp (XSPE_GPU_HAS_RASTER=OFF).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ndsgx)

(export '(gx-card-open gx-card-invalidate *gx-card* *gx-card-check*))

(declaim (type u8 *gx-card*) (type u64 *gx-card-check*))
(defparameter *gx-card* 0)
(defparameter *gx-card-check* 0)

(defun gx-card-open () -2)
(defun gx-card-invalidate () nil)
