;;;; swlv2_2d.lisp - verify picture-only / 2D-raster LV2 builds (:sw-raster 0) collapse unused 3D swraster pools.
;;;; With the RSX (present_swlv2_2d) the menu beside such a machine draws triangles: the vertex pools stay, and the
;;;; colours live in VRAM. Without it (present_swlv2_2dsw) nothing draws them, and every pool is a stub.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(let ((bad 0) (rsx (if (sw-lv2-rsx-p) 1 0)))
  (flet ((pool (with-rsx without) (if (= rsx 1) with-rsx without))
         (chk (name got want)
           (if (eql got want)
               (format t "OK ~A~%" name)
               (progn (incf bad) (format t "FAIL ~A: got ~S want ~S~%" name got want)))))
    (chk "color-words-const" +sw-color-words+ 4)
    (chk "color-array-len" (length *sw-color*) 4)
    (chk "depth-words-const" +sw-depth-words+ 4)
    (chk "depth-array-len" (length *sw-depth*) 4)
    (chk "stencil-array-len" (length *sw-stencil*) 4)
    (chk "max-vert-const" +sw-max-vert+ (pool 4096 4))
    (chk "vert-array-len" (length *sw-vert*) (pool 278528 272))
    (chk "max-tri-const" +sw-max-tri+ (pool 4096 4))
    (chk "tri-array-len" (length *sw-ta*) (pool 4096 4))
    (chk "vp-idx-len" (length *sw-vp-idx-buf*) (pool 16384 4))
    (chk "vp-vremap-len" (length *sw-vp-vuniq*) (pool 4096 4))
    (chk "tex-stage-len" (length *sw-tex-stage*) 1)
    ;; Any 3D surface allocation is cleanly refused (returns +sw-surfaces+)
    (chk "3d-surface-refused" (= (sw-surface #x100000 320 240 1 0) +sw-surfaces+) t))
  (format t "swlv2_2d: ~D fail~%" bad)
  (when (> bad 0) (error "present_swlv2_2d failed")))
