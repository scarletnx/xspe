;;;; vkgfx_cb.lisp - GPU-free test (present_vkgfx_cb): verify PRESENT-VKGFX-DRAW and
;;;; PRESENT-VKGFX-DRAW-VB read PR-CB after PRESENT-PASS (surviving a mid-draw flush
;;;; that swaps PR-CB) and skip drawing when PAIR-BIND-TEXTURES returns 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *vcb-fail* 0)
(defparameter *vcb-pipe-cb* 0)
(defparameter *vcb-dyn-cb* 0)
(defparameter *vcb-draw-cb* 0)
(defparameter *vcb-draw-calls* 0)
(defparameter *vcb-bind-ok* 1)

(defun vcb-check (label got want)
  (if (equal got want)
      (format t "ok ~A (~S)~%" label got)
      (progn
        (incf *vcb-fail*)
        (format t "FAIL ~A got=~S want=~S~%" label got want))))

(defun vcb-reset ()
  (setq *vcb-pipe-cb* 0 *vcb-dyn-cb* 0 *vcb-draw-cb* 0 *vcb-draw-calls* 0 *vcb-bind-ok* 1))

(setf (symbol-function 'present-frame) (lambda (p) (declare (ignore p)) nil))
(setf (symbol-function 'present-pass) (lambda (p g) (declare (ignore p g)) 1))
(setf (symbol-function 'present-prepare-pipeline-gfx)
      (lambda (p pg g vs fs) (declare (ignore p pg g vs fs)) nil))
(setf (symbol-function 'present-use-pipeline)
      (lambda (p a cb pg) (declare (ignore p a pg)) (setq *vcb-pipe-cb* cb) 1))
(setf (symbol-function 'pair-bind-textures)
      (lambda (pc p mask &optional color-view) (declare (ignore pc p mask color-view)) *vcb-bind-ok*))
(setf (symbol-function 'present-emit-dynamic-state)
      (lambda (p a cb vx vy vw vh zn zf sx sy sw sh dt dw dc cm ff sr0 sr1 &rest rest)
        (declare (ignore p a vx vy vw vh zn zf sx sy sw sh dt dw dc cm ff sr0 sr1 rest))
        (setq *vcb-dyn-cb* cb)
        nil))
(setf (symbol-function 'present-emit-upload-vb) (lambda (p slot off) (declare (ignore p slot off)) nil))
(setf (symbol-function 'vk-emit-draw)
      (lambda (a cb count instances first-v first-i)
        (declare (ignore a count instances first-v first-i))
        (incf *vcb-draw-calls*)
        (setq *vcb-draw-cb* cb)
        nil))
(setf (symbol-function 'vka-reset) (lambda (a) (declare (ignore a)) nil))

(defun vcb-main ()
  (let ((p *present*)
        (ctx *vkgfx*)
        (g (make-gfx)))
    (setf (pr-open p) 1
          (pr-pass-width p) 64
          (pr-pass-height p) 64
          (gfx-ref g primitive topology) (gfx-code topology triangle-list)
          (gfx-ref g viewport count) 1
          (gfx-ref g viewport 0 x) 0.0 (gfx-ref g viewport 0 y) 0.0
          (gfx-ref g viewport 0 width) 64.0 (gfx-ref g viewport 0 height) 64.0
          (gfx-ref g viewport 0 min-depth) 0.0 (gfx-ref g viewport 0 max-depth) 1.0
          (gfx-ref g scissor count) 1
          (gfx-ref g scissor 0 x) 0 (gfx-ref g scissor 0 y) 0
          (gfx-ref g scissor 0 width) 64 (gfx-ref g scissor 0 height) 64)

    ;; 1. present-vkgfx-draw: flush during prepare-textures swaps pr-cb from #x1001 to #x2002.
    (vcb-reset)
    (setf (pr-cb p) #x1001 (vgx-draws ctx) 0 (vgx-skips ctx) 0)
    (present-vkgfx-draw
      (ctx g 3 nil pp pg
       :walk-form 1 :compile-vs #xA1 :compile-fs #xA2 :stage-data 1
       :prepare-textures (progn (setf (pr-cb pp) #x2002) 1)
       :blend-r 0.0 :blend-g 0.0 :blend-b 0.0 :blend-a 0.0
       :index-var k :index-form k))
    (vcb-check "draw pipe cb after flush" *vcb-pipe-cb* #x2002)
    (vcb-check "draw dyn cb after flush" *vcb-dyn-cb* #x2002)
    (vcb-check "draw emit cb after flush" *vcb-draw-cb* #x2002)
    (vcb-check "draw count" *vcb-draw-calls* 1)

    ;; 2. present-vkgfx-draw: pair-bind-textures returning 0 skips the draw.
    (vcb-reset)
    (setq *vcb-bind-ok* 0)
    (setf (pr-cb p) #x2002 (vgx-draws ctx) 0 (vgx-skips ctx) 0 (vgx-why ctx) 0)
    (present-vkgfx-draw
      (ctx g 3 nil pp pg
       :walk-form 1 :compile-vs #xA1 :compile-fs #xA2 :stage-data 1 :prepare-textures 1
       :blend-r 0.0 :blend-g 0.0 :blend-b 0.0 :blend-a 0.0
       :index-var k :index-form k))
    (vcb-check "draw desc-fail skips emit" *vcb-draw-calls* 0)
    (vcb-check "draw desc-fail skip count" (vgx-skips ctx) 1)
    (vcb-check "draw desc-fail skip why" (vgx-why ctx) 5)

    ;; 3. present-vkgfx-draw-vb: flush during stage-data swaps pr-cb from #x3003 to #x4004.
    (vcb-reset)
    (setf (pr-cb p) #x3003 (vgx-draws ctx) 0 (vgx-skips ctx) 0)
    (present-vkgfx-draw-vb
      (ctx g pp pg
       :vp-limit 32768.0 :vs-handle #xB1 :fs-handle #xB2
       :stage-data (progn (setf (pr-cb pp) #x4004) 1)
       :prepare-textures 1 :vertex-offset-form 0
       :vp-x 0.0 :vp-y 0.0 :vp-w 64.0 :vp-h 64.0 :vp-min-d 0.0 :vp-max-d 1.0
       :sc-x 0 :sc-y 0 :sc-w 64 :sc-h 64
       :blend-r 0.0 :blend-g 0.0 :blend-b 0.0 :blend-a 0.0
       :count-form 3))
    (vcb-check "draw-vb pipe cb after flush" *vcb-pipe-cb* #x4004)
    (vcb-check "draw-vb dyn cb after flush" *vcb-dyn-cb* #x4004)
    (vcb-check "draw-vb emit cb after flush" *vcb-draw-cb* #x4004)
    (vcb-check "draw-vb count" *vcb-draw-calls* 1)

    (format t "vkgfx_cb: ~D failures~%" *vcb-fail*)
    (unless (= *vcb-fail* 0) (error "vkgfx_cb failed"))))

(vcb-main)
