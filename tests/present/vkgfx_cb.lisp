;;;; vkgfx_cb.lisp - GPU-free test (present_vkgfx_cb): verify PRESENT-VKGFX-DRAW and
;;;; PRESENT-VKGFX-DRAW-VB read PR-CB after PRESENT-PASS (surviving a mid-draw flush
;;;; that swaps PR-CB) and skip drawing when PAIR-BIND-TEXTURES returns 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *vcb-fail* 0)
(defparameter *vcb-pipe-cb* 0)
(defparameter *vcb-dyn-cb* 0)
(defparameter *vcb-raster-cb* 0)
(defparameter *vcb-stage-cb* 0)
(defparameter *vcb-draw-cb* 0)
(defparameter *vcb-draw-inst* 0)
(defparameter *vcb-draw-calls* 0)
(defparameter *vcb-bind-ok* 1)

(defun vcb-check (label got want)
  (if (equal got want)
      (format t "ok ~A (~S)~%" label got)
      (progn
        (incf *vcb-fail*)
        (format t "FAIL ~A got=~S want=~S~%" label got want))))

(defun vcb-reset ()
  (setq *vcb-pipe-cb* 0 *vcb-dyn-cb* 0 *vcb-raster-cb* 0 *vcb-stage-cb* 0
        *vcb-draw-cb* 0 *vcb-draw-inst* 0 *vcb-draw-calls* 0 *vcb-bind-ok* 1))

(setf (symbol-function 'present-frame) (lambda (p) (declare (ignore p)) nil))
(setf (symbol-function 'present-pass) (lambda (p g) (declare (ignore p g)) 1))
(setf (symbol-function 'present-prepare-pipeline-gfx)
      (lambda (p pg g vs fs)
        (declare (ignore p vs fs))
        (setf (gfx-ref pg raster discard) (gfx-ref g raster discard))
        nil))
(setf (symbol-function 'present-use-pipeline)
      (lambda (p a cb pg) (declare (ignore p a pg)) (setq *vcb-pipe-cb* cb) 1))
(setf (symbol-function 'pair-bind-textures)
      (lambda (pc p mask &optional color-view) (declare (ignore pc p mask color-view)) *vcb-bind-ok*))
(setf (symbol-function 'present-emit-dynamic-state)
      (lambda (p a cb vx vy vw vh zn zf sx sy sw sh dt dw dc cm ff sr0 sr1 &rest rest)
        (declare (ignore p a vx vy vw vh zn zf sx sy sw sh dt dw dc cm ff sr0 sr1 rest))
        (setq *vcb-dyn-cb* cb)
        nil))
(setf (symbol-function 'vk-emit-raster)
      (lambda (a cb cull face)
        (declare (ignore a cull face))
        (setq *vcb-raster-cb* cb)
        nil))
(setf (symbol-function 'present-emit-upload-vb) (lambda (p slot off) (declare (ignore p slot off)) nil))
(setf (symbol-function 'vk-emit-draw)
      (lambda (a cb count instances first-v first-i)
        (declare (ignore a count first-v first-i))
        (incf *vcb-draw-calls*)
        (setq *vcb-draw-cb* cb *vcb-draw-inst* instances)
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

    ;; 1. present-vkgfx-draw: flush during prepare-textures swaps pr-cb from #x1001 to #x2002 before stage-data runs.
    (vcb-reset)
    (setf (pr-cb p) #x1001 (vgx-draws ctx) 0 (vgx-skips ctx) 0)
    (present-vkgfx-draw
      (ctx g 3 nil pp pg
       :walk-form 1 :compile-vs #xA1 :compile-fs #xA2
       :stage-data (progn (setq *vcb-stage-cb* (pr-cb pp)) 1)
       :prepare-textures (progn (setf (pr-cb pp) #x2002) 1)
       :instances-form 7
       :blend-r 0.0 :blend-g 0.0 :blend-b 0.0 :blend-a 0.0
       :index-var k :index-form k))
    (vcb-check "draw stage cb after tex flush" *vcb-stage-cb* #x2002)
    (vcb-check "draw pipe cb after flush" *vcb-pipe-cb* #x2002)
    (vcb-check "draw dyn cb after flush" *vcb-dyn-cb* #x2002)
    (vcb-check "draw emit cb after flush" *vcb-draw-cb* #x2002)
    (vcb-check "draw instances" *vcb-draw-inst* 7)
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

    ;; 4. present-vkgfx-draw: rasterizer discard skips depth/stencil/blend/vp/sc dynamic state (VUID-08608).
    (vcb-reset)
    (setf (pr-cb p) #x5005 (pr-dyn-valid p) 0 (gfx-ref g raster discard) 1)
    (present-vkgfx-draw
      (ctx g 3 nil pp pg
       :walk-form 1 :compile-vs #xA1 :compile-fs 0 :stage-data 1 :prepare-textures 1
       :blend-r 0.0 :blend-g 0.0 :blend-b 0.0 :blend-a 0.0
       :index-var k :index-form k))
    (setf (gfx-ref g raster discard) 0)
    (vcb-check "discard skips full dyn state" *vcb-dyn-cb* 0)
    (vcb-check "discard emits raster state" *vcb-raster-cb* #x5005)
    (vcb-check "discard draws" *vcb-draw-calls* 1)

    ;; 5. present-target-at / present-color-target-at / present-depth-target-at MRU and depth disambiguation.
    (setf (symbol-function 'present-surface-depth-p)
          (lambda (code) (if (= code 2) 1 0)))
    (present-targets-reset p)
    (setf (pr-target-stamp p) 40
          (aref (pr-target-address p) 0) #x80000000 (aref (pr-target-image p) 0) 10
          (aref (pr-target-width p) 0) 640 (aref (pr-target-height p) 0) 360
          (aref (pr-target-format p) 0) 2 (aref (pr-target-use p) 0) 10
          (aref (pr-target-address p) 1) #x80000000 (aref (pr-target-image p) 1) 11
          (aref (pr-target-width p) 1) 320 (aref (pr-target-height p) 1) 180
          (aref (pr-target-format p) 1) 1 (aref (pr-target-use p) 1) 20
          (aref (pr-target-address p) 2) #x80000000 (aref (pr-target-image p) 2) 12
          (aref (pr-target-width p) 2) 20 (aref (pr-target-height p) 2) 11
          (aref (pr-target-format p) 2) 1 (aref (pr-target-use p) 2) 30
          (pr-target-count p) 3)
    (present-target-ht-insert p 0 #x80000000)
    (present-target-ht-insert p 1 #x80000000)
    (present-target-ht-insert p 2 #x80000000)
    (vcb-check "mru target-at prefers newer color" (present-target-at p #x80000000) 3)
    (vcb-check "color-target-at picks color" (present-color-target-at p #x80000000) 3)
    (vcb-check "depth-target-at picks depth" (present-depth-target-at p #x80000000) 1)
    (vcb-check "sized target-at picks older exact 320x180" (present-target-at-sized p #x80000000 320 180 0) 2)
    (let ((p0 (pr-target-probe-steps p)))
      (vcb-check "sized target-at picks newer exact 20x11" (present-target-at-sized p #x80000000 20 11 0) 3)
      (vcb-check "sized target-at stops on first exact hit" (- (pr-target-probe-steps p) p0) 1))
    (vcb-check "sized target-at falls back to mru on unmatched size" (present-target-at-sized p #x80000000 160 90 0) 3)
    (vcb-check "sized target-at colour aspect skips depth size" (present-target-at-sized p #x80000000 640 360 1) 3)
    (vcb-check "sized target-at depth aspect picks depth" (present-target-at-sized p #x80000000 640 360 2) 1)

    ;; 6. pair-gfx-attaches-addr-p and pair-rtt-view-format.
    (setf (gfx-ref g color-target count) 1
          (gfx-ref g color-target 0 format) 1
          (gfx-ref g attachment 0 address) #x90000000
          (gfx-ref g depth-target format) 2
          (gfx-ref g depth-attachment address) #x91000000)
    (vcb-check "attaches color addr" (pair-gfx-attaches-addr-p g #x90000000) 1)
    (vcb-check "attaches depth addr" (pair-gfx-attaches-addr-p g #x91000000) 1)
    (vcb-check "unattached addr" (pair-gfx-attaches-addr-p g #x92000000) 0)
    (vcb-check "rtt view unorm->srgb"
               (pair-rtt-view-format (vk-value VK_FORMAT_R8G8B8A8_UNORM) 7)
               (vk-value VK_FORMAT_R8G8B8A8_SRGB))
    (vcb-check "rtt view srgb->unorm"
               (pair-rtt-view-format (vk-value VK_FORMAT_R8G8B8A8_SRGB) 0)
               (vk-value VK_FORMAT_R8G8B8A8_UNORM))

    ;; 7. pair-target-snapshot respects vkc-crop-used pinning and in-pass depth.write invalidates depth snapshot gen.
    (let ((vc *present-vkcache*))
      (dotimes (i (+vkcache-crops+))
        (setf (aref (vkc-crop-image vc) i) 0 (aref (vkc-crop-rt vc) i) 0
              (aref (vkc-crop-rt-gen vc) i) 0 (aref (vkc-crop-used vc) i) 1))
      (vcb-check "snapshot returns 0 when all crop slots pinned"
                 (pair-target-snapshot (vgx-pc ctx) p 77 64 64 (vk-value VK_FORMAT_D32_SFLOAT) 1) 0)
      (setf (aref (vkc-crop-image vc) 0) 99 (aref (vkc-crop-rt vc) 0) 77
            (aref (vkc-crop-w vc) 0) 64 (aref (vkc-crop-h vc) 0) 64
            (aref (vkc-crop-d vc) 0) 1 (aref (vkc-crop-layers vc) 0) 1
            (aref (vkc-crop-levels vc) 0) 1 (aref (vkc-crop-flags vc) 0) 0
            (aref (vkc-crop-vkf vc) 0) (vk-value VK_FORMAT_D32_SFLOAT)
            (aref (vkc-crop-rt-gen vc) 0) (logior 1 (ash 5 1))
            (aref (vkc-crop-used vc) 0) 0
            (pr-pass-open p) 1 (pr-pass-serial p) 5 (pr-pass-depth p) 77)
      (vcb-check "ro-depth hit reuses snapshot and pins slot"
                 (pair-target-snapshot (vgx-pc ctx) p 77 64 64 (vk-value VK_FORMAT_D32_SFLOAT) 1) 99)
      (vcb-check "ro-depth hit sets vkc-crop-used" (aref (vkc-crop-used vc) 0) 1)
      (vcb-reset)
      (setf (pr-cb p) #x6006 (gfx-ref g raster discard) 0 (gfx-ref g depth write) 1)
      (let ((old-prep (symbol-function 'present-prepare-pipeline-gfx)))
        (setf (symbol-function 'present-prepare-pipeline-gfx)
              (lambda (pp pg gg vs fs)
                (funcall old-prep pp pg gg vs fs)
                (setf (gfx-ref pg depth write) (gfx-ref gg depth write))
                nil))
        (present-vkgfx-draw
          (ctx g 3 nil pp pg
           :walk-form 1 :compile-vs #xA1 :compile-fs #xA2 :stage-data 1 :prepare-textures 1
           :blend-r 0.0 :blend-g 0.0 :blend-b 0.0 :blend-a 0.0
           :index-var k :index-form k))
        (setf (symbol-function 'present-prepare-pipeline-gfx) old-prep))
      (vcb-check "in-pass depth write invalidates depth snapshot gen" (aref (vkc-crop-rt-gen vc) 0) 0)
      (setf (aref (vkc-crop-image vc) 0) 0 (aref (vkc-crop-rt vc) 0) 0 (pr-pass-depth p) 0))

    (format t "vkgfx_cb: ~D failures~%" *vcb-fail*)
    (unless (= *vcb-fail* 0) (error "vkgfx_cb failed"))))

(vcb-main)
