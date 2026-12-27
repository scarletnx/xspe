;;;; presentgen.lisp - backend-neutral NVGPU events to the presenter (D3DKMT, SW, i915, amdgpu, adreno, nvrm, Metal).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

;; an event not drawn, counted: by the presenter, or as a named gap of the software rasterizer where it takes the
;; draws
(defmacro nx-present-skip (p reason)
  (let ((sym (find-symbol "PRESENT-SKIP" :present))
        (sw (find-symbol "SW-REFUSE" :present))
        (gap (find-symbol "+SW-R-TEXTURE-RECT+" :present)))
    (cond (sym `(,sym ,p ,reason))
          ((and sw gap) `(,sw ,gap))
          (t (error "presentgen: the presenter counts no event it does not draw (PRESENT-SKIP or SW-REFUSE)")))))

(defmacro nx-present-clear (p gfx)
  (let ((sym (find-symbol "PRESENT-CLEAR" :present))
        (sw (find-symbol "PRESENT-SW-CLEAR" :present)))
    (cond (sym `(,sym ,p ,gfx))
          (sw `(,sw ,gfx))
          (t 'nil))))

;; Only the software rasterizer can take a draw from the graphics state alone.
;; The host draw commands need translated programs or vertex and index ranges.
(defmacro nx-present-draw (p gfx)
  (let ((draw (find-symbol "PRESENT-SW-DRAW" :present)))
    (if (and draw (fboundp draw))
        `(,draw ,gfx)
        `(nx-present-skip ,p 0))))

;; Keep the device's default MX-SHOW on presenters without a target cache.
(defmacro define-mx-target-show ()
  (let ((show (find-symbol "PRESENT-SHOW-TARGET" :present)))
    (when (and show (fboundp show))
      `(defun mx-show (gva width height &optional (flip-v 0))
         (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) width height flip-v))
         (,show present:*present* gva width height flip-v)))))

(define-mx-target-show)

(defun mx-event (ch kind)
  "Forward 3D and compute engine events over the backend-neutral presenter interface."
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 8) kind))
  (let ((p present:*present*))
    (cond ((= kind +mx-event-launch+) (mx-comp-on-cpu p ch))
          ((= (present:pr-open p) 1)
           (cond ((= kind +mx-event-clear+) (nx-present-clear p *mx-gfx*))
                 ((= kind +mx-event-draw+) (nx-present-draw p *mx-gfx*))
                 ((= kind +mx-event-draw-texture+) (nx-present-skip p 0))))))
  nil)
