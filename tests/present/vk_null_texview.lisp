;;;; vk_null_texview.lisp - GPU-free test (present_vk_null_texview): verify that
;;;;   1. present-texpart-resolve skips fragment storage-only slots (:fs-skip-mask) and no-fs entries
;;;;      without pushing VK_NULL_HANDLE COMBINED_IMAGE_SAMPLER descriptors,
;;;;   2. present-vkcache-bind never passes a zero view/sampler to vk-texture-writes (substitutes a 1x1
;;;;      dummy view, increments *vkcache-null-bind-fallbacks*, and logs once),
;;;;   3. present-vk-compute-writes refuses zero sampled/storage views or samplers,
;;;;   4. present-replay-dummy covers every texture-kind cleanly (including cube-array fallback) and
;;;;      present-replay-prepare-gfx-unit falls back to present-replay-dummy when pair-view-of fails,
;;;;   5. vk-emit-graphics-pipeline clamps depthBiasClamp to 0.0 when depthBiasClamp is not enabled.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *vnt-pass* 0)
(defparameter *vnt-fail* 0)
(defparameter *vnt-next-view* #x3000)
(defparameter *vnt-next-smp* #x4000)
(defparameter *vnt-last-mask* 0)
(defparameter *vnt-saw-null* 0)
(defparameter *vnt-emit-calls* 0)
(defparameter *vnt-last-cb* 0)
(defparameter *vnt-fail-img* 0)
(defparameter *vnt-last-vtype* 0)
(defparameter *vnt-last-layers* 0)
(defparameter *vnt-say-hits* 0)

(defun vnt-check (label ok)
  (if ok
      (setq *vnt-pass* (+ *vnt-pass* 1))
      (progn
        (setq *vnt-fail* (+ *vnt-fail* 1))
        (format t "FAIL ~A~%" label))))

(setf (symbol-function 'present-shader-module)
      (lambda (a dev stage)
        (declare (ignore a dev stage))
        #x5001))

(setf (symbol-function 'vk-emit-image-view)
      (lambda (a dev img-h fmt vt sw asp lv lay &optional usage base)
        (declare (ignore a dev fmt sw asp lv usage base))
        (if (and (/= *vnt-fail-img* 0) (= img-h (host-vkp-image-handle *vnt-fail-img*)))
            0
            (progn
              (setq *vnt-last-vtype* vt
                    *vnt-last-layers* lay)
              (incf *vnt-next-view*)))))

(setf (symbol-function 'vk-emit-sampler)
      (lambda (a dev g u &optional force-cmp)
        (declare (ignore a dev g u force-cmp))
        (incf *vnt-next-smp*)))

(setf (symbol-function 'vk-destroy-image-view)
      (lambda (dev h) (declare (ignore dev h)) nil))

(setf (symbol-function 'vk-destroy-sampler)
      (lambda (dev h) (declare (ignore dev h)) nil))

(let ((orig-writes (symbol-function 'vk-texture-writes)))
  (setf (symbol-function 'vk-texture-writes)
        (lambda (a mask views samplers layouts color-view)
          (setq *vnt-last-mask* mask)
          (dotimes (u 32)
            (when (logbitp u mask)
              (when (or (= (aref views u) 0) (= (aref samplers u) 0))
                (setq *vnt-saw-null* (+ *vnt-saw-null* 1)))))
          (funcall orig-writes a mask views samplers layouts color-view))))

(setf (symbol-function 'vk-emit-descriptors)
      (lambda (a cb layout dev pool set-layout count writes)
        (declare (ignore a layout dev pool set-layout count writes))
        (setq *vnt-emit-calls* (+ *vnt-emit-calls* 1)
              *vnt-last-cb* cb)
        1))

(let ((orig-write-str (symbol-function 'host-write-string)))
  (setf (symbol-function 'host-write-string)
        (lambda (s)
          (when (and (stringp s) (search "null texture view/sampler" s))
            (setq *vnt-say-hits* (+ *vnt-say-hits* 1)))
          (funcall orig-write-str s))))

(defun run-vnt-tests ()
  (present-open 64 64 0)
  (present-frame *present*)
    (let ((p *present*)
          (c *present-vkcache*)
          (g (make-gfx)))
      ;; 1. present-texpart-resolve must skip fragment storage-only slots (:fs-skip-mask)
      ;;    and never include them in the bound mask or emit VK_NULL_HANDLE.
      (progs-reset)
      (present-texpart-invalidate)
      (present-vkcache-invalidate-binds)
      (let ((e0 (progs-store #x1000 0 (gfx-code shade-stage vertex) 0 1 #x1000 16 #xA001 0 4))
            (e1 (progs-store #x2000 0 (gfx-code shade-stage fragment) 0 2 #x2000 16 #xA002 0 4))
            (hits 0) (misses 0) (vkept 0) (vmiss 0)
            (why-arr (make-array 5 :element-type '(unsigned-byte 64) :initial-element 0)))
        (declare (ignorable hits misses vkept vmiss why-arr))
        ;; FS has sampled units 0 and 1, plus storage-only unit 2.
        (progs-set-unit e1 0 #x10)
        (progs-set-unit e1 1 #x11)
        (progs-set-unit e1 2 #x12)
        ;; Leave unit 2 zeroed in vkcache (as on first storage-only draw).
        (present-vkcache-set-unit 0 0 0 0)
        (present-vkcache-set-unit 1 0 0 0)
        (present-vkcache-set-unit 2 0 0 0)
        (setq *vnt-last-mask* 0 *vnt-saw-null* 0)
        (flet ((one-unit (stage entry u word)
                 (declare (ignore stage entry word))
                 (when (= u 2) (return-from one-unit 7))
                 (present-tex-set-unit u (+ #x9000 u) (+ #x9100 u) 0)
                 0))
          (let ((why (present-texpart-resolve
                       (p g e0 e1 1 2 1 hits misses why-arr vkept vmiss)
                       :unit-fn one-unit :fs-skip-mask #b100)))
            (vnt-check "texpart-fs-skip-ok" (= why 0))
            (vnt-check "texpart-fs-skip-mask" (= *vnt-last-mask* #b011))
            (vnt-check "texpart-fs-skip-no-null" (= *vnt-saw-null* 0))))
        ;; no-fs draw (e1 = +progs-entries+) must succeed without OOB or touching stale FS slots.
        (present-texpart-invalidate)
        (present-vkcache-invalidate-binds)
        (setq *vnt-last-mask* 0 *vnt-saw-null* 0)
        (flet ((no-unit (stage entry u word)
                 (declare (ignore stage entry u word))
                 0))
          (let ((why (present-texpart-resolve
                       (p g e0 (+progs-entries+) 1 1 2 hits misses why-arr vkept vmiss)
                       :unit-fn no-unit :fs-skip-mask 0)))
            (vnt-check "texpart-nofs-ok" (= why 0))
            (vnt-check "texpart-nofs-no-null" (= *vnt-saw-null* 0)))))

      ;; 2. Defensive guard in present-vkcache-bind: binding a mask whose unit has view == 0
      ;;    must substitute a non-zero dummy view, count the fallback, and log once.
      (present-vkcache-invalidate-binds)
      (present-vkcache-set-unit 0 #xA001 #xB001 (vk-value VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL))
      (present-vkcache-set-unit 2 0 0 0)
      (setq *vnt-saw-null* 0 *vnt-say-hits* 0)
      (let ((fb0 *vkcache-null-bind-fallbacks*))
        (vnt-check "bind-null-fallback-ok" (= (present-vkcache-bind p #b101) 1))
        (vnt-check "bind-null-no-null-emitted" (= *vnt-saw-null* 0))
        (vnt-check "bind-null-view-populated" (/= (aref (vkc-views c) 2) 0))
        (vnt-check "bind-null-smp-populated" (/= (aref (vkc-samplers c) 2) 0))
        (vnt-check "bind-null-counted-1" (= *vkcache-null-bind-fallbacks* (+ fb0 1)))
        (vnt-check "bind-null-logged-once-1" (= *vnt-say-hits* 1))
        ;; Trigger a second null bind: count increments to 2, log stays at 1 (once-guard).
        (present-vkcache-invalidate-binds)
        (present-vkcache-set-unit 3 0 0 0)
        (vnt-check "bind-null-fallback-ok-2" (= (present-vkcache-bind p #b1001) 1))
        (vnt-check "bind-null-counted-2" (= *vkcache-null-bind-fallbacks* (+ fb0 2)))
        (vnt-check "bind-null-logged-once-2" (= *vnt-say-hits* 1))
        ;; If present-vk-null-unit replaces (pr-cb p) (e.g. upload flush), bind must emit on the new cb.
        (let ((orig-null (symbol-function 'present-vk-null-unit))
              (saved-cb (pr-cb p)))
          (unwind-protect
              (progn
                (present-vkcache-invalidate-binds)
                (present-vkcache-set-unit 4 0 0 0)
                (setf (pr-cb p) #xAAAA)
                (setf (symbol-function 'present-vk-null-unit)
                      (lambda (pp uu dim arr sh nk)
                        (setf (pr-cb pp) #xBBBB)
                        (funcall orig-null pp uu dim arr sh nk)))
                (setq *vnt-last-cb* 0)
                (vnt-check "bind-null-fresh-cb-ok" (= (present-vkcache-bind p #b10001) 1))
                (vnt-check "bind-null-fresh-cb-used" (= *vnt-last-cb* #xBBBB))
                (present-vkcache-invalidate-binds)
                (setf (pr-cb p) 0)
                (vnt-check "bind-zero-cb-refused" (= (present-vkcache-bind p #b1) 0)))
            (setf (symbol-function 'present-vk-null-unit) orig-null
                  (pr-cb p) saved-cb))))

      ;; 3. present-vk-compute-writes must reject zero sampled view, zero sampler, or zero storage view.
      (let ((smps (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
            (vws (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
            (lays (make-array 32 :element-type '(unsigned-byte 32)
                              :initial-element (vk-value VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)))
            (stov (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)))
        (setf (aref smps 0) #xB001 (aref vws 0) 0)
        (vnt-check "comp-writes-reject-null-view" (= (present-vk-compute-writes 1 32 smps vws lays 0 stov 0) 0))
        (vka-reset *present-arena*)
        (setf (aref smps 0) 0 (aref vws 0) #xA001)
        (vnt-check "comp-writes-reject-null-smp" (= (present-vk-compute-writes 1 32 smps vws lays 0 stov 0) 0))
        (vka-reset *present-arena*)
        (setf (aref smps 0) #xB001 (aref vws 0) #xA001 (aref stov 0) 0)
        (vnt-check "comp-writes-reject-null-sto" (= (present-vk-compute-writes 1 32 smps vws lays 0 stov 1) 0))
        (vka-reset *present-arena*)
        (setf (aref stov 0) #xC001)
        (vnt-check "comp-writes-accept-valid" (/= (present-vk-compute-writes 1 32 smps vws lays 0 stov 1) 0))
        (vka-reset *present-arena*))

      ;; 4. present-replay-dummy covers every texture-kind cleanly (including cube-array fallback)
      ;;    and present-replay-prepare-gfx-unit falls back to present-replay-dummy when pair-view-of fails.
      (present-vkgfx-reset *vkgfx* 0)
      (dolist (spec (list (list "dummy-d2" (gfx-code texture-kind d2) (vk-value VK_IMAGE_VIEW_TYPE_2D) 1)
                          (list "dummy-d3" (gfx-code texture-kind d3) (vk-value VK_IMAGE_VIEW_TYPE_3D) 1)
                          (list "dummy-cube" (gfx-code texture-kind cube) (vk-value VK_IMAGE_VIEW_TYPE_CUBE) 6)
                          (list "dummy-d2-sh" (gfx-code texture-kind d2-shadow) (vk-value VK_IMAGE_VIEW_TYPE_2D) 1)
                          (list "dummy-cube-sh" (gfx-code texture-kind cube-shadow) (vk-value VK_IMAGE_VIEW_TYPE_CUBE) 6)
                          (list "dummy-d2-arr" (gfx-code texture-kind d2-array) (vk-value VK_IMAGE_VIEW_TYPE_2D_ARRAY) 1)
                          (list "dummy-cube-arr" (gfx-code texture-kind cube-array) (vk-value VK_IMAGE_VIEW_TYPE_CUBE_ARRAY) 6)
                          (list "dummy-d2-arr-sh" (gfx-code texture-kind d2-array-shadow) (vk-value VK_IMAGE_VIEW_TYPE_2D_ARRAY) 1)
                          (list "dummy-cube-arr-sh" (gfx-code texture-kind cube-array-shadow) (vk-value VK_IMAGE_VIEW_TYPE_CUBE_ARRAY) 6)))
        (let* ((name (first spec))
               (kind (second spec))
               (want-vt (third spec))
               (want-lay (fourth spec))
               (v (present-replay-dummy p kind)))
          (vnt-check name (and (/= v 0) (= *vnt-last-vtype* want-vt) (= *vnt-last-layers* want-lay)))))
      ;; Without imageCubeArray, cube-array dummy falls back to 6-layer CUBE without calling CUBE_ARRAY.
      (let ((orig-ca (symbol-function 'host-vkp-image-cube-array)))
        (unwind-protect
            (progn
              (present-vkgfx-reset *vkgfx* 0)
              (setf (symbol-function 'host-vkp-image-cube-array) (lambda () 0))
              (let ((v (present-replay-dummy p (gfx-code texture-kind cube-array))))
                (vnt-check "dummy-cube-arr-no-cap-fallback"
                           (and (/= v 0)
                                (= *vnt-last-vtype* (vk-value VK_IMAGE_VIEW_TYPE_CUBE))
                                (= *vnt-last-layers* 6)))))
          (setf (symbol-function 'host-vkp-image-cube-array) orig-ca)))
      ;; Failed pair-view-of in present-replay-prepare-gfx-unit must fall back to present-replay-dummy.
      (let* ((pc (vgx-pc *vkgfx*))
             (bad-img (host-vkp-texture 4 4 1 1 1 (vk-value VK_FORMAT_R8G8B8A8_UNORM) 0)))
        (setf (aref (pc-tex-image pc) 0) bad-img
              (aref (pc-tex-format pc) 0) (vk-value VK_FORMAT_R8G8B8A8_UNORM)
              (gfx-ref g texture 0 enable) 1
              (gfx-ref g texture 0 kind) (gfx-code texture-kind d2-array)
              (gfx-ref g texture 0 address) #x50000
              (gfx-ref g texture 0 width) 4
              (gfx-ref g texture 0 height) 4
              (gfx-ref g texture 0 depth) 1
              (gfx-ref g texture 0 levels) 1
              (gfx-ref g texture 0 layers) 1
              (gfx-ref g texture 0 format) 1)
        (setq *vnt-fail-img* bad-img)
        (present-replay-prepare-gfx-unit
          (p g 0 ch :depth-fmt-form nil :rtt-channel-form ch :ensure-tex-form 1
           :face-bytes-form 64 :level-offset-fn (lambda (&rest r) (declare (ignore r)) 0)
           :levels-upload 0))
        (setq *vnt-fail-img* 0)
        (vnt-check "replay-pair-view-fail-dummy"
                   (and (/= (aref (pc-views pc) 0) 0)
                        (= (aref (pc-layouts pc) 0) (rh-layout :sampled)))))

      ;; 5. depthBiasClamp gating in vk-emit-graphics-pipeline
      (let* ((m (isa.vk:make-vk-model))
             (ma (isa.vk:vkm-arena m))
             (pg (make-gfx))
             (orig-m isa.vk:*vk-reference-model*)
             (orig-off isa.vk:*vk-reference-off*))
        (isa.vk::vka-init ma)
        (setf (gfx-ref pg program (gfx-code shade-stage vertex) identity) #x11
              (gfx-ref pg program (gfx-code shade-stage fragment) identity) #x12
              (gfx-ref pg viewport count) 1 (gfx-ref pg scissor count) 1
              (gfx-ref pg color-target count) 1 (gfx-ref pg color-target 0 format) (vk-value VK_FORMAT_R8G8B8A8_UNORM)
              (gfx-ref pg blend count) 1
              (gfx-ref pg depth-bias enable) 1
              (gfx-ref pg depth-bias constant) 2.0
              (gfx-ref pg depth-bias clamp) 1.0
              (gfx-ref pg depth-bias slope) 0.5)
        (unwind-protect
            (progn
              (setq isa.vk:*vk-reference-model* m
                    isa.vk:*vk-reference-off* nil)
              (let ((p1 (vk-emit-graphics-pipeline ma 1 2 pg 0)))
                (isa.vk::vk-emit-bind-pipeline ma 7 p1)
                (vnt-check "depth-bias-clamp-enabled" (= (gfx-ref (isa.vk:vkm-gfx m) depth-bias clamp) 1.0)))
              (setq isa.vk:*vk-reference-off* (list (isa.vk::vk-key-hash "depthBiasClamp")))
              (let ((p2 (vk-emit-graphics-pipeline ma 1 2 pg 0)))
                (isa.vk::vk-emit-bind-pipeline ma 7 p2)
                (vnt-check "depth-bias-clamp-disabled-zero" (= (gfx-ref (isa.vk:vkm-gfx m) depth-bias clamp) 0.0))))
          (setq isa.vk:*vk-reference-model* orig-m
                isa.vk:*vk-reference-off* orig-off)))

      (present-tex-caches-close p)
      (present-close))
  (format t "vk_null_texview: ~D passed, ~D failed~%" *vnt-pass* *vnt-fail*))

(run-vnt-tests)
