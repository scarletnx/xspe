;;;; plan.lisp - declarative core:passplan DAG for GBA and DS 2D engine frames (src/core/passplan.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Describes one frame of the 2D engine(s) as host-neutral abstract operations (:dispatch, :write-back, :flip)
;;;; with pixel counts, staged memory bytes, and causal resource edges (display capture readback when active).
;;;; Any registered passplan host (DEFINE-PASS-HOST) plans domain placement, cross-memory transfers, and barrier
;;;; covers from its own declarative cost model via PASSPLAN-SOLVE and PASSPLAN-VERIFY.

(in-package :isa.nds2d)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun nds2d-frame-ops (&key (engines 1) (pixels 38400) (upload-bytes 131072) (capture nil))
    "Build a host-neutral core:passplan operation stream for a GBA (ENGINES=1, PIXELS=38400) or DS
     (ENGINES=2, PIXELS=49152 per engine) 2D frame. When CAPTURE is true on engine A, appends a
     :write-back op to guest memory so passplan models the CPU/VRAM readback hazard."
    (let ((ops nil)
          (id 1))
      (flet ((add (op) (push op ops) (incf id)))
        ;; Engine A (or GBA) 2D pixel graph dispatch reading staged row/VRAM/palette/obj upload buffers
        (add (gfx->pass-op :dispatch :id id :src :nds2d-upload-a :dst :nds2d-pic-a :full-overwrite t
                           :items pixels :bytes upload-bytes :label "nds2d-engine-a"))
        (when capture
          (add (gfx->pass-op :write-back :id id :src :nds2d-pic-a :dst :nds2d-cap-vram :full-overwrite t
                             :items pixels :bytes (* pixels 2) :label "nds2d-capture")))
        ;; Engine B (DS second screen): independent of Engine A, eligible for parallel/batched execution
        (when (> engines 1)
          (add (gfx->pass-op :dispatch :id id :src :nds2d-upload-b :dst :nds2d-pic-b :full-overwrite t
                             :items pixels :bytes upload-bytes :label "nds2d-engine-b")))
        ;; Present/flip consuming the composed screen output(s)
        (add (gfx->pass-op :flip :id id
                           :src (if (> engines 1) '(:nds2d-pic-a :nds2d-pic-b) :nds2d-pic-a)
                           :items 1 :bytes (* pixels engines 4) :label "nds2d-flip")))
      (nreverse ops)))

  (defun nds2d-plan-frame (host &key (engines 1) (pixels 38400) (upload-bytes 131072) (capture nil))
    "Solve and independently verify a 2D engine frame pass plan for registered passplan HOST."
    (let* ((ops (nds2d-frame-ops :engines engines :pixels pixels :upload-bytes upload-bytes :capture capture))
           (plan (passplan-solve host ops))
           (verdict (passplan-verify ops plan)))
      (unless (and (consp verdict) (eq (car verdict) :ok))
        (error "nds2d-plan-frame ~S: passplan-verify failed: ~S" host verdict))
      plan))

  (defun nds2d-plan-prefers-gpu-p (host &key (engines 1) (pixels 38400) (upload-bytes 131072) (capture nil))
    "Return 1 if HOST's verified passplan places engine A's 2D :dispatch off :cpu, else 0."
    (let* ((plan (nds2d-plan-frame host :engines engines :pixels pixels :upload-bytes upload-bytes :capture capture))
           (entry (find 1 (getf plan :placement) :key (lambda (p) (getf p :id))))
           (eng (and entry (getf entry :engine))))
      (if (and eng (not (eq eng :cpu))) 1 0))))
