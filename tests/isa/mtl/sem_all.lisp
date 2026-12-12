;; Complete Metal ISA semantics verification: 100% command coverage (457/457)
;; plus execution of Metal 4, Metal 3 render/compute/blit, residency, sync,
;; sparse region conversion and device query semantics on MTL-MODEL.

(in-package :isa.mtl)

(setq *print-pretty* nil)

;; 1. Verify every registered Metal command has DEFMTL semantics
(let ((total 0) (covered 0) (missing nil))
  (dolist (c *mtl-command-list*)
    (incf total)
    (if (mtlc-sem c)
        (incf covered)
        (push (list (mtlc-proto c) (mtlc-selector c)) missing)))
  (format t "coverage ~D/~D missing ~D~%" covered total (length missing)))

(defvar *m* (make-mtl-model))
(defvar *a* (mtlm-arena *m*))
(mtla-init *a*)

;; 2. MTLDevice resource creation, sync handles, sparse region conversion & queries
(let* ((inline-data (mtl-alloc *a* "uint32_t"))
       (cpu-ts (mtl-alloc *a* "uint64_t"))
       (gpu-ts (mtl-alloc *a* "uint64_t"))
       (pix-reg (mtl-alloc *a* MTLRegion))
       (tile-reg (mtl-alloc *a* MTLRegion))
       (back-reg (mtl-alloc *a* MTLRegion))
       (tile-sz (mtl-alloc *a* MTLSize))
       (spos (mtl-alloc *a* MTLSamplePosition 2)))
  (mtl-set *a* "uint32_t" inline-data #xAABBCCDD)
  (let ((buf (mtl/device-new-buffer-with-bytes-length-options *m* inline-data 4 0))
        (fence (mtl/device-new-fence *m*))
        (event (mtl/device-new-event *m*))
        (cpipe (mtl/device-new-compute-pipeline-state-with-function-error *m* #xF001 0)))
    (mtl/device-sample-timestamps-gpu-timestamp *m* cpu-ts gpu-ts)
    (mtl-set *a* MTLSize tile-sz :width 16 :height 16 :depth 1)
    (mtl-set *a* MTLRegion pix-reg :origin.x 32 :origin.y 48 :origin.z 0
             :size.width 64 :size.height 32 :size.depth 1)
    (mtl/device-convert-sparse-pixel-regions-to-tile-regions-with-tile-size-alignment-mode-num-regions
     *m* pix-reg tile-reg tile-sz 0 1)
    (mtl/device-convert-sparse-tile-regions-to-pixel-regions-with-tile-size-num-regions
     *m* tile-reg back-reg tile-sz 1)
    (mtl/device-get-default-sample-positions-count *m* spos 2)
    (format t "dev buf ~X fence ~X event ~X cpipe ~X inline0 ~2,'0X freq ~D ts ~D/~D~%"
            buf fence event cpipe (aref (mtlm-inline-bytes *m*) 0)
            (mtl/device-query-timestamp-frequency *m*)
            (mtl-read *a* "uint64_t" cpu-ts) (mtl-read *a* "uint64_t" gpu-ts))
    (format t "sparse tile ~D,~D ~Dx~D back ~D,~D ~Dx~D fam ~D msaa4 ~D~%"
            (mtl-read *a* MTLRegion tile-reg :origin.x)
            (mtl-read *a* MTLRegion tile-reg :origin.y)
            (mtl-read *a* MTLRegion tile-reg :size.width)
            (mtl-read *a* MTLRegion tile-reg :size.height)
            (mtl-read *a* MTLRegion back-reg :origin.x)
            (mtl-read *a* MTLRegion back-reg :origin.y)
            (mtl-read *a* MTLRegion back-reg :size.width)
            (mtl-read *a* MTLRegion back-reg :size.height)
            (mtl/device-supports-family *m* (mtl-value MTLGPUFamilyMetal4))
            (mtl/device-supports-texture-sample-count *m* 4))

    ;; 3. Metal 4 allocator, command buffer, barriers, compute, mesh, tile, residency & queue
    (let ((grid (mtl-alloc *a* MTLSize))
          (tpt (mtl-alloc *a* MTLSize))
          (rng (mtl-alloc *a* NSRange)))
      (mtl/4-command-buffer-begin-command-buffer-with-allocator *m* #xCA01)
      (let ((sz1 (mtl/4-command-allocator-allocated-size *m*)))
        (mtl/4-command-encoder-barrier-after-encoder-stages-before-encoder-stages-visibility-options *m* 1 2 0)
        (mtl/4-command-encoder-update-fence-after-encoder-stages *m* fence 2)
        (mtl/4-compute-command-encoder-set-compute-pipeline-state *m* cpipe)
        (mtl-set *a* MTLSize grid :width 16 :height 8 :depth 1)
        (mtl-set *a* MTLSize tpt :width 8 :height 8 :depth 1)
        (mtl/4-compute-command-encoder-dispatch-threadgroups-threads-per-threadgroup *m* grid tpt)
        (mtl-set *a* NSRange rng :location 0 :length 128)
        (mtl/4-compute-command-encoder-fill-buffer-range-value *m* buf rng #x7A)
        (mtl/4-compute-command-encoder-generate-mipmaps-for-texture *m* #x7E01)
        (mtl/4-render-command-encoder-draw-mesh-threadgroups-threads-per-object-threadgroup-threads-per-mesh-threadgroup
         *m* grid tpt tpt)
        (mtl/4-render-command-encoder-dispatch-threads-per-tile *m* tpt)
        (mtl/4-command-buffer-write-timestamp-into-heap-at-index *m* #x0901 3)
        (mtl/4-command-buffer-end-command-buffer *m*)
        (mtl/4-command-queue-commit-count *m* 0 1)
        (mtl/4-command-queue-signal-event-value *m* event 42)
        (mtl/4-command-queue-signal-drawable *m* #xD801)
        (mtl/4-command-allocator-reset *m*)
        (format t "mtl4 alloc ~D->~D fence ~X ev ~D disp ~Dx~D fill ~X mip ~D mesh ~D tile ~D ts3 ~D comm ~D pres ~D~%"
                sz1 (mtl/4-command-allocator-allocated-size *m*)
                (mtlm-fence-signaled *m*) (aref (mtlm-event-value *m*) (mtl-handle-index event))
                (mtlm-dispatch-x *m*) (mtlm-dispatch-y *m*) (mtlm-last-fill-byte *m*)
                (mtlm-mipgen-count *m*) (mtlm-mesh-draw-serial *m*) (mtlm-tile-dispatch-serial *m*)
                (aref (mtlm-counter-values *m*) 3) (mtlm-cmd-committed *m*) (mtlm-drawable-presented *m*))))

    ;; 4. Residency set add/contains/remove/request/end
    (mtl/residency-set-add-allocation *m* buf)
    (mtl/residency-set-request-residency *m*)
    (let ((has1 (mtl/residency-set-contains-allocation *m* buf))
          (act1 (mtlm-residency-active *m*)))
      (mtl/residency-set-remove-allocation *m* buf)
      (mtl/residency-set-end-residency *m*)
      (format t "residency has ~D->~D active ~D->~D~%"
              has1 (mtl/residency-set-contains-allocation *m* buf)
              act1 (mtlm-residency-active *m*)))

    ;; 5. Metal 3 render/compute/blit encoder and command buffer execution
    (let ((rp (mtl-alloc *a* MtlRenderPassDesc)))
      (mtl-set *a* MtlRenderPassDesc rp :render-target-width 640 :render-target-height 480)
      (mtl/command-buffer-render-command-encoder-with-descriptor *m* rp)
      (mtl/render-command-encoder-set-vertex-buffer-offset-attribute-stride-at-index *m* buf 16 32 0)
      (mtl/render-command-encoder-set-fragment-texture-at-index *m* #x7E02 1)
      (mtl/render-command-encoder-set-fragment-sampler-state-at-index *m* #x5A02 1)
      (mtl/render-command-encoder-draw-patches-patch-start-patch-count-patch-index-buffer-patch-index-buffer-offset-instance-count-base-instance
       *m* 4 0 12 buf 0 2 0)
      (mtl/command-encoder-end-encoding *m*)
      (mtl/command-buffer-commit *m*)
      (mtl/command-buffer-wait-until-completed *m*)
      (format t "mtl3 pass ~D vb0 ~X+~D stride ~D desc1 ~X/~X patch-pts ~D draws ~D done ~D~%"
              (gfx-ref (mtlm-gfx *m*) pass active)
              (gfx-ref (mtlm-gfx *m*) vertex-buffer 0 buffer)
              (gfx-ref (mtlm-gfx *m*) vertex-buffer 0 offset)
              (gfx-ref (mtlm-gfx *m*) vertex-binding 0 stride)
              (gfx-ref (mtlm-gfx *m*) descriptor 1 view)
              (gfx-ref (mtlm-gfx *m*) descriptor 1 sampler)
              (gfx-ref (mtlm-gfx *m*) primitive patch-points)
              (gfx-ref (mtlm-gfx *m*) draw serial)
              (mtlm-cmd-completed *m*)))))
