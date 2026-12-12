;;;; sem-mtl4.lisp - Remaining Metal 4 and residency-set command semantics:
;;;;   MTL4ArgumentTable, MTL4CommandAllocator, MTL4CommandBuffer, MTL4CommandEncoder,
;;;;   MTL4CommandQueue, MTL4ComputeCommandEncoder, MTL4RenderCommandEncoder, MTLResidencySet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mtl)

;;; ---- shared helpers for Metal 4 & legacy encoders -------------------------------------------------

(defun mtl-record-blit (mtl src dst size)
  (declare (type mtl-model mtl) (type (unsigned-byte 64) src dst size))
  (setf (mtlm-blit-serial mtl) (+ (mtlm-blit-serial mtl) 1)
        (mtlm-last-src-obj mtl) src
        (mtlm-last-dst-obj mtl) dst
        (mtlm-last-blit-size mtl) size)
  nil)

(defun mtl-record-barrier (mtl after before)
  (declare (type mtl-model mtl) (type (unsigned-byte 64) after before))
  (setf (mtlm-barrier-count mtl) (+ (mtlm-barrier-count mtl) 1)
        (mtlm-last-after-stages mtl) after
        (mtlm-last-before-stages mtl) before)
  nil)

(defun mtl-signal-fence (mtl fence)
  (declare (type mtl-model mtl) (type (unsigned-byte 64) fence))
  (when (= (ash fence -32) #xFE)
    (let ((idx (mtl-handle-index fence)))
      (when (< idx 32)
        (setf (mtlm-fence-signaled mtl) (logior (mtlm-fence-signaled mtl) (ash 1 idx))))))
  nil)

(defun mtl-signal-event (mtl event value)
  (declare (type mtl-model mtl) (type (unsigned-byte 64) event value))
  (when (= (ash event -32) #xE7)
    (let ((idx (mtl-handle-index event)))
      (when (and (< idx 32) (> value (aref (mtlm-event-value mtl) idx)))
        (setf (aref (mtlm-event-value mtl) idx) value))))
  nil)

(defun mtl-add-residency (mtl rset)
  (declare (type mtl-model mtl) (type (unsigned-byte 64) rset))
  (let ((n (mtlm-residency-count mtl)))
    (when (< n (mtl-residency-capacity))
      (setf (aref (mtlm-residency-sets mtl) n) rset
            (mtlm-residency-count mtl) (+ n 1))))
  nil)

(defun mtl-remove-residency (mtl rset)
  (declare (type mtl-model mtl) (type (unsigned-byte 64) rset))
  (let ((n (mtlm-residency-count mtl))
        (out 0))
    (dotimes (i n)
      (let ((cur (aref (mtlm-residency-sets mtl) i)))
        (unless (= cur rset)
          (setf (aref (mtlm-residency-sets mtl) out) cur
                out (+ out 1)))))
    (setf (mtlm-residency-count mtl) out))
  nil)

(defun mtl-write-timestamp (mtl index)
  (declare (type mtl-model mtl) (type (unsigned-byte 64) index))
  (let ((ts (+ (mtlm-timestamp-counter mtl) 1)))
    (setf (mtlm-timestamp-counter mtl) ts)
    (when (< index 64)
      (setf (aref (mtlm-counter-values mtl) index) ts)))
  nil)

(defun mtl-size-volume (m sz)
  (declare (type mtl-arena m) (type (unsigned-byte 64) sz))
  (if (= sz 0) 0
      (* (mtl-read m MTLSize sz :width)
         (max 1 (mtl-read m MTLSize sz :height))
         (max 1 (mtl-read m MTLSize sz :depth)))))

(defun mtl-range-loc (m r)
  (declare (type mtl-arena m) (type (unsigned-byte 64) r))
  (if (= r 0) 0 (mtl-read m NSRange r :location)))

(defun mtl-range-len (m r)
  (declare (type mtl-arena m) (type (unsigned-byte 64) r))
  (if (= r 0) 0 (mtl-read m NSRange r :length)))

(defun mtl-copy-inline-bytes (mtl bytes len)
  (declare (type mtl-model mtl) (type (unsigned-byte 64) bytes len))
  (when (/= bytes 0)
    (let ((m (mtlm-arena mtl))
          (n (min len 256))
          (base (ldb (byte 32 0) (mtla-off (mtlm-arena mtl) bytes))))
      (dotimes (i n)
        (setf (aref (mtlm-inline-bytes mtl) i) (mtla-get8 m (+ base i))))))
  nil)

(defun mtl-begin-render-pass-common (mtl desc)
  "apply MtlRenderPassDesc at DESC to GFX and TBDR attachment tracking"
  (declare (type mtl-model mtl) (type (unsigned-byte 64) desc))
  (when (/= desc 0)
    (let* ((mtl-mem (mtlm-arena mtl))
           (gfx (mtlm-gfx mtl))
           (w (mtl-read mtl-mem MtlRenderPassDesc desc :render-target-width))
           (h (mtl-read mtl-mem MtlRenderPassDesc desc :render-target-height))
           (n (mtl-read mtl-mem MtlRenderPassDesc desc :color-attachment-count))
           (colors (mtl-read mtl-mem MtlRenderPassDesc desc :color-attachments))
           (depth (mtl-read mtl-mem MtlRenderPassDesc desc :depth-attachment))
           (stencil (mtl-read mtl-mem MtlRenderPassDesc desc :stencil-attachment)))
      (setf (gs pass active) 1
            (gs pass x) 0
            (gs pass y) 0
            (gs pass width) (ldb (byte 32 0) w)
            (gs pass height) (ldb (byte 32 0) h)
            (gs pass layers) (ldb (byte 32 0) (max 1 (mtl-read mtl-mem MtlRenderPassDesc desc :render-target-array-length))))
      (dotimes (i 8)
        (setf (gs attachment i view) 0 (gs attachment i read) 0))
      (when (/= colors 0)
        (dotimes (i n)
          (let ((c (mtl-elt MtlRenderPassColorDesc colors i)))
            (setf (gs attachment i view) (mtl-read mtl-mem MtlRenderPassColorDesc c :texture)
                  (gs attachment i read) (mtl-read mtl-mem MtlRenderPassColorDesc c :read-in-place)
                  (aref (mtlm-color-store-actions mtl) i)
                  (ldb (byte 8 0) (mtl-read mtl-mem MtlRenderPassColorDesc c :store-action))
                  (aref (mtlm-color-storage-modes mtl) i)
                  (ldb (byte 8 0) (mtl-read mtl-mem MtlRenderPassColorDesc c :storage-mode)))
            (when (= (mtl-read mtl-mem MtlRenderPassColorDesc c :load-action) (mtl-value MTLLoadActionClear))
              (gfx-clear gfx 1 i
                         (float (mtl-read mtl-mem MtlRenderPassColorDesc c :clear-color.red) 1.0)
                         (float (mtl-read mtl-mem MtlRenderPassColorDesc c :clear-color.green) 1.0)
                         (float (mtl-read mtl-mem MtlRenderPassColorDesc c :clear-color.blue) 1.0)
                         (float (mtl-read mtl-mem MtlRenderPassColorDesc c :clear-color.alpha) 1.0)
                         0.0 0 0 0 (ldb (byte 32 0) w) (ldb (byte 32 0) h))))))
      (setf (gs depth-attachment view)
            (if (= depth 0) 0 (mtl-read mtl-mem MtlRenderPassDepthDesc depth :texture)))
      (setf (gs depth-attachment stencil-view)
            (if (= stencil 0) 0 (mtl-read mtl-mem MtlRenderPassStencilDesc stencil :texture)))
      (unless (= depth 0)
        (setf (mtlm-depth-store-action mtl)
              (ldb (byte 8 0) (mtl-read mtl-mem MtlRenderPassDepthDesc depth :store-action))
              (mtlm-depth-storage-mode mtl)
              (ldb (byte 8 0) (mtl-read mtl-mem MtlRenderPassDepthDesc depth :storage-mode))))
      (unless (= stencil 0)
        (setf (mtlm-stencil-store-action mtl)
              (ldb (byte 8 0) (mtl-read mtl-mem MtlRenderPassStencilDesc stencil :store-action))))
      (let ((aspects (logior (if (and (/= depth 0)
                                      (= (mtl-read mtl-mem MtlRenderPassDepthDesc depth :load-action)
                                         (mtl-value MTLLoadActionClear)))
                                 2 0)
                             (if (and (/= stencil 0)
                                      (= (mtl-read mtl-mem MtlRenderPassStencilDesc stencil :load-action)
                                         (mtl-value MTLLoadActionClear)))
                                 4 0))))
        (unless (= aspects 0)
          (gfx-clear gfx aspects 0 0.0 0.0 0.0 0.0
                     (if (= depth 0) 0.0
                         (float (mtl-read mtl-mem MtlRenderPassDepthDesc depth :clear-depth) 1.0))
                     (if (= stencil 0) 0
                         (mtl-read mtl-mem MtlRenderPassStencilDesc stencil :clear-stencil))
                     0 0 (ldb (byte 32 0) w) (ldb (byte 32 0) h))))))
  nil)

;;; ---- MTL4ArgumentTable (1 remaining) --------------------------------------------------------------

(defmtl ("MTL4ArgumentTable" "setResource:atBufferIndex:") (resource-id index)
  "bind a resource ID (acceleration structure, visible/intersection table) at buffer slot INDEX"
  (:cost :bind)
  (let ((s (mtlm-active-arg-table mtl)))
    (when (< index 21)
      (let ((e (+ (* s 21) index)))
        (setf (aref (mtlm-arg-type mtl) e) 3
              (aref (mtlm-arg-buffer mtl) e) resource-id))))
  nil)

;;; ---- MTL4CommandAllocator (2) ---------------------------------------------------------------------

(defmtl ("MTL4CommandAllocator" "allocatedSize") ()
  "return the bytes currently allocated by this command allocator"
  (:cost :other)
  (mtlm-alloc-size mtl))

(defmtl ("MTL4CommandAllocator" "reset") ()
  "reclaim all command memory owned by this command allocator"
  (:cost :other)
  (setf (mtlm-alloc-size mtl) 0)
  nil)

;;; ---- MTL4CommandBuffer (11 remaining) -------------------------------------------------------------

(defmtl ("MTL4CommandBuffer" "beginCommandBufferWithAllocator:") (allocator)
  "open this Metal 4 command buffer for encoding using ALLOCATOR"
  (:cost :other)
  (setf (mtlm-cmd-recording mtl) 1
        (mtlm-alloc-size mtl) (+ (mtlm-alloc-size mtl) 4096))
  nil)

(defmtl ("MTL4CommandBuffer" "beginCommandBufferWithAllocator:options:") (allocator options)
  "open this Metal 4 command buffer for encoding using ALLOCATOR and OPTIONS"
  (:cost :other)
  (setf (mtlm-cmd-recording mtl) 1
        (mtlm-alloc-size mtl) (+ (mtlm-alloc-size mtl) 4096))
  nil)

(defmtl ("MTL4CommandBuffer" "endCommandBuffer") ()
  "close this Metal 4 command buffer, making it ready for queue commit"
  (:cost :other)
  (setf (mtlm-cmd-recording mtl) 2)
  nil)

(defmtl ("MTL4CommandBuffer" "computeCommandEncoder") ()
  "begin a unified Metal 4 compute/blit/AS command encoder"
  (:cost :other)
  (mtl-alloc-handle mtl #xE4C1))

(defmtl ("MTL4CommandBuffer" "machineLearningCommandEncoder") ()
  "begin a Metal 4 machine-learning command encoder"
  (:cost :other)
  (mtl-alloc-handle mtl #xE4C2))

(defmtl ("MTL4CommandBuffer" "renderCommandEncoderWithDescriptor:options:") (desc options)
  "begin a Metal 4 TBDR render pass with explicit encoder OPTIONS"
  (:cost :pass)
  (mtl-begin-render-pass-common mtl desc)
  (mtl-alloc-handle mtl #xE4C0))

(defmtl ("MTL4CommandBuffer" "useResidencySets:count:") (rsets count)
  "attach COUNT residency sets to this Metal 4 command buffer"
  (:cost :bind)
  (when (/= rsets 0)
    (dotimes (i count)
      (mtl-add-residency mtl (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" rsets i)))))
  nil)

(defmtl ("MTL4CommandBuffer" "writeTimestampIntoHeap:atIndex:") (heap index)
  "write a command-buffer timestamp into counter HEAP at INDEX"
  (:cost :other)
  (mtl-write-timestamp mtl index))

(defmtl ("MTL4CommandBuffer" "resolveCounterHeap:withRange:intoBuffer:waitFence:updateFence:")
    (heap range buf-range wait-fence update-fence)
  "resolve counter HEAP entries in RANGE into BUF-RANGE, updating UPDATE-FENCE"
  (:cost :other)
  (let ((dst (if (= buf-range 0) 0 (mtl-in buf-range :buffer-address)))
        (len (if (= buf-range 0) 0 (mtl-in buf-range :length))))
    (mtl-record-blit mtl heap dst len))
  (when (/= update-fence 0) (mtl-signal-fence mtl update-fence))
  nil)

(defmtl ("MTL4CommandBuffer" "pushDebugGroup:") (label)
  "push a nested debug group on this Metal 4 command buffer"
  (:cost :other)
  (setf (mtlm-cmd-debug-depth mtl) (+ (mtlm-cmd-debug-depth mtl) 1))
  nil)

(defmtl ("MTL4CommandBuffer" "popDebugGroup") ()
  "pop the innermost debug group on this Metal 4 command buffer"
  (:cost :other)
  (when (> (mtlm-cmd-debug-depth mtl) 0)
    (setf (mtlm-cmd-debug-depth mtl) (- (mtlm-cmd-debug-depth mtl) 1)))
  nil)

;;; ---- MTL4CommandEncoder (8 remaining) -------------------------------------------------------------

(defmtl ("MTL4CommandEncoder" "barrierAfterEncoderStages:beforeEncoderStages:visibilityOptions:")
    (after before vis)
  "insert an intra-encoder stage barrier between AFTER and BEFORE stages"
  (:cost :other)
  (mtl-record-barrier mtl after before))

(defmtl ("MTL4CommandEncoder" "barrierAfterQueueStages:beforeStages:visibilityOptions:")
    (after before vis)
  "insert a queue-to-encoder stage barrier between AFTER and BEFORE stages"
  (:cost :other)
  (mtl-record-barrier mtl after before))

(defmtl ("MTL4CommandEncoder" "barrierAfterStages:beforeQueueStages:visibilityOptions:")
    (after before vis)
  "insert an encoder-to-queue stage barrier between AFTER and BEFORE stages"
  (:cost :other)
  (mtl-record-barrier mtl after before))

(defmtl ("MTL4CommandEncoder" "updateFence:afterEncoderStages:") (fence stages)
  "signal FENCE after AFTER-ENCODER-STAGES complete"
  (:cost :other)
  (mtl-signal-fence mtl fence)
  (setf (mtlm-last-after-stages mtl) stages)
  nil)

(defmtl ("MTL4CommandEncoder" "waitForFence:beforeEncoderStages:") (fence stages)
  "wait for FENCE before BEFORE-ENCODER-STAGES begin"
  (:cost :other)
  (setf (mtlm-last-before-stages mtl) stages)
  nil)

(defmtl ("MTL4CommandEncoder" "pushDebugGroup:") (label)
  "push a nested debug group on this Metal 4 encoder"
  (:cost :other)
  (setf (mtlm-enc-debug-depth mtl) (+ (mtlm-enc-debug-depth mtl) 1))
  nil)

(defmtl ("MTL4CommandEncoder" "popDebugGroup") ()
  "pop the innermost debug group on this Metal 4 encoder"
  (:cost :other)
  (when (> (mtlm-enc-debug-depth mtl) 0)
    (setf (mtlm-enc-debug-depth mtl) (- (mtlm-enc-debug-depth mtl) 1)))
  nil)

(defmtl ("MTL4CommandEncoder" "insertDebugSignpost:") (label)
  "record a point debug signpost in this Metal 4 encoder"
  (:cost :other)
  (setf (mtlm-debug-signpost-count mtl) (+ (mtlm-debug-signpost-count mtl) 1))
  nil)

;;; ---- MTL4CommandQueue (13 remaining) --------------------------------------------------------------

(defmtl ("MTL4CommandQueue" "addResidencySets:count:") (rsets count)
  "attach COUNT residency sets to this Metal 4 command queue"
  (:cost :bind)
  (when (/= rsets 0)
    (dotimes (i count)
      (mtl-add-residency mtl (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" rsets i)))))
  nil)

(defmtl ("MTL4CommandQueue" "removeResidencySet:") (rset)
  "detach RSET from this Metal 4 command queue"
  (:cost :other)
  (mtl-remove-residency mtl rset))

(defmtl ("MTL4CommandQueue" "removeResidencySets:count:") (rsets count)
  "detach COUNT residency sets from this Metal 4 command queue"
  (:cost :other)
  (when (/= rsets 0)
    (dotimes (i count)
      (mtl-remove-residency mtl (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" rsets i)))))
  nil)

(defmtl ("MTL4CommandQueue" "commit:count:") (cmdbufs count)
  "commit COUNT Metal 4 command buffers to the queue"
  (:cost :other)
  (setf (mtlm-cmd-committed mtl) (+ (mtlm-cmd-committed mtl) (ldb (byte 32 0) count))
        (mtlm-cmd-recording mtl) 3)
  nil)

(defmtl ("MTL4CommandQueue" "commit:count:options:") (cmdbufs count options)
  "commit COUNT Metal 4 command buffers with commit OPTIONS"
  (:cost :other)
  (setf (mtlm-cmd-committed mtl) (+ (mtlm-cmd-committed mtl) (ldb (byte 32 0) count))
        (mtlm-cmd-recording mtl) 3)
  nil)

(defmtl ("MTL4CommandQueue" "signalEvent:value:") (event value)
  "signal EVENT to VALUE on the command queue"
  (:cost :other)
  (mtl-signal-event mtl event value))

(defmtl ("MTL4CommandQueue" "waitForEvent:value:") (event value)
  "enqueue a wait on EVENT reaching VALUE"
  (:cost :other)
  (setf (mtlm-barrier-count mtl) (+ (mtlm-barrier-count mtl) 1))
  nil)

(defmtl ("MTL4CommandQueue" "signalDrawable:") (drawable)
  "signal presentation readiness for DRAWABLE"
  (:cost :other)
  (setf (mtlm-drawable-signaled mtl) drawable
        (mtlm-drawable-presented mtl) (+ (mtlm-drawable-presented mtl) 1))
  nil)

(defmtl ("MTL4CommandQueue" "waitForDrawable:") (drawable)
  "wait for DRAWABLE to become available for rendering"
  (:cost :other)
  (setf (mtlm-drawable-waited mtl) drawable)
  nil)

(defmtl ("MTL4CommandQueue" "updateBufferMappings:heap:operations:count:") (buf heap ops count)
  "update COUNT sparse buffer page mappings on BUF from HEAP"
  (:cost :other)
  (setf (mtlm-sparse-map-count mtl) (+ (mtlm-sparse-map-count mtl) (ldb (byte 32 0) count)))
  nil)

(defmtl ("MTL4CommandQueue" "updateTextureMappings:heap:operations:count:") (tex heap ops count)
  "update COUNT sparse texture tile mappings on TEX from HEAP"
  (:cost :other)
  (setf (mtlm-sparse-map-count mtl) (+ (mtlm-sparse-map-count mtl) (ldb (byte 32 0) count)))
  nil)

(defmtl ("MTL4CommandQueue" "copyBufferMappingsFromBuffer:toBuffer:operations:count:") (src dst ops count)
  "copy COUNT sparse buffer page mappings from SRC to DST"
  (:cost :other)
  (setf (mtlm-sparse-map-count mtl) (+ (mtlm-sparse-map-count mtl) (ldb (byte 32 0) count)))
  (mtl-record-blit mtl src dst count))

(defmtl ("MTL4CommandQueue" "copyTextureMappingsFromTexture:toTexture:operations:count:") (src dst ops count)
  "copy COUNT sparse texture tile mappings from SRC to DST"
  (:cost :other)
  (setf (mtlm-sparse-map-count mtl) (+ (mtlm-sparse-map-count mtl) (ldb (byte 32 0) count)))
  (mtl-record-blit mtl src dst count))

;;; ---- MTL4ComputeCommandEncoder (35 remaining) -----------------------------------------------------

(defmtl ("MTL4ComputeCommandEncoder" "setComputePipelineState:") (state)
  "bind compute pipeline STATE"
  (:cost :pipeline)
  (setf (mtlm-compute-pipeline mtl) state)
  nil)

(defmtl ("MTL4ComputeCommandEncoder" "setArgumentTable:") (table)
  "bind Metal 4 argument table TABLE for compute dispatches"
  (:cost :bind)
  (setf (mtlm-active-arg-table mtl) (mtl-arg-index table))
  nil)

(defmtl ("MTL4ComputeCommandEncoder" "setThreadgroupMemoryLength:atIndex:") (len index)
  "allocate LEN bytes of threadgroup memory at binding INDEX"
  (:cost :dynamic)
  (when (< index 16)
    (setf (aref (mtlm-tg-mem-len mtl) index) len))
  nil)

(defmtl ("MTL4ComputeCommandEncoder" "setImageblockWidth:height:") (w h)
  "set compute imageblock tile dimensions (W x H)"
  (:cost :dynamic)
  (setf (mtlm-imageblock-width mtl) (ldb (byte 32 0) w)
        (mtlm-imageblock-height mtl) (ldb (byte 32 0) h))
  nil)

(defmtl ("MTL4ComputeCommandEncoder" "stages") ()
  "return the stage mask covered by this unified Metal 4 compute encoder"
  (:cost :other)
  (logior (mtl-value MTLStageDispatch) (mtl-value MTLStageBlit) (mtl-value MTLStageAccelerationStructure)))

(defmtl ("MTL4ComputeCommandEncoder" "dispatchThreadgroupsWithIndirectBuffer:threadsPerThreadgroup:")
    (ibuf tpt)
  "indirect compute threadgroup dispatch from GPU address IBUF"
  (:cost :draw)
  (setf (mtlm-dispatch-serial mtl) (+ (mtlm-dispatch-serial mtl) 1)
        (mtlm-dispatch-indirect-buf mtl) ibuf
        (mtlm-dispatch-indirect-off mtl) 0)
  (when (/= tpt 0)
    (setf (mtlm-tpt-x mtl) (ldb (byte 32 0) (mtl-in tpt :width))
          (mtlm-tpt-y mtl) (ldb (byte 32 0) (mtl-in tpt :height))
          (mtlm-tpt-z mtl) (ldb (byte 32 0) (mtl-in tpt :depth))))
  nil)

(defmtl ("MTL4ComputeCommandEncoder" "dispatchThreadsWithIndirectBuffer:") (ibuf)
  "indirect non-uniform compute thread dispatch from GPU address IBUF"
  (:cost :draw)
  (setf (mtlm-dispatch-serial mtl) (+ (mtlm-dispatch-serial mtl) 1)
        (mtlm-dispatch-indirect-buf mtl) ibuf
        (mtlm-dispatch-indirect-off mtl) 0)
  nil)

(defmtl ("MTL4ComputeCommandEncoder" "executeCommandsInBuffer:withRange:") (icb range)
  "execute compute commands in indirect command buffer ICB across RANGE"
  (:cost :draw)
  (setf (mtlm-icb-exec-count mtl) (+ (mtlm-icb-exec-count mtl) (ldb (byte 32 0) (max 1 (mtl-range-len mtl-mem range)))))
  nil)

(defmtl ("MTL4ComputeCommandEncoder" "executeCommandsInBuffer:indirectBuffer:") (icb range-buf)
  "execute compute commands in ICB using indirect range buffer RANGE-BUF"
  (:cost :draw)
  (setf (mtlm-icb-exec-count mtl) (+ (mtlm-icb-exec-count mtl) 1)
        (mtlm-dispatch-indirect-buf mtl) range-buf)
  nil)

(defmtl ("MTL4ComputeCommandEncoder" "copyFromBuffer:sourceOffset:toBuffer:destinationOffset:size:")
    (src src-off dst dst-off size)
  "copy SIZE bytes from SRC+SRC-OFF to DST+DST-OFF"
  (:cost :draw)
  (mtl-record-blit mtl src dst size))

(defmtl ("MTL4ComputeCommandEncoder"
         "copyFromBuffer:sourceOffset:sourceBytesPerRow:sourceBytesPerImage:sourceSize:toTexture:destinationSlice:destinationLevel:destinationOrigin:")
    (src src-off bpr bpi sz dst slice level origin)
  "copy texels from buffer SRC into texture DST"
  (:cost :draw)
  (mtl-record-blit mtl src dst (mtl-size-volume mtl-mem sz)))

(defmtl ("MTL4ComputeCommandEncoder"
         "copyFromBuffer:sourceOffset:sourceBytesPerRow:sourceBytesPerImage:sourceSize:toTexture:destinationSlice:destinationLevel:destinationOrigin:options:")
    (src src-off bpr bpi sz dst slice level origin opts)
  "copy texels from buffer SRC into texture DST with blit OPTIONS"
  (:cost :draw)
  (mtl-record-blit mtl src dst (mtl-size-volume mtl-mem sz)))

(defmtl ("MTL4ComputeCommandEncoder"
         "copyFromTexture:sourceSlice:sourceLevel:sourceOrigin:sourceSize:toBuffer:destinationOffset:destinationBytesPerRow:destinationBytesPerImage:")
    (src slice level origin sz dst dst-off bpr bpi)
  "copy texels from texture SRC into buffer DST"
  (:cost :draw)
  (mtl-record-blit mtl src dst (mtl-size-volume mtl-mem sz)))

(defmtl ("MTL4ComputeCommandEncoder"
         "copyFromTexture:sourceSlice:sourceLevel:sourceOrigin:sourceSize:toBuffer:destinationOffset:destinationBytesPerRow:destinationBytesPerImage:options:")
    (src slice level origin sz dst dst-off bpr bpi opts)
  "copy texels from texture SRC into buffer DST with blit OPTIONS"
  (:cost :draw)
  (mtl-record-blit mtl src dst (mtl-size-volume mtl-mem sz)))

(defmtl ("MTL4ComputeCommandEncoder"
         "copyFromTexture:sourceSlice:sourceLevel:sourceOrigin:sourceSize:toTexture:destinationSlice:destinationLevel:destinationOrigin:")
    (src s-slice s-level s-origin sz dst d-slice d-level d-origin)
  "copy a texel region from texture SRC to texture DST"
  (:cost :draw)
  (mtl-record-blit mtl src dst (mtl-size-volume mtl-mem sz)))

(defmtl ("MTL4ComputeCommandEncoder"
         "copyFromTexture:sourceSlice:sourceLevel:toTexture:destinationSlice:destinationLevel:sliceCount:levelCount:")
    (src s-slice s-level dst d-slice d-level slices levels)
  "copy SLICES x LEVELS subresources from texture SRC to texture DST"
  (:cost :draw)
  (mtl-record-blit mtl src dst (* slices levels)))

(defmtl ("MTL4ComputeCommandEncoder" "copyFromTexture:toTexture:") (src dst)
  "copy whole texture SRC into texture DST"
  (:cost :draw)
  (mtl-record-blit mtl src dst 1))

(defmtl ("MTL4ComputeCommandEncoder"
         "copyFromTensor:sourceOrigin:sourceDimensions:toTensor:destinationOrigin:destinationDimensions:")
    (src s-orig s-dims dst d-orig d-dims)
  "copy a slice from tensor SRC to tensor DST"
  (:cost :draw)
  (mtl-record-blit mtl src dst 1))

(defmtl ("MTL4ComputeCommandEncoder"
         "copyFromTensor:sourceOrigin:sourceDimensions:sourcePlane:toTensor:destinationOrigin:destinationDimensions:destinationPlane:")
    (src s-orig s-dims s-plane dst d-orig d-dims d-plane)
  "copy a planar slice from tensor SRC to tensor DST"
  (:cost :draw)
  (mtl-record-blit mtl src dst 1))

(defmtl ("MTL4ComputeCommandEncoder" "copyIndirectCommandBuffer:sourceRange:destination:destinationIndex:")
    (src range dst dst-idx)
  "copy indirect command slots in RANGE from SRC into DST at DST-IDX"
  (:cost :draw)
  (mtl-record-blit mtl src dst (mtl-range-len mtl-mem range)))

(defmtl ("MTL4ComputeCommandEncoder" "fillBuffer:range:value:") (buf range val)
  "fill buffer BUF across RANGE with byte VAL"
  (:cost :draw)
  (setf (mtlm-last-fill-byte mtl) val)
  (mtl-record-blit mtl 0 buf (mtl-range-len mtl-mem range)))

(defmtl ("MTL4ComputeCommandEncoder" "generateMipmapsForTexture:") (tex)
  "generate the full mipmap pyramid for texture TEX"
  (:cost :draw)
  (setf (mtlm-mipgen-count mtl) (+ (mtlm-mipgen-count mtl) 1))
  (mtl-record-blit mtl tex tex 1))

(defmtl ("MTL4ComputeCommandEncoder" "optimizeContentsForCPUAccess:") (tex)
  "optimise texture TEX layout for CPU reads/writes"
  (:cost :other)
  (mtl-record-blit mtl tex tex 0))

(defmtl ("MTL4ComputeCommandEncoder" "optimizeContentsForCPUAccess:slice:level:") (tex slice level)
  "optimise a single slice/level of texture TEX for CPU access"
  (:cost :other)
  (mtl-record-blit mtl tex tex 0))

(defmtl ("MTL4ComputeCommandEncoder" "optimizeContentsForGPUAccess:") (tex)
  "optimise texture TEX layout for GPU sampling/rendering"
  (:cost :other)
  (mtl-record-blit mtl tex tex 0))

(defmtl ("MTL4ComputeCommandEncoder" "optimizeContentsForGPUAccess:slice:level:") (tex slice level)
  "optimise a single slice/level of texture TEX for GPU access"
  (:cost :other)
  (mtl-record-blit mtl tex tex 0))

(defmtl ("MTL4ComputeCommandEncoder" "optimizeIndirectCommandBuffer:withRange:") (icb range)
  "optimise commands in ICB across RANGE for GPU execution"
  (:cost :other)
  (mtl-record-blit mtl icb icb (mtl-range-len mtl-mem range)))

(defmtl ("MTL4ComputeCommandEncoder" "resetCommandsInBuffer:withRange:") (icb range)
  "reset commands in ICB across RANGE to empty"
  (:cost :other)
  (mtl-record-blit mtl 0 icb (mtl-range-len mtl-mem range)))

(defmtl ("MTL4ComputeCommandEncoder" "buildAccelerationStructure:descriptor:scratchBuffer:")
    (as desc scratch)
  "build ray-tracing acceleration structure AS using SCRATCH"
  (:cost :draw)
  (setf (mtlm-accel-build-count mtl) (+ (mtlm-accel-build-count mtl) 1))
  nil)

(defmtl ("MTL4ComputeCommandEncoder" "refitAccelerationStructure:descriptor:destination:scratchBuffer:")
    (src desc dst scratch)
  "refit acceleration structure SRC into DST"
  (:cost :draw)
  (setf (mtlm-accel-build-count mtl) (+ (mtlm-accel-build-count mtl) 1))
  (mtl-record-blit mtl src dst 1))

(defmtl ("MTL4ComputeCommandEncoder" "refitAccelerationStructure:descriptor:destination:scratchBuffer:options:")
    (src desc dst scratch opts)
  "refit acceleration structure SRC into DST with refit OPTIONS"
  (:cost :draw)
  (setf (mtlm-accel-build-count mtl) (+ (mtlm-accel-build-count mtl) 1))
  (mtl-record-blit mtl src dst 1))

(defmtl ("MTL4ComputeCommandEncoder" "copyAccelerationStructure:toAccelerationStructure:") (src dst)
  "copy acceleration structure SRC to DST"
  (:cost :draw)
  (mtl-record-blit mtl src dst 1))

(defmtl ("MTL4ComputeCommandEncoder" "copyAndCompactAccelerationStructure:toAccelerationStructure:") (src dst)
  "copy and compact acceleration structure SRC into DST"
  (:cost :draw)
  (mtl-record-blit mtl src dst 1))

(defmtl ("MTL4ComputeCommandEncoder" "writeCompactedAccelerationStructureSize:toBuffer:") (as buf-range)
  "write compacted byte size of acceleration structure AS into BUF-RANGE"
  (:cost :other)
  (mtl-record-blit mtl as (if (= buf-range 0) 0 (mtl-in buf-range :buffer-address)) 8))

(defmtl ("MTL4ComputeCommandEncoder" "writeTimestampWithGranularity:intoHeap:atIndex:") (gran heap index)
  "write a compute-encoder timestamp into counter HEAP at INDEX"
  (:cost :other)
  (mtl-write-timestamp mtl index))

;;; ---- MTL4RenderCommandEncoder (16 remaining) ------------------------------------------------------

(defmtl ("MTL4RenderCommandEncoder" "drawPrimitives:vertexStart:vertexCount:") (ptype vstart vcount)
  "draw non-indexed primitives (single instance, base instance 0)"
  (:cost :draw)
  (setf (gs primitive topology) (mtl->gfx topology ptype))
  (gfx-draw gfx (gfx-code draw-kind direct)
            (ldb (byte 32 0) vcount) 1 (ldb (byte 32 0) vstart) 0 0))

(defmtl ("MTL4RenderCommandEncoder" "drawPrimitives:vertexStart:vertexCount:instanceCount:")
    (ptype vstart vcount icount)
  "draw instanced non-indexed primitives (base instance 0)"
  (:cost :draw)
  (setf (gs primitive topology) (mtl->gfx topology ptype))
  (gfx-draw gfx (gfx-code draw-kind direct)
            (ldb (byte 32 0) vcount) (ldb (byte 32 0) icount) (ldb (byte 32 0) vstart) 0 0))

(defmtl ("MTL4RenderCommandEncoder" "drawIndexedPrimitives:indexCount:indexType:indexBuffer:indexBufferLength:")
    (ptype icount itype ibuf ilen)
  "draw indexed primitives (single instance, base vertex 0, base instance 0)"
  (:cost :draw)
  (setf (gs primitive topology) (mtl->gfx topology ptype)
        (gs index buffer) ibuf
        (gs index offset) 0
        (gs index size) ilen
        (gs index type) (mtl->gfx index-type itype))
  (gfx-draw gfx (gfx-code draw-kind indexed) (ldb (byte 32 0) icount) 1 0 0 0))

(defmtl ("MTL4RenderCommandEncoder"
         "drawIndexedPrimitives:indexCount:indexType:indexBuffer:indexBufferLength:instanceCount:")
    (ptype icount itype ibuf ilen inst-count)
  "draw instanced indexed primitives (base vertex 0, base instance 0)"
  (:cost :draw)
  (setf (gs primitive topology) (mtl->gfx topology ptype)
        (gs index buffer) ibuf
        (gs index offset) 0
        (gs index size) ilen
        (gs index type) (mtl->gfx index-type itype))
  (gfx-draw gfx (gfx-code draw-kind indexed) (ldb (byte 32 0) icount) (ldb (byte 32 0) inst-count) 0 0 0))

(defmtl ("MTL4RenderCommandEncoder" "drawMeshThreadgroups:threadsPerObjectThreadgroup:threadsPerMeshThreadgroup:")
    (grid obj-tpt mesh-tpt)
  "dispatch a mesh/object shader grid by threadgroup count"
  (:cost :draw)
  (setf (mtlm-mesh-draw-serial mtl) (+ (mtlm-mesh-draw-serial mtl) 1))
  (when (/= grid 0)
    (setf (mtlm-dispatch-x mtl) (ldb (byte 32 0) (mtl-in grid :width))
          (mtlm-dispatch-y mtl) (ldb (byte 32 0) (mtl-in grid :height))
          (mtlm-dispatch-z mtl) (ldb (byte 32 0) (mtl-in grid :depth))))
  nil)

(defmtl ("MTL4RenderCommandEncoder" "drawMeshThreads:threadsPerObjectThreadgroup:threadsPerMeshThreadgroup:")
    (grid obj-tpt mesh-tpt)
  "dispatch a mesh/object shader grid by total thread count"
  (:cost :draw)
  (setf (mtlm-mesh-draw-serial mtl) (+ (mtlm-mesh-draw-serial mtl) 1))
  (when (/= grid 0)
    (setf (mtlm-dispatch-x mtl) (ldb (byte 32 0) (mtl-in grid :width))
          (mtlm-dispatch-y mtl) (ldb (byte 32 0) (mtl-in grid :height))
          (mtlm-dispatch-z mtl) (ldb (byte 32 0) (mtl-in grid :depth))))
  nil)

(defmtl ("MTL4RenderCommandEncoder"
         "drawMeshThreadgroupsWithIndirectBuffer:threadsPerObjectThreadgroup:threadsPerMeshThreadgroup:")
    (ibuf obj-tpt mesh-tpt)
  "dispatch a mesh/object shader grid using indirect dimensions at IBUF"
  (:cost :draw)
  (setf (mtlm-mesh-draw-serial mtl) (+ (mtlm-mesh-draw-serial mtl) 1)
        (mtlm-dispatch-indirect-buf mtl) ibuf)
  nil)

(defmtl ("MTL4RenderCommandEncoder" "dispatchThreadsPerTile:") (tpt)
  "dispatch a TBDR tile shader across the render pass tiles"
  (:cost :draw)
  (setf (mtlm-tile-dispatch-serial mtl) (+ (mtlm-tile-dispatch-serial mtl) 1))
  (when (/= tpt 0)
    (setf (mtlm-tpt-x mtl) (ldb (byte 32 0) (mtl-in tpt :width))
          (mtlm-tpt-y mtl) (ldb (byte 32 0) (mtl-in tpt :height))
          (mtlm-tpt-z mtl) (ldb (byte 32 0) (mtl-in tpt :depth))))
  nil)

(defmtl ("MTL4RenderCommandEncoder" "executeCommandsInBuffer:withRange:") (icb range)
  "execute render commands in indirect command buffer ICB across RANGE"
  (:cost :draw)
  (setf (mtlm-icb-exec-count mtl) (+ (mtlm-icb-exec-count mtl) (ldb (byte 32 0) (max 1 (mtl-range-len mtl-mem range)))))
  nil)

(defmtl ("MTL4RenderCommandEncoder" "executeCommandsInBuffer:indirectBuffer:") (icb range-buf)
  "execute render commands in ICB using indirect range buffer RANGE-BUF"
  (:cost :draw)
  (setf (mtlm-icb-exec-count mtl) (+ (mtlm-icb-exec-count mtl) 1)
        (mtlm-dispatch-indirect-buf mtl) range-buf)
  nil)

(defmtl ("MTL4RenderCommandEncoder" "setColorAttachmentMap:") (mapping)
  "set logical-to-physical colour attachment remapping"
  (:cost :dynamic)
  (setf (mtlm-color-att-map mtl) mapping)
  nil)

(defmtl ("MTL4RenderCommandEncoder" "setObjectThreadgroupMemoryLength:atIndex:") (len index)
  "allocate LEN bytes of object-stage threadgroup memory at INDEX"
  (:cost :dynamic)
  (when (< index 16)
    (setf (aref (mtlm-obj-tg-mem-len mtl) index) len))
  nil)

(defmtl ("MTL4RenderCommandEncoder" "setThreadgroupMemoryLength:offset:atIndex:") (len offset index)
  "allocate LEN bytes of tile/render threadgroup memory at OFFSET and INDEX"
  (:cost :dynamic)
  (when (< index 16)
    (setf (aref (mtlm-tg-mem-len mtl) index) len))
  nil)

(defmtl ("MTL4RenderCommandEncoder" "setVertexAmplificationCount:viewMappings:") (count mappings)
  "configure vertex amplification count and viewport/layer mappings"
  (:cost :dynamic)
  (setf (mtlm-vamp-count mtl) (ldb (byte 32 0) count))
  nil)

(defmtl ("MTL4RenderCommandEncoder" "setVisibilityResultMode:offset:") (mode offset)
  "configure occlusion visibility query mode and result buffer byte offset"
  (:cost :dynamic)
  (setf (mtlm-visibility-mode mtl) (ldb (byte 32 0) mode)
        (mtlm-visibility-offset mtl) offset)
  nil)

(defmtl ("MTL4RenderCommandEncoder" "writeTimestampWithGranularity:afterStage:intoHeap:atIndex:")
    (gran stage heap index)
  "write a render-stage timestamp into counter HEAP at INDEX"
  (:cost :other)
  (mtl-write-timestamp mtl index))

;;; ---- MTLResidencySet (7 remaining) ----------------------------------------------------------------

(defmtl ("MTLResidencySet" "addAllocations:count:") (allocs count)
  "add COUNT resource allocations to this residency set"
  (:cost :other)
  (when (/= allocs 0)
    (dotimes (i count)
      (mtl-add-residency mtl (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" allocs i)))))
  nil)

(defmtl ("MTLResidencySet" "removeAllocation:") (alloc)
  "remove ALLOC from this residency set"
  (:cost :other)
  (mtl-remove-residency mtl alloc))

(defmtl ("MTLResidencySet" "removeAllocations:count:") (allocs count)
  "remove COUNT resource allocations from this residency set"
  (:cost :other)
  (when (/= allocs 0)
    (dotimes (i count)
      (mtl-remove-residency mtl (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" allocs i)))))
  nil)

(defmtl ("MTLResidencySet" "removeAllAllocations") ()
  "clear all allocations from this residency set"
  (:cost :other)
  (setf (mtlm-residency-count mtl) 0)
  nil)

(defmtl ("MTLResidencySet" "containsAllocation:") (alloc)
  "return 1 if ALLOC is present in this residency set, else 0"
  (:cost :other)
  (let ((found 0)
        (n (mtlm-residency-count mtl)))
    (dotimes (i n found)
      (when (= (aref (mtlm-residency-sets mtl) i) alloc)
        (setq found 1)))))

(defmtl ("MTLResidencySet" "requestResidency") ()
  "make the committed allocations in this residency set resident on the GPU"
  (:cost :other)
  (setf (mtlm-residency-active mtl) 1)
  nil)

(defmtl ("MTLResidencySet" "endResidency") ()
  "release GPU residency of this residency set"
  (:cost :other)
  (setf (mtlm-residency-active mtl) 0)
  nil)
