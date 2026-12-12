;;;; sem-compute-blit.lisp - Metal 3 compute, blit, encoder, command-buffer and
;;;;   command-queue command semantics (104 methods).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mtl)

;;; ---- MTLCommandEncoder (5) ------------------------------------------------------------------------

(defmtl ("MTLCommandEncoder" "endEncoding") ()
  (:cost :pass)
  (setf (gs pass active) 0)
  nil)

(defmtl ("MTLCommandEncoder" "barrierAfterQueueStages:beforeStages:") (after before)
  (:cost :other)
  (mtl-record-barrier mtl after before))

(defmtl ("MTLCommandEncoder" "pushDebugGroup:") (label)
  (:cost :other)
  (setf (mtlm-enc-debug-depth mtl) (+ (mtlm-enc-debug-depth mtl) 1))
  nil)

(defmtl ("MTLCommandEncoder" "popDebugGroup") ()
  (:cost :other)
  (when (> (mtlm-enc-debug-depth mtl) 0)
    (setf (mtlm-enc-debug-depth mtl) (- (mtlm-enc-debug-depth mtl) 1)))
  nil)

(defmtl ("MTLCommandEncoder" "insertDebugSignpost:") (label)
  (:cost :other)
  (setf (mtlm-debug-signpost-count mtl) (+ (mtlm-debug-signpost-count mtl) 1))
  nil)

;;; ---- MTLCommandQueue (8) --------------------------------------------------------------------------

(defmtl ("MTLCommandQueue" "commandBuffer") ()
  (:cost :other)
  (mtl-alloc-handle mtl #xCB))

(defmtl ("MTLCommandQueue" "commandBufferWithDescriptor:") (desc)
  (:cost :other)
  (mtl-alloc-handle mtl #xCB))

(defmtl ("MTLCommandQueue" "commandBufferWithUnretainedReferences") ()
  (:cost :other)
  (mtl-alloc-handle mtl #xCB))

(defmtl ("MTLCommandQueue" "addResidencySet:") (rset)
  (:cost :bind)
  (mtl-add-residency mtl rset))

(defmtl ("MTLCommandQueue" "addResidencySets:count:") (rsets count)
  (:cost :bind)
  (when (/= rsets 0)
    (dotimes (i count)
      (mtl-add-residency mtl (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" rsets i)))))
  nil)

(defmtl ("MTLCommandQueue" "removeResidencySet:") (rset)
  (:cost :other)
  (mtl-remove-residency mtl rset))

(defmtl ("MTLCommandQueue" "removeResidencySets:count:") (rsets count)
  (:cost :other)
  (when (/= rsets 0)
    (dotimes (i count)
      (mtl-remove-residency mtl (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" rsets i)))))
  nil)

(defmtl ("MTLCommandQueue" "insertDebugCaptureBoundary") ()
  (:cost :other)
  (setf (mtlm-debug-signpost-count mtl) (+ (mtlm-debug-signpost-count mtl) 1))
  nil)

;;; ---- MTLCommandBuffer (26) ------------------------------------------------------------------------

(defmtl ("MTLCommandBuffer" "renderCommandEncoderWithDescriptor:") (desc)
  (:cost :pass)
  (mtl-begin-render-pass-common mtl desc)
  (mtl-alloc-handle mtl #xE3C0))

(defmtl ("MTLCommandBuffer" "parallelRenderCommandEncoderWithDescriptor:") (desc)
  (:cost :pass)
  (mtl-begin-render-pass-common mtl desc)
  (mtl-alloc-handle mtl #xE3C5))

(defmtl ("MTLCommandBuffer" "blitCommandEncoder") ()
  (:cost :other)
  (mtl-alloc-handle mtl #xE3C1))

(defmtl ("MTLCommandBuffer" "blitCommandEncoderWithDescriptor:") (desc)
  (:cost :other)
  (mtl-alloc-handle mtl #xE3C1))

(defmtl ("MTLCommandBuffer" "computeCommandEncoder") ()
  (:cost :other)
  (mtl-alloc-handle mtl #xE3C2))

(defmtl ("MTLCommandBuffer" "computeCommandEncoderWithDescriptor:") (desc)
  (:cost :other)
  (mtl-alloc-handle mtl #xE3C2))

(defmtl ("MTLCommandBuffer" "computeCommandEncoderWithDispatchType:") (dtype)
  (:cost :other)
  (mtl-alloc-handle mtl #xE3C2))

(defmtl ("MTLCommandBuffer" "resourceStateCommandEncoder") ()
  (:cost :other)
  (mtl-alloc-handle mtl #xE3C3))

(defmtl ("MTLCommandBuffer" "resourceStateCommandEncoderWithDescriptor:") (desc)
  (:cost :other)
  (mtl-alloc-handle mtl #xE3C3))

(defmtl ("MTLCommandBuffer" "accelerationStructureCommandEncoder") ()
  (:cost :other)
  (mtl-alloc-handle mtl #xE3C4))

(defmtl ("MTLCommandBuffer" "accelerationStructureCommandEncoderWithDescriptor:") (desc)
  (:cost :other)
  (mtl-alloc-handle mtl #xE3C4))

(defmtl ("MTLCommandBuffer" "enqueue") ()
  (:cost :other)
  (setf (mtlm-cmd-enqueued mtl) (+ (mtlm-cmd-enqueued mtl) 1))
  nil)

(defmtl ("MTLCommandBuffer" "commit") ()
  (:cost :other)
  (setf (mtlm-cmd-committed mtl) (+ (mtlm-cmd-committed mtl) 1)
        (mtlm-cmd-recording mtl) 3)
  nil)

(defmtl ("MTLCommandBuffer" "waitUntilScheduled") ()
  (:cost :other)
  nil)

(defmtl ("MTLCommandBuffer" "waitUntilCompleted") ()
  (:cost :other)
  (setf (mtlm-cmd-completed mtl) (+ (mtlm-cmd-completed mtl) 1))
  nil)

(defmtl ("MTLCommandBuffer" "addScheduledHandler:") (block)
  (:cost :other)
  nil)

(defmtl ("MTLCommandBuffer" "addCompletedHandler:") (block)
  (:cost :other)
  nil)

(defmtl ("MTLCommandBuffer" "presentDrawable:") (drawable)
  (:cost :other)
  (setf (mtlm-drawable-signaled mtl) drawable
        (mtlm-drawable-presented mtl) (+ (mtlm-drawable-presented mtl) 1))
  nil)

(defmtl ("MTLCommandBuffer" "presentDrawable:atTime:") (drawable pres-time)
  (:cost :other)
  (setf (mtlm-drawable-signaled mtl) drawable
        (mtlm-drawable-presented mtl) (+ (mtlm-drawable-presented mtl) 1))
  nil)

(defmtl ("MTLCommandBuffer" "presentDrawable:afterMinimumDuration:") (drawable dur)
  (:cost :other)
  (setf (mtlm-drawable-signaled mtl) drawable
        (mtlm-drawable-presented mtl) (+ (mtlm-drawable-presented mtl) 1))
  nil)

(defmtl ("MTLCommandBuffer" "encodeSignalEvent:value:") (event value)
  (:cost :other)
  (mtl-signal-event mtl event value))

(defmtl ("MTLCommandBuffer" "encodeWaitForEvent:value:") (event value)
  (:cost :other)
  (setf (mtlm-barrier-count mtl) (+ (mtlm-barrier-count mtl) 1))
  nil)

(defmtl ("MTLCommandBuffer" "useResidencySet:") (rset)
  (:cost :bind)
  (mtl-add-residency mtl rset))

(defmtl ("MTLCommandBuffer" "useResidencySets:count:") (rsets count)
  (:cost :bind)
  (when (/= rsets 0)
    (dotimes (i count)
      (mtl-add-residency mtl (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" rsets i)))))
  nil)

(defmtl ("MTLCommandBuffer" "pushDebugGroup:") (label)
  (:cost :other)
  (setf (mtlm-cmd-debug-depth mtl) (+ (mtlm-cmd-debug-depth mtl) 1))
  nil)

(defmtl ("MTLCommandBuffer" "popDebugGroup") ()
  (:cost :other)
  (when (> (mtlm-cmd-debug-depth mtl) 0)
    (setf (mtlm-cmd-debug-depth mtl) (- (mtlm-cmd-debug-depth mtl) 1)))
  nil)

;;; ---- MTLComputeCommandEncoder (38) ----------------------------------------------------------------

(defmtl ("MTLComputeCommandEncoder" "setComputePipelineState:") (state)
  (:cost :pipeline)
  (setf (mtlm-compute-pipeline mtl) state)
  nil)

(defmtl ("MTLComputeCommandEncoder" "setBuffer:offset:atIndex:") (buf off index)
  (:cost :bind)
  (when (< index 16)
    (setf (aref (mtlm-comp-buf mtl) index) buf
          (aref (mtlm-comp-off mtl) index) off))
  nil)

(defmtl ("MTLComputeCommandEncoder" "setBuffer:offset:attributeStride:atIndex:") (buf off stride index)
  (:cost :bind)
  (when (< index 16)
    (setf (aref (mtlm-comp-buf mtl) index) buf
          (aref (mtlm-comp-off mtl) index) off))
  nil)

(defmtl ("MTLComputeCommandEncoder" "setBufferOffset:atIndex:") (off index)
  (:cost :bind)
  (when (< index 16)
    (setf (aref (mtlm-comp-off mtl) index) off))
  nil)

(defmtl ("MTLComputeCommandEncoder" "setBufferOffset:attributeStride:atIndex:") (off stride index)
  (:cost :bind)
  (when (< index 16)
    (setf (aref (mtlm-comp-off mtl) index) off))
  nil)

(defmtl ("MTLComputeCommandEncoder" "setBuffers:offsets:withRange:") (bufs offs range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range)) (len (mtl-range-len mtl-mem range)))
    (when (and (/= bufs 0) (/= offs 0))
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-comp-buf mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" bufs i))
                  (aref (mtlm-comp-off mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" offs i))))))))
  nil)

(defmtl ("MTLComputeCommandEncoder" "setBuffers:offsets:attributeStrides:withRange:")
    (bufs offs strides range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range)) (len (mtl-range-len mtl-mem range)))
    (when (and (/= bufs 0) (/= offs 0))
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-comp-buf mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" bufs i))
                  (aref (mtlm-comp-off mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" offs i))))))))
  nil)

(defmtl ("MTLComputeCommandEncoder" "setBytes:length:atIndex:") (bytes len index)
  (:cost :bind)
  (mtl-copy-inline-bytes mtl bytes len)
  (when (< index 16)
    (setf (aref (mtlm-comp-buf mtl) index) bytes
          (aref (mtlm-comp-off mtl) index) 0))
  nil)

(defmtl ("MTLComputeCommandEncoder" "setBytes:length:attributeStride:atIndex:") (bytes len stride index)
  (:cost :bind)
  (mtl-copy-inline-bytes mtl bytes len)
  (when (< index 16)
    (setf (aref (mtlm-comp-buf mtl) index) bytes
          (aref (mtlm-comp-off mtl) index) 0))
  nil)

(defmtl ("MTLComputeCommandEncoder" "setTexture:atIndex:") (tex index)
  (:cost :bind)
  (when (< index 16) (setf (aref (mtlm-comp-tex mtl) index) tex))
  nil)

(defmtl ("MTLComputeCommandEncoder" "setTextures:withRange:") (texs range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range)) (len (mtl-range-len mtl-mem range)))
    (when (/= texs 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-comp-tex mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" texs i))))))))
  nil)

(defmtl ("MTLComputeCommandEncoder" "setSamplerState:atIndex:") (smp index)
  (:cost :bind)
  (when (< index 16) (setf (aref (mtlm-comp-smp mtl) index) smp))
  nil)

(defmtl ("MTLComputeCommandEncoder" "setSamplerState:lodMinClamp:lodMaxClamp:atIndex:")
    (smp min-lod max-lod index)
  (:cost :bind)
  (when (< index 16) (setf (aref (mtlm-comp-smp mtl) index) smp))
  nil)

(defmtl ("MTLComputeCommandEncoder" "setSamplerStates:withRange:") (smps range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range)) (len (mtl-range-len mtl-mem range)))
    (when (/= smps 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-comp-smp mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" smps i))))))))
  nil)

(defmtl ("MTLComputeCommandEncoder" "setSamplerStates:lodMinClamps:lodMaxClamps:withRange:")
    (smps min-lods max-lods range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range)) (len (mtl-range-len mtl-mem range)))
    (when (/= smps 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-comp-smp mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" smps i))))))))
  nil)

(defmtl ("MTLComputeCommandEncoder" "setThreadgroupMemoryLength:atIndex:") (len index)
  (:cost :dynamic)
  (when (< index 16) (setf (aref (mtlm-tg-mem-len mtl) index) len))
  nil)

(defmtl ("MTLComputeCommandEncoder" "setImageblockWidth:height:") (w h)
  (:cost :dynamic)
  (setf (mtlm-imageblock-width mtl) (ldb (byte 32 0) w)
        (mtlm-imageblock-height mtl) (ldb (byte 32 0) h))
  nil)

(defmtl ("MTLComputeCommandEncoder" "setStageInRegion:") (region)
  (:cost :dynamic)
  (when (/= region 0)
    (setf (mtlm-stage-in-w mtl) (ldb (byte 32 0) (mtl-in region :size.width))
          (mtlm-stage-in-h mtl) (ldb (byte 32 0) (mtl-in region :size.height))
          (mtlm-stage-in-d mtl) (ldb (byte 32 0) (mtl-in region :size.depth))))
  nil)

(defmtl ("MTLComputeCommandEncoder" "setStageInRegionWithIndirectBuffer:indirectBufferOffset:") (buf off)
  (:cost :dynamic)
  (setf (mtlm-dispatch-indirect-buf mtl) buf
        (mtlm-dispatch-indirect-off mtl) off)
  nil)

(defmtl ("MTLComputeCommandEncoder" "dispatchThreadgroups:threadsPerThreadgroup:") (groups tpt)
  (:cost :draw)
  (setf (mtlm-dispatch-serial mtl) (+ (mtlm-dispatch-serial mtl) 1))
  (when (/= groups 0)
    (setf (mtlm-dispatch-x mtl) (ldb (byte 32 0) (mtl-in groups :width))
          (mtlm-dispatch-y mtl) (ldb (byte 32 0) (mtl-in groups :height))
          (mtlm-dispatch-z mtl) (ldb (byte 32 0) (mtl-in groups :depth))))
  (when (/= tpt 0)
    (setf (mtlm-tpt-x mtl) (ldb (byte 32 0) (mtl-in tpt :width))
          (mtlm-tpt-y mtl) (ldb (byte 32 0) (mtl-in tpt :height))
          (mtlm-tpt-z mtl) (ldb (byte 32 0) (mtl-in tpt :depth))))
  nil)

(defmtl ("MTLComputeCommandEncoder" "dispatchThreads:threadsPerThreadgroup:") (threads tpt)
  (:cost :draw)
  (setf (mtlm-dispatch-serial mtl) (+ (mtlm-dispatch-serial mtl) 1))
  (when (/= threads 0)
    (setf (mtlm-dispatch-x mtl) (ldb (byte 32 0) (mtl-in threads :width))
          (mtlm-dispatch-y mtl) (ldb (byte 32 0) (mtl-in threads :height))
          (mtlm-dispatch-z mtl) (ldb (byte 32 0) (mtl-in threads :depth))))
  (when (/= tpt 0)
    (setf (mtlm-tpt-x mtl) (ldb (byte 32 0) (mtl-in tpt :width))
          (mtlm-tpt-y mtl) (ldb (byte 32 0) (mtl-in tpt :height))
          (mtlm-tpt-z mtl) (ldb (byte 32 0) (mtl-in tpt :depth))))
  nil)

(defmtl ("MTLComputeCommandEncoder" "dispatchThreadgroupsWithIndirectBuffer:indirectBufferOffset:threadsPerThreadgroup:")
    (ibuf off tpt)
  (:cost :draw)
  (setf (mtlm-dispatch-serial mtl) (+ (mtlm-dispatch-serial mtl) 1)
        (mtlm-dispatch-indirect-buf mtl) ibuf
        (mtlm-dispatch-indirect-off mtl) off)
  (when (/= tpt 0)
    (setf (mtlm-tpt-x mtl) (ldb (byte 32 0) (mtl-in tpt :width))
          (mtlm-tpt-y mtl) (ldb (byte 32 0) (mtl-in tpt :height))
          (mtlm-tpt-z mtl) (ldb (byte 32 0) (mtl-in tpt :depth))))
  nil)

(defmtl ("MTLComputeCommandEncoder" "executeCommandsInBuffer:withRange:") (icb range)
  (:cost :draw)
  (setf (mtlm-icb-exec-count mtl) (+ (mtlm-icb-exec-count mtl) (ldb (byte 32 0) (max 1 (mtl-range-len mtl-mem range)))))
  nil)

(defmtl ("MTLComputeCommandEncoder" "executeCommandsInBuffer:indirectBuffer:indirectBufferOffset:")
    (icb range-buf off)
  (:cost :draw)
  (setf (mtlm-icb-exec-count mtl) (+ (mtlm-icb-exec-count mtl) 1)
        (mtlm-dispatch-indirect-buf mtl) range-buf
        (mtlm-dispatch-indirect-off mtl) off)
  nil)

(defmtl ("MTLComputeCommandEncoder" "setAccelerationStructure:atBufferIndex:") (as index)
  (:cost :bind)
  (setf (mtlm-accel-struct-bind mtl) as)
  nil)

(defmtl ("MTLComputeCommandEncoder" "setVisibleFunctionTable:atBufferIndex:") (tbl index)
  (:cost :bind)
  (setf (mtlm-func-table-bind mtl) tbl)
  nil)

(defmtl ("MTLComputeCommandEncoder" "setVisibleFunctionTables:withBufferRange:") (tbls range)
  (:cost :bind)
  (when (and (/= tbls 0) (> (mtl-range-len mtl-mem range) 0))
    (setf (mtlm-func-table-bind mtl) (mtl-read mtl-mem "uint64_t" tbls)))
  nil)

(defmtl ("MTLComputeCommandEncoder" "setIntersectionFunctionTable:atBufferIndex:") (tbl index)
  (:cost :bind)
  (setf (mtlm-func-table-bind mtl) tbl)
  nil)

(defmtl ("MTLComputeCommandEncoder" "setIntersectionFunctionTables:withBufferRange:") (tbls range)
  (:cost :bind)
  (when (and (/= tbls 0) (> (mtl-range-len mtl-mem range) 0))
    (setf (mtlm-func-table-bind mtl) (mtl-read mtl-mem "uint64_t" tbls)))
  nil)

(defmtl ("MTLComputeCommandEncoder" "memoryBarrierWithScope:") (scope)
  (:cost :other)
  (mtl-record-barrier mtl scope scope))

(defmtl ("MTLComputeCommandEncoder" "memoryBarrierWithResources:count:") (res count)
  (:cost :other)
  (mtl-record-barrier mtl count count))

(defmtl ("MTLComputeCommandEncoder" "updateFence:") (fence)
  (:cost :other)
  (mtl-signal-fence mtl fence))

(defmtl ("MTLComputeCommandEncoder" "waitForFence:") (fence)
  (:cost :other)
  (setf (mtlm-barrier-count mtl) (+ (mtlm-barrier-count mtl) 1))
  nil)

(defmtl ("MTLComputeCommandEncoder" "sampleCountersInBuffer:atSampleIndex:withBarrier:") (buf idx barrier)
  (:cost :other)
  (mtl-write-timestamp mtl idx))

(defmtl ("MTLComputeCommandEncoder" "useResource:usage:") (res usage)
  (:cost :other)
  (setf (mtlm-used-resources mtl) (+ (mtlm-used-resources mtl) 1))
  nil)

(defmtl ("MTLComputeCommandEncoder" "useResources:count:usage:") (res count usage)
  (:cost :other)
  (setf (mtlm-used-resources mtl) (+ (mtlm-used-resources mtl) (ldb (byte 32 0) count)))
  nil)

(defmtl ("MTLComputeCommandEncoder" "useHeap:") (heap)
  (:cost :other)
  (setf (mtlm-used-resources mtl) (+ (mtlm-used-resources mtl) 1))
  nil)

(defmtl ("MTLComputeCommandEncoder" "useHeaps:count:") (heaps count)
  (:cost :other)
  (setf (mtlm-used-resources mtl) (+ (mtlm-used-resources mtl) (ldb (byte 32 0) count)))
  nil)

;;; ---- MTLBlitCommandEncoder (27) -------------------------------------------------------------------

(defmtl ("MTLBlitCommandEncoder" "copyFromBuffer:sourceOffset:toBuffer:destinationOffset:size:")
    (src src-off dst dst-off size)
  (:cost :draw)
  (mtl-record-blit mtl src dst size))

(defmtl ("MTLBlitCommandEncoder"
         "copyFromBuffer:sourceOffset:sourceBytesPerRow:sourceBytesPerImage:sourceSize:toTexture:destinationSlice:destinationLevel:destinationOrigin:")
    (src src-off bpr bpi sz dst slice level origin)
  (:cost :draw)
  (mtl-record-blit mtl src dst (mtl-size-volume mtl-mem sz)))

(defmtl ("MTLBlitCommandEncoder"
         "copyFromBuffer:sourceOffset:sourceBytesPerRow:sourceBytesPerImage:sourceSize:toTexture:destinationSlice:destinationLevel:destinationOrigin:options:")
    (src src-off bpr bpi sz dst slice level origin opts)
  (:cost :draw)
  (mtl-record-blit mtl src dst (mtl-size-volume mtl-mem sz)))

(defmtl ("MTLBlitCommandEncoder"
         "copyFromTexture:sourceSlice:sourceLevel:sourceOrigin:sourceSize:toBuffer:destinationOffset:destinationBytesPerRow:destinationBytesPerImage:")
    (src slice level origin sz dst dst-off bpr bpi)
  (:cost :draw)
  (mtl-record-blit mtl src dst (mtl-size-volume mtl-mem sz)))

(defmtl ("MTLBlitCommandEncoder"
         "copyFromTexture:sourceSlice:sourceLevel:sourceOrigin:sourceSize:toBuffer:destinationOffset:destinationBytesPerRow:destinationBytesPerImage:options:")
    (src slice level origin sz dst dst-off bpr bpi opts)
  (:cost :draw)
  (mtl-record-blit mtl src dst (mtl-size-volume mtl-mem sz)))

(defmtl ("MTLBlitCommandEncoder"
         "copyFromTexture:sourceSlice:sourceLevel:sourceOrigin:sourceSize:toTexture:destinationSlice:destinationLevel:destinationOrigin:")
    (src s-slice s-level s-origin sz dst d-slice d-level d-origin)
  (:cost :draw)
  (mtl-record-blit mtl src dst (mtl-size-volume mtl-mem sz)))

(defmtl ("MTLBlitCommandEncoder"
         "copyFromTexture:sourceSlice:sourceLevel:toTexture:destinationSlice:destinationLevel:sliceCount:levelCount:")
    (src s-slice s-level dst d-slice d-level slices levels)
  (:cost :draw)
  (mtl-record-blit mtl src dst (* slices levels)))

(defmtl ("MTLBlitCommandEncoder" "copyFromTexture:toTexture:") (src dst)
  (:cost :draw)
  (mtl-record-blit mtl src dst 1))

(defmtl ("MTLBlitCommandEncoder"
         "copyFromTensor:sourceOrigin:sourceDimensions:toTensor:destinationOrigin:destinationDimensions:")
    (src s-orig s-dims dst d-orig d-dims)
  (:cost :draw)
  (mtl-record-blit mtl src dst 1))

(defmtl ("MTLBlitCommandEncoder"
         "copyFromTensor:sourceOrigin:sourceDimensions:sourcePlane:toTensor:destinationOrigin:destinationDimensions:destinationPlane:")
    (src s-orig s-dims s-plane dst d-orig d-dims d-plane)
  (:cost :draw)
  (mtl-record-blit mtl src dst 1))

(defmtl ("MTLBlitCommandEncoder" "copyIndirectCommandBuffer:sourceRange:destination:destinationIndex:")
    (src range dst dst-idx)
  (:cost :draw)
  (mtl-record-blit mtl src dst (mtl-range-len mtl-mem range)))

(defmtl ("MTLBlitCommandEncoder" "fillBuffer:range:value:") (buf range val)
  (:cost :draw)
  (setf (mtlm-last-fill-byte mtl) val)
  (mtl-record-blit mtl 0 buf (mtl-range-len mtl-mem range)))

(defmtl ("MTLBlitCommandEncoder" "generateMipmapsForTexture:") (tex)
  (:cost :draw)
  (setf (mtlm-mipgen-count mtl) (+ (mtlm-mipgen-count mtl) 1))
  (mtl-record-blit mtl tex tex 1))

(defmtl ("MTLBlitCommandEncoder" "synchronizeResource:") (res)
  (:cost :other)
  (mtl-record-blit mtl res res 0))

(defmtl ("MTLBlitCommandEncoder" "synchronizeTexture:slice:level:") (tex slice level)
  (:cost :other)
  (mtl-record-blit mtl tex tex 0))

(defmtl ("MTLBlitCommandEncoder" "optimizeContentsForCPUAccess:") (tex)
  (:cost :other)
  (mtl-record-blit mtl tex tex 0))

(defmtl ("MTLBlitCommandEncoder" "optimizeContentsForCPUAccess:slice:level:") (tex slice level)
  (:cost :other)
  (mtl-record-blit mtl tex tex 0))

(defmtl ("MTLBlitCommandEncoder" "optimizeContentsForGPUAccess:") (tex)
  (:cost :other)
  (mtl-record-blit mtl tex tex 0))

(defmtl ("MTLBlitCommandEncoder" "optimizeContentsForGPUAccess:slice:level:") (tex slice level)
  (:cost :other)
  (mtl-record-blit mtl tex tex 0))

(defmtl ("MTLBlitCommandEncoder" "optimizeIndirectCommandBuffer:withRange:") (icb range)
  (:cost :other)
  (mtl-record-blit mtl icb icb (mtl-range-len mtl-mem range)))

(defmtl ("MTLBlitCommandEncoder" "resetCommandsInBuffer:withRange:") (icb range)
  (:cost :other)
  (mtl-record-blit mtl 0 icb (mtl-range-len mtl-mem range)))

(defmtl ("MTLBlitCommandEncoder" "getTextureAccessCounters:region:mipLevel:slice:resetCounters:countersBuffer:countersBufferOffset:")
    (tex region mip slice reset buf off)
  (:cost :other)
  (mtl-record-blit mtl tex buf 64))

(defmtl ("MTLBlitCommandEncoder" "resetTextureAccessCounters:region:mipLevel:slice:")
    (tex region mip slice)
  (:cost :other)
  (mtl-record-blit mtl 0 tex 0))

(defmtl ("MTLBlitCommandEncoder" "sampleCountersInBuffer:atSampleIndex:withBarrier:") (buf idx barrier)
  (:cost :other)
  (mtl-write-timestamp mtl idx))

(defmtl ("MTLBlitCommandEncoder" "resolveCounters:inRange:destinationBuffer:destinationOffset:")
    (buf range dst off)
  (:cost :other)
  (mtl-record-blit mtl buf dst (* (mtl-range-len mtl-mem range) 8)))

(defmtl ("MTLBlitCommandEncoder" "updateFence:") (fence)
  (:cost :other)
  (mtl-signal-fence mtl fence))

(defmtl ("MTLBlitCommandEncoder" "waitForFence:") (fence)
  (:cost :other)
  (setf (mtlm-barrier-count mtl) (+ (mtlm-barrier-count mtl) 1))
  nil)
