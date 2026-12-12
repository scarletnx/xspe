;;;; sem-device.lisp - MTLDevice creation, alignment, sparse, timestamp and capability
;;;;   query command semantics (all 90 remaining MTLDevice methods).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mtl)

;;; ---- helper for tracked MTLDevice buffers, fences and events --------------------------------------

(defun mtl-alloc-buffer (mtl len opts)
  (declare (type mtl-model mtl) (type (unsigned-byte 64) len opts))
  (let ((idx (mtlm-buf-count mtl)))
    (if (< idx 32)
        (progn
          (setf (mtlm-buf-count mtl) (+ idx 1)
                (aref (mtlm-buf-size mtl) idx) len
                (aref (mtlm-buf-opts mtl) idx) opts)
          (mtl-tag-handle #xB0 idx))
        (mtl-alloc-handle mtl #xB0))))

;;; ---- buffers, textures, heaps, tensors and acceleration structures --------------------------------

(defmtl ("MTLDevice" "newBufferWithLength:options:") (len opts)
  (:cost :other)
  (mtl-alloc-buffer mtl len opts))

(defmtl ("MTLDevice" "newBufferWithBytes:length:options:") (ptr len opts)
  (:cost :other)
  (mtl-copy-inline-bytes mtl ptr len)
  (mtl-alloc-buffer mtl len opts))

(defmtl ("MTLDevice" "newBufferWithBytesNoCopy:length:options:deallocator:") (ptr len opts dealloc)
  (:cost :other)
  (mtl-alloc-buffer mtl len opts))

(defmtl ("MTLDevice" "newBufferWithLength:options:placementSparsePageSize:") (len opts page-size)
  (:cost :other)
  (mtl-alloc-buffer mtl len opts))

(defmtl ("MTLDevice" "newSharedTextureWithDescriptor:") (desc)
  (:cost :create)
  (logior #x7E00000000
          (if (= desc 0) (mtl-alloc-handle mtl #x7E)
              (logior (ash (mtl-in desc :texture-type) 16) (mtl-in desc :pixel-format)))))

(defmtl ("MTLDevice" "newSharedTextureWithHandle:") (handle)
  (:cost :other)
  (mtl-alloc-handle mtl #x7E))

(defmtl ("MTLDevice" "newTextureWithDescriptor:iosurface:plane:") (desc surface plane)
  (:cost :other)
  (logior #x7E00000000
          (if (= desc 0) (mtl-alloc-handle mtl #x7E)
              (logior (ash (mtl-in desc :texture-type) 16) (mtl-in desc :pixel-format)))))

(defmtl ("MTLDevice" "newTextureViewPoolWithDescriptor:error:") (desc err)
  (:cost :other)
  (mtl-alloc-handle mtl #x79))

(defmtl ("MTLDevice" "newHeapWithDescriptor:") (desc)
  (:cost :other)
  (mtl-alloc-handle mtl #xAE))

(defmtl ("MTLDevice" "newTensorWithDescriptor:error:") (desc err)
  (:cost :other)
  (mtl-alloc-handle mtl #x7A))

(defmtl ("MTLDevice" "newTensorWithDescriptor:attachments:error:") (desc atts err)
  (:cost :other)
  (mtl-alloc-handle mtl #x7A))

(defmtl ("MTLDevice" "newAccelerationStructureWithSize:") (size)
  (:cost :other)
  (mtl-alloc-handle mtl #xA5))

(defmtl ("MTLDevice" "newAccelerationStructureWithDescriptor:") (desc)
  (:cost :other)
  (mtl-alloc-handle mtl #xA5))

(defmtl ("MTLDevice" "newIndirectCommandBufferWithDescriptor:maxCommandCount:options:") (desc max-cnt opts)
  (:cost :other)
  (mtl-alloc-handle mtl #x1C))

;;; ---- queues, command buffers, allocators, compilers, residency and sync ---------------------------

(defmtl ("MTLDevice" "newCommandQueue") ()
  (:cost :other)
  (mtl-alloc-handle mtl #x9E))

(defmtl ("MTLDevice" "newCommandQueueWithMaxCommandBufferCount:") (max-cnt)
  (:cost :other)
  (mtl-alloc-handle mtl #x9E))

(defmtl ("MTLDevice" "newCommandQueueWithDescriptor:") (desc)
  (:cost :other)
  (mtl-alloc-handle mtl #x9E))

(defmtl ("MTLDevice" "newMTL4CommandQueue") ()
  (:cost :other)
  (mtl-alloc-handle mtl #x94))

(defmtl ("MTLDevice" "newMTL4CommandQueueWithDescriptor:error:") (desc err)
  (:cost :other)
  (mtl-alloc-handle mtl #x94))

(defmtl ("MTLDevice" "newCommandBuffer") ()
  (:cost :other)
  (mtl-alloc-handle mtl #xCB))

(defmtl ("MTLDevice" "newCommandAllocator") ()
  (:cost :other)
  (mtl-alloc-handle mtl #xCA))

(defmtl ("MTLDevice" "newCommandAllocatorWithDescriptor:error:") (desc err)
  (:cost :other)
  (mtl-alloc-handle mtl #xCA))

(defmtl ("MTLDevice" "newCompilerWithDescriptor:error:") (desc err)
  (:cost :other)
  (mtl-alloc-handle mtl #xC0))

(defmtl ("MTLDevice" "newResidencySetWithDescriptor:error:") (desc err)
  (:cost :other)
  (mtl-alloc-handle mtl #x8E))

(defmtl ("MTLDevice" "newFence") ()
  (:cost :other)
  (let ((idx (mtlm-fence-count mtl)))
    (if (< idx 32)
        (progn
          (setf (mtlm-fence-count mtl) (+ idx 1)
                (mtlm-fence-signaled mtl)
                (logand (mtlm-fence-signaled mtl) (logxor #xFFFFFFFF (ash 1 idx))))
          (mtl-tag-handle #xFE idx))
        (mtl-alloc-handle mtl #xFE))))

(defmtl ("MTLDevice" "newEvent") ()
  (:cost :other)
  (let ((idx (mtlm-event-count mtl)))
    (if (< idx 32)
        (progn
          (setf (mtlm-event-count mtl) (+ idx 1)
                (aref (mtlm-event-value mtl) idx) 0)
          (mtl-tag-handle #xE7 idx))
        (mtl-alloc-handle mtl #xE7))))

(defmtl ("MTLDevice" "newSharedEvent") ()
  (:cost :other)
  (let ((idx (mtlm-event-count mtl)))
    (if (< idx 32)
        (progn
          (setf (mtlm-event-count mtl) (+ idx 1)
                (aref (mtlm-event-value mtl) idx) 0)
          (mtl-tag-handle #xE7 idx))
        (mtl-alloc-handle mtl #xE7))))

(defmtl ("MTLDevice" "newSharedEventWithHandle:") (handle)
  (:cost :other)
  (let ((idx (mtlm-event-count mtl)))
    (if (< idx 32)
        (progn
          (setf (mtlm-event-count mtl) (+ idx 1)
                (aref (mtlm-event-value mtl) idx) 0)
          (mtl-tag-handle #xE7 idx))
        (mtl-alloc-handle mtl #xE7))))

(defmtl ("MTLDevice" "newCounterHeapWithDescriptor:error:") (desc err)
  (:cost :other)
  (mtl-alloc-handle mtl #x09))

(defmtl ("MTLDevice" "newCounterSampleBufferWithDescriptor:error:") (desc err)
  (:cost :other)
  (mtl-alloc-handle mtl #x09))

;;; ---- libraries, pipelines, archives, IO, argument encoders and misc objects -----------------------

(defmtl ("MTLDevice" "newDefaultLibrary") ()
  (:cost :create)
  (mtl-alloc-handle mtl #x51))

(defmtl ("MTLDevice" "newDefaultLibraryWithBundle:error:") (bundle err)
  (:cost :create)
  (mtl-alloc-handle mtl #x51))

(defmtl ("MTLDevice" "newLibraryWithFile:error:") (path err)
  (:cost :create)
  (mtl-alloc-handle mtl #x51))

(defmtl ("MTLDevice" "newLibraryWithURL:error:") (url err)
  (:cost :create)
  (mtl-alloc-handle mtl #x51))

(defmtl ("MTLDevice" "newLibraryWithSource:options:error:") (src opts err)
  (:cost :create)
  (mtl-alloc-handle mtl #x51))

(defmtl ("MTLDevice" "newLibraryWithSource:options:completionHandler:") (src opts handler)
  (:cost :create)
  (mtl-alloc-handle mtl #x51)
  nil)

(defmtl ("MTLDevice" "newLibraryWithStitchedDescriptor:error:") (desc err)
  (:cost :create)
  (mtl-alloc-handle mtl #x51))

(defmtl ("MTLDevice" "newLibraryWithStitchedDescriptor:completionHandler:") (desc handler)
  (:cost :create)
  (mtl-alloc-handle mtl #x51)
  nil)

(defmtl ("MTLDevice" "newDynamicLibrary:error:") (lib err)
  (:cost :create)
  (mtl-alloc-handle mtl #x52))

(defmtl ("MTLDevice" "newDynamicLibraryWithURL:error:") (url err)
  (:cost :create)
  (mtl-alloc-handle mtl #x52))

(defmtl ("MTLDevice" "newBinaryArchiveWithDescriptor:error:") (desc err)
  (:cost :other)
  (mtl-alloc-handle mtl #xBA))

(defmtl ("MTLDevice" "newArchiveWithURL:error:") (url err)
  (:cost :other)
  (mtl-alloc-handle mtl #xBA))

(defmtl ("MTLDevice" "newPipelineDataSetSerializerWithDescriptor:") (desc)
  (:cost :other)
  (mtl-alloc-handle mtl #x95))

(defmtl ("MTLDevice" "newRenderPipelineStateWithDescriptor:options:reflection:error:") (desc opts refl err)
  (:cost :create)
  (mtl-pipeline-bake mtl desc))

(defmtl ("MTLDevice" "newRenderPipelineStateWithDescriptor:completionHandler:") (desc handler)
  (:cost :create)
  (mtl-pipeline-bake mtl desc)
  nil)

(defmtl ("MTLDevice" "newRenderPipelineStateWithDescriptor:options:completionHandler:") (desc opts handler)
  (:cost :create)
  (mtl-pipeline-bake mtl desc)
  nil)

(defmtl ("MTLDevice" "newRenderPipelineStateWithTileDescriptor:options:reflection:error:") (desc opts refl err)
  (:cost :create)
  (mtl-alloc-handle mtl #x97))

(defmtl ("MTLDevice" "newRenderPipelineStateWithTileDescriptor:options:completionHandler:") (desc opts handler)
  (:cost :create)
  (mtl-alloc-handle mtl #x97)
  nil)

(defmtl ("MTLDevice" "newRenderPipelineStateWithMeshDescriptor:options:reflection:error:") (desc opts refl err)
  (:cost :create)
  (mtl-alloc-handle mtl #x98))

(defmtl ("MTLDevice" "newRenderPipelineStateWithMeshDescriptor:options:completionHandler:") (desc opts handler)
  (:cost :create)
  (mtl-alloc-handle mtl #x98)
  nil)

(defmtl ("MTLDevice" "newComputePipelineStateWithFunction:error:") (fn err)
  (:cost :create)
  (let ((idx (mtlm-compute-pipe-count mtl)))
    (setf (mtlm-compute-pipe-count mtl) (ldb (byte 8 0) (+ idx 1)))
    (mtl-tag-handle #xC9 idx)))

(defmtl ("MTLDevice" "newComputePipelineStateWithFunction:options:reflection:error:") (fn opts refl err)
  (:cost :create)
  (let ((idx (mtlm-compute-pipe-count mtl)))
    (setf (mtlm-compute-pipe-count mtl) (ldb (byte 8 0) (+ idx 1)))
    (mtl-tag-handle #xC9 idx)))

(defmtl ("MTLDevice" "newComputePipelineStateWithFunction:completionHandler:") (fn handler)
  (:cost :create)
  (setf (mtlm-compute-pipe-count mtl) (ldb (byte 8 0) (+ (mtlm-compute-pipe-count mtl) 1)))
  nil)

(defmtl ("MTLDevice" "newComputePipelineStateWithFunction:options:completionHandler:") (fn opts handler)
  (:cost :create)
  (setf (mtlm-compute-pipe-count mtl) (ldb (byte 8 0) (+ (mtlm-compute-pipe-count mtl) 1)))
  nil)

(defmtl ("MTLDevice" "newComputePipelineStateWithDescriptor:options:reflection:error:") (desc opts refl err)
  (:cost :create)
  (let ((idx (mtlm-compute-pipe-count mtl)))
    (setf (mtlm-compute-pipe-count mtl) (ldb (byte 8 0) (+ idx 1)))
    (mtl-tag-handle #xC9 idx)))

(defmtl ("MTLDevice" "newComputePipelineStateWithDescriptor:options:completionHandler:") (desc opts handler)
  (:cost :create)
  (setf (mtlm-compute-pipe-count mtl) (ldb (byte 8 0) (+ (mtlm-compute-pipe-count mtl) 1)))
  nil)

(defmtl ("MTLDevice" "functionHandleWithFunction:") (fn)
  (:cost :other)
  (logior #xF100000000 (ldb (byte 32 0) fn)))

(defmtl ("MTLDevice" "functionHandleWithBinaryFunction:") (fn)
  (:cost :other)
  (logior #xF200000000 (ldb (byte 32 0) fn)))

(defmtl ("MTLDevice" "newArgumentEncoderWithArguments:") (args)
  (:cost :other)
  (mtl-alloc-handle mtl #xAE))

(defmtl ("MTLDevice" "newArgumentEncoderWithBufferBinding:") (binding)
  (:cost :other)
  (mtl-alloc-handle mtl #xAE))

(defmtl ("MTLDevice" "newRasterizationRateMapWithDescriptor:") (desc)
  (:cost :other)
  (mtl-alloc-handle mtl #x88))

(defmtl ("MTLDevice" "newLogStateWithDescriptor:error:") (desc err)
  (:cost :other)
  (mtl-alloc-handle mtl #x10))

(defmtl ("MTLDevice" "newIOCommandQueueWithDescriptor:error:") (desc err)
  (:cost :other)
  (mtl-alloc-handle mtl #x10))

(defmtl ("MTLDevice" "newIOFileHandleWithURL:error:") (url err)
  (:cost :other)
  (mtl-alloc-handle mtl #x1F))

(defmtl ("MTLDevice" "newIOFileHandleWithURL:compressionMethod:error:") (url method err)
  (:cost :other)
  (mtl-alloc-handle mtl #x1F))

(defmtl ("MTLDevice" "newIOHandleWithURL:error:") (url err)
  (:cost :other)
  (mtl-alloc-handle mtl #x1F))

(defmtl ("MTLDevice" "newIOHandleWithURL:compressionMethod:error:") (url method err)
  (:cost :other)
  (mtl-alloc-handle mtl #x1F))

;;; ---- size, alignment, sparse, timestamp and capability queries ------------------------------------

(defmtl ("MTLDevice" "heapBufferSizeAndAlignWithLength:options:") (len opts)
  (:cost :other)
  (max 256 (* 256 (floor (+ len 255) 256))))

(defmtl ("MTLDevice" "heapTextureSizeAndAlignWithDescriptor:") (desc)
  (:cost :other)
  4096)

(defmtl ("MTLDevice" "heapAccelerationStructureSizeAndAlignWithSize:") (size)
  (:cost :other)
  (max 256 (* 256 (floor (+ size 255) 256))))

(defmtl ("MTLDevice" "heapAccelerationStructureSizeAndAlignWithDescriptor:") (desc)
  (:cost :other)
  4096)

(defmtl ("MTLDevice" "accelerationStructureSizesWithDescriptor:") (desc)
  (:cost :other)
  4096)

(defmtl ("MTLDevice" "tensorSizeAndAlignWithDescriptor:") (desc)
  (:cost :other)
  4096)

(defmtl ("MTLDevice" "minimumLinearTextureAlignmentForPixelFormat:") (fmt)
  (:cost :other)
  256)

(defmtl ("MTLDevice" "minimumTextureBufferAlignmentForPixelFormat:") (fmt)
  (:cost :other)
  256)

(defmtl ("MTLDevice" "sizeOfCounterHeapEntry:") (ctype)
  (:cost :other)
  8)

(defmtl ("MTLDevice" "sparseTileSizeInBytesForSparsePageSize:") (page-size)
  (:cost :other)
  16384)

(defmtl ("MTLDevice" "sparseTileSizeWithTextureType:pixelFormat:sampleCount:") (ttype fmt samples)
  (:cost :other)
  64)

(defmtl ("MTLDevice" "sparseTileSizeWithTextureType:pixelFormat:sampleCount:sparsePageSize:")
    (ttype fmt samples page-size)
  (:cost :other)
  64)

(defmtl ("MTLDevice" "convertSparsePixelRegions:toTileRegions:withTileSize:alignmentMode:numRegions:")
    (pix-regs tile-regs tile-sz mode num)
  (:cost :other)
  (when (and (/= pix-regs 0) (/= tile-regs 0) (/= tile-sz 0))
    (let ((tw (max 1 (mtl-in tile-sz :width)))
          (th (max 1 (mtl-in tile-sz :height)))
          (td (max 1 (mtl-in tile-sz :depth))))
      (dotimes (i num)
        (let ((p (mtl-elt MTLRegion pix-regs i))
              (treg (mtl-elt MTLRegion tile-regs i)))
          (mtl-set mtl-mem MTLRegion treg
                   :origin.x (floor (mtl-read mtl-mem MTLRegion p :origin.x) tw)
                   :origin.y (floor (mtl-read mtl-mem MTLRegion p :origin.y) th)
                   :origin.z (floor (mtl-read mtl-mem MTLRegion p :origin.z) td)
                   :size.width (floor (+ (mtl-read mtl-mem MTLRegion p :size.width) (- tw 1)) tw)
                   :size.height (floor (+ (mtl-read mtl-mem MTLRegion p :size.height) (- th 1)) th)
                   :size.depth (floor (+ (mtl-read mtl-mem MTLRegion p :size.depth) (- td 1)) td))))))
  nil)

(defmtl ("MTLDevice" "convertSparseTileRegions:toPixelRegions:withTileSize:numRegions:")
    (tile-regs pix-regs tile-sz num)
  (:cost :other)
  (when (and (/= tile-regs 0) (/= pix-regs 0) (/= tile-sz 0))
    (let ((tw (max 1 (mtl-in tile-sz :width)))
          (th (max 1 (mtl-in tile-sz :height)))
          (td (max 1 (mtl-in tile-sz :depth))))
      (dotimes (i num)
        (let ((treg (mtl-elt MTLRegion tile-regs i))
              (p (mtl-elt MTLRegion pix-regs i)))
          (mtl-set mtl-mem MTLRegion p
                   :origin.x (* (mtl-read mtl-mem MTLRegion treg :origin.x) tw)
                   :origin.y (* (mtl-read mtl-mem MTLRegion treg :origin.y) th)
                   :origin.z (* (mtl-read mtl-mem MTLRegion treg :origin.z) td)
                   :size.width (* (mtl-read mtl-mem MTLRegion treg :size.width) tw)
                   :size.height (* (mtl-read mtl-mem MTLRegion treg :size.height) th)
                   :size.depth (* (mtl-read mtl-mem MTLRegion treg :size.depth) td))))))
  nil)

(defmtl ("MTLDevice" "getDefaultSamplePositions:count:") (positions count)
  (:cost :other)
  (when (/= positions 0)
    (cond ((= count 1)
           (mtl-set mtl-mem MTLSamplePosition positions :x 0.5 :y 0.5))
          ((= count 2)
           (mtl-set mtl-mem MTLSamplePosition (mtl-elt MTLSamplePosition positions 0) :x 0.25 :y 0.25)
           (mtl-set mtl-mem MTLSamplePosition (mtl-elt MTLSamplePosition positions 1) :x 0.75 :y 0.75))
          (t
           (dotimes (i count)
             (mtl-set mtl-mem MTLSamplePosition (mtl-elt MTLSamplePosition positions i) :x 0.5 :y 0.5)))))
  nil)

(defmtl ("MTLDevice" "queryTimestampFrequency") ()
  (:cost :other)
  1000000000)

(defmtl ("MTLDevice" "sampleTimestamps:gpuTimestamp:") (cpu-ts gpu-ts)
  (:cost :other)
  (let ((ts (+ (mtlm-timestamp-counter mtl) 1)))
    (setf (mtlm-timestamp-counter mtl) ts)
    (when (/= cpu-ts 0) (mtl-set mtl-mem "uint64_t" cpu-ts ts))
    (when (/= gpu-ts 0) (mtl-set mtl-mem "uint64_t" gpu-ts ts)))
  nil)

(defmtl ("MTLDevice" "supportsFamily:") (family)
  (:cost :other)
  (if (or (<= family (mtl-value MTLGPUFamilyApple7))
          (= family (mtl-value MTLGPUFamilyCommon1))
          (= family (mtl-value MTLGPUFamilyCommon2))
          (= family (mtl-value MTLGPUFamilyCommon3))
          (= family (mtl-value MTLGPUFamilyMetal3))
          (= family (mtl-value MTLGPUFamilyMetal4)))
      1 0))

(defmtl ("MTLDevice" "supportsFeatureSet:") (fset)
  (:cost :other)
  1)

(defmtl ("MTLDevice" "supportsTextureSampleCount:") (samples)
  (:cost :other)
  (if (or (= samples 1) (= samples 2) (= samples 4)) 1 0))

(defmtl ("MTLDevice" "supportsVertexAmplificationCount:") (count)
  (:cost :other)
  (if (and (>= count 1) (<= count 2)) 1 0))

(defmtl ("MTLDevice" "supportsRasterizationRateMapWithLayerCount:") (layers)
  (:cost :other)
  (if (and (>= layers 1) (<= layers 8)) 1 0))

(defmtl ("MTLDevice" "supportsCounterSampling:") (point)
  (:cost :other)
  1)
