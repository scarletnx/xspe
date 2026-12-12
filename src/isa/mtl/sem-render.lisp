;;;; sem-render.lisp - Metal 3 MTLRenderCommandEncoder command semantics (all 129 methods).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mtl)

;;; ---- dynamic raster / viewport / depth-stencil / blend / store-action state -----------------------

(defmtl ("MTLRenderCommandEncoder" "setViewport:") (vp)
  (:cost :dynamic)
  (setf (gs viewport count) 1
        (gs viewport 0 x) (float (mtl-in vp :origin-x) 1.0)
        (gs viewport 0 y) (float (mtl-in vp :origin-y) 1.0)
        (gs viewport 0 width) (float (mtl-in vp :width) 1.0)
        (gs viewport 0 height) (float (mtl-in vp :height) 1.0)
        (gs viewport 0 min-depth) (float (mtl-in vp :znear) 1.0)
        (gs viewport 0 max-depth) (float (mtl-in vp :zfar) 1.0)))

(defmtl ("MTLRenderCommandEncoder" "setViewports:count:") (vps count)
  (:cost :dynamic)
  (setf (gs viewport count) (ldb (byte 8 0) count))
  (dotimes (i count)
    (setf (gs viewport i x) (float (mtl-in vps i :origin-x) 1.0)
          (gs viewport i y) (float (mtl-in vps i :origin-y) 1.0)
          (gs viewport i width) (float (mtl-in vps i :width) 1.0)
          (gs viewport i height) (float (mtl-in vps i :height) 1.0)
          (gs viewport i min-depth) (float (mtl-in vps i :znear) 1.0)
          (gs viewport i max-depth) (float (mtl-in vps i :zfar) 1.0))))

(defmtl ("MTLRenderCommandEncoder" "setScissorRect:") (rect)
  (:cost :dynamic)
  (setf (gs scissor count) 1
        (gs scissor 0 x) (ldb (byte 32 0) (mtl-in rect :x))
        (gs scissor 0 y) (ldb (byte 32 0) (mtl-in rect :y))
        (gs scissor 0 width) (ldb (byte 32 0) (mtl-in rect :width))
        (gs scissor 0 height) (ldb (byte 32 0) (mtl-in rect :height))))

(defmtl ("MTLRenderCommandEncoder" "setScissorRects:count:") (rects count)
  (:cost :dynamic)
  (setf (gs scissor count) (ldb (byte 8 0) count))
  (dotimes (i count)
    (setf (gs scissor i x) (ldb (byte 32 0) (mtl-in rects i :x))
          (gs scissor i y) (ldb (byte 32 0) (mtl-in rects i :y))
          (gs scissor i width) (ldb (byte 32 0) (mtl-in rects i :width))
          (gs scissor i height) (ldb (byte 32 0) (mtl-in rects i :height)))))

(defmtl ("MTLRenderCommandEncoder" "setCullMode:") (mode)
  (:cost :dynamic)
  (setf (gs raster cull-mode) (mtl->gfx cull-mode mode)))

(defmtl ("MTLRenderCommandEncoder" "setFrontFacingWinding:") (winding)
  (:cost :dynamic)
  (setf (gs raster front-face) (mtl->gfx front-face winding)))

(defmtl ("MTLRenderCommandEncoder" "setTriangleFillMode:") (mode)
  (:cost :dynamic)
  (let ((m (mtl->gfx polygon-mode mode)))
    (setf (gs raster polygon-mode-front) m
          (gs raster polygon-mode-back) m)))

(defmtl ("MTLRenderCommandEncoder" "setDepthClipMode:") (mode)
  (:cost :dynamic)
  (let ((clamp (if (= mode (mtl-value MTLDepthClipModeClamp)) 1 0)))
    (setf (gs raster depth-clamp) clamp
          (gs raster depth-clip) (- 1 clamp))))

(defmtl ("MTLRenderCommandEncoder" "setDepthBias:slopeScale:clamp:") (bias slope clamp)
  (:cost :dynamic)
  (setf (gs depth-bias enable) (if (and (= bias 0.0) (= slope 0.0)) 0 1)
        (gs depth-bias constant) bias
        (gs depth-bias slope) slope
        (gs depth-bias clamp) clamp))

(defmtl ("MTLRenderCommandEncoder" "setDepthTestMinBound:maxBound:") (min-bound max-bound)
  (:cost :dynamic)
  (setf (gs depth bounds-test) 1
        (gs depth bounds-min) min-bound
        (gs depth bounds-max) max-bound))

(defmtl ("MTLRenderCommandEncoder" "setBlendColorRed:green:blue:alpha:") (r g b a)
  (:cost :dynamic)
  (setf (gs blend-constant r) r
        (gs blend-constant g) g
        (gs blend-constant b) b
        (gs blend-constant a) a))

(defmtl ("MTLRenderCommandEncoder" "setStencilReferenceValue:") (ref)
  (:cost :dynamic)
  (setf (gs stencil-face 0 reference) ref
        (gs stencil-face 1 reference) ref))

(defmtl ("MTLRenderCommandEncoder" "setStencilFrontReferenceValue:backReferenceValue:") (front-ref back-ref)
  (:cost :dynamic)
  (setf (gs stencil-face 0 reference) front-ref
        (gs stencil-face 1 reference) back-ref))

(defmtl ("MTLRenderCommandEncoder" "setColorStoreAction:atIndex:") (action index)
  (:cost :dynamic)
  (when (< index 8)
    (setf (aref (mtlm-color-store-actions mtl) index) (ldb (byte 8 0) action)))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setColorStoreActionOptions:atIndex:") (opts index)
  (:cost :dynamic)
  (when (< index 8)
    (setf (aref (mtlm-color-store-options mtl) index) (ldb (byte 8 0) opts)))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setDepthStoreAction:") (action)
  (:cost :dynamic)
  (setf (mtlm-depth-store-action mtl) (ldb (byte 8 0) action))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setDepthStoreActionOptions:") (opts)
  (:cost :dynamic)
  (setf (mtlm-depth-store-options mtl) (ldb (byte 8 0) opts))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setStencilStoreAction:") (action)
  (:cost :dynamic)
  (setf (mtlm-stencil-store-action mtl) (ldb (byte 8 0) action))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setStencilStoreActionOptions:") (opts)
  (:cost :dynamic)
  (setf (mtlm-stencil-store-options mtl) (ldb (byte 8 0) opts))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setColorAttachmentMap:") (mapping)
  (:cost :dynamic)
  (setf (mtlm-color-att-map mtl) mapping)
  nil)

(defmtl ("MTLRenderCommandEncoder" "setVisibilityResultMode:offset:") (mode offset)
  (:cost :dynamic)
  (setf (mtlm-visibility-mode mtl) (ldb (byte 32 0) mode)
        (mtlm-visibility-offset mtl) offset)
  nil)

(defmtl ("MTLRenderCommandEncoder" "setVertexAmplificationCount:viewMappings:") (count mappings)
  (:cost :dynamic)
  (setf (mtlm-vamp-count mtl) (ldb (byte 32 0) count))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setTessellationFactorBuffer:offset:instanceStride:") (buf off stride)
  (:cost :bind)
  (setf (mtlm-tess-factor-buf mtl) buf
        (mtlm-tess-factor-off mtl) off
        (mtlm-tess-factor-stride mtl) stride)
  nil)

(defmtl ("MTLRenderCommandEncoder" "setTessellationFactorScale:") (scale)
  (:cost :dynamic)
  (setf (mtlm-tess-factor-scale mtl) scale)
  nil)

(defmtl ("MTLRenderCommandEncoder" "setThreadgroupMemoryLength:offset:atIndex:") (len off index)
  (:cost :dynamic)
  (when (< index 16)
    (setf (aref (mtlm-tg-mem-len mtl) index) len))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setObjectThreadgroupMemoryLength:atIndex:") (len index)
  (:cost :dynamic)
  (when (< index 16)
    (setf (aref (mtlm-obj-tg-mem-len mtl) index) len))
  nil)

;;; ---- pipeline and depth-stencil state objects -----------------------------------------------------

(defmtl ("MTLRenderCommandEncoder" "setRenderPipelineState:") (pipeline)
  (:cost :pipeline)
  (setf (gs pipeline handle) pipeline)
  (mtl-pipeline-apply mtl pipeline))

(defmtl ("MTLRenderCommandEncoder" "setDepthStencilState:") (ds)
  (:cost :depth-stencil)
  (setf (mtlm-ds-handle mtl) ds)
  (mtl-depth-stencil-apply mtl ds))

;;; ---- draw, patch, mesh, tile and ICB commands -----------------------------------------------------

(defmtl ("MTLRenderCommandEncoder" "drawPrimitives:vertexStart:vertexCount:") (ptype vstart vcount)
  (:cost :draw)
  (setf (gs primitive topology) (mtl->gfx topology ptype))
  (gfx-draw gfx (gfx-code draw-kind direct) (ldb (byte 32 0) vcount) 1 (ldb (byte 32 0) vstart) 0 0))

(defmtl ("MTLRenderCommandEncoder" "drawPrimitives:vertexStart:vertexCount:instanceCount:")
    (ptype vstart vcount icount)
  (:cost :draw)
  (setf (gs primitive topology) (mtl->gfx topology ptype))
  (gfx-draw gfx (gfx-code draw-kind direct)
            (ldb (byte 32 0) vcount) (ldb (byte 32 0) icount) (ldb (byte 32 0) vstart) 0 0))

(defmtl ("MTLRenderCommandEncoder" "drawPrimitives:vertexStart:vertexCount:instanceCount:baseInstance:")
    (ptype vstart vcount icount base-inst)
  (:cost :draw)
  (setf (gs primitive topology) (mtl->gfx topology ptype))
  (gfx-draw gfx (gfx-code draw-kind direct)
            (ldb (byte 32 0) vcount) (ldb (byte 32 0) icount)
            (ldb (byte 32 0) vstart) 0 (ldb (byte 32 0) base-inst)))

(defmtl ("MTLRenderCommandEncoder" "drawPrimitives:indirectBuffer:indirectBufferOffset:") (ptype ibuf off)
  (:cost :draw)
  (setf (gs primitive topology) (mtl->gfx topology ptype))
  (gfx-draw-indirect gfx (gfx-code draw-kind indirect) ibuf off 1 16))

(defmtl ("MTLRenderCommandEncoder" "drawIndexedPrimitives:indexCount:indexType:indexBuffer:indexBufferOffset:")
    (ptype icount itype ibuf ioff)
  (:cost :draw)
  (setf (gs primitive topology) (mtl->gfx topology ptype)
        (gs index buffer) ibuf
        (gs index offset) ioff
        (gs index size) 0
        (gs index type) (mtl->gfx index-type itype))
  (gfx-draw gfx (gfx-code draw-kind indexed) (ldb (byte 32 0) icount) 1 0 0 0))

(defmtl ("MTLRenderCommandEncoder"
         "drawIndexedPrimitives:indexCount:indexType:indexBuffer:indexBufferOffset:instanceCount:")
    (ptype icount itype ibuf ioff inst-count)
  (:cost :draw)
  (setf (gs primitive topology) (mtl->gfx topology ptype)
        (gs index buffer) ibuf
        (gs index offset) ioff
        (gs index size) 0
        (gs index type) (mtl->gfx index-type itype))
  (gfx-draw gfx (gfx-code draw-kind indexed) (ldb (byte 32 0) icount) (ldb (byte 32 0) inst-count) 0 0 0))

(defmtl ("MTLRenderCommandEncoder"
         "drawIndexedPrimitives:indexCount:indexType:indexBuffer:indexBufferOffset:instanceCount:baseVertex:baseInstance:")
    (ptype icount itype ibuf ioff inst-count base-vtx base-inst)
  (:cost :draw)
  (setf (gs primitive topology) (mtl->gfx topology ptype)
        (gs index buffer) ibuf
        (gs index offset) ioff
        (gs index size) 0
        (gs index type) (mtl->gfx index-type itype))
  (gfx-draw gfx (gfx-code draw-kind indexed)
            (ldb (byte 32 0) icount) (ldb (byte 32 0) inst-count)
            0 (sext 32 base-vtx) (ldb (byte 32 0) base-inst)))

(defmtl ("MTLRenderCommandEncoder"
         "drawIndexedPrimitives:indexType:indexBuffer:indexBufferOffset:indirectBuffer:indirectBufferOffset:")
    (ptype itype ibuf ioff indirect-buf indirect-off)
  (:cost :draw)
  (setf (gs primitive topology) (mtl->gfx topology ptype)
        (gs index buffer) ibuf
        (gs index offset) ioff
        (gs index size) 0
        (gs index type) (mtl->gfx index-type itype))
  (gfx-draw-indirect gfx (gfx-code draw-kind indexed-indirect) indirect-buf indirect-off 1 20))

(defmtl ("MTLRenderCommandEncoder"
         "drawPatches:patchStart:patchCount:patchIndexBuffer:patchIndexBufferOffset:instanceCount:baseInstance:")
    (ctrl-pts pstart pcount pbuf poff icount base-inst)
  (:cost :draw)
  (setf (gs primitive topology) (gfx-code topology patch-list)
        (gs primitive patch-points) (ldb (byte 8 0) ctrl-pts))
  (gfx-draw gfx (gfx-code draw-kind direct)
            (ldb (byte 32 0) pcount) (ldb (byte 32 0) icount)
            (ldb (byte 32 0) pstart) 0 (ldb (byte 32 0) base-inst)))

(defmtl ("MTLRenderCommandEncoder"
         "drawPatches:patchIndexBuffer:patchIndexBufferOffset:indirectBuffer:indirectBufferOffset:")
    (ctrl-pts pbuf poff ibuf ioff)
  (:cost :draw)
  (setf (gs primitive topology) (gfx-code topology patch-list)
        (gs primitive patch-points) (ldb (byte 8 0) ctrl-pts))
  (gfx-draw-indirect gfx (gfx-code draw-kind indirect) ibuf ioff 1 16))

(defmtl ("MTLRenderCommandEncoder"
         "drawIndexedPatches:patchStart:patchCount:patchIndexBuffer:patchIndexBufferOffset:controlPointIndexBuffer:controlPointIndexBufferOffset:instanceCount:baseInstance:")
    (ctrl-pts pstart pcount pbuf poff cpbuf cpoff icount base-inst)
  (:cost :draw)
  (setf (gs primitive topology) (gfx-code topology patch-list)
        (gs primitive patch-points) (ldb (byte 8 0) ctrl-pts)
        (gs index buffer) cpbuf
        (gs index offset) cpoff)
  (gfx-draw gfx (gfx-code draw-kind indexed)
            (ldb (byte 32 0) pcount) (ldb (byte 32 0) icount)
            (ldb (byte 32 0) pstart) 0 (ldb (byte 32 0) base-inst)))

(defmtl ("MTLRenderCommandEncoder"
         "drawIndexedPatches:patchIndexBuffer:patchIndexBufferOffset:controlPointIndexBuffer:controlPointIndexBufferOffset:indirectBuffer:indirectBufferOffset:")
    (ctrl-pts pbuf poff cpbuf cpoff ibuf ioff)
  (:cost :draw)
  (setf (gs primitive topology) (gfx-code topology patch-list)
        (gs primitive patch-points) (ldb (byte 8 0) ctrl-pts)
        (gs index buffer) cpbuf
        (gs index offset) cpoff)
  (gfx-draw-indirect gfx (gfx-code draw-kind indexed-indirect) ibuf ioff 1 16))

(defmtl ("MTLRenderCommandEncoder" "drawMeshThreadgroups:threadsPerObjectThreadgroup:threadsPerMeshThreadgroup:")
    (grid obj-tpt mesh-tpt)
  (:cost :draw)
  (setf (mtlm-mesh-draw-serial mtl) (+ (mtlm-mesh-draw-serial mtl) 1))
  (when (/= grid 0)
    (setf (mtlm-dispatch-x mtl) (ldb (byte 32 0) (mtl-in grid :width))
          (mtlm-dispatch-y mtl) (ldb (byte 32 0) (mtl-in grid :height))
          (mtlm-dispatch-z mtl) (ldb (byte 32 0) (mtl-in grid :depth))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "drawMeshThreads:threadsPerObjectThreadgroup:threadsPerMeshThreadgroup:")
    (grid obj-tpt mesh-tpt)
  (:cost :draw)
  (setf (mtlm-mesh-draw-serial mtl) (+ (mtlm-mesh-draw-serial mtl) 1))
  (when (/= grid 0)
    (setf (mtlm-dispatch-x mtl) (ldb (byte 32 0) (mtl-in grid :width))
          (mtlm-dispatch-y mtl) (ldb (byte 32 0) (mtl-in grid :height))
          (mtlm-dispatch-z mtl) (ldb (byte 32 0) (mtl-in grid :depth))))
  nil)

(defmtl ("MTLRenderCommandEncoder"
         "drawMeshThreadgroupsWithIndirectBuffer:indirectBufferOffset:threadsPerObjectThreadgroup:threadsPerMeshThreadgroup:")
    (ibuf ioff obj-tpt mesh-tpt)
  (:cost :draw)
  (setf (mtlm-mesh-draw-serial mtl) (+ (mtlm-mesh-draw-serial mtl) 1)
        (mtlm-dispatch-indirect-buf mtl) ibuf
        (mtlm-dispatch-indirect-off mtl) ioff)
  nil)

(defmtl ("MTLRenderCommandEncoder" "dispatchThreadsPerTile:") (tpt)
  (:cost :draw)
  (setf (mtlm-tile-dispatch-serial mtl) (+ (mtlm-tile-dispatch-serial mtl) 1))
  (when (/= tpt 0)
    (setf (mtlm-tpt-x mtl) (ldb (byte 32 0) (mtl-in tpt :width))
          (mtlm-tpt-y mtl) (ldb (byte 32 0) (mtl-in tpt :height))
          (mtlm-tpt-z mtl) (ldb (byte 32 0) (mtl-in tpt :depth))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "executeCommandsInBuffer:withRange:") (icb range)
  (:cost :draw)
  (setf (mtlm-icb-exec-count mtl) (+ (mtlm-icb-exec-count mtl) (ldb (byte 32 0) (max 1 (mtl-range-len mtl-mem range)))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "executeCommandsInBuffer:indirectBuffer:indirectBufferOffset:")
    (icb range-buf off)
  (:cost :draw)
  (setf (mtlm-icb-exec-count mtl) (+ (mtlm-icb-exec-count mtl) 1)
        (mtlm-dispatch-indirect-buf mtl) range-buf
        (mtlm-dispatch-indirect-off mtl) off)
  nil)

;;; ---- vertex stage bindings ------------------------------------------------------------------------

(defmtl ("MTLRenderCommandEncoder" "setVertexBuffer:offset:atIndex:") (buf off index)
  (:cost :bind)
  (when (< index 16)
    (setf (gs vertex-buffer index buffer) buf
          (gs vertex-buffer index offset) off
          (gs vertex-buffer index size) 0)))

(defmtl ("MTLRenderCommandEncoder" "setVertexBuffer:offset:attributeStride:atIndex:") (buf off stride index)
  (:cost :bind)
  (when (< index 16)
    (setf (gs vertex-buffer index buffer) buf
          (gs vertex-buffer index offset) off
          (gs vertex-buffer index size) 0
          (gs vertex-binding index stride) (ldb (byte 32 0) stride))))

(defmtl ("MTLRenderCommandEncoder" "setVertexBufferOffset:atIndex:") (off index)
  (:cost :bind)
  (when (< index 16)
    (setf (gs vertex-buffer index offset) off)))

(defmtl ("MTLRenderCommandEncoder" "setVertexBufferOffset:attributeStride:atIndex:") (off stride index)
  (:cost :bind)
  (when (< index 16)
    (setf (gs vertex-buffer index offset) off
          (gs vertex-binding index stride) (ldb (byte 32 0) stride))))

(defmtl ("MTLRenderCommandEncoder" "setVertexBuffers:offsets:withRange:") (bufs offs range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range))
        (len (mtl-range-len mtl-mem range)))
    (when (and (/= bufs 0) (/= offs 0))
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (gs vertex-buffer slot buffer) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" bufs i))
                  (gs vertex-buffer slot offset) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" offs i))
                  (gs vertex-buffer slot size) 0)))))))

(defmtl ("MTLRenderCommandEncoder" "setVertexBuffers:offsets:attributeStrides:withRange:")
    (bufs offs strides range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range))
        (len (mtl-range-len mtl-mem range)))
    (when (and (/= bufs 0) (/= offs 0))
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (gs vertex-buffer slot buffer) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" bufs i))
                  (gs vertex-buffer slot offset) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" offs i))
                  (gs vertex-buffer slot size) 0)
            (when (/= strides 0)
              (setf (gs vertex-binding slot stride)
                    (ldb (byte 32 0) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" strides i)))))))))))

(defmtl ("MTLRenderCommandEncoder" "setVertexBytes:length:atIndex:") (bytes len index)
  (:cost :bind)
  (mtl-copy-inline-bytes mtl bytes len)
  (when (< index 16)
    (setf (gs vertex-buffer index buffer) bytes
          (gs vertex-buffer index offset) 0
          (gs vertex-buffer index size) len)))

(defmtl ("MTLRenderCommandEncoder" "setVertexBytes:length:attributeStride:atIndex:") (bytes len stride index)
  (:cost :bind)
  (mtl-copy-inline-bytes mtl bytes len)
  (when (< index 16)
    (setf (gs vertex-buffer index buffer) bytes
          (gs vertex-buffer index offset) 0
          (gs vertex-buffer index size) len
          (gs vertex-binding index stride) (ldb (byte 32 0) stride))))

(defmtl ("MTLRenderCommandEncoder" "setVertexTexture:atIndex:") (tex index)
  (:cost :bind)
  (when (< index 16)
    (setf (aref (mtlm-vtx-tex mtl) index) tex))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setVertexTextures:withRange:") (texs range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range))
        (len (mtl-range-len mtl-mem range)))
    (when (/= texs 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-vtx-tex mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" texs i))))))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setVertexSamplerState:atIndex:") (smp index)
  (:cost :bind)
  (when (< index 16)
    (setf (aref (mtlm-vtx-smp mtl) index) smp))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setVertexSamplerState:lodMinClamp:lodMaxClamp:atIndex:")
    (smp min-lod max-lod index)
  (:cost :bind)
  (when (< index 16)
    (setf (aref (mtlm-vtx-smp mtl) index) smp))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setVertexSamplerStates:withRange:") (smps range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range))
        (len (mtl-range-len mtl-mem range)))
    (when (/= smps 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-vtx-smp mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" smps i))))))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setVertexSamplerStates:lodMinClamps:lodMaxClamps:withRange:")
    (smps min-lods max-lods range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range))
        (len (mtl-range-len mtl-mem range)))
    (when (/= smps 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-vtx-smp mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" smps i))))))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setVertexAccelerationStructure:atBufferIndex:") (as index)
  (:cost :bind)
  (setf (mtlm-accel-struct-bind mtl) as)
  nil)

(defmtl ("MTLRenderCommandEncoder" "setVertexVisibleFunctionTable:atBufferIndex:") (tbl index)
  (:cost :bind)
  (setf (mtlm-func-table-bind mtl) tbl)
  nil)

(defmtl ("MTLRenderCommandEncoder" "setVertexVisibleFunctionTables:withBufferRange:") (tbls range)
  (:cost :bind)
  (when (and (/= tbls 0) (> (mtl-range-len mtl-mem range) 0))
    (setf (mtlm-func-table-bind mtl) (mtl-read mtl-mem "uint64_t" tbls)))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setVertexIntersectionFunctionTable:atBufferIndex:") (tbl index)
  (:cost :bind)
  (setf (mtlm-func-table-bind mtl) tbl)
  nil)

(defmtl ("MTLRenderCommandEncoder" "setVertexIntersectionFunctionTables:withBufferRange:") (tbls range)
  (:cost :bind)
  (when (and (/= tbls 0) (> (mtl-range-len mtl-mem range) 0))
    (setf (mtlm-func-table-bind mtl) (mtl-read mtl-mem "uint64_t" tbls)))
  nil)

;;; ---- fragment stage bindings ----------------------------------------------------------------------

(defmtl ("MTLRenderCommandEncoder" "setFragmentBuffer:offset:atIndex:") (buf off index)
  (:cost :bind)
  (when (< index 16)
    (setf (aref (mtlm-frag-buf mtl) index) buf
          (aref (mtlm-frag-off mtl) index) off))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setFragmentBufferOffset:atIndex:") (off index)
  (:cost :bind)
  (when (< index 16)
    (setf (aref (mtlm-frag-off mtl) index) off))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setFragmentBuffers:offsets:withRange:") (bufs offs range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range))
        (len (mtl-range-len mtl-mem range)))
    (when (and (/= bufs 0) (/= offs 0))
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-frag-buf mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" bufs i))
                  (aref (mtlm-frag-off mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" offs i))))))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setFragmentBytes:length:atIndex:") (bytes len index)
  (:cost :bind)
  (mtl-copy-inline-bytes mtl bytes len)
  (when (< index 16)
    (setf (aref (mtlm-frag-buf mtl) index) bytes
          (aref (mtlm-frag-off mtl) index) 0))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setFragmentTexture:atIndex:") (tex index)
  (:cost :bind)
  (when (< index 16)
    (setf (aref (mtlm-frag-tex mtl) index) tex)
    (gfx-descriptor gfx index (gfx-code descriptor-type combined-image-sampler)
                    tex (aref (mtlm-frag-smp mtl) index) 0))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setFragmentTextures:withRange:") (texs range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range))
        (len (mtl-range-len mtl-mem range)))
    (when (/= texs 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (let ((tex (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" texs i))))
              (setf (aref (mtlm-frag-tex mtl) slot) tex)
              (gfx-descriptor gfx slot (gfx-code descriptor-type combined-image-sampler)
                              tex (aref (mtlm-frag-smp mtl) slot) 0)))))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setFragmentSamplerState:atIndex:") (smp index)
  (:cost :bind)
  (when (< index 16)
    (setf (aref (mtlm-frag-smp mtl) index) smp)
    (gfx-descriptor gfx index (gfx-code descriptor-type combined-image-sampler)
                    (aref (mtlm-frag-tex mtl) index) smp 0))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setFragmentSamplerState:lodMinClamp:lodMaxClamp:atIndex:")
    (smp min-lod max-lod index)
  (:cost :bind)
  (when (< index 16)
    (setf (aref (mtlm-frag-smp mtl) index) smp)
    (gfx-descriptor gfx index (gfx-code descriptor-type combined-image-sampler)
                    (aref (mtlm-frag-tex mtl) index) smp 0))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setFragmentSamplerStates:withRange:") (smps range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range))
        (len (mtl-range-len mtl-mem range)))
    (when (/= smps 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (let ((smp (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" smps i))))
              (setf (aref (mtlm-frag-smp mtl) slot) smp)
              (gfx-descriptor gfx slot (gfx-code descriptor-type combined-image-sampler)
                              (aref (mtlm-frag-tex mtl) slot) smp 0)))))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setFragmentSamplerStates:lodMinClamps:lodMaxClamps:withRange:")
    (smps min-lods max-lods range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range))
        (len (mtl-range-len mtl-mem range)))
    (when (/= smps 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (let ((smp (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" smps i))))
              (setf (aref (mtlm-frag-smp mtl) slot) smp)
              (gfx-descriptor gfx slot (gfx-code descriptor-type combined-image-sampler)
                              (aref (mtlm-frag-tex mtl) slot) smp 0)))))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setFragmentAccelerationStructure:atBufferIndex:") (as index)
  (:cost :bind)
  (setf (mtlm-accel-struct-bind mtl) as)
  nil)

(defmtl ("MTLRenderCommandEncoder" "setFragmentVisibleFunctionTable:atBufferIndex:") (tbl index)
  (:cost :bind)
  (setf (mtlm-func-table-bind mtl) tbl)
  nil)

(defmtl ("MTLRenderCommandEncoder" "setFragmentVisibleFunctionTables:withBufferRange:") (tbls range)
  (:cost :bind)
  (when (and (/= tbls 0) (> (mtl-range-len mtl-mem range) 0))
    (setf (mtlm-func-table-bind mtl) (mtl-read mtl-mem "uint64_t" tbls)))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setFragmentIntersectionFunctionTable:atBufferIndex:") (tbl index)
  (:cost :bind)
  (setf (mtlm-func-table-bind mtl) tbl)
  nil)

(defmtl ("MTLRenderCommandEncoder" "setFragmentIntersectionFunctionTables:withBufferRange:") (tbls range)
  (:cost :bind)
  (when (and (/= tbls 0) (> (mtl-range-len mtl-mem range) 0))
    (setf (mtlm-func-table-bind mtl) (mtl-read mtl-mem "uint64_t" tbls)))
  nil)

;;; ---- tile, object and mesh stage bindings ---------------------------------------------------------

(defmtl ("MTLRenderCommandEncoder" "setTileBuffer:offset:atIndex:") (buf off index)
  (:cost :bind)
  (when (< index 16) (setf (aref (mtlm-tile-buf mtl) index) buf))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setTileBufferOffset:atIndex:") (off index)
  (:cost :bind)
  (when (< index 16) (setf (aref (mtlm-tile-buf mtl) index) (+ (aref (mtlm-tile-buf mtl) index) off)))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setTileBuffers:offsets:withRange:") (bufs offs range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range)) (len (mtl-range-len mtl-mem range)))
    (when (/= bufs 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-tile-buf mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" bufs i))))))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setTileBytes:length:atIndex:") (bytes len index)
  (:cost :bind)
  (mtl-copy-inline-bytes mtl bytes len)
  (when (< index 16) (setf (aref (mtlm-tile-buf mtl) index) bytes))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setTileTexture:atIndex:") (tex index)
  (:cost :bind)
  (when (< index 16) (setf (aref (mtlm-tile-tex mtl) index) tex))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setTileTextures:withRange:") (texs range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range)) (len (mtl-range-len mtl-mem range)))
    (when (/= texs 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-tile-tex mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" texs i))))))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setTileSamplerState:atIndex:") (smp index)
  (:cost :bind)
  (when (< index 16) (setf (aref (mtlm-tile-smp mtl) index) smp))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setTileSamplerState:lodMinClamp:lodMaxClamp:atIndex:")
    (smp min-lod max-lod index)
  (:cost :bind)
  (when (< index 16) (setf (aref (mtlm-tile-smp mtl) index) smp))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setTileSamplerStates:withRange:") (smps range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range)) (len (mtl-range-len mtl-mem range)))
    (when (/= smps 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-tile-smp mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" smps i))))))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setTileSamplerStates:lodMinClamps:lodMaxClamps:withRange:")
    (smps min-lods max-lods range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range)) (len (mtl-range-len mtl-mem range)))
    (when (/= smps 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-tile-smp mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" smps i))))))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setTileAccelerationStructure:atBufferIndex:") (as index)
  (:cost :bind)
  (setf (mtlm-accel-struct-bind mtl) as)
  nil)

(defmtl ("MTLRenderCommandEncoder" "setTileVisibleFunctionTable:atBufferIndex:") (tbl index)
  (:cost :bind)
  (setf (mtlm-func-table-bind mtl) tbl)
  nil)

(defmtl ("MTLRenderCommandEncoder" "setTileVisibleFunctionTables:withBufferRange:") (tbls range)
  (:cost :bind)
  (when (and (/= tbls 0) (> (mtl-range-len mtl-mem range) 0))
    (setf (mtlm-func-table-bind mtl) (mtl-read mtl-mem "uint64_t" tbls)))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setTileIntersectionFunctionTable:atBufferIndex:") (tbl index)
  (:cost :bind)
  (setf (mtlm-func-table-bind mtl) tbl)
  nil)

(defmtl ("MTLRenderCommandEncoder" "setTileIntersectionFunctionTables:withBufferRange:") (tbls range)
  (:cost :bind)
  (when (and (/= tbls 0) (> (mtl-range-len mtl-mem range) 0))
    (setf (mtlm-func-table-bind mtl) (mtl-read mtl-mem "uint64_t" tbls)))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setObjectBuffer:offset:atIndex:") (buf off index)
  (:cost :bind)
  (when (< index 16) (setf (aref (mtlm-obj-buf mtl) index) buf))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setObjectBufferOffset:atIndex:") (off index)
  (:cost :bind)
  (when (< index 16) (setf (aref (mtlm-obj-buf mtl) index) (+ (aref (mtlm-obj-buf mtl) index) off)))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setObjectBuffers:offsets:withRange:") (bufs offs range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range)) (len (mtl-range-len mtl-mem range)))
    (when (/= bufs 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-obj-buf mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" bufs i))))))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setObjectBytes:length:atIndex:") (bytes len index)
  (:cost :bind)
  (mtl-copy-inline-bytes mtl bytes len)
  (when (< index 16) (setf (aref (mtlm-obj-buf mtl) index) bytes))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setObjectTexture:atIndex:") (tex index)
  (:cost :bind)
  (when (< index 16) (setf (aref (mtlm-obj-tex mtl) index) tex))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setObjectTextures:withRange:") (texs range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range)) (len (mtl-range-len mtl-mem range)))
    (when (/= texs 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-obj-tex mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" texs i))))))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setObjectSamplerState:atIndex:") (smp index)
  (:cost :bind)
  (when (< index 16) (setf (aref (mtlm-obj-smp mtl) index) smp))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setObjectSamplerState:lodMinClamp:lodMaxClamp:atIndex:")
    (smp min-lod max-lod index)
  (:cost :bind)
  (when (< index 16) (setf (aref (mtlm-obj-smp mtl) index) smp))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setObjectSamplerStates:withRange:") (smps range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range)) (len (mtl-range-len mtl-mem range)))
    (when (/= smps 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-obj-smp mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" smps i))))))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setObjectSamplerStates:lodMinClamps:lodMaxClamps:withRange:")
    (smps min-lods max-lods range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range)) (len (mtl-range-len mtl-mem range)))
    (when (/= smps 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-obj-smp mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" smps i))))))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setMeshBuffer:offset:atIndex:") (buf off index)
  (:cost :bind)
  (when (< index 16) (setf (aref (mtlm-mesh-buf mtl) index) buf))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setMeshBufferOffset:atIndex:") (off index)
  (:cost :bind)
  (when (< index 16) (setf (aref (mtlm-mesh-buf mtl) index) (+ (aref (mtlm-mesh-buf mtl) index) off)))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setMeshBuffers:offsets:withRange:") (bufs offs range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range)) (len (mtl-range-len mtl-mem range)))
    (when (/= bufs 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-mesh-buf mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" bufs i))))))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setMeshBytes:length:atIndex:") (bytes len index)
  (:cost :bind)
  (mtl-copy-inline-bytes mtl bytes len)
  (when (< index 16) (setf (aref (mtlm-mesh-buf mtl) index) bytes))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setMeshTexture:atIndex:") (tex index)
  (:cost :bind)
  (when (< index 16) (setf (aref (mtlm-mesh-tex mtl) index) tex))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setMeshTextures:withRange:") (texs range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range)) (len (mtl-range-len mtl-mem range)))
    (when (/= texs 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-mesh-tex mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" texs i))))))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setMeshSamplerState:atIndex:") (smp index)
  (:cost :bind)
  (when (< index 16) (setf (aref (mtlm-mesh-smp mtl) index) smp))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setMeshSamplerState:lodMinClamp:lodMaxClamp:atIndex:")
    (smp min-lod max-lod index)
  (:cost :bind)
  (when (< index 16) (setf (aref (mtlm-mesh-smp mtl) index) smp))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setMeshSamplerStates:withRange:") (smps range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range)) (len (mtl-range-len mtl-mem range)))
    (when (/= smps 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-mesh-smp mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" smps i))))))))
  nil)

(defmtl ("MTLRenderCommandEncoder" "setMeshSamplerStates:lodMinClamps:lodMaxClamps:withRange:")
    (smps min-lods max-lods range)
  (:cost :bind)
  (let ((loc (mtl-range-loc mtl-mem range)) (len (mtl-range-len mtl-mem range)))
    (when (/= smps 0)
      (dotimes (i len)
        (let ((slot (+ loc i)))
          (when (< slot 16)
            (setf (aref (mtlm-mesh-smp mtl) slot) (mtl-read mtl-mem "uint64_t" (mtl-elt "uint64_t" smps i))))))))
  nil)

;;; ---- synchronisation, counters and explicit resource usage ----------------------------------------

(defmtl ("MTLRenderCommandEncoder" "memoryBarrierWithScope:afterStages:beforeStages:") (scope after before)
  (:cost :other)
  (mtl-record-barrier mtl after before))

(defmtl ("MTLRenderCommandEncoder" "memoryBarrierWithResources:count:afterStages:beforeStages:")
    (res count after before)
  (:cost :other)
  (mtl-record-barrier mtl after before))

(defmtl ("MTLRenderCommandEncoder" "textureBarrier") ()
  (:cost :other)
  (mtl-record-barrier mtl 0 0))

(defmtl ("MTLRenderCommandEncoder" "updateFence:afterStages:") (fence stages)
  (:cost :other)
  (mtl-signal-fence mtl fence)
  (setf (mtlm-last-after-stages mtl) stages)
  nil)

(defmtl ("MTLRenderCommandEncoder" "waitForFence:beforeStages:") (fence stages)
  (:cost :other)
  (setf (mtlm-last-before-stages mtl) stages)
  nil)

(defmtl ("MTLRenderCommandEncoder" "sampleCountersInBuffer:atSampleIndex:withBarrier:") (buf idx barrier)
  (:cost :other)
  (mtl-write-timestamp mtl idx))

(defmtl ("MTLRenderCommandEncoder" "useResource:usage:") (res usage)
  (:cost :other)
  (setf (mtlm-used-resources mtl) (+ (mtlm-used-resources mtl) 1))
  nil)

(defmtl ("MTLRenderCommandEncoder" "useResource:usage:stages:") (res usage stages)
  (:cost :other)
  (setf (mtlm-used-resources mtl) (+ (mtlm-used-resources mtl) 1))
  nil)

(defmtl ("MTLRenderCommandEncoder" "useResources:count:usage:") (res count usage)
  (:cost :other)
  (setf (mtlm-used-resources mtl) (+ (mtlm-used-resources mtl) (ldb (byte 32 0) count)))
  nil)

(defmtl ("MTLRenderCommandEncoder" "useResources:count:usage:stages:") (res count usage stages)
  (:cost :other)
  (setf (mtlm-used-resources mtl) (+ (mtlm-used-resources mtl) (ldb (byte 32 0) count)))
  nil)

(defmtl ("MTLRenderCommandEncoder" "useHeap:") (heap)
  (:cost :other)
  (setf (mtlm-used-resources mtl) (+ (mtlm-used-resources mtl) 1))
  nil)

(defmtl ("MTLRenderCommandEncoder" "useHeap:stages:") (heap stages)
  (:cost :other)
  (setf (mtlm-used-resources mtl) (+ (mtlm-used-resources mtl) 1))
  nil)

(defmtl ("MTLRenderCommandEncoder" "useHeaps:count:") (heaps count)
  (:cost :other)
  (setf (mtlm-used-resources mtl) (+ (mtlm-used-resources mtl) (ldb (byte 32 0) count)))
  nil)

(defmtl ("MTLRenderCommandEncoder" "useHeaps:count:stages:") (heaps count stages)
  (:cost :other)
  (setf (mtlm-used-resources mtl) (+ (mtlm-used-resources mtl) (ldb (byte 32 0) count)))
  nil)
