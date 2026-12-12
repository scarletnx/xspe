;;;; sem-cmd.lisp - Vulkan command-buffer command semantics: compute, transfers,
;;;;   synchronisation, queries, descriptor buffers, render passes and debug labels.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Supplements sem.lisp so every vkCmd* command in gen/cmds.lisp has genuine
;;;; declarative semantics on the abstract graphics state and VK-MODEL.

(in-package :isa.vk)

;;; ---- helper routines for command-buffer operations ------------------------------------------------

(defun vk-set-image-layout (vk image layout)
  "transition a tracked image's current layout to LAYOUT"
  (declare (type vk-model vk) (type (unsigned-byte 64) image) (type (unsigned-byte 32) layout))
  (when (= (ash image -32) #x1A)
    (let ((idx (vk-handle-index image)))
      (when (< idx 32)
        (setf (aref (vkm-img-layout vk) idx) layout))))
  nil)

(defun vk-apply-dependency-info (vk dep-info)
  "record a synchronization2 VkDependencyInfo and apply its image layout transitions"
  (declare (type vk-model vk) (type (unsigned-byte 64) dep-info))
  (when (/= dep-info 0)
    (let ((m (vkm-arena vk))
          (mc (vk-read (vkm-arena vk) VkDependencyInfo dep-info :memory-barrier-count))
          (mb (vk-read (vkm-arena vk) VkDependencyInfo dep-info :p-memory-barriers))
          (bc (vk-read (vkm-arena vk) VkDependencyInfo dep-info :buffer-memory-barrier-count))
          (bb (vk-read (vkm-arena vk) VkDependencyInfo dep-info :p-buffer-memory-barriers))
          (ic (vk-read (vkm-arena vk) VkDependencyInfo dep-info :image-memory-barrier-count))
          (ib (vk-read (vkm-arena vk) VkDependencyInfo dep-info :p-image-memory-barriers))
          (src 0)
          (dst 0))
      (declare (type (unsigned-byte 64) src dst))
      (when (/= mb 0)
        (dotimes (i mc)
          (let ((b (vk-elt VkMemoryBarrier2 mb i)))
            (setq src (logior src (vk-read m VkMemoryBarrier2 b :src-stage-mask))
                  dst (logior dst (vk-read m VkMemoryBarrier2 b :dst-stage-mask))))))
      (when (/= bb 0)
        (dotimes (i bc)
          (let ((b (vk-elt VkBufferMemoryBarrier2 bb i)))
            (setq src (logior src (vk-read m VkBufferMemoryBarrier2 b :src-stage-mask))
                  dst (logior dst (vk-read m VkBufferMemoryBarrier2 b :dst-stage-mask))))))
      (when (/= ib 0)
        (dotimes (i ic)
          (let ((b (vk-elt VkImageMemoryBarrier2 ib i)))
            (setq src (logior src (vk-read m VkImageMemoryBarrier2 b :src-stage-mask))
                  dst (logior dst (vk-read m VkImageMemoryBarrier2 b :dst-stage-mask)))
            (vk-set-image-layout vk (vk-read m VkImageMemoryBarrier2 b :image)
                                 (vk-read m VkImageMemoryBarrier2 b :new-layout)))))
      (setf (vkm-barrier-count vk) (+ (vkm-barrier-count vk) 1)
            (vkm-last-src-stage vk) src
            (vkm-last-dst-stage vk) dst)))
  nil)

(defun vk-set-event-bit (vk event)
  (declare (type vk-model vk) (type (unsigned-byte 64) event))
  (when (= (ash event -32) #xE7)
    (let ((idx (vk-handle-index event)))
      (when (< idx 32)
        (setf (vkm-event-signaled vk) (logior (vkm-event-signaled vk) (ash 1 idx))))))
  nil)

(defun vk-clear-event-bit (vk event)
  (declare (type vk-model vk) (type (unsigned-byte 64) event))
  (when (= (ash event -32) #xE7)
    (let ((idx (vk-handle-index event)))
      (when (< idx 32)
        (setf (vkm-event-signaled vk)
              (logand (vkm-event-signaled vk) (logxor #xFFFFFFFF (ash 1 idx)))))))
  nil)

(defun vk-record-transfer (vk src dst size)
  (declare (type vk-model vk) (type (unsigned-byte 64) src dst size))
  (setf (vkm-transfer-serial vk) (+ (vkm-transfer-serial vk) 1)
        (vkm-last-src-obj vk) src
        (vkm-last-dst-obj vk) dst
        (vkm-last-transfer-size vk) size)
  nil)

(defun vk-record-draw-indirect-count (vk kind buffer offset count-buffer count-offset max-count stride)
  "record an indirect-count draw on the model and advance the draw event"
  (declare (type vk-model vk) (type u8 kind)
           (type (unsigned-byte 64) buffer offset count-buffer count-offset)
           (type (unsigned-byte 32) max-count stride))
  (setf (vkm-draw-count-buf vk) count-buffer
        (vkm-draw-count-off vk) count-offset)
  (gfx-draw-indirect (vkm-gfx vk) kind buffer offset max-count stride)
  nil)

(defun vk-apply-descriptor-template-to-set (vk set-idx template data)
  "apply descriptor update TEMPLATE from DATA into descriptor set SET-IDX"
  (declare (type vk-model vk) (type (unsigned-byte 32) set-idx)
           (type (unsigned-byte 64) template data))
  (when (and (= (ash template -32) #xD7) (/= data 0) (< set-idx (vk-set-capacity)))
    (let ((tidx (vk-handle-index template))
          (m (vkm-arena vk)))
      (when (< tidx 16)
        (let ((n (aref (vkm-dut-entry-count vk) tidx)))
          (dotimes (i n)
            (let* ((slot (+ (* tidx 8) i))
                   (base-b (aref (vkm-dut-dst-binding vk) slot))
                   (cnt (aref (vkm-dut-desc-count vk) slot))
                   (dtype (aref (vkm-dut-desc-type vk) slot))
                   (off (aref (vkm-dut-offset vk) slot))
                   (stride (aref (vkm-dut-stride vk) slot)))
              (dotimes (k cnt)
                (let ((b (+ base-b k)))
                  (when (< b 21)
                    (let ((p (+ data off (* k stride)))
                          (e (+ (* set-idx 21) b)))
                      (setf (aref (vkm-set-type vk) e) (+ 1 (vk->gfx descriptor-type dtype))
                            (aref (vkm-set-sampler vk) e) (vk-read m VkDescriptorImageInfo p :sampler)
                            (aref (vkm-set-view vk) e) (vk-read m VkDescriptorImageInfo p :image-view)
                            (aref (vkm-set-layout vk) e) (vk-read m VkDescriptorImageInfo p :image-layout))))))))))))
  nil)

(defun vk-apply-descriptor-template-push (vk template data)
  "apply descriptor update TEMPLATE from DATA directly into graphics set 0"
  (declare (type vk-model vk) (type (unsigned-byte 64) template data))
  (when (and (= (ash template -32) #xD7) (/= data 0))
    (let ((tidx (vk-handle-index template))
          (m (vkm-arena vk))
          (gfx (vkm-gfx vk)))
      (when (< tidx 16)
        (let ((n (aref (vkm-dut-entry-count vk) tidx)))
          (dotimes (i n)
            (let* ((slot (+ (* tidx 8) i))
                   (base-b (aref (vkm-dut-dst-binding vk) slot))
                   (cnt (aref (vkm-dut-desc-count vk) slot))
                   (dtype (aref (vkm-dut-desc-type vk) slot))
                   (off (aref (vkm-dut-offset vk) slot))
                   (stride (aref (vkm-dut-stride vk) slot)))
              (dotimes (k cnt)
                (let ((b (+ base-b k)))
                  (when (< b 21)
                    (let ((p (+ data off (* k stride))))
                      (gfx-descriptor gfx b (vk->gfx descriptor-type dtype)
                                      (vk-read m VkDescriptorImageInfo p :image-view)
                                      (vk-read m VkDescriptorImageInfo p :sampler)
                                      (vk-read m VkDescriptorImageInfo p :image-layout))))))))))))
  nil)

;;; ---- device mask, push constants and descriptor buffers -------------------------------------------

(defvk vkCmdSetDeviceMask (device-mask)
  "restrict subsequent commands in this command buffer to physical devices in DEVICE-MASK"
  (setf (vkm-cmd-device-mask vk) device-mask))

(defvk vkCmdPushConstants (layout stage-flags offset size values)
  "copy SIZE bytes from VALUES into the command buffer's push-constant bank at OFFSET"
  (setf (vkm-push-stages vk) (logior (vkm-push-stages vk) stage-flags))
  (when (/= values 0)
    (let ((base (ldb (byte 32 0) (vka-off vk-mem values))))
      (dotimes (i size)
        (let ((dst (+ offset i)))
          (when (< dst 256)
            (setf (aref (vkm-push-constants vk) dst)
                  (vka-get8 vk-mem (+ base i)))))))))

(defvk vkCmdPushDescriptorSetWithTemplate (template layout set data)
  "push descriptors described by descriptor update TEMPLATE from DATA into SET"
  (:inputs "vkCreateDescriptorUpdateTemplate")
  (when (= set 0)
    (vk-apply-descriptor-template-push vk template data)))

(defvk vkCmdBindDescriptorBuffersEXT (count binding-infos)
  "bind COUNT descriptor buffer base addresses and usages"
  (:cost :bind)
  (let ((n (min count 8)))
    (setf (vkm-desc-buf-count vk) n)
    (when (/= binding-infos 0)
      (dotimes (i n)
        (setf (aref (vkm-desc-buf-addr vk) i) (vk-in binding-infos i :address)
              (aref (vkm-desc-buf-usage vk) i) (vk-in binding-infos i :usage))))))

(defvk vkCmdSetDescriptorBufferOffsetsEXT (bind-point layout first-set set-count buffer-indices offsets)
  "select descriptor buffer indices and byte offsets for sets [FIRST-SET, FIRST-SET+SET-COUNT)"
  (:cost :bind)
  (when (and (/= buffer-indices 0) (/= offsets 0))
    (dotimes (i set-count)
      (let ((s (+ first-set i)))
        (when (< s 8)
          (setf (aref (vkm-desc-set-buf-idx vk) s) (vk-in buffer-indices i)
                (aref (vkm-desc-set-buf-off vk) s) (vk-in offsets i)))))))

(defvk vkCmdBindDescriptorBufferEmbeddedSamplersEXT (bind-point layout set)
  "mark descriptor SET as bound to the pipeline layout's embedded immutable samplers"
  (:cost :bind)
  (when (< set 32)
    (setf (vkm-desc-embedded-mask vk) (logior (vkm-desc-embedded-mask vk) (ash 1 set)))))

;;; ---- compute dispatches, indirect-count draws and secondary command buffers -----------------------

(defvk vkCmdDispatch (group-count-x group-count-y group-count-z)
  "dispatch a compute workgroup grid (GROUP-COUNT-X, GROUP-COUNT-Y, GROUP-COUNT-Z)"
  (:cost :draw)
  (setf (vkm-dispatch-serial vk) (+ (vkm-dispatch-serial vk) 1)
        (vkm-dispatch-base-x vk) 0
        (vkm-dispatch-base-y vk) 0
        (vkm-dispatch-base-z vk) 0
        (vkm-dispatch-x vk) group-count-x
        (vkm-dispatch-y vk) group-count-y
        (vkm-dispatch-z vk) group-count-z))

(defvk vkCmdDispatchBase (base-x base-y base-z group-count-x group-count-y group-count-z)
  "dispatch a compute workgroup grid with non-zero base group coordinates"
  (:cost :draw)
  (setf (vkm-dispatch-serial vk) (+ (vkm-dispatch-serial vk) 1)
        (vkm-dispatch-base-x vk) base-x
        (vkm-dispatch-base-y vk) base-y
        (vkm-dispatch-base-z vk) base-z
        (vkm-dispatch-x vk) group-count-x
        (vkm-dispatch-y vk) group-count-y
        (vkm-dispatch-z vk) group-count-z))

(defvk vkCmdDispatchIndirect (buffer offset)
  "dispatch compute workgroups whose dimensions reside in BUFFER at OFFSET"
  (:cost :draw)
  (setf (vkm-dispatch-serial vk) (+ (vkm-dispatch-serial vk) 1)
        (vkm-dispatch-indirect-buf vk) buffer
        (vkm-dispatch-indirect-off vk) offset))

(defvk vkCmdDrawIndirectCount (buffer offset count-buffer count-offset max-draw-count stride)
  "indirect non-indexed draw whose draw count is sourced from COUNT-BUFFER, bounded by MAX-DRAW-COUNT"
  (:cost :draw)
  (vk-record-draw-indirect-count vk (gfx-code draw-kind indirect)
                                 buffer offset count-buffer count-offset max-draw-count stride))

(defvk vkCmdDrawIndexedIndirectCount (buffer offset count-buffer count-offset max-draw-count stride)
  "indirect indexed draw whose draw count is sourced from COUNT-BUFFER, bounded by MAX-DRAW-COUNT"
  (:cost :draw)
  (vk-record-draw-indirect-count vk (gfx-code draw-kind indexed-indirect)
                                 buffer offset count-buffer count-offset max-draw-count stride))

(defvk vkCmdExecuteCommands (count command-buffers)
  "execute COUNT secondary command buffers within the primary command buffer"
  (:cost :other)
  (setf (vkm-cmd-exec-count vk) (+ (vkm-cmd-exec-count vk) count)))

;;; ---- render pass 2 and subpasses ------------------------------------------------------------------

(defvk vkCmdBeginRenderPass2 (begin-info subpass-begin-info)
  "begin a legacy render pass instance (Vulkan 1.2) and reset the subpass index"
  (:cost :pass)
  (setf (vkm-cmd-renderpass vk) (vk-in begin-info :render-pass)
        (vkm-cmd-framebuffer vk) (vk-in begin-info :framebuffer)
        (vkm-cmd-subpass vk) 0
        (gs pass active) 1
        (gs pass x) (vk-in begin-info :render-area.offset.x)
        (gs pass y) (vk-in begin-info :render-area.offset.y)
        (gs pass width) (vk-in begin-info :render-area.extent.width)
        (gs pass height) (vk-in begin-info :render-area.extent.height)))

(defvk vkCmdEndRenderPass2 (subpass-end-info)
  "end the active legacy render pass instance (Vulkan 1.2)"
  (:cost :pass)
  (setf (gs pass active) 0
        (vkm-cmd-subpass vk) 0))

(defvk vkCmdNextSubpass (contents)
  "advance to the next subpass of the active render pass"
  (:cost :pass)
  (setf (vkm-cmd-subpass vk) (+ (vkm-cmd-subpass vk) 1)))

(defvk vkCmdNextSubpass2 (subpass-begin-info subpass-end-info)
  "advance to the next subpass of the active render pass (Vulkan 1.2)"
  (:cost :pass)
  (setf (vkm-cmd-subpass vk) (+ (vkm-cmd-subpass vk) 1)))

;;; ---- transfer and off-pass clear commands ---------------------------------------------------------

(defvk vkCmdCopyBuffer (src-buffer dst-buffer region-count regions)
  "copy REGION-COUNT byte ranges from SRC-BUFFER to DST-BUFFER"
  (:cost :draw)
  (let ((total 0))
    (declare (type (unsigned-byte 64) total))
    (when (/= regions 0)
      (dotimes (i region-count)
        (setq total (+ total (vk-in regions i :size)))))
    (vk-record-transfer vk src-buffer dst-buffer total)))

(defvk vkCmdCopyBuffer2 (info)
  "copy byte ranges described by VkCopyBufferInfo2"
  (:cost :draw)
  (let ((src (vk-in info :src-buffer))
        (dst (vk-in info :dst-buffer))
        (cnt (vk-in info :region-count))
        (regs (vk-in info :p-regions))
        (total 0))
    (declare (type (unsigned-byte 64) total))
    (when (/= regs 0)
      (dotimes (i cnt)
        (setq total (+ total (vk-read vk-mem VkBufferCopy2 (vk-elt VkBufferCopy2 regs i) :size)))))
    (vk-record-transfer vk src dst total)))

(defvk vkCmdCopyImage (src-image src-layout dst-image dst-layout region-count regions)
  "copy REGION-COUNT subresource regions from SRC-IMAGE to DST-IMAGE"
  (:cost :draw)
  (let ((total 0))
    (declare (type (unsigned-byte 64) total))
    (when (/= regions 0)
      (dotimes (i region-count)
        (setq total (+ total (* (vk-in regions i :extent.width)
                                (vk-in regions i :extent.height)
                                (max 1 (vk-in regions i :extent.depth)))))))
    (vk-record-transfer vk src-image dst-image total)))

(defvk vkCmdCopyImage2 (info)
  "copy image regions described by VkCopyImageInfo2"
  (:cost :draw)
  (let ((src (vk-in info :src-image))
        (dst (vk-in info :dst-image))
        (cnt (vk-in info :region-count))
        (regs (vk-in info :p-regions))
        (total 0))
    (declare (type (unsigned-byte 64) total))
    (when (/= regs 0)
      (dotimes (i cnt)
        (let ((r (vk-elt VkImageCopy2 regs i)))
          (setq total (+ total (* (vk-read vk-mem VkImageCopy2 r :extent.width)
                                  (vk-read vk-mem VkImageCopy2 r :extent.height)
                                  (max 1 (vk-read vk-mem VkImageCopy2 r :extent.depth))))))))
    (vk-record-transfer vk src dst total)))

(defvk vkCmdCopyBufferToImage (src-buffer dst-image dst-layout region-count regions)
  "copy texel data from SRC-BUFFER into DST-IMAGE"
  (:cost :draw)
  (let ((total 0))
    (declare (type (unsigned-byte 64) total))
    (when (/= regions 0)
      (dotimes (i region-count)
        (setq total (+ total (* (vk-in regions i :image-extent.width)
                                (vk-in regions i :image-extent.height)
                                (max 1 (vk-in regions i :image-extent.depth)))))))
    (vk-record-transfer vk src-buffer dst-image total)))

(defvk vkCmdCopyBufferToImage2 (info)
  "copy texel data from buffer to image described by VkCopyBufferToImageInfo2"
  (:cost :draw)
  (let ((src (vk-in info :src-buffer))
        (dst (vk-in info :dst-image))
        (cnt (vk-in info :region-count))
        (regs (vk-in info :p-regions))
        (total 0))
    (declare (type (unsigned-byte 64) total))
    (when (/= regs 0)
      (dotimes (i cnt)
        (let ((r (vk-elt VkBufferImageCopy2 regs i)))
          (setq total (+ total (* (vk-read vk-mem VkBufferImageCopy2 r :image-extent.width)
                                  (vk-read vk-mem VkBufferImageCopy2 r :image-extent.height)
                                  (max 1 (vk-read vk-mem VkBufferImageCopy2 r :image-extent.depth))))))))
    (vk-record-transfer vk src dst total)))

(defvk vkCmdCopyImageToBuffer (src-image src-layout dst-buffer region-count regions)
  "copy texel data from SRC-IMAGE into DST-BUFFER"
  (:cost :draw)
  (let ((total 0))
    (declare (type (unsigned-byte 64) total))
    (when (/= regions 0)
      (dotimes (i region-count)
        (setq total (+ total (* (vk-in regions i :image-extent.width)
                                (vk-in regions i :image-extent.height)
                                (max 1 (vk-in regions i :image-extent.depth)))))))
    (vk-record-transfer vk src-image dst-buffer total)))

(defvk vkCmdCopyImageToBuffer2 (info)
  "copy texel data from image to buffer described by VkCopyImageToBufferInfo2"
  (:cost :draw)
  (let ((src (vk-in info :src-image))
        (dst (vk-in info :dst-buffer))
        (cnt (vk-in info :region-count))
        (regs (vk-in info :p-regions))
        (total 0))
    (declare (type (unsigned-byte 64) total))
    (when (/= regs 0)
      (dotimes (i cnt)
        (let ((r (vk-elt VkBufferImageCopy2 regs i)))
          (setq total (+ total (* (vk-read vk-mem VkBufferImageCopy2 r :image-extent.width)
                                  (vk-read vk-mem VkBufferImageCopy2 r :image-extent.height)
                                  (max 1 (vk-read vk-mem VkBufferImageCopy2 r :image-extent.depth))))))))
    (vk-record-transfer vk src dst total)))

(defvk vkCmdBlitImage (src-image src-layout dst-image dst-layout region-count regions filter)
  "copy and filter REGION-COUNT image regions from SRC-IMAGE to DST-IMAGE"
  (:cost :draw)
  (vk-record-transfer vk src-image dst-image region-count))

(defvk vkCmdBlitImage2 (info)
  "copy and filter image regions described by VkBlitImageInfo2"
  (:cost :draw)
  (vk-record-transfer vk (vk-in info :src-image) (vk-in info :dst-image) (vk-in info :region-count)))

(defvk vkCmdResolveImage (src-image src-layout dst-image dst-layout region-count regions)
  "resolve multisampled SRC-IMAGE into single-sampled DST-IMAGE"
  (:cost :draw)
  (let ((total 0))
    (declare (type (unsigned-byte 64) total))
    (when (/= regions 0)
      (dotimes (i region-count)
        (setq total (+ total (* (vk-in regions i :extent.width)
                                (vk-in regions i :extent.height)
                                (max 1 (vk-in regions i :extent.depth)))))))
    (vk-record-transfer vk src-image dst-image total)))

(defvk vkCmdResolveImage2 (info)
  "resolve multisampled image regions described by VkResolveImageInfo2"
  (:cost :draw)
  (let ((src (vk-in info :src-image))
        (dst (vk-in info :dst-image))
        (cnt (vk-in info :region-count))
        (regs (vk-in info :p-regions))
        (total 0))
    (declare (type (unsigned-byte 64) total))
    (when (/= regs 0)
      (dotimes (i cnt)
        (let ((r (vk-elt VkImageResolve2 regs i)))
          (setq total (+ total (* (vk-read vk-mem VkImageResolve2 r :extent.width)
                                  (vk-read vk-mem VkImageResolve2 r :extent.height)
                                  (max 1 (vk-read vk-mem VkImageResolve2 r :extent.depth))))))))
    (vk-record-transfer vk src dst total)))

(defvk vkCmdFillBuffer (dst-buffer dst-offset size data)
  "fill DST-BUFFER from DST-OFFSET for SIZE bytes with the 32-bit word DATA"
  (:cost :draw)
  (setf (vkm-last-fill-data vk) data)
  (vk-record-transfer vk 0 dst-buffer size))

(defvk vkCmdUpdateBuffer (dst-buffer dst-offset data-size data)
  "inline-update DST-BUFFER at DST-OFFSET with DATA-SIZE bytes from host memory DATA"
  (:cost :draw)
  (vk-record-transfer vk data dst-buffer data-size))

(defvk vkCmdClearColorImage (image layout color range-count ranges)
  "clear RANGE-COUNT colour subresource ranges of IMAGE outside a render pass"
  (:cost :draw)
  (setf (vkm-image-clear-serial vk) (+ (vkm-image-clear-serial vk) 1)
        (vkm-last-clear-image vk) image))

(defvk vkCmdClearDepthStencilImage (image layout depth-stencil range-count ranges)
  "clear RANGE-COUNT depth/stencil subresource ranges of IMAGE outside a render pass"
  (:cost :draw)
  (setf (vkm-image-clear-serial vk) (+ (vkm-image-clear-serial vk) 1)
        (vkm-last-clear-image vk) image))

(defvk vkCmdCopyQueryPoolResults (query-pool first-query query-count dst-buffer dst-offset stride flags)
  "copy query results from QUERY-POOL into DST-BUFFER at DST-OFFSET"
  (:cost :draw)
  (vk-record-transfer vk query-pool dst-buffer (* query-count stride)))

;;; ---- synchronisation commands (barriers and events) -----------------------------------------------

(defvk vkCmdPipelineBarrier (src-stage-mask dst-stage-mask dependency-flags
                             mem-count mem-barriers buf-count buf-barriers img-count img-barriers)
  "insert an execution and memory barrier, transitioning any image barrier layouts"
  (:cost :other)
  (setf (vkm-barrier-count vk) (+ (vkm-barrier-count vk) 1)
        (vkm-last-src-stage vk) src-stage-mask
        (vkm-last-dst-stage vk) dst-stage-mask)
  (when (/= img-barriers 0)
    (dotimes (i img-count)
      (vk-set-image-layout vk (vk-in img-barriers i :image) (vk-in img-barriers i :new-layout)))))

(defvk vkCmdPipelineBarrier2 (dependency-info)
  "insert a synchronization2 barrier and transition any image barrier layouts"
  (:cost :other)
  (vk-apply-dependency-info vk dependency-info))

(defvk vkCmdSetEvent (event stage-mask)
  "signal EVENT from the device once stages in STAGE-MASK complete"
  (:cost :other)
  (vk-set-event-bit vk event)
  (setf (vkm-last-src-stage vk) stage-mask))

(defvk vkCmdSetEvent2 (event dependency-info)
  "signal EVENT with synchronization2 DEPENDENCY-INFO"
  (:cost :other)
  (vk-set-event-bit vk event)
  (vk-apply-dependency-info vk dependency-info))

(defvk vkCmdResetEvent (event stage-mask)
  "reset EVENT to unsignalled once stages in STAGE-MASK complete"
  (:cost :other)
  (vk-clear-event-bit vk event)
  (setf (vkm-last-src-stage vk) stage-mask))

(defvk vkCmdResetEvent2 (event stage-mask)
  "reset EVENT to unsignalled using synchronization2 STAGE-MASK"
  (:cost :other)
  (vk-clear-event-bit vk event)
  (setf (vkm-last-src-stage vk) stage-mask))

(defvk vkCmdWaitEvents (event-count events src-stage-mask dst-stage-mask
                        mem-count mem-barriers buf-count buf-barriers img-count img-barriers)
  "wait for EVENT-COUNT events and apply memory and image layout barriers"
  (:cost :other)
  (setf (vkm-barrier-count vk) (+ (vkm-barrier-count vk) 1)
        (vkm-last-src-stage vk) src-stage-mask
        (vkm-last-dst-stage vk) dst-stage-mask)
  (when (/= img-barriers 0)
    (dotimes (i img-count)
      (vk-set-image-layout vk (vk-in img-barriers i :image) (vk-in img-barriers i :new-layout)))))

(defvk vkCmdWaitEvents2 (event-count events dependency-infos)
  "wait for EVENT-COUNT events using synchronization2 VkDependencyInfo entries"
  (:cost :other)
  (when (/= dependency-infos 0)
    (dotimes (i event-count)
      (vk-apply-dependency-info vk (vk-elt VkDependencyInfo dependency-infos i)))))

;;; ---- query pool commands --------------------------------------------------------------------------

(defun vk-query-reset-range (vk query-pool first-query query-count)
  (declare (type vk-model vk) (type (unsigned-byte 64) query-pool)
           (type (unsigned-byte 32) first-query query-count))
  (when (= (ash query-pool -32) #x09)
    (let ((pidx (vk-handle-index query-pool)))
      (when (< pidx 16)
        (dotimes (i query-count)
          (let ((q (+ first-query i)))
            (when (< q 32)
              (let ((slot (+ (* pidx 32) q)))
                (setf (aref (vkm-qp-values vk) slot) 0
                      (aref (vkm-qp-avail vk) slot) 0))))))))
  nil)

(defun vk-query-store (vk query-pool query value)
  (declare (type vk-model vk) (type (unsigned-byte 64) query-pool value)
           (type (unsigned-byte 32) query))
  (when (= (ash query-pool -32) #x09)
    (let ((pidx (vk-handle-index query-pool)))
      (when (and (< pidx 16) (< query 32))
        (let ((slot (+ (* pidx 32) query)))
          (setf (aref (vkm-qp-values vk) slot) value
                (aref (vkm-qp-avail vk) slot) 1)))))
  nil)

(defvk vkCmdResetQueryPool (query-pool first-query query-count)
  "reset queries [FIRST-QUERY, FIRST-QUERY+QUERY-COUNT) in QUERY-POOL to unavailable"
  (:cost :other)
  (vk-query-reset-range vk query-pool first-query query-count))

(defvk vkCmdBeginQuery (query-pool query flags)
  "begin recording query QUERY in QUERY-POOL"
  (:cost :other)
  (setf (vkm-qp-active-pool vk) query-pool
        (vkm-qp-active-idx vk) query))

(defvk vkCmdEndQuery (query-pool query)
  "end recording query QUERY in QUERY-POOL and mark its result available"
  (:cost :other)
  (vk-query-store vk query-pool query (gs draw serial))
  (setf (vkm-qp-active-pool vk) 0
        (vkm-qp-active-idx vk) 0))

(defvk vkCmdWriteTimestamp (stage query-pool query)
  "write a monotonically increasing timestamp into QUERY of QUERY-POOL"
  (:cost :other)
  (let ((ts (+ (vkm-qp-timestamp vk) 1)))
    (setf (vkm-qp-timestamp vk) ts)
    (vk-query-store vk query-pool query ts)))

(defvk vkCmdWriteTimestamp2 (stage query-pool query)
  "write a monotonically increasing timestamp into QUERY of QUERY-POOL (synchronization2)"
  (:cost :other)
  (let ((ts (+ (vkm-qp-timestamp vk) 1)))
    (setf (vkm-qp-timestamp vk) ts)
    (vk-query-store vk query-pool query ts)))

;;; ---- debug utils command-buffer labels ------------------------------------------------------------

(defvk vkCmdBeginDebugUtilsLabelEXT (label-info)
  "open a nested debug label region in the command buffer"
  (:cost :other)
  (setf (vkm-debug-label-depth vk) (+ (vkm-debug-label-depth vk) 1)))

(defvk vkCmdEndDebugUtilsLabelEXT ()
  "close the innermost debug label region in the command buffer"
  (:cost :other)
  (when (> (vkm-debug-label-depth vk) 0)
    (setf (vkm-debug-label-depth vk) (- (vkm-debug-label-depth vk) 1))))

(defvk vkCmdInsertDebugUtilsLabelEXT (label-info)
  "insert a point debug label marker into the command buffer"
  (:cost :other)
  (setf (vkm-debug-msg-count vk) (+ (vkm-debug-msg-count vk) 1)))
