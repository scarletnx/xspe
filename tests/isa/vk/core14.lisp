;;;; core14.lisp - the Vulkan 1.4 commands that take their arguments in a structure, and the host's image copies.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each *2 command leaves in the model what its older form leaves. The host's copies and transitions change the
;;;; image's layout and accesses when called, and a layout the caller names wrongly is marked.

(in-package :isa.vk)

(defvar *m* (make-vk-model))
(defvar *a* (vkm-arena *m*))
(vka-init *a*)

(defmacro at (type &rest members)
  `(let ((p (vk-alloc *a* ,type))) (vk-set *a* ,type p ,@members) p))

(defun words (&rest values)
  "VALUES as a u32 array in the arena"
  (let ((p (vk-alloc *a* VkPushConstantsInfo)))
    (loop for v in values for i from 0 do (vka-put32 *a* (+ (ldb (byte 32 0) (vka-off *a* p)) (* 4 i)) v))
    p))

(let ((dev (vk-tag-handle #xDE 0))
      (gfx-stages (vk-value VK_SHADER_STAGE_FRAGMENT_BIT)))
  ;; push constants
  (vk/cmd-push-constants2 *m* (at VkPushConstantsInfo :stage-flags gfx-stages :offset 4 :size 8
                                  :p-values (words #x11223344 #x55667788)))
  (format t "push constants: stages ~X, bytes 0-15 ~{~2,'0X~^ ~}~%" (vkm-push-stages *m*)
          (loop for i below 16 collect (aref (vkm-push-constants *m*) i)))
  ;; map and unmap
  (setf (aref (vkm-mem-size *m*) 2) 4096)
  (let ((out (words 0 0)))
    (vk/map-memory2 *m* dev (at VkMemoryMapInfo :memory (vk-tag-handle #xAE 2) :offset 256 :size 512) out)
    (format t "mapped: ~D, pointer ~X, size ~D~%" (aref (vkm-mem-mapped *m*) 2)
            (vka-get32 *a* (ldb (byte 32 0) (vka-off *a* out))) (aref (vkm-mem-map-size *m*) 2))
    (vk/unmap-memory2 *m* dev (at VkMemoryUnmapInfo :memory (vk-tag-handle #xAE 2)))
    (format t "unmapped: ~D~%" (aref (vkm-mem-mapped *m*) 2)))
  ;; the rendering mappings
  (flet ((say (what)
           (format t "~A: locations ~{~D~^ ~}, inputs ~{~D~^ ~}, depth ~X, stencil ~X~%" what
                   (coerce (vkm-cmd-color-location *m*) 'list) (coerce (vkm-cmd-color-input *m*) 'list)
                   (vkm-cmd-depth-input *m*) (vkm-cmd-stencil-input *m*))))
    (vk/cmd-begin-rendering *m* (at VkRenderingInfo :layer-count 1))
    (say "begun")
    (vk/cmd-set-rendering-attachment-locations
     *m* (at VkRenderingAttachmentLocationInfo :color-attachment-count 3
             :p-color-attachment-locations (words 2 1 #xFFFFFFFF)))
    (vk/cmd-set-rendering-input-attachment-indices
     *m* (at VkRenderingInputAttachmentIndexInfo :color-attachment-count 2
             :p-depth-input-attachment-index (words 5)))
    (say "set")
    (vk/cmd-begin-rendering *m* (at VkRenderingInfo :layer-count 1))
    (say "begun again"))
  ;; descriptors: pushed by the *2 form, read back from the graphics state
  (let ((writes (at VkWriteDescriptorSet :dst-binding 3 :descriptor-count 1
                    :descriptor-type (vk-value VK_DESCRIPTOR_TYPE_SAMPLED_IMAGE)
                    :p-image-info (at VkDescriptorImageInfo :image-view (vk-tag-handle #x2B 7))))
        (gfx (vkm-gfx *m*)))
    (vk/cmd-push-descriptor-set2 *m* (at VkPushDescriptorSetInfo :stage-flags (vk-value VK_SHADER_STAGE_COMPUTE_BIT)
                                         :descriptor-write-count 1 :p-descriptor-writes writes))
    (format t "pushed for compute: binding 3 bound ~D~%" (gs descriptor 3 bound))
    (vk/cmd-push-descriptor-set2 *m* (at VkPushDescriptorSetInfo :stage-flags gfx-stages
                                         :descriptor-write-count 1 :p-descriptor-writes writes))
    (format t "pushed for graphics: binding 3 bound ~D~%" (gs descriptor 3 bound))
    (let ((sets (words #x1234 0)))
      (vk/cmd-bind-descriptor-sets2 *m* (at VkBindDescriptorSetsInfo :stage-flags gfx-stages :first-set 1
                                            :descriptor-set-count 1 :p-descriptor-sets sets))
      (format t "set 1 bound: ~X~%" (gs descriptor-set 1 handle))))
  ;; host image copies
  (let ((image (vk-tag-handle #x1A 1)) (other (vk-tag-handle #x1A 2))
        (general (vk-value VK_IMAGE_LAYOUT_GENERAL))
        (dst-opt (vk-value VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL)))
    (flet ((say (what)
             (format t "~A: layouts ~D ~D, raced ~D ~D~%" what
                     (aref (vkm-layout *m*) 33) (aref (vkm-layout *m*) 34)
                     (aref (vkm-raced *m*) 33) (aref (vkm-raced *m*) 34))))
      (vk/transition-image-layout *m* dev 1 (at VkHostImageLayoutTransitionInfo :image image :new-layout general))
      (vk/transition-image-layout *m* dev 1 (at VkHostImageLayoutTransitionInfo :image other :new-layout general))
      (say "both to general")
      (vk/copy-memory-to-image *m* dev (at VkCopyMemoryToImageInfo :dst-image image :dst-image-layout general))
      (vk/copy-image-to-image *m* dev (at VkCopyImageToImageInfo :src-image image :src-image-layout general
                                          :dst-image other :dst-image-layout general))
      (vk/copy-image-to-memory *m* dev (at VkCopyImageToMemoryInfo :src-image other :src-image-layout general))
      (say "copied")
      (vk/copy-image-to-memory *m* dev (at VkCopyImageToMemoryInfo :src-image other :src-image-layout dst-opt))
      (say "read with a wrong layout"))))
