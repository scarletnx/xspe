;;;; vk_no_attach_pass.lisp - GPU-free unit test (present_vk_no_attach_pass):
;;;;   Verify attachmentless dynamic rendering in Vulkan present-pass, vk-emit-begin-rendering,
;;;;   and vk-emit-graphics-pipeline across SSBO (*present-win-written*), storage image
;;;;   (*present-frag-sto-mask*), occlusion query (pr-zpass-count), stream-out, side-effectless
;;;;   refusal, clear=1 refusal after an open attachmentless pass, pass switching, and reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *vnap-pass* 0)
(defparameter *vnap-fail* 0)
(defparameter *vnap-br-calls* 0)
(defparameter *vnap-br-cc* #xFFFFFFFF)
(defparameter *vnap-br-cptr* 1)
(defparameter *vnap-br-dptr* 1)
(defparameter *vnap-br-sptr* 1)
(defparameter *vnap-br-w* 0)
(defparameter *vnap-br-h* 0)
(defparameter *vnap-pipe-cc* #xFFFFFFFF)
(defparameter *vnap-pipe-cptr* 1)
(defparameter *vnap-pipe-bc* #xFFFFFFFF)
(defparameter *vnap-pipe-bptr* 1)
(defparameter *vnap-pipe-logic* 1)

(defun vnap-check (label ok)
  (if ok
      (setq *vnap-pass* (+ *vnap-pass* 1))
      (progn
        (setq *vnap-fail* (+ *vnap-fail* 1))
        (format t "FAIL ~A~%" label))))

;; Match C present.c: host_vkp_image_view(0) returns VK_NULL_HANDLE (0).
(let ((orig-iv (symbol-function 'host-vkp-image-view)))
  (setf (symbol-function 'host-vkp-image-view)
        (lambda (img) (if (= img 0) 0 (funcall orig-iv img)))))

(let ((orig-br (symbol-function 'isa.vk::host-vk-cmd-begin-rendering)))
  (setf (symbol-function 'isa.vk::host-vk-cmd-begin-rendering)
        (lambda (cb info)
          (setq *vnap-br-calls* (+ *vnap-br-calls* 1)
                *vnap-br-cc* (vk-read *present-arena* VkRenderingInfo info :color-attachment-count)
                *vnap-br-cptr* (vk-read *present-arena* VkRenderingInfo info :p-color-attachments)
                *vnap-br-dptr* (vk-read *present-arena* VkRenderingInfo info :p-depth-attachment)
                *vnap-br-sptr* (vk-read *present-arena* VkRenderingInfo info :p-stencil-attachment)
                *vnap-br-w* (vk-read *present-arena* VkRenderingInfo info :render-area.extent.width)
                *vnap-br-h* (vk-read *present-arena* VkRenderingInfo info :render-area.extent.height))
          (funcall orig-br cb info))))

(let ((orig-pipe (symbol-function 'isa.vk::host-vk-create-graphics-pipelines)))
  (setf (symbol-function 'isa.vk::host-vk-create-graphics-pipelines)
        (lambda (dev cache count infos alloc out)
          (let* ((a *present-arena*)
                 (rend (vk-read a VkGraphicsPipelineCreateInfo infos :p-next))
                 (cb (vk-read a VkGraphicsPipelineCreateInfo infos :p-color-blend-state)))
            (setq *vnap-pipe-cc* (vk-read a VkPipelineRenderingCreateInfo rend :color-attachment-count)
                  *vnap-pipe-cptr* (vk-read a VkPipelineRenderingCreateInfo rend :p-color-attachment-formats)
                  *vnap-pipe-bc* (vk-read a VkPipelineColorBlendStateCreateInfo cb :attachment-count)
                  *vnap-pipe-bptr* (vk-read a VkPipelineColorBlendStateCreateInfo cb :p-attachments)
                  *vnap-pipe-logic* (vk-read a VkPipelineColorBlendStateCreateInfo cb :logic-op-enable)))
          (funcall orig-pipe dev cache count infos alloc out))))

(defun vnap-make-empty-gfx ()
  (let ((g (make-gfx)))
    (setf (gfx-ref g pass x) 0 (gfx-ref g pass y) 0
          (gfx-ref g pass width) 65536 (gfx-ref g pass height) 65536
          (gfx-ref g pass layers) 1
          (gfx-ref g color-target count) 4
          (gfx-ref g depth-attachment address) 0
          (gfx-ref g depth-target format) 0
          (gfx-ref g stream-out enable) 0)
    (dotimes (i 4)
      (setf (gfx-ref g attachment i address) 0
            (gfx-ref g color-target i format) 0
            (gfx-ref g blend i write-mask) #xF
            (gfx-ref g blend i write-enable) 1))
    g))

(defun run-vnap-tests ()
  (present-open 64 64 0)
  (present-frame *present*)
  (let* ((p *present*)
         (g (vnap-make-empty-gfx))
         (max-w (max 1 (wrap 32 (isa.vk:vk-limit-rt isa.vk::max-framebuffer-width))))
         (max-h (max 1 (wrap 32 (isa.vk:vk-limit-rt isa.vk::max-framebuffer-height)))))
    ;; 1. Side-effectless attachmentless draw is refused
    (setq *present-win-written* 0 *present-frag-sto-mask* 0)
    (setf (pr-zpass-count p) 0)
    (vnap-check "no side effects returns 0" (= (present-pass p g 0) 0))

    ;; 2. SSBO write (*present-win-written* = 1) opens attachmentless pass with clamped extent & n=0
    (setq *present-win-written* 1 *vnap-br-calls* 0)
    (vnap-check "ssbo win-written opens pass" (= (present-pass p g 0) 1))
    (vnap-check "ssbo pass count = 0" (= (pr-pass-count p) 0))
    (vnap-check "ssbo pass depth = 0" (= (pr-pass-depth p) 0))
    (vnap-check "ssbo pass width clamped" (= (pr-pass-width p) max-w))
    (vnap-check "ssbo pass height clamped" (= (pr-pass-height p) max-h))
    (vnap-check "begin-rendering emitted once" (= *vnap-br-calls* 1))
    (vnap-check "begin-rendering colorAttachmentCount = 0" (= *vnap-br-cc* 0))
    (vnap-check "begin-rendering pColorAttachments = NULL" (= *vnap-br-cptr* 0))
    (vnap-check "begin-rendering pDepthAttachment = NULL" (= *vnap-br-dptr* 0))
    (vnap-check "begin-rendering pStencilAttachment = NULL" (= *vnap-br-sptr* 0))
    (vnap-check "begin-rendering extent clamped" (and (= *vnap-br-w* max-w) (= *vnap-br-h* max-h)))

    ;; 3. Pipeline emitted for attachmentless pass has 0 color/blend attachments and logicOpEnable=0
    (let ((pg (make-gfx)))
      (setf (gfx-ref pg program (gfx-code shade-stage vertex) identity) #x1001
            (gfx-ref pg program (gfx-code shade-stage fragment) identity) #x1002
            (gfx-ref pg color-target count) 0
            (gfx-ref pg blend count) 0
            (gfx-ref pg logic-op enable) 1
            (gfx-ref pg viewport count) 1
            (gfx-ref pg scissor count) 1
            (gfx-ref pg multisample samples) 1)
      (vk-emit-graphics-pipeline *present-arena* (pr-device p) (pr-layout p) pg (present-dynamic))
      (vka-reset *present-arena*)
      (vnap-check "pipeline colorAttachmentCount = 0" (= *vnap-pipe-cc* 0))
      (vnap-check "pipeline pColorAttachmentFormats = NULL" (= *vnap-pipe-cptr* 0))
      (vnap-check "pipeline blend attachmentCount = 0" (= *vnap-pipe-bc* 0))
      (vnap-check "pipeline pAttachments = NULL" (= *vnap-pipe-bptr* 0))
      (vnap-check "pipeline logicOpEnable = 0 when bc=0" (= *vnap-pipe-logic* 0)))

    ;; 4. clear=1 immediately after open attachmentless pass must still return 0 (even with win-written=1)
    (setf (gfx-ref g color-target count) 0)
    (vnap-check "clear=1 refused after open attachmentless pass" (= (present-pass p g 1) 0))

    ;; 5. Side-effectless draw immediately after open attachmentless pass must return 0 (fast-path guard)
    (setq *present-win-written* 0)
    (vnap-check "side-effectless refused after open attachmentless pass" (= (present-pass p g 0) 0))

    ;; 6. Storage image (*present-frag-sto-mask* = 1) reuses open attachmentless pass without restarting
    (setq *present-frag-sto-mask* 1)
    (vnap-check "frag-sto opens/reuses pass" (= (present-pass p g 0) 1))
    (vnap-check "frag-sto did not restart pass" (= *vnap-br-calls* 1))
    (setq *present-frag-sto-mask* 0)

    ;; 7. Occlusion query (pr-zpass-count = 1) permitted
    (setf (pr-zpass-count p) 1)
    (vnap-check "zpass opens/reuses pass" (= (present-pass p g 0) 1))
    (setf (pr-zpass-count p) 0)

    ;; 8. Stream-out permitted
    (setf (gfx-ref g stream-out enable) 1)
    (vnap-check "stream-out opens/reuses pass" (= (present-pass p g 0) 1))
    (setf (gfx-ref g stream-out enable) 0)

    ;; 9. Attachmentless <-> normal pass switch
    (let ((gn (make-gfx)))
      (setf (gfx-ref gn pass x) 0 (gfx-ref gn pass y) 0
            (gfx-ref gn pass width) 64 (gfx-ref gn pass height) 64
            (gfx-ref gn pass layers) 1
            (gfx-ref gn color-target count) 1
            (gfx-ref gn attachment 0 address) #x100000
            (gfx-ref gn color-target 0 format) #x1F200
            (gfx-ref gn blend 0 write-mask) #xF
            (gfx-ref gn blend 0 write-enable) 1)
      (vnap-check "switch attachmentless -> normal pass" (= (present-pass p gn 0) 1))
      (vnap-check "normal pass count = 1" (= (pr-pass-count p) 1))
      (vnap-check "normal pass emitted begin-rendering" (= *vnap-br-calls* 2))
      (setq *present-win-written* 1)
      (vnap-check "switch normal -> attachmentless pass" (= (present-pass p g 0) 1))
      (vnap-check "back to attachmentless count = 0" (= (pr-pass-count p) 0))
      (vnap-check "attachmentless pass restarted cleanly" (= *vnap-br-calls* 3)))

    ;; 10. present-reset-vk clears *present-win-written*
    (setq *present-win-written* 1)
    (present-reset-vk p)
    (vnap-check "present-reset-vk clears *present-win-written*" (= *present-win-written* 0)))
  (present-close)
  (format t "vk_no_attach_pass: ~D passed, ~D failed~%" *vnap-pass* *vnap-fail*)
  (assert (= *vnap-fail* 0)))

(run-vnap-tests)
