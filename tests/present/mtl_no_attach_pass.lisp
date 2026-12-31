;;;; mtl_no_attach_pass.lisp - GPU-free unit test (present_mtl_no_attach_pass):
;;;;   Verify attachmentless render pass parity on Metal (mtlframe.lisp + isa/mtl/emit.lisp)
;;;;   across SSBO (*present-win-written*), storage image (*present-frag-sto-mask*), stream-out,
;;;;   side-effectless refusal, clear=1 refusal, and present-close reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *mnap-pass* 0)
(defparameter *mnap-fail* 0)
(defparameter *mnap-cc* #xFFFFFFFF)
(defparameter *mnap-cptr* 1)
(defparameter *mnap-w* 0)
(defparameter *mnap-h* 0)
(defparameter *mnap-pipe-cc* #xFFFFFFFF)
(defparameter *mnap-pipe-cptr* 1)

(defun mnap-check (label ok)
  (if ok
      (setq *mnap-pass* (+ *mnap-pass* 1))
      (progn
        (setq *mnap-fail* (+ *mnap-fail* 1))
        (format t "FAIL ~A~%" label))))

(let ((orig-enc (symbol-function 'isa.mtl::host-mtl-4-command-buffer-render-command-encoder-with-descriptor)))
  (setf (symbol-function 'isa.mtl::host-mtl-4-command-buffer-render-command-encoder-with-descriptor)
        (lambda (cb desc)
          (setq *mnap-cc* (mtl-read *present-arena* MtlRenderPassDesc desc :color-attachment-count)
                *mnap-cptr* (mtl-read *present-arena* MtlRenderPassDesc desc :color-attachments)
                *mnap-w* (mtl-read *present-arena* MtlRenderPassDesc desc :render-target-width)
                *mnap-h* (mtl-read *present-arena* MtlRenderPassDesc desc :render-target-height))
          (funcall orig-enc cb desc))))

(let ((orig-pso (symbol-function 'isa.mtl::host-mtl-device-new-render-pipeline-state-with-descriptor-error)))
  (setf (symbol-function 'isa.mtl::host-mtl-device-new-render-pipeline-state-with-descriptor-error)
        (lambda (dev desc err)
          (setq *mnap-pipe-cc* (mtl-read *present-arena* MtlRenderPipelineDesc desc :color-attachment-count)
                *mnap-pipe-cptr* (mtl-read *present-arena* MtlRenderPipelineDesc desc :color-attachments))
          (funcall orig-pso dev desc err))))

(defun run-mnap-tests ()
  (present-mtl-trace-reset nil)
  (let* ((m (make-mtl-model :arena *present-arena*))
         (*mtl-reference-model* m))
    (present-open 64 64 2)
    (present-frame *present*)
    (let* ((p *present*)
           (g (make-gfx))
           (max-dim (max 1 (wrap 32 (isa.mtl:mtl-limit isa.mtl::max-texture-dimension2d)))))
    (setf (gfx-ref g pass x) 0 (gfx-ref g pass y) 0
          (gfx-ref g pass width) 65536 (gfx-ref g pass height) 65536
          (gfx-ref g pass layers) 1
          (gfx-ref g color-target count) 4
          (gfx-ref g depth-attachment address) 0
          (gfx-ref g depth-target format) 0
          (gfx-ref g stream-out enable) 0)
    (setq *present-win-written* 0 *present-frag-sto-mask* 0)
    (mnap-check "mtl no side effects returns 0" (= (present-pass-with p g 0) 0))
    (setq *present-win-written* 1)
    (mnap-check "mtl clear=1 refused" (= (present-pass-with p g 1) 0))
    (mnap-check "mtl ssbo win-written opens pass" (= (present-pass-with p g 0) 1))
    (mnap-check "mtl pass count = 0" (= (pr-pass-count p) 0))
    (mnap-check "mtl pass depth = 0" (= (pr-pass-depth p) 0))
    (mnap-check "mtl desc colorAttachmentCount = 0" (= *mnap-cc* 0))
    (mnap-check "mtl desc colorAttachments = NULL" (= *mnap-cptr* 0))
    (mnap-check "mtl renderTargetWidth clamped" (= *mnap-w* max-dim))
    (mnap-check "mtl renderTargetHeight clamped" (= *mnap-h* max-dim))
    (let ((pg (make-gfx)))
      (setf (gfx-ref pg program (gfx-code shade-stage vertex) identity) #x1001
            (gfx-ref pg program (gfx-code shade-stage fragment) identity) #x1002
            (gfx-ref pg color-target count) 0
            (gfx-ref pg multisample samples) 1)
      (mtl-emit-render-pipeline *present-arena* (pr-device p) pg)
      (mtla-reset *present-arena*)
      (mnap-check "mtl pipeline colorAttachmentCount = 0" (= *mnap-pipe-cc* 0))
      (mnap-check "mtl pipeline colorAttachments = NULL" (= *mnap-pipe-cptr* 0)))
    (setq *present-win-written* 0 *present-frag-sto-mask* 1)
    (mnap-check "mtl frag-sto opens/reuses pass" (= (present-pass-with p g 0) 1))
    (setq *present-frag-sto-mask* 0)
    (setf (gfx-ref g stream-out enable) 1)
    (mnap-check "mtl stream-out opens/reuses pass" (= (present-pass-with p g 0) 1))
    (setf (gfx-ref g stream-out enable) 0)
    (mnap-check "mtl side-effectless refused after open pass" (= (present-pass-with p g 0) 0))
    (setq *present-win-written* 1 *present-frag-sto-mask* 2)
    (present-close)
    (mnap-check "mtl present-close resets side-effect flags"
                (and (= *present-win-written* 0) (= *present-frag-sto-mask* 0)))))
  (format t "mtl_no_attach_pass: ~D passed, ~D failed~%" *mnap-pass* *mnap-fail*)
  (assert (= *mnap-fail* 0)))

(run-mnap-tests)
