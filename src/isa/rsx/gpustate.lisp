;;;; gpustate.lisp - RSX NV40/G70 declarative GPU state-shadow and fast-clear metadata profiles.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; NV4097 FIFO surface/depth flushes vs VP/FP constants; ZCULL + tiled clear (docs/gpustate.md).

(in-package :core)

(define-gpu-state-profile :rsx
  :architecture :imr
  :context-roll-depth 2
  :batch-rules (:max-ib-dwords 8192
                :coalesce-contiguous-regs t
                :max-draws-per-flush 128
                :prefer-inline-constants-max-bytes 64
                :reorder-window 8
                :preserve-draw-order-on-hazard t)
  :groups ((:render-target :id 0 :slots 6 :class :fifo-method :rolls-context t :stall-cost 40 :write-cost 4
                           :reg-base #x0200 :doc "NV4097_SET_SURFACE_FORMAT..COLOR_OFFSET")
           (:depth-stencil :id 1 :slots 6 :class :fifo-method :rolls-context t :stall-cost 34 :write-cost 4
                           :reg-base #x0A6C :doc "NV4097_SET_DEPTH_TEST_ENABLE / ZCULL")
           (:blend         :id 2 :slots 4 :class :fifo-method :rolls-context t :stall-cost 22 :write-cost 3
                           :reg-base #x0310 :doc "NV4097_SET_BLEND_ENABLE..FUNC")
           (:raster        :id 3 :slots 4 :class :fifo-method :rolls-context t :stall-cost 20 :write-cost 3
                           :reg-base #x1834 :doc "NV4097_SET_CULL_FACE / FRONT_FACE")
           (:viewport      :id 4 :slots 6 :class :fifo-method :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base #x0A20 :doc "NV4097_SET_VIEWPORT_HORIZONTAL..OFFSET")
           (:scissor       :id 5 :slots 2 :class :fifo-method :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base #x08C0 :doc "NV4097_SET_SCISSOR_HORIZONTAL/VERTICAL")
           (:pipeline-vs   :id 6 :slots 4 :class :fifo-method :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base #x1E9C :doc "NV4097_SET_TRANSFORM_PROGRAM_START")
           (:pipeline-ps   :id 7 :slots 4 :class :fifo-method :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base #x08E4 :doc "NV4097_SET_SHADER_PROGRAM")
           (:sh-constants  :id 8 :slots 8 :class :fifo-method :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base #x1EFC :doc "NV4097_SET_TRANSFORM_CONSTANT")
           (:bindings      :id 9 :slots 8 :class :fifo-method :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base #x1A00 :doc "NV4097_SET_TEXTURE_OFFSET..FORMAT")))

(define-gpu-meta-profile :rsx
  :doc "RSX tiled-region colour clear and ZCULL hierarchical depth fast-clear"
  :color-meta (:scheme :tiled-clear :fast-clear t :clear-color-mode :arbitrary :zbc-slots 0
               :sample-compressed nil :sample-fast-clear :full-resolve
               :compute-read-mode :full-resolve :compute-write-mode :decompress
               :scanout-compressed nil :scanout-fast-clear :full-resolve
               :copy-src-mode :full-resolve :cpu-readback-mode :decompress
               :fast-clear-cost 15 :full-clear-cost 350
               :partial-resolve-cost 90 :full-resolve-cost 180 :decompress-cost 200)
  :depth-meta (:scheme :zcull :fast-clear t :clear-depth-mode :arbitrary :zbc-slots 0
               :sample-compressed nil :sample-fast-clear :full-resolve
               :compute-read-mode :full-resolve :compute-write-mode :decompress
               :copy-src-mode :full-resolve :cpu-readback-mode :decompress
               :fast-clear-cost 10 :full-clear-cost 320
               :partial-resolve-cost 80 :full-resolve-cost 160 :decompress-cost 180))
