;;;; gpustate.lisp - Arm Mali Bifrost/Valhall declarative GPU state-shadow and fast-clear metadata profiles.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Framebuffer descriptor pass split vs draw descriptors; AFBC (docs/gpustate.md).

(in-package :core)

(define-gpu-state-profile :mali
  :architecture :tbdr
  :context-roll-depth 0
  :batch-rules (:max-ib-dwords 16384
                :coalesce-contiguous-regs nil
                :max-draws-per-flush 512
                :prefer-inline-constants-max-bytes 128
                :reorder-window 16
                :preserve-draw-order-on-hazard t)
  :groups ((:render-target :id 0 :slots 8 :class :job-desc :rolls-context t :stall-cost 38 :write-cost 4
                           :reg-base 0 :doc "MALI_FRAMEBUFFER_PARAMETERS / tile-pass split")
           (:depth-stencil :id 1 :slots 4 :class :job-desc :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base 0 :doc "RENDERER_STATE depth/stencil descriptor")
           (:blend         :id 2 :slots 4 :class :job-desc :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base 0 :doc "MALI_BLEND descriptor")
           (:raster        :id 3 :slots 4 :class :job-desc :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base 0 :doc "MALI_PRIMITIVE / DRAW descriptor")
           (:viewport      :id 4 :slots 4 :class :job-desc :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base 0 :doc "MALI_VIEWPORT descriptor")
           (:scissor       :id 5 :slots 2 :class :job-desc :rolls-context nil :stall-cost 0 :write-cost 1
                           :reg-base 0 :doc "Scissor descriptor")
           (:pipeline-vs   :id 6 :slots 4 :class :job-desc :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base 0 :doc "Vertex shader descriptor")
           (:pipeline-ps   :id 7 :slots 4 :class :job-desc :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base 0 :doc "Fragment shader descriptor")
           (:sh-constants  :id 8 :slots 8 :class :job-desc :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base 0 :doc "FAU push uniform buffer")
           (:bindings      :id 9 :slots 8 :class :job-desc :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base 0 :doc "Resource table descriptors")))

(define-gpu-meta-profile :mali
  :doc "Arm Mali AFBC framebuffer compression and tile-local fast-clear"
  :color-meta (:scheme :afbc :fast-clear t :clear-color-mode :tile-clear :zbc-slots 0
               :sample-compressed t :sample-fast-clear :direct
               :compute-read-mode :direct :compute-write-mode :decompress
               :scanout-compressed t :scanout-fast-clear :direct
               :copy-src-mode :direct :cpu-readback-mode :decompress
               :fast-clear-cost 8 :full-clear-cost 280
               :partial-resolve-cost 55 :full-resolve-cost 150 :decompress-cost 210)
  :depth-meta (:scheme :afbc-depth :fast-clear t :clear-depth-mode :tile-clear :zbc-slots 0
               :sample-compressed t :sample-fast-clear :direct
               :compute-read-mode :full-resolve :compute-write-mode :decompress
               :copy-src-mode :full-resolve :cpu-readback-mode :decompress
               :fast-clear-cost 8 :full-clear-cost 250
               :partial-resolve-cost 50 :full-resolve-cost 140 :decompress-cost 190))
