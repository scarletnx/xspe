;;;; gpustate.lisp - Intel Gen9-Xe3P (i915) declarative GPU state-shadow and fast-clear metadata profiles.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; genxml PIPELINE_SELECT/3DSTATE stall vs push constants; CCS_E/D + HiZ (docs/gpustate.md).

(in-package :core)

(define-gpu-state-profile :i915
  :architecture :imr
  :context-roll-depth 1
  :batch-rules (:max-ib-dwords 8192
                :coalesce-contiguous-regs nil
                :max-draws-per-flush 128
                :prefer-inline-constants-max-bytes 256
                :reorder-window 16
                :preserve-draw-order-on-hazard t)
  :groups ((:pipeline-select :id 0 :slots 2 :class :3dstate-stall :rolls-context t :stall-cost 80 :write-cost 4
                             :reg-base #x6904 :doc "PIPELINE_SELECT 3D/GPGPU (requires PIPE_CONTROL stall)")
           (:state-base      :id 1 :slots 4 :class :3dstate-stall :rolls-context t :stall-cost 70 :write-cost 6
                             :reg-base #x6101 :doc "STATE_BASE_ADDRESS (requires pipeline flush)")
           (:render-target   :id 2 :slots 6 :class :3dstate-stall :rolls-context t :stall-cost 36 :write-cost 4
                             :reg-base #x7805 :doc "3DSTATE_DRAWING_RECTANGLE / RT surface state")
           (:depth-stencil   :id 3 :slots 6 :class :3dstate-stall :rolls-context t :stall-cost 34 :write-cost 4
                             :reg-base #x7805 :doc "3DSTATE_DEPTH_BUFFER / 3DSTATE_WM_DEPTH_STENCIL")
           (:blend           :id 4 :slots 4 :class :3dstate-stall :rolls-context t :stall-cost 28 :write-cost 4
                             :reg-base #x7824 :doc "3DSTATE_BLEND_STATE_POINTERS")
           (:raster          :id 5 :slots 4 :class :3dstate-stall :rolls-context t :stall-cost 26 :write-cost 4
                             :reg-base #x7850 :doc "3DSTATE_RASTER / 3DSTATE_SF")
           (:viewport        :id 6 :slots 4 :class :3dstate-cheap :rolls-context nil :stall-cost 0 :write-cost 2
                             :reg-base #x7823 :doc "3DSTATE_VIEWPORT_STATE_POINTERS_SF_CLIP")
           (:scissor         :id 7 :slots 2 :class :3dstate-cheap :rolls-context nil :stall-cost 0 :write-cost 2
                             :reg-base #x780F :doc "3DSTATE_SCISSOR_STATE_POINTERS")
           (:pipeline-vs     :id 8 :slots 4 :class :3dstate-cheap :rolls-context nil :stall-cost 0 :write-cost 3
                             :reg-base #x7810 :doc "3DSTATE_VS")
           (:pipeline-ps     :id 9 :slots 4 :class :3dstate-cheap :rolls-context nil :stall-cost 0 :write-cost 3
                             :reg-base #x7820 :doc "3DSTATE_PS")
           (:sh-constants    :id 10 :slots 8 :class :3dstate-cheap :rolls-context nil :stall-cost 0 :write-cost 2
                             :reg-base #x7815 :doc "3DSTATE_CONSTANT_VS/PS push constants (zero stall)")
           (:bindings        :id 11 :slots 8 :class :3dstate-cheap :rolls-context nil :stall-cost 0 :write-cost 2
                             :reg-base #x7826 :doc "3DSTATE_BINDING_TABLE_POINTERS_*")))

(define-gpu-meta-profile :i915
  :doc "Intel Gen/Xe CCS_E/CCS_D colour control surface and HiZ hierarchical depth fast-clear"
  :color-meta (:scheme :ccs-e :secondary :ccs-d :fast-clear t :clear-color-mode :arbitrary :zbc-slots 0
               :sample-compressed t :sample-fast-clear :partial-resolve
               :compute-read-mode :partial-resolve :compute-write-mode :decompress
               :scanout-compressed t :scanout-fast-clear :partial-resolve
               :copy-src-mode :partial-resolve :cpu-readback-mode :full-resolve
               :fast-clear-cost 14 :full-clear-cost 420
               :partial-resolve-cost 65 :full-resolve-cost 210 :decompress-cost 250)
  :depth-meta (:scheme :hiz :fast-clear t :clear-depth-mode :arbitrary :zbc-slots 0
               :sample-compressed nil :sample-fast-clear :full-resolve
               :compute-read-mode :full-resolve :compute-write-mode :decompress
               :copy-src-mode :full-resolve :cpu-readback-mode :full-resolve
               :fast-clear-cost 12 :full-clear-cost 380
               :partial-resolve-cost 60 :full-resolve-cost 190 :decompress-cost 220))
