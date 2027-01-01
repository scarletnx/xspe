;;;; gpustate.lisp - Qualcomm Adreno declarative GPU state-shadow and fast-clear metadata profiles.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; PM4 TYPE4 vs TYPE7/HLSQ; UBWC + LRZ (docs/gpustate.md).

(in-package :core)

(define-gpu-state-profile :adreno
  :architecture :tbdr
  :context-roll-depth 4
  :batch-rules (:max-ib-dwords 16384
                :coalesce-contiguous-regs t
                :max-draws-per-flush 512
                :prefer-inline-constants-max-bytes 128
                :reorder-window 16
                :preserve-draw-order-on-hazard t)
  :groups ((:render-target :id 0 :slots 8 :class :pm4-type4 :rolls-context t :stall-cost 30 :write-cost 3
                           :reg-base #x8820 :doc "RB_MRT0_BUF_INFO..FLAG_BUFFER")
           (:depth-stencil :id 1 :slots 6 :class :pm4-type4 :rolls-context t :stall-cost 28 :write-cost 3
                           :reg-base #x8870 :doc "RB_DEPTH_CNTL / RB_STENCIL_CONTROL / GRAS_LRZ_CNTL")
           (:blend         :id 2 :slots 4 :class :pm4-type4 :rolls-context t :stall-cost 24 :write-cost 3
                           :reg-base #x8860 :doc "RB_MRT0_BLEND_CONTROL")
           (:raster        :id 3 :slots 4 :class :pm4-type4 :rolls-context t :stall-cost 22 :write-cost 3
                           :reg-base #x8100 :doc "GRAS_SU_CNTL / GRAS_CL_CNTL")
           (:viewport      :id 4 :slots 6 :class :pm4-type4 :rolls-context t :stall-cost 18 :write-cost 3
                           :reg-base #x8102 :doc "GRAS_CL_VPORT_XOFFSET_0..ZSCALE_0")
           (:scissor       :id 5 :slots 2 :class :pm4-type4 :rolls-context t :stall-cost 14 :write-cost 3
                           :reg-base #x80B0 :doc "GRAS_SC_WINDOW_SCISSOR_TL/BR")
           (:pipeline-vs   :id 6 :slots 4 :class :hlsq      :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base #xA800 :doc "SP_VS_OBJ_START / SP_VS_CTRL_REG0")
           (:pipeline-ps   :id 7 :slots 4 :class :hlsq      :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base #xA980 :doc "SP_FS_OBJ_START / SP_FS_CTRL_REG0")
           (:sh-constants  :id 8 :slots 8 :class :pm4-type7 :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base #xB980 :doc "CP_LOAD_STATE6 HLSQ inline constants")
           (:bindings      :id 9 :slots 8 :class :pm4-type7 :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base #xB9A0 :doc "CP_LOAD_STATE6 bindless texture/sampler state")))

(define-gpu-meta-profile :adreno
  :doc "Qualcomm Adreno UBWC colour compression/fast-clear and LRZ hierarchical depth"
  :color-meta (:scheme :ubwc :fast-clear t :clear-color-mode :tile-clear :zbc-slots 0
               :sample-compressed t :sample-fast-clear :direct
               :compute-read-mode :direct :compute-write-mode :decompress
               :scanout-compressed t :scanout-fast-clear :direct
               :copy-src-mode :direct :cpu-readback-mode :decompress
               :fast-clear-cost 8 :full-clear-cost 300
               :partial-resolve-cost 60 :full-resolve-cost 160 :decompress-cost 220)
  :depth-meta (:scheme :lrz :fast-clear t :clear-depth-mode :arbitrary :zbc-slots 0
               :sample-compressed nil :sample-fast-clear :full-resolve
               :compute-read-mode :full-resolve :compute-write-mode :decompress
               :copy-src-mode :full-resolve :cpu-readback-mode :decompress
               :fast-clear-cost 8 :full-clear-cost 260
               :partial-resolve-cost 50 :full-resolve-cost 150 :decompress-cost 200))
