;;;; gpustate.lisp - AMD RDNA declarative GPU state-shadow and fast-clear metadata profiles.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; PM4 Type-3 SET_CONTEXT_REG vs SET_SH_REG/SET_UCONFIG_REG; DCC/CMASK + HTILE (docs/gpustate.md).

(in-package :core)

(define-gpu-state-profile :rdna
  :architecture :imr
  :context-roll-depth 8
  :batch-rules (:max-ib-dwords 16384
                :coalesce-contiguous-regs t
                :max-draws-per-flush 256
                :prefer-inline-constants-max-bytes 64
                :reorder-window 16
                :preserve-draw-order-on-hazard t)
  :groups ((:render-target :id 0 :slots 8 :class :context-reg :rolls-context t :stall-cost 45 :write-cost 4
                           :reg-base #x28C60 :doc "CB_COLOR0_BASE..ATTRIB (context roll)")
           (:depth-stencil :id 1 :slots 6 :class :context-reg :rolls-context t :stall-cost 40 :write-cost 4
                           :reg-base #x28040 :doc "DB_Z_INFO / DB_DEPTH_CONTROL / DB_STENCIL_CONTROL")
           (:blend         :id 2 :slots 4 :class :context-reg :rolls-context t :stall-cost 35 :write-cost 4
                           :reg-base #x28780 :doc "CB_BLEND0_CONTROL / CB_TARGET_MASK")
           (:raster        :id 3 :slots 4 :class :context-reg :rolls-context t :stall-cost 35 :write-cost 4
                           :reg-base #x28810 :doc "PA_SU_SC_MODE_CNTL / PA_CL_CLIP_CNTL")
           (:viewport      :id 4 :slots 6 :class :context-reg :rolls-context t :stall-cost 30 :write-cost 4
                           :reg-base #x2843C :doc "PA_CL_VPORT_XSCALE..ZOFFSET")
           (:scissor       :id 5 :slots 2 :class :context-reg :rolls-context t :stall-cost 25 :write-cost 4
                           :reg-base #x28250 :doc "PA_SC_VPORT_SCISSOR_0_TL/BR")
           (:pipeline-vs   :id 6 :slots 4 :class :sh-reg      :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base #x2C48  :doc "SPI_SHADER_PGM_LO_VS / RSRC1..2 (zero context roll)")
           (:pipeline-ps   :id 7 :slots 4 :class :sh-reg      :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base #x2C08  :doc "SPI_SHADER_PGM_LO_PS / RSRC1..2 (zero context roll)")
           (:sh-constants  :id 8 :slots 8 :class :sh-reg      :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base #x2C4C  :doc "SPI_SHADER_USER_DATA_* push constants (zero roll)")
           (:bindings      :id 9 :slots 8 :class :sh-reg      :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base #x2C54  :doc "Descriptor table user SGPRs (zero roll)")
           (:uconfig       :id 10 :slots 4 :class :uconfig-reg :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base #x30908 :doc "VGT_PRIMITIVE_TYPE / IA_MULTI_VGT_PARAM (zero roll)")))

(define-gpu-meta-profile :rdna
  :doc "AMD RDNA DCC + CMASK colour compression/fast-clear and HTILE depth/stencil fast-clear"
  :color-meta (:scheme :dcc :secondary :cmask :fast-clear t :clear-color-mode :arbitrary :zbc-slots 0
               :sample-compressed t :sample-fast-clear :color-update
               :compute-read-mode :color-update :compute-write-mode :decompress
               :scanout-compressed t :scanout-fast-clear :partial-resolve
               :copy-src-mode :color-update :cpu-readback-mode :decompress
               :fast-clear-cost 12 :full-clear-cost 400
               :partial-resolve-cost 80 :full-resolve-cost 220 :decompress-cost 280)
  :depth-meta (:scheme :htile :fast-clear t :clear-depth-mode :zero-one-only :zbc-slots 0
               :sample-compressed t :sample-fast-clear :full-resolve
               :compute-read-mode :full-resolve :compute-write-mode :decompress
               :copy-src-mode :full-resolve :cpu-readback-mode :decompress
               :fast-clear-cost 10 :full-clear-cost 350
               :partial-resolve-cost 70 :full-resolve-cost 200 :decompress-cost 240))
