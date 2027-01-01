;;;; gpustate.lisp - NVIDIA WDDM D3DKMT declarative GPU state-shadow and fast-clear metadata profiles.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 3D class methods vs LOAD_INLINE_DATA; 16-entry ZBC + block-linear (docs/gpustate.md).

(in-package :core)

(define-gpu-state-profile :d3dkmt-nvidia
  :architecture :imr
  :context-roll-depth 4
  :batch-rules (:max-ib-dwords 32768
                :coalesce-contiguous-regs t
                :max-draws-per-flush 512
                :prefer-inline-constants-max-bytes 256
                :reorder-window 16
                :preserve-draw-order-on-hazard t)
  :groups ((:render-target :id 0 :slots 8 :class :class-method :rolls-context t :stall-cost 32 :write-cost 3
                           :reg-base #x0800 :doc "SET_CT_A..FORMAT 3D class methods")
           (:depth-stencil :id 1 :slots 6 :class :class-method :rolls-context t :stall-cost 28 :write-cost 3
                           :reg-base #x0FE0 :doc "SET_ZT_A..TEST 3D class methods")
           (:blend         :id 2 :slots 4 :class :class-method :rolls-context t :stall-cost 24 :write-cost 3
                           :reg-base #x133C :doc "SET_BLEND_* 3D class methods")
           (:raster        :id 3 :slots 4 :class :class-method :rolls-context t :stall-cost 22 :write-cost 3
                           :reg-base #x1918 :doc "SET_CULL_FACE / SET_FRONT_FACE")
           (:viewport      :id 4 :slots 6 :class :class-method :rolls-context t :stall-cost 16 :write-cost 3
                           :reg-base #x0A00 :doc "SET_VIEWPORT_SCALE_X..OFFSET_Z")
           (:scissor       :id 5 :slots 2 :class :class-method :rolls-context t :stall-cost 12 :write-cost 3
                           :reg-base #x0E04 :doc "SET_SCISSOR_HORIZONTAL/VERTICAL")
           (:pipeline-vs   :id 6 :slots 4 :class :class-method :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base #x2040 :doc "SET_PIPELINE_PROGRAM vertex stage")
           (:pipeline-ps   :id 7 :slots 4 :class :class-method :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base #x2140 :doc "SET_PIPELINE_PROGRAM fragment stage")
           (:sh-constants  :id 8 :slots 8 :class :inline-const :rolls-context nil :stall-cost 0 :write-cost 1
                           :reg-base #x2380 :doc "LOAD_CONSTANT_BUFFER inline constant data (zero roll)")
           (:bindings      :id 9 :slots 8 :class :inline-const :rolls-context nil :stall-cost 0 :write-cost 2
                           :reg-base #x2410 :doc "TIC/TSC/CB bind slots")))

(define-gpu-meta-profile :d3dkmt-nvidia
  :doc "NVIDIA 16-entry ZBC zero-bandwidth clear table and block-linear compressible PTEs"
  :color-meta (:scheme :zbc :fast-clear t :clear-color-mode :zbc-table :zbc-slots 16
               :sample-compressed t :sample-fast-clear :direct
               :compute-read-mode :direct :compute-write-mode :decompress
               :scanout-compressed t :scanout-fast-clear :direct
               :copy-src-mode :decompress :cpu-readback-mode :decompress
               :fast-clear-cost 10 :full-clear-cost 360
               :partial-resolve-cost 70 :full-resolve-cost 180 :decompress-cost 220)
  :depth-meta (:scheme :zbc-depth :fast-clear t :clear-depth-mode :zbc-table :zbc-slots 16
               :sample-compressed t :sample-fast-clear :direct
               :compute-read-mode :full-resolve :compute-write-mode :decompress
               :copy-src-mode :decompress :cpu-readback-mode :decompress
               :fast-clear-cost 10 :full-clear-cost 320
               :partial-resolve-cost 60 :full-resolve-cost 160 :decompress-cost 200))
