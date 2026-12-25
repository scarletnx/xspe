;;;; a850.lisp - the Adreno model a850: an a8xx (gen 2), the Snapdragon 8 Elite Extreme Gen 6's (SM8975/Hawi) GPU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; :chip is the register database's variant (A8XX, 8), :isa-gen ir3's generation as isaspec counts it (800).
;;;; Hardware facts for SM8975 ("hawi", Motorola Signature 27 "wukong", kernel release MMI-A172CW.36-19-4
;;;; [MOTMSM-SM8975], GPL-2.0-only, facts only) and upstream Linux drm/msm a8xx / Mesa Turnip bring-up:
;;;;
;;;;   - :chip-id #x44051431: KGSL chip_id reported for Adreno 850v2 (exact MMI-A172CW.36-19-4 patch byte
;;;;     *(unverified)* until probed on hardware via /dev/kgsl-3d0).
;;;;   - :gmem-size 18874368 (18 MiB = #x1200000): on-chip GMEM reported for Adreno 850 / drm/msm a8xx.
;;;;   - :num-slices 3, :num-ccu 6: 3-slice sliced a8xx gen 2 architecture with 6 CCUs *(unverified)*.
;;;;   - :tile-align-w 96, :tile-align-h 32, :tile-max-w 16416, :tile-max-h 16384, :num-vsc-pipes 32,
;;;;     :cs-shared-mem-size 32768, :wave-granularity 2, :fibers-per-sp 4096 *(unverified: a8xx gen 1/2
;;;;     Turnip baseline, [MESAFD])*.
;;;;   - :ubwc-mode 6 (UBWC 6.0; UBWC v6/v7 reported for SM8975), :highest-bank-bit 16, :uche-gmem-vaddr
;;;;     #x4000000 *(unverified: a8xx flagship LPDDR5X/LPDDR6 baseline)*.
;;;;   - :f16-denormals :keep, :dp4acc-compliant t: a8xx architectural baseline ([MESAFD] tu_device.cc).
;;;;   - :ccu-sysmem-color-offset #xFF0000, :ccu-sysmem-depth-offset #xE70000: derived from the 18 MiB
;;;;     (:gmem-size #x1200000) carve-out across 6 CCUs matching present.lisp's fd6_calc_gmem_cache_offsets
;;;;     formula (:sysmem-vpc-bv-pos-buf-size 32 KiB, :sysmem-vpc-attr-buf-size 128 KiB,
;;;;     :sysmem-vpc-pos-buf-size 64 KiB, :sysmem-ccu-color-per-ccu 128 KiB, :sysmem-ccu-depth-per-ccu
;;;;     256 KiB) *(unverified against a hardware Turnip capture)*.
;;;;   - :matrix-alu t: dedicated Matrix ALU (MALU) block introduced on Adreno 850.

(in-package :isa.adreno)

(defmodel a850 :family adreno :isa adreno :role :gpu
  :doc "Adreno 850 (a8xx gen 2): the Snapdragon 8 Elite Extreme Gen 6 (SM8975/Hawi) GPU"
  :chip 8 :isa-gen 800 :chip-id #x44051431
  :num-ccu 6 :num-slices 3 :tile-align-w 96 :tile-align-h 32 :tile-max-w 16416 :tile-max-h 16384
  :num-vsc-pipes 32 :cs-shared-mem-size 32768 :wave-granularity 2 :fibers-per-sp 4096
  :gmem-size 18874368 :ubwc-mode 6 :highest-bank-bit 16 :uche-gmem-vaddr #x4000000
  :f16-denormals :keep :dp4acc-compliant t
  :ccu-sysmem-color-offset #xFF0000 :ccu-sysmem-depth-offset #xE70000
  :sysmem-ccu-color-per-ccu 131072 :sysmem-ccu-depth-per-ccu 262144
  :sysmem-vpc-attr-buf-size 131072 :sysmem-vpc-pos-buf-size 65536 :sysmem-vpc-bv-pos-buf-size 32768
  :scanout-ubwc t :matrix-alu t)
