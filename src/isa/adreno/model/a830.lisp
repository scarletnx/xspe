;;;; a830.lisp - the Adreno model a830: an a8xx (gen 1), the Snapdragon 8 Elite's GPU (the POCO F8's).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; :chip is the register database's variant (A8XX, 8), :isa-gen ir3's generation as isaspec counts
;;;; it (800). The rest are Mesa's freedreno_devices.py ([MESAFD]) for the chip ids 0xffff44050000,
;;;; 0xffff44050001 and 0x44050001 (the last the id KGSL reports): a7xx_base, a7xx_gen3, a8xx_base,
;;;; a8xx_gen1, 6 CCUs in 3 slices, tiles aligned to 96 x 32 and at most 16416 x 16384, 32 VSC pipes,
;;;; 32 KiB of compute shared memory, wave granularity 2, 4096 fibers per SP. :f16-denormals: an a8xx keeps
;;;; 16-bit denormals (turnip's shaderDenormPreserveFloat16, tu_device.cc); 32-bit ones flush on every chip.
;;;; :dp4acc-compliant is a7xx_gen3's has_compliant_dp4acc: dp4acc with a signed second source and a (sat)
;;;; that works for unsigned bytes (alu.lisp). :ccu-sysmem-color-offset and :ccu-sysmem-depth-offset are the CCU's layout
;;;; in sysmem mode turnip writes on this GPU (RB_CCU_CACHE_CNTL 0x087009f0 in its capture on the POCO F8 Pro;
;;;; present.lisp), matching Mesa's a8xx_gen1 GMEM carve-out from :gmem-size 12582912 (12 MiB) across 6 CCUs
;;;; (:sysmem-vpc-bv-pos-buf-size 32 KiB, :sysmem-vpc-attr-buf-size 128 KiB, :sysmem-vpc-pos-buf-size 64 KiB,
;;;; :sysmem-ccu-color-per-ccu 128 KiB, :sysmem-ccu-depth-per-ccu 256 KiB). :gmem-size, :ubwc-mode (5 = UBWC 5.0),
;;;; :highest-bank-bit (16) and :uche-gmem-vaddr (#x4000000) are the hardware facts measured through KGSL on the
;;;; POCO F8 Pro (ubwc.lisp, present.lisp). :scanout-ubwc: the display's buffers asked UBWC, as gralloc gives them
;;;; on the F8 (tests/isa/adreno/ahbprobe.c).

(in-package :isa.adreno)

(defmodel a830 :family adreno :isa adreno :role :gpu
  :doc "Adreno 830 (a8xx gen 1): the Snapdragon 8 Elite's GPU"
  :chip 8 :isa-gen 800 :chip-id #x44050001
  :num-ccu 6 :num-slices 3 :tile-align-w 96 :tile-align-h 32 :tile-max-w 16416 :tile-max-h 16384
  :num-vsc-pipes 32 :cs-shared-mem-size 32768 :wave-granularity 2 :fibers-per-sp 4096
  :gmem-size 12582912 :ubwc-mode 5 :highest-bank-bit 16 :uche-gmem-vaddr #x4000000
  :f16-denormals :keep :dp4acc-compliant t :ccu-sysmem-color-offset #x9F0000 :ccu-sysmem-depth-offset #x870000
  :sysmem-ccu-color-per-ccu 131072 :sysmem-ccu-depth-per-ccu 262144
  :sysmem-vpc-attr-buf-size 131072 :sysmem-vpc-pos-buf-size 65536 :sysmem-vpc-bv-pos-buf-size 32768
  :scanout-ubwc t
  ;; the present's KGSL calls, their CPU on the calling thread (median, p99 ns): tests/isa/adreno/presentwin.lisp on
  ;; the F8, 600 frames into UBWC buffers, 2026-12-09. The wait's is a retired copy's: the call alone
  :kgsl-calls (("IOCTL_KGSL_GPU_COMMAND" 35313 123282) ("IOCTL_KGSL_TIMESTAMP_EVENT" 10000 50729)
               ("IOCTL_KGSL_DEVICE_WAITTIMESTAMP_CTXTID" 23750 123333)))
