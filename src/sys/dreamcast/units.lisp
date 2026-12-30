;;;; units.lisp - Dreamcast PVR2 and AICA :STREAM units planned by CORE:CONCPLAN (src/core/sched/unit.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declares two :STREAM units for Dreamcast:
;;;;   1. DC-PVR (:role :compute): asynchronous PowerVR2 software triangle rasterization (background clear +
;;;;      opaque / punch-through / translucent list passes into VRAM), drained before framebuffer scanout and
;;;;      before any SH-4 / DMA access to VRAM, TA FIFO/YUV, or PVR2 reset/re-render while a render is active.
;;;;   2. DC-AICA (:role :io-wait): asynchronous AICA 64-channel PCM/ADPCM/LPF synthesis, 128-step VLIW DSP,
;;;;      timers, RTC, ARM7DI sound CPU stepping, and host audio output, staged per sample and drained before
;;;;      SH-4 AICA register / Sound RAM / Holly SPU IRQ / G2 DMA / CD-DA state accesses (running inline when
;;;;      CD-DA disc streaming is active or an unmasked Holly SPU IRQ / SPU-triggered PVR-DMA is armed).
;;;;
;;;; CORE:CONCPLAN derives worker assignment and thread count from host topology and runtime self-timing
;;;; (no hardcoded thread counts, :work-ns literals, or unit-apart toggles); 1-thread, CTIL_ONE_THREAD,
;;;; non-:threads-host, and --deterministic runs fold both units inline automatically.

(in-package :sys.dreamcast)

;; Main-thread-only dirty flags so idle VRAM/TA/AICA accesses pay zero lock overhead:
;;   *dc-pvr-async-dirty*  non-zero while DC-PVR has in-flight software rasterization reading TA tris / writing VRAM.
;;   *dc-aica-async-dirty* non-zero while DC-AICA has staged or in-flight audio / ARM7DI work.
(declaim (type u8 *dc-pvr-async-dirty* *dc-aica-async-dirty*))
(defparameter *dc-pvr-async-dirty* 0)
(defparameter *dc-aica-async-dirty* 0)
(define-run-variables *dc-pvr-async-dirty* *dc-aica-async-dirty*)

(declaim (notinline dc-pvr-step dc-aica-step dc-aica-step-batch
                    holly-apply-spu-irq dc-units-reset))

(defunit dc-pvr
  :body dc-pvr-step :items 16 :batch 4 :arity 2
  :role :compute :switches 1
  :reads (vram ta-tris) :writes (vram) :pass-op :gfx-raster :pass-item :pixel
  :syncs ((pvr-vblank :wait-ns 15000 :late-weight 3)
          (pvr-vram   :wait-ns 15000 :late-weight 2)))

;; 44,100 Hz / 60 Hz = 735 samples/frame -> :items 1024 holds a full frame without ring-full stalls
;; when sharing a worker thread with DC-PVR on 2-core hosts; :batch 64 coalesces ~1.45 ms per lock acquire.
(defunit dc-aica
  :body dc-aica-step :batch-body dc-aica-step-batch :items 1024 :batch 64 :arity 1
  :role :io-wait :switches 1
  :reads (aica-ram) :writes (aica-ram pcm)
  :syncs ((aica-reg :wait-ns 10000 :late-weight 2)
          (aica-ram :wait-ns 12000 :late-weight 2))
  :leaves ((dc-aica-irq-leave :last ((k 1) val) (holly-apply-spu-irq val))))

(sched:define-unit-stream dc-pvr)
(sched:define-unit-stream dc-aica)

(defun dc-pvr-sync-all ()
  "Drain all in-flight DC-PVR rasterization work (zero lock cost when idle)."
  (when (/= *dc-pvr-async-dirty* 0)
    (dc-pvr-sync)
    (setq *dc-pvr-async-dirty* 0))
  nil)

(defun dc-aica-sync-all ()
  "Drain all staged and in-flight DC-AICA audio work and deliver any deferred Holly SPU IRQ."
  (when (/= *dc-aica-async-dirty* 0)
    (dc-aica-sync)
    (setq *dc-aica-async-dirty* 0))
  nil)
