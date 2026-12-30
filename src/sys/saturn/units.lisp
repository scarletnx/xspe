;;;; units.lisp - Saturn VDP1/VDP2 and SCSP :STREAM units planned by CORE:CONCPLAN (src/core/sched/unit.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declares two :STREAM units for Saturn:
;;;;   1. SATURN-VDP (:role :compute): asynchronous VDP1 command-table rasterization, display-buffer erase,
;;;;      and Draw/Display framebuffer bank swap, drained before VDP2 scanout and before any CPU/DMA access
;;;;      that reads VDP1 status/framebuffer or writes VDP1 VRAM while a draw is active.
;;;;   2. SATURN-SCSP (:role :io-wait): asynchronous SCSP 32-slot PCM/FM/ADSR synthesis, 128-step VLIW DSP,
;;;;      CD-DA mixing, M68EC000 sound CPU stepping, and host audio output, staged across scanlines and
;;;;      drained before SH-2 Sound RAM / SCSP register / SCU Sound IRQ accesses (running inline when an
;;;;      unmasked SCU Sound Request IRQ is armed for cycle-exact delivery).
;;;;
;;;; CORE:CONCPLAN derives worker assignment and thread count from host topology and runtime self-timing
;;;; (no hardcoded thread counts, :work-ns literals, or unit-apart toggles); 1-thread, CTIL_ONE_THREAD,
;;;; non-:threads-host, and --deterministic runs fold both units inline automatically.

(in-package :sys.saturn)

;; SATURN-VDP stream command opcodes (arg0)
(defconstant +vdp-op-exec+      0 "execute VDP1 command table into Draw FB (arg1 = latched TVMR)")
(defconstant +vdp-op-erase+     1 "erase Display FB rect (arg1 = ewlr | ewrr<<16 | ewdr<<32 | tvmr<<48)")
(defconstant +vdp-op-swap+      2 "swap Draw/Display FB banks and shift EDSR.CEF->BEF / latch LOPR")
(defconstant +vdp-op-swap-exec+ 3 "swap Draw/Display FB banks then auto-plot PTMR=2 (arg1 = latched TVMR)")

;; Main-thread-only dirty flags so idle VRAM/SCSP accesses pay zero lock overhead:
;;   *vdp-async-dirty*  bit 0: async VDP1 exec reading VDP1 VRAM; bit 1: async erase/swap touching FB/FB-disp.
;;   *scsp-async-dirty* non-zero while SATURN-SCSP has staged or in-flight audio work.
(declaim (type u8 *vdp-async-dirty* *scsp-async-dirty*))
(defparameter *vdp-async-dirty* 0)
(defparameter *scsp-async-dirty* 0)
(define-run-variables *vdp-async-dirty* *scsp-async-dirty*)

(declaim (notinline saturn-vdp-step saturn-scsp-step saturn-scsp-step-batch
                    scu-raise-sound-irq saturn-units-reset))

(defunit saturn-vdp
  :body saturn-vdp-step :items 16 :batch 4 :arity 2
  :role :compute :switches 1
  :reads (vdp1-vram) :writes (vdp1-fb vdp1-fb-disp) :pass-op :gfx-raster :pass-item :pixel
  :syncs ((vdp-vblank :wait-ns 15000 :late-weight 3)
          (vdp-vram   :wait-ns 15000 :late-weight 2)))

(defunit saturn-scsp
  :body saturn-scsp-step :batch-body saturn-scsp-step-batch :items 128 :batch 16 :arity 1
  :role :io-wait :switches 1
  :reads (scsp-ram) :writes (scsp-ram pcm)
  :syncs ((scsp-reg :wait-ns 10000 :late-weight 2)
          (scsp-ram :wait-ns 12000 :late-weight 2))
  :leaves ((saturn-scsp-irq-leave :once () (scu-raise-sound-irq))))

(sched:define-unit-stream saturn-vdp)
(sched:define-unit-stream saturn-scsp)

(defun saturn-vdp-sync-all ()
  "Drain all in-flight SATURN-VDP work (zero lock cost when idle)."
  (when (/= *vdp-async-dirty* 0)
    (saturn-vdp-sync)
    (setq *vdp-async-dirty* 0))
  nil)

(defun saturn-vdp-sync-vram ()
  "Drain SATURN-VDP only when an async VDP1 command-table draw is reading VDP1 VRAM."
  (when (logbitp 0 *vdp-async-dirty*)
    (saturn-vdp-sync)
    (setq *vdp-async-dirty* 0))
  nil)

(defun saturn-scsp-sync-all ()
  "Drain all staged and in-flight SATURN-SCSP audio work and deliver any deferred Sound Request IRQ."
  (when (/= *scsp-async-dirty* 0)
    (saturn-scsp-sync)
    (setq *scsp-async-dirty* 0))
  nil)
