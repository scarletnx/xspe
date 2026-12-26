;;;; ps1unit.lisp - PS1 GPU and SPU :STREAM units planned by CORE:CONCPLAN (src/core/sched/unit.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declares two :STREAM units for the PS1:
;;;;   1. PS1-GPU (:role :compute): asynchronous GP0 command/data rasterization stream (65536-word DOD ring,
;;;;      1024-word staging/worker batch + bulk batch body) active only when *PS1-GPU-APART* = 1 (and software
;;;;      rasterizing, *VK-RASTER* = 0; hardware presenters keep GPU commands on the main/presenter thread).
;;;;   2. PS1-SPU (:role :io-wait): asynchronous 24-voice ADPCM/reverb mixing stream (128-item DOD ring,
;;;;      16-item staging/worker batch) active only when *PS1-SPU-APART* = 1 (non-IRQ9 SPU batches; IRQ9-armed
;;;;      periods drain synchronously for cycle-exact IRQ9).
;;;;
;;;; Both *PS1-GPU-APART* and *PS1-SPU-APART* default to 1 (off-thread worker enabled by default on
;;;; hosts with >= 2 runnable threads; automatically packed onto 1 shared worker on 2-thread hosts,
;;;; or 2 dedicated workers on 3+ thread hosts). CORE:CONCPLAN and SCHED-CONC-UNITS-DEFAULT-P keep
;;;; both inline on single-thread, CTIL_ONE_THREAD, non-:threads-host, and --deterministic runs.

(in-package :sys.ps1)

(declaim (type u8 *ps1-gpu-apart* *ps1-spu-apart*))
(defparameter *ps1-gpu-apart* 1
  "1: PS1-GPU may run on a worker thread (default when software rasterizing); 0: inline on main thread")
(defparameter *ps1-spu-apart* 1
  "1: PS1-SPU may run on a worker thread (default); 0: inline on main thread")
(define-run-variables *ps1-gpu-apart* *ps1-spu-apart*)

(declaim (notinline ps1-gpu-step ps1-gpu-step-batch ps1-spu-step))

(defunit ps1-gpu
  :body ps1-gpu-step :batch-body ps1-gpu-step-batch :items 65536 :batch 1024 :arity 2
  :apart (= *ps1-gpu-apart* 1)
  :role :compute :switches 1
  :reads (vram) :writes (vram) :pass-op :gfx-raster :pass-item :pixel
  :syncs ((vram-read :wait-ns 15000 :late-weight 3)
          (vblank-show :wait-ns 20000 :late-weight 2)))

(defunit ps1-spu
  :body ps1-spu-step :items 128 :batch 16 :arity 1
  :apart (= *ps1-spu-apart* 1)
  :role :io-wait :switches 1
  :reads (spu-ram) :writes (pcm)
  :syncs ((spu-reg :wait-ns 10000 :late-weight 2)
          (spu-dma :wait-ns 12000 :late-weight 2)))

(sched:define-unit-stream ps1-gpu)
(sched:define-unit-stream ps1-spu)
