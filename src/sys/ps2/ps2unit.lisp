;;;; ps2unit.lisp - PS2 GS and SPU2 :STREAM units planned by CORE:CONCPLAN (src/core/sched/unit.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declares two :STREAM units for the PS2:
;;;;   1. PS2-GS (:role :compute): asynchronous GIF PATH1/PATH2/PATH3 quadword stream (65536-qword DOD ring,
;;;;      1024-qword staging/worker batch + bulk batch body) active when CPU software GS rasterization runs
;;;;      ((PS2-GS-HW-P) = 0; hardware GPU GS modes --gs gpu / --gs check stay inline on the presenter thread).
;;;;   2. PS2-SPU2 (:role :io-wait): asynchronous 48-voice SPU2 mixing stream (128-item DOD ring, 16-item
;;;;      staging/worker batch) for non-IRQ, non-pending-AutoDMA sample blocks; IRQA-armed and AutoDMA-pending
;;;;      periods drain synchronously for cycle-exact IOP interrupts and DMA completion.
;;;;
;;;; Neither unit hardcodes host thread counts, :work-ns, or static toggle switches: CORE:CONCPLAN derives
;;;; execution mode and worker assignment from detected host threads and runtime self-timing, folding both
;;;; inline on 1-thread, CTIL_ONE_THREAD, non-:threads-host, and --deterministic runs.

(in-package :sys.ps2)

(declaim (notinline ps2-gs-hw-p ps2-gs-step ps2-gs-step-batch ps2-spu2-step))

(defun ps2-gs-hw-p ()
  "1 when the GS runs on the GPU host presenter (--gs gpu or --gs check); show.lisp defines it again"
  0)

;; Main-thread shadow GIF packet framing for PATH1..3 (indices 0..2) so VU1 XGKICK and PATH3 MSKPATH3
;; detect packet boundaries (EOP) without stalling the PS2-GS worker, and detect PACKED A+D writes to
;; SIGNAL (#x60), FINISH (#x61), and LABEL (#x62) so KERN-INTERRUPTS drains only when an event is queued.
(declaim (type (simple-array (unsigned-byte 8) (3)) *gs-sh-active* *gs-sh-eop* *gs-sh-flg* *gs-sh-nreg* *gs-sh-ri*)
         (type (simple-array (unsigned-byte 32) (3)) *gs-sh-nloop*)
         (type (simple-array (unsigned-byte 64) (3)) *gs-sh-regs*)
         (type (unsigned-byte 8) *gs-sh-dirty* *ps2-gs-event-pending*))
(defparameter *gs-sh-active* (make-array 3 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *gs-sh-eop* (make-array 3 :element-type '(unsigned-byte 8) :initial-element 1))
(defparameter *gs-sh-flg* (make-array 3 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *gs-sh-nreg* (make-array 3 :element-type '(unsigned-byte 8) :initial-element 16))
(defparameter *gs-sh-ri* (make-array 3 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *gs-sh-nloop* (make-array 3 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gs-sh-regs* (make-array 3 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *gs-sh-dirty* 0)
(defparameter *ps2-gs-event-pending* 0)
(define-run-variables *gs-sh-active* *gs-sh-eop* *gs-sh-flg* *gs-sh-nreg* *gs-sh-ri*
                      *gs-sh-nloop* *gs-sh-regs* *gs-sh-dirty* *ps2-gs-event-pending*)

(defunit ps2-gs
  :body ps2-gs-step :batch-body ps2-gs-step-batch :items 65536 :batch 1024 :arity 3
  :apart (= (ps2-gs-hw-p) 0)
  :role :compute :switches 1
  :reads (ram vu1) :writes (vram) :pass-op :gfx-raster :pass-item :pixel
  :syncs ((gs-priv :wait-ns 15000 :late-weight 3)
          (gs-xfer-read :wait-ns 15000 :late-weight 3)
          (vblank-show :wait-ns 20000 :late-weight 2)))

(defunit ps2-spu2
  :body ps2-spu2-step :items 128 :batch 16 :arity 1
  :role :io-wait :switches 1
  :reads (spu2-ram) :writes (pcm)
  :syncs ((spu2-reg :wait-ns 10000 :late-weight 2)
          (spu2-dma :wait-ns 12000 :late-weight 2)))

(sched:define-unit-stream ps2-gs)
(sched:define-unit-stream ps2-spu2)

(defun ps2-gs-sync-all ()
  "drain all staged and in-flight PS2-GS GIF quadwords and clear shadow/event flags"
  (ps2-gs-sync)
  (setq *ps2-gs-event-pending* 0 *gs-sh-dirty* 0)
  nil)
