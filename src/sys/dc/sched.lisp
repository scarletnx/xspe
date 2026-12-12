;;;; sched.lisp - Dreamcast SH-4 clock (200 MHz), memory layout constants and event scheduler.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SH-4 core clock: 200 MHz. SPG NTSC 60 Hz scanout: 525 lines per frame
;;;; (~3,333,333 cycles/frame -> 6,349 cycles per line). Each instruction
;;;; advances *NOW* by *CPI* core cycles (default 1).

(in-package :sys.dc)

(defconstant +cpu-hz+ 200000000)
(defconstant +lines-per-frame+ 525)
(defconstant +vblank-line+ 480)
(defconstant +line-cycles+ 6349)        ; ~200 MHz / (60 * 525)

;; Guest flat-memory layout (all well below stage-base 60000000h;
;; +VRAM+ and +RAM+ sit at their real Dreamcast physical addresses!)
(defconstant +bios+      #x00000000)    ; 2 MiB Boot ROM
(defconstant +bios-max+  #x00200000)
(defconstant +flash+     #x00200000)    ; 128 KiB Flash ROM
(defconstant +flash-max+ #x00020000)
(defconstant +aica-ram+  #x00800000)    ; 2 MiB AICA Sound RAM
(defconstant +aica-size+ #x00200000)
(defconstant +vram+      #x04000000)    ; 8 MiB PVR2 Video RAM
(defconstant +vram-size+ #x00800000)
(defconstant +ram+       #x0C000000)    ; 16 MiB Main RAM
(defconstant +ram-size+  #x01000000)
(defconstant +screen+    #x10000000)    ; up to 640 x 480 x 4 bytes (#x00RRGGBB)
(defconstant +max-w+ 640)
(defconstant +max-h+ 480)

(declaim (type sh *cpu*))
(defvar *cpu* (make-sh))

(declaim (type u64 *insns* *frames* *frame-limit* *insn-limit* *unmapped*)
         (type u32 *cpi* *bios-size* *flash-size* *entry* *scif-bytes* *ta-writes* *pvr-renders*)
         (type u16 *pvr-line* *screen-w* *screen-h*)
         (type u8 *dc-stop* *frame-done*))

(defparameter *cpi* 1)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)
(defparameter *unmapped* 0)
(defparameter *bios-size* 0)
(defparameter *flash-size* 0)
(defparameter *entry* #x8C010000)       ; standard 1ST_READ.BIN virtual entry
(defparameter *scif-bytes* 0)
(defparameter *ta-writes* 0)
(defparameter *pvr-renders* 0)
(defparameter *pvr-line* 0)
(defparameter *screen-w* 640)
(defparameter *screen-h* 480)
(defparameter *dc-stop* 0)
(defparameter *frame-done* 0)

(defconstant +ev-spg+ 0)

(declaim (notinline pvr-spg-event))
(defun pvr-spg-event () nil)

(defun dc-dispatch-event (slot)
  (declare (type u8 slot))
  (when (= slot +ev-spg+) (pvr-spg-event))
  nil)

(define-event-slots ev-count 1 dc-dispatch-event)

(defun dc-clock-usec ()
  "machine time in microseconds (200 SH-4 cycles each)"
  (floor *now* 200))
