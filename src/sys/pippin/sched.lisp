;;;; sched.lisp - Apple Bandai Pippin 66 MHz PowerPC 603 clock, memory layout & scheduler.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pippin)

(defconstant +cpu-hz+       66000000)   ; 66 MHz PowerPC 603 [MAME]
(defconstant +tb-hz+        16500000)   ; 16.5 MHz timebase (66 MHz / 4) [PPC32PEM]
(defconstant +line-cycles+  4198)       ; ~66 MHz / (60 Hz * 262 lines)

;; Memory sizes & flat guest-space backing layout (all below staging #x60000000)
(defconstant +sys-ram-size+ #x00500000) ; 5 MiB system RAM (00000000h..004FFFFFh)
(defconstant +vram-size+    #x00100000) ; 1 MiB video/expansion RAM (00500000h..005FFFFFh)
(defconstant +ram-size+     #x00600000) ; 6 MiB total RAM
(defconstant +rom-size+     #x00400000) ; 4 MiB Mac/Pippin Boot ROM (FFC00000h..FFFFFFFFh)
(defconstant +nvram-size+   #x00020000) ; 128 KiB NVRAM (F2000000h..F201FFFFh)
(defconstant +rom-backing+  #x01000000) ; Flat backing for 4 MiB ROM
(defconstant +screen-base+  #x02000000) ; 640x480 XRGB8888 rendered output (~1.2 MiB)
(defconstant +screen-maxw+  640)
(defconstant +screen-maxh+  480)

(declaim (type ppu *cpu*)
         (type u8 *pip-stop* *frame-done*)
         (type u32 *scanline* *pip-entry*)
         (type u64 *insns* *frames* *frame-limit* *insn-limit*))
(defvar *cpu* (make-ppu))
(defparameter *pip-stop* 0)             ; 0: running, 1: limit, 2: fault
(defparameter *frame-done* 0)
(defparameter *scanline* 0)
(defparameter *pip-entry* #xFFF00100)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)

(defun pippin-clock-usec ()
  (with-machine-model (pippin)
    (let ((hz (model-value :cpu-hz)))
      (declare (type u64 hz))
      (floor (* *now* 1000000) hz))))

(defun ppu-timebase ()
  "PowerPC 603 timebase ticking at 16.5 MHz (CPU clock / 4)."
  (ash *now* -2))

(defconstant ev-scanline 0)
(define-event-slots ev-count 1 run-event)

(defun pip-cycles (n)
  (declare (type u32 n))
  (setq *now* (wrap 64 (+ *now* n)))
  (when (>= *now* *next-event*)
    (run-events))
  nil)
