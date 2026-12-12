;;;; sched.lisp - 3DO Interactive Multiplayer timing, memory layout and shared state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware clocks: 12.5 MHz ARM60 (ARMv3), NTSC 60 Hz display (263 scanlines/frame,
;;;; 240 visible lines, 792 CPU cycles per scanline -> 208,296 cycles/frame, ~60.01 Hz).
;;;; Output picture: 320 x 240 (#x00RRGGBB).

(in-package :sys.threedo)

(defconstant +cpu-hz+ 12500000)
(defconstant +bus-clocks+ 2)
(defconstant +cycles-per-line+ 792)
(defconstant +lines-per-frame+ 263)
(defconstant +active-lines+ 240)
(defconstant +screen-w+ 320)
(defconstant +screen-h+ 240)

;; Guest flat-memory layout (all well below stage-base #x60000000)
(defconstant +dram+       #x00000000)     ; 2 MiB DRAM ($00000000-$001FFFFF)
(defconstant +dram-size+  #x00200000)
(defconstant +vram+       #x00200000)     ; 1 MiB VRAM ($00200000-$002FFFFF)
(defconstant +vram-size+  #x00100000)
(defconstant +rom+        #x00300000)     ; up to 1 MiB BIOS ROM ($03000000-$030FFFFF)
(defconstant +rom-max+    #x00100000)
(defconstant +nvram+      #x00400000)     ; 32 KiB NVRAM ($03140000-$0315FFFF, byte-on-word-stride)
(defconstant +nvram-size+ #x00008000)
(defconstant +screen+     #x00500000)     ; 320 x 240 x 4 bytes (#x00RRGGBB)
(defconstant +load-base+  #x00010000)     ; default AIF / raw binary load address

(declaim (type arm *cpu*))
(defvar *cpu* (make-arm))

(declaim (type u64 *cycles* *insns* *frames* *frame-limit* *insn-limit*)
         (type u32 *rom-size* *entry* *unmapped*)
         (type u16 *scanline* *line-cycle*)
         (type u8 *td-stop* *frame-done* *rom-overlay* *opera-detected*))

(defparameter *cycles* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)
(defparameter *rom-size* 0)
(defparameter *entry* +load-base+)
(defparameter *unmapped* 0)
(defparameter *scanline* 0)
(defparameter *line-cycle* 0)
(defparameter *td-stop* 0)
(defparameter *frame-done* 0)
(defparameter *rom-overlay* 0)
(defparameter *opera-detected* 0)

(defun td-clock-usec ()
  "machine time in microseconds (12.5 MHz ARM60)"
  (floor (* *cycles* 1000000) +cpu-hz+))
