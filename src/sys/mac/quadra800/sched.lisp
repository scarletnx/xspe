;;;; sched.lisp - 68k Macintosh timing, memory layout and shared state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Default Quadra 800 hardware clocks: 33 MHz MC68040, 60 Hz 640x480 display
;;;; (525 scanlines/frame, 1048 CPU cycles/scanline -> 550,200 cycles/frame).
;;;; Dual 6522 VIAs run at 783.36 kHz (1 VIA tick per 42 cycles at 33 MHz).
;;;; Sibling Macintosh models scale CPU Hz, RAM size, and screen geometry from
;;;; their DEFMODEL properties at compile time (zero cost for single-model builds).

(in-package :sys.mac)

(defconstant +cpu-hz+ 33000000)
(defconstant +bus-clocks+ 4)
(defconstant +cycles-per-line+ 1048)
(defconstant +lines-per-frame+ 525)
(defconstant +active-lines+ 480)
(defconstant +screen-w+ 640)
(defconstant +screen-h+ 480)

;; Guest flat-memory layout (all well below stage-base #x60000000)
(defconstant +ram+       #x00000000)     ; up to 8 MiB on-board DRAM
(defconstant +ram-max+   #x00800000)
(defconstant +rom+       #x01000000)     ; up to 1 MiB ROM ($40800000 or $400000, overlay at $00000000)
(defconstant +rom-max+   #x00100000)
(defconstant +vram+      #x01200000)     ; 1 MiB DAFB / LCD / Slot-E VRAM
(defconstant +vram-size+ #x00100000)
(defconstant +screen+    #x01400000)     ; 640 x 480 x 4 bytes (#x00RRGGBB) for 2/4bpp & compact/LCD scan-out
(defconstant +load-base+ #x00010000)     ; default flat binary load address

;; Shared 6522 VIA register offsets and IFR/IER bit masks (used by via.lisp, adb.lisp, asc.lisp, scsi.lisp, memc.lisp)
(defconstant +via-orb+   0)
(defconstant +via-ora+   1)
(defconstant +via-ddrb+  2)
(defconstant +via-ddra+  3)
(defconstant +via-t1cl+  4)
(defconstant +via-t1ch+  5)
(defconstant +via-t1ll+  6)
(defconstant +via-t1lh+  7)
(defconstant +via-t2cl+  8)
(defconstant +via-t2ch+  9)
(defconstant +via-sr+    10)
(defconstant +via-acr+   11)
(defconstant +via-pcr+   12)
(defconstant +via-ifr+   13)
(defconstant +via-ier+   14)
(defconstant +via-oranh+ 15)

(defconstant +via-irq-ca2+ #x01)
(defconstant +via-irq-ca1+ #x02)
(defconstant +via-irq-sr+  #x04)
(defconstant +via-irq-cb2+ #x08)
(defconstant +via-irq-cb1+ #x10)
(defconstant +via-irq-t2+  #x20)
(defconstant +via-irq-t1+  #x40)

(declaim (type m68k *cpu*))
(defvar *cpu* (make-m68k))

(declaim (type u64 *cycles* *insns* *frames* *frame-limit* *insn-limit*)
         (type u32 *ram-size* *rom-size* *entry* *unmapped* *via-accum*)
         (type u16 *scanline* *line-cycle*)
         (type u8 *q8-stop* *frame-done* *rom-overlay* *mac-nmi*
               *sonic-irq* *scc-irq* *cuda-treq*))

(defparameter *cycles* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)
(defparameter *ram-size* #x00800000)     ; 8 MiB default (Quadra 800)
(defparameter *rom-size* 0)
(defparameter *entry* +load-base+)
(defparameter *unmapped* 0)
(defparameter *via-accum* 0)
(defparameter *scanline* 0)
(defparameter *line-cycle* 0)
(defparameter *q8-stop* 0)
(defparameter *frame-done* 0)
(defparameter *rom-overlay* 0)
(defparameter *mac-nmi* 0)
(defparameter *sonic-irq* 0)
(defparameter *scc-irq* 0)
(defparameter *cuda-treq* 1)             ; 1 = deasserted (active-low TREQ on VIA1 PB3)

(defun mac-cpu-hz ()
  (with-machine-model (mac) (model-value :clock-hz)))

(defun mac-cycles-per-line ()
  "CPU cycles per scanline (1048 on 33 MHz Quadra 800; scaled for other clocks)."
  (let ((hz (mac-cpu-hz)))
    (declare (type u32 hz))
    (if (= hz +cpu-hz+)
        +cycles-per-line+
        (max 128 (floor hz (* 60 +lines-per-frame+))))))

(defun mac-via-div ()
  "CPU cycles per 783.36 kHz VIA tick (42 at 33 MHz, 10 at 7.8336 MHz)."
  (let ((hz (mac-cpu-hz)))
    (declare (type u32 hz))
    (if (= hz +cpu-hz+) 42 (max 1 (floor hz 783360)))))

(defun q8-clock-usec ()
  "machine time in microseconds"
  (floor (* *cycles* 1000000) (mac-cpu-hz)))
