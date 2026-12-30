;;;; sched.lisp - Atari Jaguar 13.295 MHz MC68000 clock, 24-bit memory layout and NTSC frame timing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.jaguar)

(defconstant +cpu-hz+ 13295000)         ; 13.295 MHz MC68000 (26.590906 MHz / 2)
(defconstant +bus-clocks+ 4)            ; 4 cycles per 68000 bus cycle
(defconstant +lines-per-frame+ 262)     ; NTSC 262 scanlines (60 Hz)
(defconstant +line-cycles+ 846)         ; ~221,652 cycles per 60 Hz frame
(defconstant +vdisp-start+ 12)          ; first visible display scanline (240 visible lines)
(defconstant +screen-w+ 320)
(defconstant +screen-h+ 240)
(defconstant +tom-vector+ #x40)         ; Tom/Jerry 68000 user vector 64 ($000100)

;; Flat guest memory backing regions (in 32-bit core mem)
(defconstant +dram-base+  #x00000000)   ; 2 MiB DRAM ($000000..$1FFFFF)
(defconstant +dram-size+  #x00200000)
(defconstant +cart-base+  #x00800000)   ; 6 MiB Cartridge ROM ($800000..$DFFFFF)
(defconstant +cart-size+  #x00600000)
(defconstant +boot-base+  #x00E00000)   ; 128 KiB Boot ROM ($E00000..$E1FFFF)
(defconstant +boot-size+  #x00020000)
(defconstant +screen+     #x02000000)   ; 320x240 XRGB8888 rendered framebuffer
(defconstant +stage-base+ #x03000000)   ; Loader staging buffer (up to 6 MiB)

(define-code-watch :bytes +dram-size+ :views (0))

(declaim (type m68k *cpu*)
         (type u8 *jag-stop* *frame-done* *boot-loaded*)
         (type u32 *scanline*)
         (type u64 *insns* *frames* *frame-limit* *insn-limit*))
(defvar *cpu* (make-m68k))
(defparameter *jag-stop* 0)             ; 0: running, 1: limit, 2: fault/refusal
(defparameter *frame-done* 0)
(defparameter *boot-loaded* 0)
(defparameter *scanline* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)

(defun jaguar-clock-usec ()
  (floor (* *now* 1000000) +cpu-hz+))

(defconstant ev-scanline 0)
(define-event-slots ev-count 1 run-event)

(defun jag-cycles (n)
  (declare (type u32 n))
  (setq *now* (+ *now* n))
  (when (>= *now* *next-event*)
    (run-events))
  nil)

(define-access-costs :fixed :cycles +bus-clocks+ :charge-fn jag-cycles)
