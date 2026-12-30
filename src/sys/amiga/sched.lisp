;;;; sched.lisp - Amiga 500 (PAL) 7.09379 MHz clock, memory layout and 312-line frame timing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.amiga)

(defconstant +cpu-hz+ 7093790)          ; PAL 68000 clock (7.09379 MHz)
(defconstant +bus-clocks+ 4)            ; 4 cycles per 68000 bus access
(defconstant +lines-per-frame+ 312)     ; PAL 312 scanlines (50 Hz)
(defconstant +line-cycles+ 454)         ; ~141,648 cycles per 50 Hz frame
(defconstant +vdisp-start+ 44)          ; first visible PAL display line
(defconstant +screen-w+ 320)
(defconstant +screen-h+ 256)

;; Flat guest memory backing regions
(defconstant +chip-ram+   #x00000000)   ; 1 MiB Chip RAM (000000h..0FFFFFh)
(defconstant +chip-size+  #x00100000)
(defconstant +slow-ram+   #x00C00000)   ; 512 KiB Slow/Trapdoor RAM (C00000h..C7FFFFh)
(defconstant +slow-size+  #x00080000)
(defconstant +kick-rom+   #x00F80000)   ; 512 KiB Kickstart ROM (F80000h..FFFFFFh)
(defconstant +kick-size+  #x00080000)
(defconstant +screen+     #x02000000)   ; 320x256 XRGB8888 output framebuffer
(defconstant +stage-base+ #x03000000)   ; Hunk/ROM loader staging buffer

(define-code-watch :bytes +chip-size+ :views (0))

(declaim (type m68k *cpu*)
         (type u8 *amiga-stop* *frame-done* *kick-loaded*)
         (type u32 *scanline*)
         (type u64 *insns* *frames* *frame-limit* *insn-limit*))
(defvar *cpu* (make-m68k))
(defparameter *amiga-stop* 0)           ; 0: running, 1: limit, 2: fault
(defparameter *frame-done* 0)
(defparameter *kick-loaded* 0)
(defparameter *scanline* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)

(defun amiga-clock-usec ()
  (floor (* *now* 1000000) +cpu-hz+))

(defconstant ev-scanline 0)
(define-event-slots ev-count 1 run-event)

(defun ami-cycles (n)
  (declare (type u32 n))
  (setq *now* (+ *now* n))
  (when (>= *now* *next-event*)
    (run-events))
  nil)

(define-access-costs :fixed :cycles +bus-clocks+ :charge-fn ami-cycles)
