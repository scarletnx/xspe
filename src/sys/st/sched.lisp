;;;; sched.lisp - Atari ST PAL clock, memory layout constants and shared state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; PAL Atari ST timing: 8,021,247 Hz 68000 clock, 512 cycles per scanline,
;;;; 313 scanlines per frame (160,256 cycles/frame, ~50.05 Hz).
;;;; Active display spans scanlines 63..262 (200 active lines in low/medium
;;;; resolution, or 400 lines rendered as 2 rows per active scanline in high
;;;; resolution monochrome). The output buffer is 640 x 400 (#x00RRGGBB).

(in-package :sys.st)

(defconstant +cpu-hz+ 8021247)
(defconstant +mfp-hz+ 2457600)
(defconstant +bus-clocks+ 4)
(defconstant +cycles-per-line+ 512)
(defconstant +lines-per-frame+ 313)
(defconstant +first-active-line+ 63)
(defconstant +active-lines+ 200)
(defconstant +screen-w+ 640)
(defconstant +screen-h+ 400)

;; Guest flat-memory layout (all well below stage-base #x60000000)
(defconstant +ram+           #x00000000)  ; up to 4 MiB ST RAM
(defconstant +ram-max+       #x00400000)
(defconstant +rom+           #x00400000)  ; up to 256 KiB TOS ROM ($FC0000 or $E00000)
(defconstant +rom-max+       #x00040000)
(defconstant +screen+        #x00500000)  ; 640 x 400 x 4 bytes (#x00RRGGBB)
(defconstant +prg-load-base+ #x00010000)  ; default GEMDOS basepage address

(declaim (type m68k *cpu*))
(defvar *cpu* (make-m68k))

(declaim (type u64 *cycles* *insns* *frames* *frame-limit* *insn-limit* *bus-errors* *unmapped*)
         (type u32 *ram-size* *rom-size* *rom-base* *prg-entry* *prg-basepage* *mfp-accum*)
         (type u16 *scanline* *line-cycle*)
         (type u8 *st-stop* *frame-done* *mmu-memconf* *vbl-pending* *hbl-pending*))

(defparameter *cycles* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)
(defparameter *bus-errors* 0)
(defparameter *unmapped* 0)
(defparameter *ram-size* #x00100000)      ; 1 MiB default (1040ST)
(defparameter *rom-size* 0)
(defparameter *rom-base* #x00FC0000)
(defparameter *prg-entry* #x00010100)
(defparameter *prg-basepage* #x00010000)
(defparameter *mfp-accum* 0)
(defparameter *scanline* 0)
(defparameter *line-cycle* 0)
(defparameter *st-stop* 0)
(defparameter *frame-done* 0)
(defparameter *mmu-memconf* #x05)         ; 512 KiB + 512 KiB = 1 MiB
(defparameter *vbl-pending* 0)
(defparameter *hbl-pending* 0)

(defun st-clock-usec ()
  "machine time in microseconds (~8.021 MHz)"
  (floor (* *cycles* 1000000) +cpu-hz+))

(define-access-costs :fixed :cycles +bus-clocks+ :charge-fn st-cycles)
