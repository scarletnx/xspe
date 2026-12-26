;;;; sched.lisp - ColecoVision NTSC/PAL timing, memory layout constants and shared state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; NTSC (coleco-ntsc, coleco-sgm): Z80 at 3.579545 MHz, 228 T-states/line, 262 lines/frame (~59.92 Hz).
;;;; PAL  (coleco-pal):              Z80 at 3.546895 MHz, 228 T-states/line, 313 lines/frame (~49.7 Hz).
;;;; Facts from [MAME] src/mame/coleco/coleco.cpp and [TMS9918A-DM].

(in-package :sys.coleco)

(defconstant +cpu-hz+ 3579545)
(defconstant +cycles-per-line+ 228)
(defconstant +lines-per-frame+ 262)
(defconstant +screen-w+ 256)
(defconstant +screen-h+ 192)

;; Guest flat-memory regions (well below stage-base 60000000h)
(defconstant +ram+        #x00000000)   ; 1 KiB Stock Work RAM (mirrored 6000h-7FFFh)
(defconstant +bios+       #x00001000)   ; 8 KiB BIOS ROM (0000h-1FFFh)
(defconstant +sgm-ram+    #x00010000)   ; 32 KiB Super Game Module RAM (0000h-7FFFh)
(defconstant +sgm-ram-hi+ #x00012000)   ; upper 24 KiB SGM RAM (2000h-7FFFh)
(defconstant +cart+       #x00020000)   ; Cartridge ROM up to 1 MiB (MegaCart 64 x 16 KiB banks)

(defun coleco-cpu-hz () (machine-model-value coleco :cpu-hz))
(defun coleco-cycles-per-line () (machine-model-value coleco :cycles-per-line))
(defun coleco-lines-per-frame () (machine-model-value coleco :lines-per-frame))
(defun coleco-vblank-line () (machine-model-value coleco :vblank-line))

(declaim (type z80 *cpu*))
(defvar *cpu* (make-z80))

(declaim (type u64 *cycles* *insns* *frames* *frame-limit* *insn-limit*)
         (type u32 *cart-size* *bios-size* *mega-fixed-off* *mega-bank-off*)
         (type u16 *scanline* *line-cycles* *cart-entry*)
         (type u8 *coleco-stop* *frame-done* *ctrl-mode*
               *sgm-present* *sgm-ram-en* *sgm-bios-off*
               *mega-mode* *mega-bank* *mega-banks*))

(defparameter *cycles* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)
(defparameter *cart-size* 0)
(defparameter *bios-size* 0)
(defparameter *mega-fixed-off* 0)
(defparameter *mega-bank-off* 0)
(defparameter *scanline* 0)
(defparameter *line-cycles* 0)
(defparameter *cart-entry* #x8000)
(defparameter *coleco-stop* 0)
(defparameter *frame-done* 0)
(defparameter *ctrl-mode* 1)            ; 1 = joystick mode (C0h), 0 = keypad mode (80h)
(defparameter *sgm-present* 0)          ; 1 = Super Game Module attached (always 1 on coleco-sgm)
(defparameter *sgm-ram-en* 0)           ; port 53h bit 0: 1 = 24 KiB SGM RAM at 2000h-7FFFh
(defparameter *sgm-bios-off* 0)         ; port 7Fh bit 1=0: 1 = 8 KiB SGM RAM swapped over BIOS 0000h-1FFFh
(defparameter *mega-mode* 0)            ; 1 = MegaCart (>32 KiB, 16 KiB bankswitching at FFC0h-FFFFh)
(defparameter *mega-bank* 0)            ; active 16 KiB bank index at C000h-FFFFh
(defparameter *mega-banks* 0)           ; total 16 KiB banks (4..64)

(defun coleco-clock-usec ()
  "machine time in microseconds (3.579545 MHz NTSC or 3.546895 MHz PAL Z80 clock)"
  (floor (* *cycles* 1000000) (coleco-cpu-hz)))
