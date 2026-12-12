;;;; sched.lisp - NEC PC-FX 21.47727 MHz NTSC V810 clock, backing windows and 262-line frame timing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pcfx)

(defconstant +cpu-hz+ 21477272)         ; 21.477272 MHz V810 clock (6 * NTSC colourburst)
(defconstant +lines-per-frame+ 262)     ; NTSC 262 scanlines (0..239 visible, 240..261 VBlank)
(defconstant +line-cycles+ 1365)        ; ~357,630 CPU cycles per 60 Hz frame (~1365 cycles/line)
(defconstant +screen-w+ 256)
(defconstant +screen-h+ 240)

;; Disjoint flat guest memory backing windows
(defconstant +ram-base+   #x00000000)   ; 2 MiB Main Work RAM (00000000h..001FFFFFh)
(defconstant +ram-size+   #x00200000)
(defconstant +bios-base+  #x00200000)   ; 1 MiB BIOS ROM backing (maps to FFF00000h..FFFFFFFFh)
(defconstant +bios-size+  #x00100000)
(defconstant +bram-base+  #x00300000)   ; 32 KiB Internal Backup RAM (E0000000h..E000FFFFh)
(defconstant +bram-size+  #x00008000)
(defconstant +vram0-base+ #x00310000)   ; 64 KiB HuC6270 VDC-A VRAM (32768 x 16-bit LE words)
(defconstant +satb0-base+ #x00320000)   ; 512 B HuC6270 VDC-A SATB (256 x 16-bit words)
(defconstant +vram1-base+ #x00330000)   ; 64 KiB HuC6270 VDC-B VRAM (32768 x 16-bit LE words)
(defconstant +satb1-base+ #x00340000)   ; 512 B HuC6270 VDC-B SATB (256 x 16-bit words)
(defconstant +kram-base+  #x00380000)   ; 512 KiB HuC6272 KING KRAM (262144 x 16-bit words)
(defconstant +kram-size+  #x00080000)
(defconstant +screen+     #x00400000)   ; 256x240 32-bit XRGB8888 output framebuffer
(defconstant +stage-base+ #x00600000)   ; Loader staging buffer (up to 2 MiB)
(defconstant +stage-max+  #x00200000)

(declaim (type v810 *cpu*)
         (type u8 *pcfx-stop* *frame-done*)
         (type u32 *scanline* *line-cyc* *entry-pc*)
         (type u64 *cycles* *insns* *frames* *frame-limit* *insn-limit*))
(defvar *cpu* (make-v810))
(defparameter *pcfx-stop* 0)            ; 0: running, 1: limit, 2: fault
(defparameter *frame-done* 0)           ; 1: a frame ended at VBlank; cleared by run-until-frame-end
(defparameter *scanline* 0)
(defparameter *line-cyc* 0)
(defparameter *entry-pc* #xFFFFFFF0)    ; V810 reset vector (or ELF/flat entry point)
(defparameter *cycles* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)

(defun pcfx-clock-usec ()
  (floor (* *cycles* 1000000) +cpu-hz+))
