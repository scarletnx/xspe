;;;; sched.lisp - Mattel Intellivision clocks, memory layout constants and shared state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; NTSC (intv, intv2, intv-ecs): CP1610 at 894.886 kHz, 57 cycles/line, 262 lines/frame (~59.92 Hz).
;;;; PAL (intv-pal): CP1610 at 1.000 MHz, 64 cycles/line, 312 lines/frame (~50.08 Hz).
;;;; Facts from [MAME] src/mame/mattel/intv.cpp and [INTV-TECH].

(in-package :sys.intv)

(defconstant +screen-w+ 160)
(defconstant +screen-h+ 192)

;; Guest flat-memory regions (well below stage-base 60000000h)
;;   +cart-mem+:  16 pages x 4 Mattel banks x 4096 words x 2 bytes = 512 KiB (00020000h..0009FFFFh)
;;   +icart-mem+: 64 KiW Intellicart/CC3 RAM/ROM x 2 bytes = 128 KiB (000A0000h..000BFFFFh)
(defconstant +cart-mem+  #x00020000)
(defconstant +icart-mem+ #x000A0000)

(defun intv-cpu-hz () (machine-model-value intv :cpu-hz))
(defun intv-cycles-per-line () (machine-model-value intv :cycles-per-line))
(defun intv-lines-per-frame () (machine-model-value intv :lines-per-frame))
(defun intv-vblank-line () (machine-model-value intv :vblank-line))
(defun intv-vblank-irq-lines () (machine-model-value intv :vblank-irq-lines))

(declaim (type cp1610 *cpu*))
(defvar *cpu* (make-cp1610))

(declaim (type (simple-array u8 (240)) *scratch-ram*)
         (type (simple-array u16 (352)) *sys-ram*)
         (type (simple-array u16 (4096)) *exec-rom*)
         (type (simple-array u16 (256)) *exec2-rom*)
         (type (simple-array u8 (2048)) *grom* *ecs-ram*)
         (type (simple-array u8 (512)) *gram*)
         (type (simple-array u8 (16)) *page-bank*)
         (type (simple-array u8 (64)) *page-has-bank*)
         (type (simple-array u8 (32)) *icart-attr* *icart-bank*)
         (type (simple-array u8 (256)) *icart-seg-present*)
         (type u64 *cycles* *insns* *frames* *frame-limit* *insn-limit*)
         (type u32 *cart-words*)
         (type u16 *scanline* *line-cycles* *cart-entry*)
         (type u8 *intv-stop* *frame-done* *exec-loaded* *grom-loaded* *ecs-loaded*
               *icart-active* *ivoice-en*))

(defparameter *scratch-ram* (make-array 240 :element-type 'u8 :initial-element 0))
(defparameter *sys-ram* (make-array 352 :element-type 'u16 :initial-element 0))
(defparameter *exec-rom* (make-array 4096 :element-type 'u16 :initial-element 0))
(defparameter *exec2-rom* (make-array 256 :element-type 'u16 :initial-element 0))
(defparameter *grom* (make-array 2048 :element-type 'u8 :initial-element 0))
(defparameter *gram* (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *ecs-ram* (make-array 2048 :element-type 'u8 :initial-element 0))
(defparameter *page-bank* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *page-has-bank* (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *icart-attr* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *icart-bank* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *icart-seg-present* (make-array 256 :element-type 'u8 :initial-element 0))

(defparameter *cycles* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)
(defparameter *cart-words* 0)
(defparameter *scanline* 0)
(defparameter *line-cycles* 0)
(defparameter *cart-entry* #x5000)
(defparameter *intv-stop* 0)
(defparameter *frame-done* 0)
(defparameter *exec-loaded* 0)
(defparameter *grom-loaded* 0)
(defparameter *ecs-loaded* 0)
(defparameter *icart-active* 0)
(defparameter *ivoice-en* 0)

(defun intv-clock-usec ()
  "machine time in microseconds (894.886 kHz NTSC or 1.0 MHz PAL)"
  (floor (* *cycles* 1000000) (intv-cpu-hz)))
