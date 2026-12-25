;;;; sched.lisp - NeXTcube / NeXTstation clock, memory backing layout & event scheduler.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.next)

(defconstant +screen-w+       1120)     ; NeXT MegaPixel / Color display width [NEXTHW]
(defconstant +screen-h+       832)      ; NeXT MegaPixel / Color display height [NEXTHW]
(defconstant +lines-per-frame+ 864)     ; ~68 Hz MegaPixel frame (832 visible + 32 vblank) *(unverified)*
(defconstant +line-cycles+    425)      ; ~25 MHz / (68 Hz * 864 lines)
(defconstant +bus-clocks+     4)

;; Guest flat-memory backing layout (all below staging #x60000000)
(defconstant +rom-backing+        #x01000000) ; 128 KiB Boot ROM
(defconstant +rom-max-size+       #x00020000)
(defconstant +ram-backing+        #x04000000) ; up to 64 MiB Main DRAM (04000000h..07FFFFFFh)
(defconstant +mono-vram-backing+  #x0B000000) ; 256 KiB 2-bpp monochrome VRAM (288 B/line)
(defconstant +color-vram-backing+ #x0C000000) ; 2 MiB 12-bit/16-bit colour VRAM (2304 B/line)
(defconstant +screen-base+        #x0E000000) ; 1120x832 XRGB8888 rendered framebuffer (~3.7 MiB)

;; NeXT INT_STATUS / INT_MASK bit positions [NEXTHW] [MAME] *(unverified)*
(defconstant +irq-softint0+   0)        ; IPL 1
(defconstant +irq-softint1+   1)        ; IPL 2
(defconstant +irq-power+      2)        ; IPL 3
(defconstant +irq-kms+        3)        ; IPL 3: Keyboard/Mouse/Soundbox
(defconstant +irq-monitor+    4)        ; IPL 3: Monitor
(defconstant +irq-video+      5)        ; IPL 3: Video VBlank
(defconstant +irq-dsp3+       6)        ; IPL 3: DSP level 3
(defconstant +irq-disk+       7)        ; IPL 3: Canon MO / Floppy
(defconstant +irq-scsi+       12)       ; IPL 3: NCR 53C90 SCSI
(defconstant +irq-printer+    13)       ; IPL 3: Laser printer
(defconstant +irq-enet-rx+    9)        ; IPL 3: MB8795 RX
(defconstant +irq-enet-tx+    10)       ; IPL 3: MB8795 TX
(defconstant +irq-dma-scsi+   16)       ; IPL 6: SCSI DMA
(defconstant +irq-dma-sound+  17)       ; IPL 6: Sound Out DMA
(defconstant +irq-dma-disk+   18)       ; IPL 6: Disk DMA
(defconstant +irq-dma-dsp+    20)       ; IPL 6: DSP DMA
(defconstant +irq-dma-enet+   22)       ; IPL 6: Ethernet DMA
(defconstant +irq-scc+        25)       ; IPL 5/6: Z8530 SCC
(defconstant +irq-dsp4+       27)       ; IPL 4: DSP level 4
(defconstant +irq-timer+      29)       ; IPL 6: Hardclock timer
(defconstant +irq-nmi+        31)       ; IPL 7: NMI / Power fail

(declaim (type m68k *cpu*)
         (type u8 *next-stop* *frame-done*)
         (type u32 *scanline* *next-entry*)
         (type u64 *insns* *frames* *frame-limit* *insn-limit*))
(defvar *cpu* (make-m68k))
(defparameter *next-stop* 0)            ; 0: running, 1: limit, 2: fault/refusal
(defparameter *frame-done* 0)
(defparameter *scanline* 0)
(defparameter *next-entry* #x04000000)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)

(defun next-clock-usec ()
  (with-machine-model (next)
    (let ((hz (model-value :cpu-hz)))
      (declare (type u32 hz))
      (floor (* *now* 1000000) hz))))

(defconstant ev-scanline 0)
(define-event-slots ev-count 1 run-event)

(defun next-cycles (n)
  (declare (type u32 n))
  (setq *now* (wrap 64 (+ *now* n)))
  (when (>= *now* *next-event*)
    (run-events))
  nil)
