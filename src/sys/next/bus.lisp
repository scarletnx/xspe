;;;; bus.lisp - NeXTcube / NeXTstation 32-bit memory map (DEFBUSMAP) and M68K bus callbacks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map from [NEXTHW] and [MAME] (src/mame/next/next.cpp) *(unverified)*:
;;;;   00000000h..0001FFFFh  Boot ROM overlay (when *next-rom-ovl* = 1 on reset)
;;;;   01000000h..0101FFFFh  128 KiB Boot ROM
;;;;   02000000h..0201FFFFh  NeXT System ASIC & Peripheral I/O space
;;;;   04000000h..07FFFFFFh  8..64 MiB Main DRAM (model-dependent :ram-size)
;;;;   0B000000h..0B03FFFFh  256 KiB MegaPixel Mono VRAM (mono models)
;;;;   0C000000h..0C1FFFFFh  2 MiB NeXTstation Color VRAM (next-station-color)

(in-package :sys.next)

(declaim (type u32 *next-unmapped*))
(defparameter *next-unmapped* 0)

(defun next-bus-reset ()
  (setq *next-unmapped* 0)
  nil)

(defbusmap next-map (:bits 32 :sizes (8 16 32) :order :be :peek (8)
                     :default (:read (progn (setq *next-unmapped* (wrap 32 (+ *next-unmapped* bytes))) 0)
                               :write (setq *next-unmapped* (wrap 32 (+ *next-unmapped* bytes)))
                               :peek 0))
  ;; Boot ROM reset overlay at 00000000h until SCR2 bit 0 clears *next-rom-ovl*
  (rom-ovl    #x00000000 #x00020000 :rom +rom-backing+ :when (= *next-rom-ovl* 1))
  ;; 128 KiB Boot ROM
  (boot-rom   #x01000000 #x00020000 :rom +rom-backing+)
  ;; NeXT System ASIC & Peripherals (DMA, INT, DSP56001, SCR1/2, KMS, ENET, MO, SCSI, FDC, SCC, Timer)
  (sys-io     #x02000000 #x00020000 :read next-io-read :write next-io-write)
  ;; Main DRAM (up to 64 MiB, bounded by model :ram-size)
  (dram       #x04000000 #x04000000 :ram +ram-backing+
                                    :limit (with-machine-model (next) (model-value :ram-size)))
  ;; MegaPixel 2-bpp Monochrome Display VRAM
  (mono-vram  #x0B000000 #x00040000 :ram +mono-vram-backing+
                                    :when (with-machine-model (next) (model-has :mono)))
  ;; NeXTstation Color 12-bit/16-bit Display VRAM
  (color-vram #x0C000000 #x00200000 :ram +color-vram-backing+
                                    :when (with-machine-model (next) (model-has :color))))

(defun next-peek16 (a)
  (declare (type u32 a))
  (logior (ash (next-map-peek8 a) 8)
          (next-map-peek8 (wrap 32 (+ a 1)))))

(defun next-peek32 (a)
  (declare (type u32 a))
  (logior (ash (next-peek16 a) 16)
          (next-peek16 (wrap 32 (+ a 2)))))

;;; ---- Direct Bus Helpers (used by DMA and Loader) ---------------------------

(defun next-bus-read8  (a) (declare (type u32 a)) (next-map-read8 a))
(defun next-bus-read16 (a) (declare (type u32 a)) (next-map-read16 a))
(defun next-bus-read32 (a) (declare (type u32 a)) (next-map-read32 a))
(defun next-bus-write8  (a v) (declare (type u32 a) (type u8 v))  (next-map-write8 a v) nil)
(defun next-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (next-map-write16 a v) nil)
(defun next-bus-write32 (a v) (declare (type u32 a v))            (next-map-write32 a v) nil)

;;; ---- M68K ISA Bus Callbacks (src/isa/m68k/bus.lisp) ------------------------

(defun isa.m68k:m68k-bus-read8 (a)  (declare (type u32 a)) (next-cycles +bus-clocks+) (next-bus-read8 a))
(defun isa.m68k:m68k-bus-read16 (a) (declare (type u32 a)) (next-cycles +bus-clocks+) (next-bus-read16 a))
(defun isa.m68k:m68k-bus-read32 (a) (declare (type u32 a)) (next-cycles +bus-clocks+) (next-bus-read32 a))
(defun isa.m68k:m68k-bus-write8 (a v)  (declare (type u32 a) (type u8 v))  (next-cycles +bus-clocks+) (next-bus-write8 a v))
(defun isa.m68k:m68k-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (next-cycles +bus-clocks+) (next-bus-write16 a v))
(defun isa.m68k:m68k-bus-write32 (a v) (declare (type u32 a v))            (next-cycles +bus-clocks+) (next-bus-write32 a v))
(defun isa.m68k:m68k-bus-peek16 (a) (declare (type u32 a)) (next-peek16 a))
(defun isa.m68k:m68k-bus-iack (level ivec)
  (declare (type u8 level) (type u16 ivec) (ignore level))
  (if (= ivec +ivec-autovector+) +ivec-autovector+ ivec))
