;;;; bus.lisp - Philips CD-i memory map (DEFBUSMAP) and SCC68070 bus callbacks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map from [MAME] (src/mame/philips/cdi.cpp) *(unverified)*:
;;;;   00000000h..0007FFFFh  Plane A / Channel 1 DRAM (512 KiB; ROM overlay on reset)
;;;;   00200000h..0027FFFFh  Plane B / Channel 2 DRAM (512 KiB)
;;;;   00300000h..00303FFFh  CDIC (16 KiB buffer RAM + control registers)
;;;;   00310000h..0031FFFFh  SLAVE MCU
;;;;   00320000h..00323FFFh  MK48T08 8 KiB Timekeeper NVRAM + RTC (odd bytes)
;;;;   00400000h..0047FFFFh  System ROM (512 KiB)
;;;;   004FFFE0h..004FFFFFh  MCD212 VDSC registers
;;;;   00E00000h..00EFFFFFh  Optional Digital Video Cartridge (DVC) slot
;;;;   80001000h..8000807Fh  SCC68070 on-chip peripherals (LIR/I2C/UART/TMR/PICR/DMA/MMU)

(in-package :sys.cdi)

(declaim (type u32 *cdi-unmapped*))
(defparameter *cdi-unmapped* 0)

(defun cdi-bus-reset ()
  (setq *cdi-unmapped* 0)
  nil)

(defbusmap cdi-map (:bits 32 :sizes (8 16 32) :order :be :peek (8)
                    :default (:read (progn (setq *cdi-unmapped* (wrap 32 (+ *cdi-unmapped* bytes))) 0)
                              :write (setq *cdi-unmapped* (wrap 32 (+ *cdi-unmapped* bytes)))
                              :peek 0))
  ;; Reset vector overlay: first 4 bus cycles at 000000h read from System ROM
  (rom-ovl   #x00000000 #x00000010 :rom +rom-base+ :when (> *vdsc-rom-ovl* 0))
  ;; Dual 512 KiB DRAM planes
  (ram-a     #x00000000 #x00080000 :ram +ram-a-base+)
  (ram-b     #x00200000 #x00080000 :ram +ram-b-base+)
  ;; CD-i board peripherals
  (cdic      #x00300000 #x00004000 :read cdic-read   :write cdic-write)
  (slave     #x00310000 #x00010000 :read slave-read  :write slave-write)
  (nvram     #x00320000 #x00004000 :read nvram-read  :write nvram-write)
  ;; System ROM and MCD212 VDSC
  (sys-rom   #x00400000 #x00080000 :rom +rom-base+)
  (mcd212    #x004FFFE0 #x00000020 :read mcd212-read :write mcd212-write)
  ;; Optional Digital Video Cartridge (DVC)
  (dvc       #x00E00000 #x00100000 :read dvc-read    :write dvc-write)
  ;; SCC68070 on-chip peripherals (80001000h..8000807Fh)
  (scc-int   #x80001000 #x00007080 :read scc-read    :write scc-write))

(defun cdi-peek16 (a)
  (declare (type u32 a))
  (logior (ash (cdi-map-peek8 a) 8)
          (cdi-map-peek8 (wrap 32 (+ a 1)))))

(defun cdi-peek32 (a)
  (declare (type u32 a))
  (logior (ash (cdi-peek16 a) 16)
          (cdi-peek16 (wrap 32 (+ a 2)))))

;;; ---- Bus helpers used by SCC68070 DMA & M68K callbacks ---------------------

(defun cdi-bus-read8 (a)
  (declare (type u32 a))
  (prog1 (cdi-map-read8 a)
    (when (and (> *vdsc-rom-ovl* 0) (< a #x10))
      (setq *vdsc-rom-ovl* (- *vdsc-rom-ovl* 1)))))

(defun cdi-bus-read16 (a)
  (declare (type u32 a))
  (prog1 (cdi-map-read16 a)
    (when (and (> *vdsc-rom-ovl* 0) (< a #x10))
      (setq *vdsc-rom-ovl* (- *vdsc-rom-ovl* 1)))))

(defun cdi-bus-read32 (a)
  (declare (type u32 a))
  (prog1 (cdi-map-read32 a)
    (when (and (> *vdsc-rom-ovl* 0) (< a #x10))
      (setq *vdsc-rom-ovl* (if (>= *vdsc-rom-ovl* 2) (- *vdsc-rom-ovl* 2) 0)))))

(defun cdi-bus-write8 (a v) (declare (type u32 a) (type u8 v)) (cdi-map-write8 a v) nil)
(defun cdi-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (cdi-map-write16 a v) nil)
(defun cdi-bus-write32 (a v) (declare (type u32 a v)) (cdi-map-write32 a v) nil)

;;; ---- M68K ISA Bus Callbacks (src/isa/m68k/bus.lisp) ------------------------

(defun isa.m68k:m68k-bus-read8 (a) (declare (type u32 a)) (cdi-cycles +bus-clocks+) (cdi-bus-read8 a))
(defun isa.m68k:m68k-bus-read16 (a) (declare (type u32 a)) (cdi-cycles +bus-clocks+) (cdi-bus-read16 a))
(defun isa.m68k:m68k-bus-read32 (a) (declare (type u32 a)) (cdi-cycles (* +bus-clocks+ 2)) (cdi-bus-read32 a))
(defun isa.m68k:m68k-bus-write8 (a v) (declare (type u32 a) (type u8 v)) (cdi-cycles +bus-clocks+) (cdi-bus-write8 a v))
(defun isa.m68k:m68k-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (cdi-cycles +bus-clocks+) (cdi-bus-write16 a v))
(defun isa.m68k:m68k-bus-write32 (a v) (declare (type u32 a v)) (cdi-cycles (* +bus-clocks+ 2)) (cdi-bus-write32 a v))
(defun isa.m68k:m68k-bus-peek16 (a) (declare (type u32 a)) (cdi-peek16 a))
(defun isa.m68k:m68k-bus-iack (level ivec)
  (declare (type u8 level) (type u16 ivec) (ignore level))
  ivec)
