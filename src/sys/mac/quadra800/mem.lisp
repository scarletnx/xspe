;;;; mem.lisp - 68k Macintosh memory map (Quadra 800 LLE, Compact 24-bit, 020/030, PowerBook) and M68K bus hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Quadra 800 32-bit physical address map ([MAME] macquadra800.cpp, [QEMU] hw/m68k/q800.c facts):
;;;;   $00000000-$007FFFFF  8 MiB DRAM (overlaid by ROM while VIA1 PA4 = 1)
;;;;   $40800000-$40FFFFFF  1 MiB ROM (mirrored)
;;;;   $50F00000-$50F01FFF  VIA1 (6522, 512-byte stride, IPL 1, CUDA/Egret/ADB/RTC)
;;;;   $50F02000-$50F03FFF  VIA2 (6522, 512-byte stride, IPL 2, DAFB/NuBus/SCSI/EASC)
;;;;   $50F04000-$50F05FFF  Z85C30 ESCC alias (or SCC IOP on IIfx/Q900/Q950)
;;;;   $50F08000-$50F09FFF  DP83932 SONIC Apple MAC PROM
;;;;   $50F0A000-$50F0BFFF  DP83932C SONIC Ethernet (IPL 3)
;;;;   $50F0C000-$50F0DFFF  Z85C30 ESCC primary (IPL 4)
;;;;   $50F0E000-$50F0FFFF  DJMEMC memory controller
;;;;   $50F10000-$50F10FFF  NCR 53C96 ESP SCSI (or NCR 5380 on Mac II/SE30/LC/PB030)
;;;;   $50F10100-$50F101FF  NCR 53C96 ESP PDMA data port (and $50F12000 alias)
;;;;   $50F14000-$50F15FFF  ASC / EASC Apple Sound Chip (VIA2 CB1)
;;;;   $50F16000-$50F17FFF  SWIM/ADB IOP (IIfx/Q900/Q950)
;;;;   $50F18000-$50F19FFF  MACE Ethernet (Quadra 840AV)
;;;;   $50F1A000-$50F1BFFF  OSS interrupt controller (IIfx)
;;;;   $50F1E000-$50F1FFFF  SWIM2 / SWIM / IWM floppy controller
;;;;   $50F20000-$50F21FFF  GSC/CSC LCD controller (PowerBook 180/540)
;;;;   $50F26000-$50F27FFF  RBV / V8 / Sonora pseudovia2 & video control
;;;;   $50F28000-$50F29FFF  Sonora video control (LC III)
;;;;   $50F31000-$50F31FFF  PSC DMA controller (Quadra 840AV)
;;;;   $90000000-$EFFFFFFF  NuBus Super-Slots 9h-Eh (256 MiB each)
;;;;   $F9000000-$F90FFFFF  DAFB 1 MiB VRAM (Slot 9h)
;;;;   $F9800000-$F98003FF  DAFB control and RAMDAC CLUT registers
;;;;   $F9000000-$FEFFFFFF  NuBus Standard Slots 9h-Eh (16 MiB each; Slot 9 Format Block)
;;;;
;;;; Compact 68000 24-bit map (128K..Classic, PB100):
;;;;   $000000-$3FFFFF DRAM, $400000 ROM, $580000 NCR 5380 SCSI, $900000/$B00000 SCC,
;;;;   $D00000 IWM/SWIM, $E80000 VIA1, $FA0000 PB100 LCD.

(in-package :sys.mac)

(defun q8-cycles (n)
  "advance the active Macintosh CPU clock by N cycles, stepping VIA1/VIA2, RTC, ASC and scanlines"
  (declare (type u32 n))
  (setq *cycles* (wrap 64 (+ *cycles* n)))
  (via-tick n)
  (rtc-tick n)
  (with-machine-model (mac)
    (feature-case
      ((:snd-asc :snd-easc) (asc-tick n))
      (t nil)))
  (let ((cpl (mac-cycles-per-line))
        (lc (+ *line-cycle* n)))
    (declare (type u32 cpl lc))
    (loop while (>= lc cpl) do
      (setq lc (- lc cpl))
      (let ((next (+ *scanline* 1)))
        (declare (type u16 next))
        (cond
          ((= next +active-lines+)
           (setq *scanline* next)
           ;; 60 Hz VBlank raises VIA1 CA1 (IPL 1) and DAFB VBlank -> VIA2 CA1 (IPL 2)
           (via-raise-ifr 0 +via-irq-ca1+)
           (when (/= (logand *dafb-ctrl* 2) 0)
             (setq *dafb-irq* 1)
             (via-raise-ifr 1 +via-irq-ca1+)))
          ((>= next +lines-per-frame+)
           (setq *scanline* 0
                 *frames* (wrap 64 (+ *frames* 1))
                 *frame-done* 1)
           (dafb-render-frame)
           (q8-frame))
          (t
           (setq *scanline* next)))))
    (setq *line-cycle* lc))
  nil)

;; the DAFB takes an aligned 32-bit access whole and every other one byte by byte, high byte first
(defun q8-dafb-read (off bytes)
  (declare (type u32 off bytes))
  (if (and (= bytes 4) (= (logand off 3) 0))
      (dafb-read32 off)
      (let ((r 0))
        (declare (type u32 r))
        (dotimes (i bytes)
          (let ((w (dafb-read32 (+ off i))))
            (declare (type u32 w))
            (setq r (wrap 32 (logior (ash r 8) (logand (ash w (- (* 8 (- 3 (logand (+ off i) 3))))) #xFF))))))
        r)))

(defun q8-dafb-write (off bytes v)
  (declare (type u32 off bytes v))
  (if (and (= bytes 4) (= (logand off 3) 0))
      (dafb-write32 off v)
      (dotimes (i bytes)
        (dafb-write32 (+ off i) (logand (ash v (- (* 8 (- bytes 1 i)))) #xFF))))
  nil)

(defbusmap q8 (:sizes (8 16 32) :order :be :peek (8)
               :default (:read (progn (setq *unmapped* (wrap 32 (+ *unmapped* bytes))) 0)
                         :write (setq *unmapped* (wrap 32 (+ *unmapped* bytes)))
                         :peek 0))
  ;; while VIA1 PA4 is set the ROM lies over the DRAM for reads
  (boot       #x00000000 #x800000 :rom +rom+ :limit *rom-size* :when (= *rom-overlay* 1))
  (ram        #x00000000 #x800000 :ram +ram+ :limit *ram-size*)
  ;; ---- Compact 68000 / PowerBook 100 24-bit bus ----
  (rom24      #x00400000 #x100000 :rom +rom+ :wraps *rom-size* :width 8
                                   :when (and (with-machine-model (mac) (model-has :bus24)) (> *rom-size* 0)))
  (scsi24     #x00580000 #x080000 :read (ncr5380-read8 off) :write (ncr5380-write8 off v) :width 8
                                   :when (with-machine-model (mac) (and (model-has :bus24) (model-has :scsi-5380))))
  (scc24-r    #x00900000 #x100000 :read (scc-read8 off) :write :ignored :width 8
                                   :when (with-machine-model (mac) (model-has :bus24)))
  (scc24-w    #x00B00000 #x100000 :read 0 :write (scc-write8 off v) :width 8
                                   :when (with-machine-model (mac) (model-has :bus24)))
  (iwm24      #x00D00000 #x100000 :read (swim-read8 off) :write (swim-write8 off v) :width 8
                                   :when (with-machine-model (mac) (model-has :bus24)))
  (via24      #x00E80000 #x080000 :read (via-read8 0 (logand (ash off -9) #x0F))
                                   :write (via-write8 0 (logand (ash off -9) #x0F) v) :width 8
                                   :when (with-machine-model (mac) (model-has :bus24)))
  (pb100-lcd  #x00FA0000 #x010000 :ram +vram+
                                   :when (with-machine-model (mac) (and (model-has :bus24) (model-has :vid-gsc))))
  ;; ---- 32-bit Macintosh II / LC / Quadra / PowerBook 030/040 bus ----
  (rom        #x40800000 #x800000 :rom +rom+ :wraps *rom-size* :width 8 :when (> *rom-size* 0))
  (rom-none   #x40800000 #x800000 :read 0 :width 8)
  (via1       #x50F00000 #x2000 :read (via-read8 0 (logand (ash off -9) #x0F))
                                 :write (via-write8 0 (logand (ash off -9) #x0F) v) :width 8 :share 100)
  (via2       #x50F02000 #x2000 :read (via-read8 1 (logand (ash off -9) #x0F))
                                 :write (via-write8 1 (logand (ash off -9) #x0F) v) :width 8 :share 100)
  (scc-iop    #x50F04000 #x2000 :read (iop-read8 0 off) :write (iop-write8 0 off v) :width 8
                                 :when (with-machine-model (mac) (model-has :iop)))
  (scc        #x50F04000 #x2000 :read (scc-read8 off) :write (scc-write8 off v) :width 8 :share 10)
  (sonic-prom #x50F08000 #x2000 :read (sonic-prom-read8 off) :write :ignored :width 8
                                 :when (with-machine-model (mac) (model-has :sonic)))
  (sonic      #x50F0A000 #x2000 :read sonic-read :write sonic-write
                                 :when (with-machine-model (mac) (model-has :sonic)))
  (escc       #x50F0C000 #x2000 :read (scc-read8 off) :write (scc-write8 off v) :width 8 :share 10)
  (djmemc     #x50F0E000 #x2000 :read djmemc-read :write djmemc-write
                                 :when (with-machine-model (mac) (model-has :djmemc)))
  (esp-pdma   #x50F10100 #x0100 :read esp-pdma-read :write esp-pdma-write
                                 :when (with-machine-model (mac) (model-has :scsi-esp)))
  (scsi       #x50F10000 #x1000 :read (esp-read8 off) :write (esp-write8 off v) :width 8 :share 10
                                 :when (with-machine-model (mac) (model-has :scsi-esp)))
  (scsi-5380  #x50F10000 #x1000 :read (ncr5380-read8 off) :write (ncr5380-write8 off v) :width 8
                                 :when (with-machine-model (mac) (model-has :scsi-5380)))
  (esp-pdma2  #x50F12000 #x2000 :read esp-pdma-read :write esp-pdma-write
                                 :when (with-machine-model (mac) (model-has :scsi-esp)))
  (asc        #x50F14000 #x2000 :read (asc-read8 off) :write (asc-write8 off v) :width 8
                                 :when (with-machine-model (mac) (or (model-has :snd-asc) (model-has :snd-easc))))
  (swim-iop   #x50F16000 #x2000 :read (iop-read8 1 off) :write (iop-write8 1 off v) :width 8
                                 :when (with-machine-model (mac) (model-has :iop)))
  (mace       #x50F18000 #x2000 :read (mace-read8 off) :write (mace-write8 off v) :width 8
                                 :when (with-machine-model (mac) (model-has :mace)))
  (oss        #x50F1A000 #x2000 :read (oss-read8 off) :write (oss-write8 off v) :width 8
                                 :when (with-machine-model (mac) (model-has :oss)))
  (swim       #x50F1E000 #x2000 :read (swim-read8 off) :write (swim-write8 off v) :width 8)
  (gsc        #x50F20000 #x2000 :read (gsc-read8 off) :write (gsc-write8 off v) :width 8
                                 :when (with-machine-model (mac) (model-has :vid-gsc)))
  (rbv        #x50F26000 #x2000 :read (rbv-read8 off) :write (rbv-write8 off v) :width 8
                                 :when (with-machine-model (mac) (model-has :rbv)))
  (sonora     #x50F28000 #x2000 :read (sonora-read8 off) :write (sonora-write8 off v) :width 8
                                 :when (with-machine-model (mac) (model-has :sonora)))
  (psc        #x50F31000 #x1000 :read (psc-read8 off) :write (psc-write8 off v) :width 8
                                 :when (with-machine-model (mac) (model-has :psc)))
  (pb-vram    #x60000000 #x100000 :ram +vram+
                                   :when (with-machine-model (mac) (model-has :vid-gsc)))
  (nubus-sup  #x90000000 #x60000000 :read nubus-super-read :write nubus-super-write
                                     :when (with-machine-model (mac) (model-has :nubus)))
  (vram       #xF9000000 #x100000 :ram +vram+)
  (dafb       #xF9800000 #x400 :read q8-dafb-read :write q8-dafb-write :quiet t :share 100)
  (nubus-std  #xF9000000 #x06000000 :read nubus-std-read :write nubus-std-write
                                     :when (with-machine-model (mac) (or (model-has :nubus)
                                                                         (model-has :vid-se30)
                                                                         (model-has :vid-gsc)))))

(defun q8-peek16 (a)
  (declare (type u32 a))
  (logior (ash (q8-peek8 a) 8)
          (q8-peek8 (wrap 32 (+ a 1)))))

(defun q8-peek32 (a)
  (declare (type u32 a))
  (logior (ash (q8-peek16 a) 16)
          (q8-peek16 (wrap 32 (+ a 2)))))

;;; ---- M68K bus callbacks (src/isa/m68k/bus.lisp) -------------------------------------

(defun m68k-bus-read8 (a)
  (declare (type u32 a))
  (q8-cycles +bus-clocks+)
  (q8-read8 a))

(defun m68k-bus-read16 (a)
  (declare (type u32 a))
  (q8-cycles +bus-clocks+)
  (q8-read16 a))

(defun m68k-bus-read32 (a)
  (declare (type u32 a))
  (q8-cycles +bus-clocks+)
  (q8-read32 a))

(defun m68k-bus-write8 (a v)
  (declare (type u32 a) (type u8 v))
  (q8-cycles +bus-clocks+)
  (q8-write8 a v)
  nil)

(defun m68k-bus-write16 (a v)
  (declare (type u32 a) (type u16 v))
  (q8-cycles +bus-clocks+)
  (q8-write16 a v)
  nil)

(defun m68k-bus-write32 (a v)
  (declare (type u32 a v))
  (q8-cycles +bus-clocks+)
  (q8-write32 a v)
  nil)

(defun m68k-bus-peek16 (a)
  (declare (type u32 a))
  (q8-peek16 a))

(defun m68k-bus-iack (level ivec)
  (declare (type u8 level) (type u16 ivec) (ignore level))
  ;; Macintosh interrupts (VIA1 IPL 1, VIA2 IPL 2, SONIC IPL 3, ESCC IPL 4, NMI IPL 7) use autovectors
  (if (= ivec +ivec-autovector+) +ivec-autovector+ ivec))
