;;;; mem.lisp - Xbox 360 64-bit physical address map: 512 MiB GDDR3, Southbridge PCIe, Xenos GPU and SoC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Real address map (42-bit Xenon physical address; bit 63 uncached-real-mode flag stripped):
;;;;   0x0000_0000_0000 .. 0x0000_1FFF_FFFF  512 MiB unified GDDR3 RAM (wide space, big-endian)
;;;;   0x0000_C800_0000 .. 0x0000_CBFF_FFFF  64 MiB memory-mapped NAND flash read-only window (SFCX)
;;;;   0x0000_D000_0000 .. 0x0000_D0FF_FFFF  16 MiB PCI Configuration Space
;;;;   0x0000_E000_0000 .. 0x0000_E1FF_FFFF  32 MiB PCIe Root Complex / Host Bridge
;;;;   0x0000_EA00_0000 .. 0x0000_EA00_0FFF  4 KiB Southbridge PCIe Bridge & IRQ Router
;;;;   0x0000_EA00_1000 .. 0x0000_EA00_10FF  256 B SMC (FIFO, UART, RTC, ANA/HANA I2C)
;;;;   0x0000_EA00_1200 .. 0x0000_EA00_12FF  256 B SATA-I ODD (ATAPI DVD-ROM)
;;;;   0x0000_EA00_1300 .. 0x0000_EA00_13FF  256 B SATA-I HDD (ATA disk)
;;;;   0x0000_EA00_1400 .. 0x0000_EA00_147F  128 B Fast Ethernet Adapter (ENET)
;;;;   0x0000_EA00_1600 .. 0x0000_EA00_163F  64 B Audio Controller
;;;;   0x0000_EA00_1800 .. 0x0000_EA00_1BFF  1 KiB XMA Hardware Audio Decoder
;;;;   0x0000_EA00_2000 .. 0x0000_EA00_2FFF  4 KiB USB OHCI 0
;;;;   0x0000_EA00_3000 .. 0x0000_EA00_3FFF  4 KiB USB EHCI 0
;;;;   0x0000_EA00_4000 .. 0x0000_EA00_4FFF  4 KiB USB OHCI 1
;;;;   0x0000_EA00_5000 .. 0x0000_EA00_5FFF  4 KiB USB EHCI 1
;;;;   0x0000_EA00_C000 .. 0x0000_EA00_CFFF  4 KiB SFCX NAND Flash Controller
;;;;   0x0000_EC80_0000 .. 0x0000_EC80_FFFF  64 KiB Xenos GPU MMIO (R500 / CP / D1GRPH)
;;;;   0x0200_0000_0000 .. 0x0200_0000_7FFF  32 KiB on-die 1BL Boot ROM
;;;;   0x0200_0001_0000 .. 0x0200_0001_FFFF  64 KiB on-die secure SRAM
;;;;   0x0200_0002_0000 .. 0x0200_0002_FFFF  64 KiB Security Engine & 12 x 64-bit eFuses
;;;;   0x0200_0005_0000 .. 0x0200_0005_7FFF  32 KiB Xenon Interrupt Controller (IIC, 6 x 4 KiB)
;;;;   0x0200_0006_0000 .. 0x0200_0006_FFFF  64 KiB SoC BIU / CBA / Timebase / POST bus
;;;;
;;;; Unassigned real addresses return 0 on read, drop writes, and are counted and named once.

(in-package :sys.x360.hw)

(defconstant +unassigned-max+ 1024)
(defconstant +pa-mask+        #x000003FFFFFFFFFF) ; 42-bit Xenon physical address space

(declaim (type u64 *unassigned* *unassigned-last* *unassigned-last-pc*)
         (type u32 *unassigned-n* *wmem-reserved*)
         (type (simple-array u64 (1024)) *unassigned-at*))
(defparameter *unassigned*         0)
(defparameter *unassigned-n*       0)
(defparameter *unassigned-at*      (make-array 1024 :element-type 'u64 :initial-element 0))
(defparameter *unassigned-last*    0)
(defparameter *unassigned-last-pc* 0)
(defparameter *wmem-reserved*      0)

(defun record-unassigned (pa size write v)
  (declare (type u64 pa v) (type u32 size write))
  (setq *unassigned* (wrap 64 (+ *unassigned* 1))
        *unassigned-last* pa
        *unassigned-last-pc* *pc-now*)
  (let ((seen 0))
    (declare (type u8 seen))
    (dotimes (k *unassigned-n*)
      (when (= (aref *unassigned-at* k) pa) (setq seen 1)))
    (when (and (= seen 0) (< *unassigned-n* +unassigned-max+))
      (setf (aref *unassigned-at* *unassigned-n*) pa)
      (setq *unassigned-n* (+ *unassigned-n* 1))
      (if (= write 1)
          (say 1 "x360: no unit at " (hex pa 11) ": write" (udec (* size 8)) " " (hex v (* size 2))
               " pc " (hex *pc-now* 16))
          (say 1 "x360: no unit at " (hex pa 11) ": read" (udec (* size 8))
               " pc " (hex *pc-now* 16)))))
  nil)

(defun unassigned-read (pa bytes)
  (declare (type u64 pa) (type u32 bytes))
  (record-unassigned pa bytes 0 0)
  0)

(defun unassigned-write (pa bytes v)
  (declare (type u64 pa v) (type u32 bytes))
  (record-unassigned pa bytes 1 v)
  nil)

;;; ---- Hardware MMIO bus map (44-bit decode covering 0x0..0x200_0007_0000) -------------------

(defbusmap hw-unit (:bits 44 :order :be :sizes (8 16 32 64) :aligned t
                    :default (:read (unassigned-read a bytes) :write (unassigned-write a bytes v)))
  ;; Xenon SoC internal blocks (0x200_0000_0000..0x200_0006_FFFF)
  (rom-1bl    #x20000000000 #x00008000 :read (rom-read off bytes)         :write (rom-write off bytes v))
  (sram       #x20000010000 #x00010000 :read (sram-read off bytes)        :write (sram-write off bytes v))
  (sec        #x20000020000 #x00010000 :read (sec-read off bytes)         :write (sec-write off bytes v))
  (iic        #x20000050000 #x00008000 :read (iic-read off bytes)         :write (iic-write off bytes v))
  (biu        #x20000060000 #x00010000 :read (biu-read off bytes)         :write (biu-write off bytes v))
  ;; Memory-mapped read-only NAND flash aperture (64 MiB, Xenon uncached PA 0x200_C800_0000)
  (nand-ro    #x200C8000000 #x04000000 :read (sfcx-flash-read off bytes)  :write (sfcx-flash-write off bytes v))
  ;; PCI Configuration Space (16 MiB)
  (pci-cfg    #x200D0000000 #x01000000 :read (pci-cfg-read off bytes)     :write (pci-cfg-write off bytes v))
  ;; PCIe Root Complex / Host Bridge (32 MiB)
  (pci-root   #x200E0000000 #x02000000 :read (pci-root-read off bytes)    :write (pci-root-write off bytes v))
  ;; Southbridge PCIe Bridge & peripherals (0x200_EA00_0000..0x200_EA00_FFFF)
  (sb-bridge  #x200EA000000 #x00001000 :read (pci-bridge-read off bytes)  :write (pci-bridge-write off bytes v))
  (smc        #x200EA001000 #x00000100 :read (smc-read off bytes)         :write (smc-write off bytes v))
  (sata-odd   #x200EA001200 #x00000100 :read (sata-odd-read off bytes)    :write (sata-odd-write off bytes v))
  (sata-hdd   #x200EA001300 #x00000100 :read (sata-hdd-read off bytes)    :write (sata-hdd-write off bytes v))
  (enet       #x200EA001400 #x00000080 :read (enet-read off bytes)        :write (enet-write off bytes v))
  (audio      #x200EA001600 #x00000040 :read (audio-read off bytes)       :write (audio-write off bytes v))
  (xma        #x200EA001800 #x00000400 :read (xma-read off bytes)         :write (xma-write off bytes v))
  (ohci0      #x200EA002000 #x00001000 :read (usb-ohci0-read off bytes)   :write (usb-ohci0-write off bytes v))
  (ehci0      #x200EA003000 #x00001000 :read (usb-ehci0-read off bytes)   :write (usb-ehci0-write off bytes v))
  (ohci1      #x200EA004000 #x00001000 :read (usb-ohci1-read off bytes)   :write (usb-ohci1-write off bytes v))
  (ehci1      #x200EA005000 #x00001000 :read (usb-ehci1-read off bytes)   :write (usb-ehci1-write off bytes v))
  (sfcx       #x200EA00C000 #x00001000 :read (sfcx-mmio-read off bytes)   :write (sfcx-mmio-write off bytes v))
  ;; Xenos GPU (ATI R500) MMIO registers (64 KiB)
  (xgpu       #x200EC800000 #x00010000 :read (xgpu-read off bytes)        :write (xgpu-write off bytes v)))

(defun hw-unit-norm-pa (pa)
  "Normalize 32-bit PCI BAR aliases (0x000_C800_0000..0x000_EC80_FFFF) onto Xenon bit-41 MMIO space."
  (declare (type u64 pa))
  (if (and (>= pa #x000C8000000) (< pa #x000ED000000))
      (logior pa #x20000000000)
      pa))

(defun hw-unit-read (pa bytes)
  (declare (type u64 pa) (type u32 bytes))
  (let ((a (hw-unit-norm-pa pa)))
    (declare (type u64 a))
    (case bytes
      (1 (hw-unit-read8 a))
      (2 (hw-unit-read16 a))
      (4 (hw-unit-read32 a))
      (t (hw-unit-read64 a)))))

(defun hw-unit-write (pa bytes v)
  (declare (type u64 pa v) (type u32 bytes))
  (let ((a (hw-unit-norm-pa pa)))
    (declare (type u64 a))
    (case bytes
      (1 (hw-unit-write8 a (wrap 8 v)))
      (2 (hw-unit-write16 a (wrap 16 v)))
      (4 (hw-unit-write32 a (wrap 32 v)))
      (t (hw-unit-write64 a v))))
  nil)

(defbusmap hw-real (:bits 44 :order :be :sizes (8 16 32 64)
                    :default (:read (hw-unit-read a bytes) :write (hw-unit-write a bytes v)))
  ;; 512 MiB unified GDDR3 physical memory at PA 0x00000000 (big-endian in wide space)
  (ram 0 #x20000000 :ram 0 :wide t))

(defun phys-read (pa size)
  "Read SIZE bytes (1, 2, 4 or 8) big-endian at 64-bit Xenon physical address PA."
  (declare (type u64 pa) (type u32 size))
  (let ((a (logand pa +pa-mask+)))
    (declare (type u64 a))
    (case size
      (1 (hw-real-read8 a))
      (2 (hw-real-read16 a))
      (4 (hw-real-read32 a))
      (t (hw-real-read64 a)))))

(defun phys-write (pa size v)
  "Write SIZE bytes (1, 2, 4 or 8) of V big-endian at 64-bit Xenon physical address PA."
  (declare (type u64 pa v) (type u32 size))
  (let ((a (logand pa +pa-mask+)))
    (declare (type u64 a))
    (case size
      (1 (hw-real-write8 a (wrap 8 v)))
      (2 (hw-real-write16 a (wrap 16 v)))
      (4 (hw-real-write32 a (wrap 32 v)))
      (t (hw-real-write64 a v))))
  nil)

(defun mem-reset ()
  "Reserve wide space (1 GiB: 512 MiB GDDR3 + 10 MiB eDRAM) and reset every hardware unit."
  (when (= *wmem-reserved* 0)
    (host-wmem-reserve 30) ; 2^30 = 1 GiB covering 512 MiB GDDR3 + 10 MiB eDRAM
    (setq *wmem-reserved* 1))
  (setq *unassigned* 0
        *unassigned-n* 0
        *unassigned-last* 0
        *unassigned-last-pc* 0)
  (sec-reset)
  (iic-reset)
  (pci-reset)
  (xgpu-reset)
  (smc-reset)
  (sfcx-reset)
  (sata-reset)
  (usb-reset)
  (enet-reset)
  (audio-reset)
  nil)

(defun say-unassigned ()
  (say 1 "x360: " (udec *unassigned*) " unassigned accesses (" (udec *unassigned-n*)
       " distinct); last " (hex *unassigned-last* 11) " pc " (hex *unassigned-last-pc* 16))
  nil)
