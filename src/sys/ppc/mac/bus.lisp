;;;; bus.lisp - PowerPC Mac 32-bit physical memory map and PowerPC OEA bus hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ppcmac)

(defun ppcmac-bus-reset ()
  (setq *unmapped* 0)
  (macio-reset)
  nil)

(defun ppcmac-phys-read (pa size)
  "Read SIZE bytes (1/2/4) big-endian from 32-bit physical address PA."
  (declare (type u32 pa size))
  (with-machine-model (ppcmac)
    (let ((macio-base (model-value :macio-base))
          (macio-size (model-value :macio-size))
          (cfg-addr (model-value :pci-cfg-addr))
          (cfg-data (model-value :pci-cfg-data))
          (io-base (model-value :pci-io-base))
          (uni (model-value :uninorth-reg))
          (rom-addr (model-value :rom-addr)))
      (declare (type u32 macio-base macio-size cfg-addr cfg-data io-base uni rom-addr))
      (cond
        ;; Main DRAM at 0 .. *ram-size*
        ((< pa *ram-size*)
         (case size
           (1 (mem-read 8 pa))
           (2 (mem-read 16 pa :be))
           (t (mem-read 32 pa :be))))
        ;; BootROM / OpenBIOS at FFF00000h..FFFFFFFFh
        ((>= pa rom-addr)
         (let ((off (- pa rom-addr)))
           (declare (type u32 off))
           (if (< off +rom-max+)
               (case size
                 (1 (mem-read 8 (+ +rom-mem+ off)))
                 (2 (mem-read 16 (+ +rom-mem+ off) :be))
                 (t (mem-read 32 (+ +rom-mem+ off) :be)))
               0)))
        ;; MacIO ASIC (KeyLargo / Heathrow)
        ((and (>= pa macio-base) (< pa (+ macio-base macio-size)))
         (macio-read (- pa macio-base) size))
        ;; UniNorth system controller registers (mac99)
        ((and (/= uni 0) (>= pa uni) (< pa (+ uni #x1000)))
         *uninorth-cfg*)
        ;; PCI config address / data registers
        ((and (>= pa cfg-addr) (< pa (+ cfg-addr 4)))
         *pci-cfg-addr*)
        ((and (>= pa cfg-data) (< pa (+ cfg-data 4)))
         (pci-dev-read32 *pci-cfg-addr*))
        ;; PCI I/O window -> VGA legacy ports
        ((and (>= pa io-base) (< pa (+ io-base #x10000)))
         (vga-port-read *vga* (- pa io-base) (min size 2)))
        ;; PCI VGA LFB / MMIO BARs
        ((vga-lfb-p *vga* pa)
         (vga-lfb-read *vga* (wrap 32 (- pa (vga-bar0 *vga*))) size))
        ((vga-mmio-p *vga* pa)
         (vga-mmio-read *vga* (wrap 32 (- pa (vga-bar2 *vga*))) size))
        (t
         (setq *unmapped* (+ *unmapped* 1))
         0)))))

(defun ppcmac-phys-write (pa size val)
  "Write SIZE bytes (1/2/4) big-endian VAL to 32-bit physical address PA."
  (declare (type u32 pa size val))
  (with-machine-model (ppcmac)
    (let ((macio-base (model-value :macio-base))
          (macio-size (model-value :macio-size))
          (cfg-addr (model-value :pci-cfg-addr))
          (cfg-data (model-value :pci-cfg-data))
          (io-base (model-value :pci-io-base))
          (uni (model-value :uninorth-reg)))
      (declare (type u32 macio-base macio-size cfg-addr cfg-data io-base uni))
      (cond
        ((< pa *ram-size*)
         (case size
           (1 (mem-write 8 pa (wrap 8 val)))
           (2 (mem-write 16 pa (wrap 16 val) :be))
           (t (mem-write 32 pa val :be))))
        ((and (>= pa macio-base) (< pa (+ macio-base macio-size)))
         (macio-write (- pa macio-base) size val))
        ((and (/= uni 0) (>= pa uni) (< pa (+ uni #x1000)))
         (setq *uninorth-cfg* val))
        ((and (>= pa cfg-addr) (< pa (+ cfg-addr 4)))
         (setq *pci-cfg-addr* val))
        ((and (>= pa cfg-data) (< pa (+ cfg-data 4)))
         (pci-dev-write32 *pci-cfg-addr* val))
        ((and (>= pa io-base) (< pa (+ io-base #x10000)))
         (vga-port-write *vga* (- pa io-base) (min size 2) val))
        ((vga-lfb-p *vga* pa)
         (vga-lfb-write *vga* (wrap 32 (- pa (vga-bar0 *vga*))) size val))
        ((vga-mmio-p *vga* pa)
         (vga-mmio-write *vga* (wrap 32 (- pa (vga-bar2 *vga*))) size val))
        (t (setq *unmapped* (+ *unmapped* 1))))))
  nil)

;;; ---- PowerPC 32-bit OEA bus hooks (src/isa/ppc/bus.lisp) -------------------

(defun xlate-ea (ea fetch)
  (declare (type u32 ea) (type u8 fetch))
  (let ((pa (ppc-translate *cpu* ea fetch)))
    (declare (type u64 pa))
    (if (= pa +ppc-no-bat+) ea (wrap 32 pa))))

(defun ppc-bus-read8 (a) (declare (type u32 a)) (wrap 8 (ppcmac-phys-read (xlate-ea a 0) 1)))
(defun ppc-bus-read16 (a) (declare (type u32 a)) (wrap 16 (ppcmac-phys-read (xlate-ea a 0) 2)))
(defun ppc-bus-read32 (a) (declare (type u32 a)) (ppcmac-phys-read (xlate-ea a 0) 4))
(defun ppc-bus-read64 (a)
  (declare (type u32 a))
  (let ((pa (xlate-ea a 0)))
    (declare (type u32 pa))
    (logior (ash (ppcmac-phys-read pa 4) 32)
            (ppcmac-phys-read (wrap 32 (+ pa 4)) 4))))

(defun ppc-bus-write8 (a v) (declare (type u32 a) (type u8 v)) (ppcmac-phys-write (xlate-ea a 0) 1 v))
(defun ppc-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (ppcmac-phys-write (xlate-ea a 0) 2 v))
(defun ppc-bus-write32 (a v) (declare (type u32 a v)) (ppcmac-phys-write (xlate-ea a 0) 4 v))
(defun ppc-bus-write64 (a v)
  (declare (type u32 a) (type u64 v))
  (let ((pa (xlate-ea a 0)))
    (declare (type u32 pa))
    (ppcmac-phys-write pa 4 (ldb (byte 32 32) v))
    (ppcmac-phys-write (wrap 32 (+ pa 4)) 4 (ldb (byte 32 0) v))))

(defun ppc-bus-fetch32 (a) (declare (type u32 a)) (ppcmac-phys-read (xlate-ea a 1) 4))
