;;;; pci.lisp - Xbox 360 PCIe Root Complex, Host Bridge, PCI config space and Southbridge IRQ router.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Address regions ([FREE60]; bridge IRQ table and host bridge registers *(unverified: from [XENON-EMU])*):
;;;;   0xD0000000 .. 0xD0FFFFFF  PCI Configuration Space (16 MiB):
;;;;     bus = bits 23:16, dev = bits 15:11, fn = bits 10:8, reg = bits 7:0 (word-aligned, little-endian)
;;;;   0xE0000000 .. 0xE1FFFFFF  PCIe Root Complex / Host Bridge registers
;;;;   0xEA000000 .. 0xEA000FFF  Southbridge PCIe Bridge & Interrupt Router:
;;;;     +0x00  BRIDGE_CTRL       enable/init (bits 1:0)
;;;;     +0x04  BRIDGE_IRQ_CFG    interrupt target configuration
;;;;     +0x0C  BRIDGE_IRQ_MASK   global bridge interrupt mask
;;;;     +0x10..+0x4F  IRQ_ROUTE[0..15]  per-source PCI IRQ routing (bits 21:16 target CPU mask, bits 7:0 IIC prio)
;;;;
;;;; Integrated PCI devices (Vendor ID 0x1414 Microsoft, [FREE60]):
;;;;   00:00.0  1414:5800  PCIe Host / Southbridge
;;;;   00:01.0  1414:5802  SATA ODD (BAR0 0xEA001200)
;;;;   00:02.0  1414:5803  SATA HDD (BAR0 0xEA001300)
;;;;   00:04.0  1414:5804  USB OHCI 0 (BAR0 0xEA002000)
;;;;   00:04.1  1414:5805  USB EHCI 0 (BAR0 0xEA003000)
;;;;   00:05.0  1414:5806  USB OHCI 1 (BAR0 0xEA004000)
;;;;   00:05.1  1414:5807  USB EHCI 1 (BAR0 0xEA005000)
;;;;   00:07.0  1414:580A  Fast Ethernet (BAR0 0xEA001400)
;;;;   00:08.0  1414:580B  SFCX NAND Flash (BAR0 0xEA00C000, BAR1 0xC8000000)
;;;;   00:09.0  1414:580C  Audio Controller (BAR0 0xEA001600)
;;;;   00:0A.0  1414:580D  XMA Decoder (BAR0 0xEA001800)
;;;;   00:0F.0  1414:580E  SMC / System Bus (BAR0 0xEA001000)
;;;;   01:00.0  1414:5810  Xenos GPU (BAR0 0xEC800000) *(device ID unverified: from [XENON-EMU])*

(in-package :sys.x360.hw)

(defconstant +pci-max-devs+ 13)
(defconstant +pci-vid-ms+   #x1414)

;; Southbridge bridge IRQ line indices (0..15)
(defconstant +sb-irq-smc+     0)
(defconstant +sb-irq-sfcx+    1)
(defconstant +sb-irq-hdd+     2)
(defconstant +sb-irq-odd+     3)
(defconstant +sb-irq-ohci0+   4)
(defconstant +sb-irq-ehci0+   5)
(defconstant +sb-irq-ohci1+   6)
(defconstant +sb-irq-ehci1+   7)
(defconstant +sb-irq-xma+     8)
(defconstant +sb-irq-audio+   9)
(defconstant +sb-irq-enet+    10)
(defconstant +sb-irq-gpu+     11)

(declaim (type (simple-array u16 (13)) *pci-bdf*)
         (type (simple-array u32 (832)) *pci-cfg*)      ; 13 devices x 64 dwords (256 bytes each)
         (type (simple-array u32 (78)) *pci-bar-mask*)  ; 13 devices x 6 BARs
         (type (simple-array u32 (16)) *pci-irq-route*)
         (type (simple-array u32 (64)) *pci-root-regs*)
         (type u32 *pci-bridge-ctrl* *pci-bridge-cfg* *pci-bridge-mask* *pci-irq-lines*)
         (type u64 *pci-irqs*))
(defparameter *pci-bdf*         (make-array 13 :element-type 'u16 :initial-element #xFFFF))
(defparameter *pci-cfg*         (make-array 832 :element-type 'u32 :initial-element 0))
(defparameter *pci-bar-mask*    (make-array 78 :element-type 'u32 :initial-element 0))
(defparameter *pci-irq-route*   (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *pci-root-regs*   (make-array 64 :element-type 'u32 :initial-element 0))
(defparameter *pci-bridge-ctrl* 0)
(defparameter *pci-bridge-cfg*  0)
(defparameter *pci-bridge-mask* 0)
(defparameter *pci-irq-lines*   0)
(defparameter *pci-irqs*        0)

(defun pci-make-bdf (bus dev fn)
  (declare (type u32 bus dev fn))
  (wrap 16 (logior (ash (logand bus #xFF) 8) (ash (logand dev #x1F) 3) (logand fn 7))))

(defun pci-init-dev (idx bus dev fn vid did rev class hdr bar0 mask0 bar1 mask1 irq-pin)
  (declare (type u32 idx bus dev fn vid did rev class hdr bar0 mask0 bar1 mask1 irq-pin))
  (let ((base (* idx 64))
        (bbase (* idx 6)))
    (declare (type u32 base bbase))
    (setf (aref *pci-bdf* idx) (pci-make-bdf bus dev fn))
    (dotimes (k 64) (setf (aref *pci-cfg* (+ base k)) 0))
    (dotimes (k 6) (setf (aref *pci-bar-mask* (+ bbase k)) 0))
    ;; Word 0: Vendor/Device ID; Word 1: Command (Mem+BusMaster) / Status; Word 2: Rev/Class; Word 3: Header
    (setf (aref *pci-cfg* (+ base 0)) (wrap 32 (logior (logand vid #xFFFF) (ash (logand did #xFFFF) 16)))
          (aref *pci-cfg* (+ base 1)) #x00100006
          (aref *pci-cfg* (+ base 2)) (wrap 32 (logior (logand rev #xFF) (ash (logand class #xFFFFFF) 8)))
          (aref *pci-cfg* (+ base 3)) (wrap 32 (ash (logand hdr #xFF) 16))
          (aref *pci-cfg* (+ base 4)) bar0
          (aref *pci-cfg* (+ base 5)) bar1
          (aref *pci-cfg* (+ base 15)) (wrap 32 (ash (logand irq-pin #xFF) 8))
          (aref *pci-bar-mask* (+ bbase 0)) mask0
          (aref *pci-bar-mask* (+ bbase 1)) mask1))
  nil)

(defun pci-find-slot (bus dev fn)
  (declare (type u32 bus dev fn))
  (let ((want (pci-make-bdf bus dev fn))
        (found 255))
    (declare (type u16 want) (type u32 found))
    (dotimes (i +pci-max-devs+ found)
      (when (and (= found 255) (= (aref *pci-bdf* i) want))
        (setq found i)))))

(defun pci-default-prio (line)
  "Default IIC priority associated with Southbridge IRQ line LINE."
  (declare (type u32 line))
  (case line
    (0  +prio-smm+)
    (1  +prio-sfcx+)
    (2  +prio-sata-hdd+)
    (3  +prio-sata-cdrom+)
    (4  +prio-ohci-0+)
    (5  +prio-ehci-0+)
    (6  +prio-ohci-1+)
    (7  +prio-ehci-1+)
    (8  +prio-xma+)
    (9  +prio-audio+)
    (10 +prio-enet+)
    (11 +prio-graphics+)
    (t  +prio-none+)))

(defun pci-reset ()
  (let ((sbrev (hw-rev-sb-rev))
        (gpurev (hw-rev-xenos-rev)))
    (declare (type u8 sbrev gpurev))
    (pci-init-dev 0  0  0 0 +pci-vid-ms+ #x5800 sbrev  #x060000 #x80 #xEA000000 #xFFFFF000 0 0 0)
    (pci-init-dev 1  0  1 0 +pci-vid-ms+ #x5802 sbrev  #x010601 #x00 #xEA001200 #xFFFFFF00 0 0 1)
    (pci-init-dev 2  0  2 0 +pci-vid-ms+ #x5803 sbrev  #x010601 #x00 #xEA001300 #xFFFFFF00 0 0 1)
    (pci-init-dev 3  0  4 0 +pci-vid-ms+ #x5804 sbrev  #x0C0310 #x80 #xEA002000 #xFFFFF000 0 0 1)
    (pci-init-dev 4  0  4 1 +pci-vid-ms+ #x5805 sbrev  #x0C0320 #x00 #xEA003000 #xFFFFF000 0 0 2)
    (pci-init-dev 5  0  5 0 +pci-vid-ms+ #x5806 sbrev  #x0C0310 #x80 #xEA004000 #xFFFFF000 0 0 1)
    (pci-init-dev 6  0  5 1 +pci-vid-ms+ #x5807 sbrev  #x0C0320 #x00 #xEA005000 #xFFFFF000 0 0 2)
    (pci-init-dev 7  0  7 0 +pci-vid-ms+ #x580A sbrev  #x020000 #x00 #xEA001400 #xFFFFFF80 0 0 1)
    (pci-init-dev 8  0  8 0 +pci-vid-ms+ #x580B sbrev  #x050100 #x00 #xEA00C000 #xFFFFF000 #xC8000000 #xFC000000 1)
    (pci-init-dev 9  0  9 0 +pci-vid-ms+ #x580C sbrev  #x040100 #x00 #xEA001600 #xFFFFFFC0 0 0 1)
    (pci-init-dev 10 0 10 0 +pci-vid-ms+ #x580D sbrev  #x048000 #x00 #xEA001800 #xFFFFFC00 0 0 1)
    (pci-init-dev 11 0 15 0 +pci-vid-ms+ #x580E sbrev  #x060100 #x00 #xEA001000 #xFFFFFF00 0 0 1)
    (pci-init-dev 12 1  0 0 +pci-vid-ms+ #x5810 gpurev #x030000 #x00 #xEC800000 #xFFFF0000 0 0 1))
  (dotimes (i 16)
    ;; Default routing: CPU 0 (mask 1) at the hardware line's standard IIC priority
    (setf (aref *pci-irq-route* i) (logior (ash 1 16) (pci-default-prio i))))
  (dotimes (i 64) (setf (aref *pci-root-regs* i) 0))
  (setq *pci-bridge-ctrl* #x00000003
        *pci-bridge-cfg*  #x00000001
        *pci-bridge-mask* #x00000000
        *pci-irq-lines*   0
        *pci-irqs*        0)
  nil)

;;; ---- Southbridge IRQ routing -> Xenon IIC -------------------------------------------------

(defun pci-raise-irq (line)
  "Assert Southbridge PCI IRQ line LINE (0..15) and deliver to Xenon IIC via its route entry."
  (declare (type u32 line))
  (when (< line 16)
    (setf *pci-irq-lines* (logior *pci-irq-lines* (ash 1 line)))
    (when (= (logand *pci-bridge-mask* (ash 1 line)) 0)
      (let* ((route (aref *pci-irq-route* line))
             (cpu-mask (logand (ash route -16) #x3F))
             (prio (logand route #x7C)))
        (declare (type u32 route cpu-mask prio))
        (when (= cpu-mask 0) (setq cpu-mask 1))
        (when (= prio 0) (setq prio (pci-default-prio line)))
        (when (< prio +prio-none+)
          (setq *pci-irqs* (wrap 64 (+ *pci-irqs* 1)))
          (iic-raise cpu-mask prio)))))
  nil)

(defun pci-lower-irq (line)
  "Deassert Southbridge PCI IRQ line LINE (0..15)."
  (declare (type u32 line))
  (when (< line 16)
    (setf *pci-irq-lines* (logand *pci-irq-lines* (lognot (ash 1 line)))))
  nil)

;;; ---- PCI Configuration Space (0xD0000000, 16 MiB, little-endian PCI words) ----------------

(defun pci-cfg-read (off bytes)
  (declare (type u64 off) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #xFFFFFF)))
         (bus (logand (ash o -16) #xFF))
         (dev (logand (ash o -11) #x1F))
         (fn  (logand (ash o -8)  #x07))
         (reg (logand o #xFF))
         (slot (pci-find-slot bus dev fn))
         (w (if (= slot 255) #xFFFFFFFF (aref *pci-cfg* (+ (* slot 64) (ash reg -2))))))
    (declare (type u32 o bus dev fn reg slot w))
    ;; PCI config space is little-endian; return big-endian bus representation of the requested slice
    (let ((be-w (bswap 32 w)))
      (declare (type u32 be-w))
      (case bytes
        (4 be-w)
        (2 (wrap 16 (ash be-w (- (* 8 (- 2 (logand reg 2)))))))
        (1 (wrap 8  (ash be-w (- (* 8 (- 3 (logand reg 3)))))))
        (t be-w)))))

(defun pci-cfg-write (off bytes v)
  (declare (type u64 off v) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #xFFFFFF)))
         (bus (logand (ash o -16) #xFF))
         (dev (logand (ash o -11) #x1F))
         (fn  (logand (ash o -8)  #x07))
         (reg (logand o #xFF))
         (slot (pci-find-slot bus dev fn)))
    (declare (type u32 o bus dev fn reg slot))
    (unless (= slot 255)
      (let* ((widx (ash reg -2))
             (idx (+ (* slot 64) widx))
             (old (aref *pci-cfg* idx))
             (val (if (= bytes 4) (bswap 32 (wrap 32 v))
                      (let* ((sh (* 8 (logand reg 3)))
                             (mask (if (= bytes 2) #xFFFF #xFF))
                             (le-v (if (= bytes 2) (bswap 16 (wrap 16 v)) (wrap 8 v))))
                        (declare (type u32 sh mask le-v))
                        (logior (logand old (lognot (ash mask sh))) (ash le-v sh))))))
        (declare (type u32 widx idx old val))
        (cond
          ((= widx 0) nil) ; VID/DID read-only
          ((= widx 1)
           ;; Command (low 16) writable; Status error bits W1C
           (setf (aref *pci-cfg* idx)
                 (logior (logand val #x0000FFFF)
                         (logand (logand old #xFFFF0000) (lognot (logand val #xF9000000))))))
          ((= widx 2) nil) ; Rev/Class read-only
          ((and (>= widx 4) (<= widx 9))
           (let ((bmask (aref *pci-bar-mask* (+ (* slot 6) (- widx 4)))))
             (declare (type u32 bmask))
             (setf (aref *pci-cfg* idx) (if (= bmask 0) 0 (logand val bmask)))))
          ((= widx 15)
           ;; Interrupt Line writable, Pin read-only
           (setf (aref *pci-cfg* idx) (logior (logand old #xFFFFFF00) (logand val #xFF))))
          (t (setf (aref *pci-cfg* idx) val))))))
  nil)

;;; ---- PCIe Root Complex / Host Bridge (0xE0000000) -----------------------------------------

(defun pci-root-read (off bytes)
  (declare (type u64 off) (type u32 bytes))
  (let* ((idx (wrap 32 (logand (ash off -2) 63)))
         (w (aref *pci-root-regs* idx)))
    (declare (type u32 idx w))
    (case bytes
      (8 (logior (ash (wrap 64 w) 32) (aref *pci-root-regs* (logand (+ idx 1) 63))))
      (4 w)
      (2 (wrap 16 (ash w (- (* 8 (- 2 (logand (wrap 32 off) 2)))))))
      (t (wrap 8  (ash w (- (* 8 (- 3 (logand (wrap 32 off) 3))))))))))

(defun pci-root-write (off bytes v)
  (declare (type u64 off v) (type u32 bytes))
  (let* ((o (wrap 32 off))
         (idx (logand (ash o -2) 63)))
    (declare (type u32 o idx))
    (if (= bytes 8)
        (progn (setf (aref *pci-root-regs* idx) (wrap 32 (ash v -32)))
               (setf (aref *pci-root-regs* (logand (+ idx 1) 63)) (wrap 32 v)))
        (setf (aref *pci-root-regs* idx) (mmio-be32-merge (aref *pci-root-regs* idx) o bytes v))))
  nil)

;;; ---- Southbridge PCIe Bridge & IRQ Router (0xEA000000, 4 KiB) -----------------------------

(defdevice x360-bridge :size #x1000 :width 32 :order :be)
(defdevreg x360-bridge ctrl  #x00 :place *pci-bridge-ctrl*)
(defdevreg x360-bridge cfg   #x04 :place *pci-bridge-cfg*)
(defdevreg x360-bridge stat  #x08 :access :ro :read *pci-irq-lines*)
(defdevreg x360-bridge mask  #x0C :place *pci-bridge-mask*)
(defdevreg x360-bridge route (#x10 :count 16 :stride 4) :place (aref *pci-irq-route* i))

(define-device-access x360-bridge :read pci-bridge-r32 :write pci-bridge-w32 :reset pci-bridge-regs-reset)

(defun pci-bridge-read (off bytes)
  (declare (type u64 off) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #xFFF)))
         (w (pci-bridge-r32 (logand o #xFFFFFFFC))))
    (declare (type u32 o w))
    (case bytes
      (4 w)
      (2 (wrap 16 (ash w (- (* 8 (- 2 (logand o 2)))))))
      (t (wrap 8  (ash w (- (* 8 (- 3 (logand o 3))))))))))

(defun pci-bridge-write (off bytes v)
  (declare (type u64 off v) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #xFFF)))
         (reg (logand o #xFFFFFFFC)))
    (declare (type u32 o reg))
    (pci-bridge-w32 reg (mmio-be32-merge (pci-bridge-r32 reg) o bytes v)))
  nil)

(defun say-pci ()
  (say 1 "x360: pci: bridge-ctrl=" (hex *pci-bridge-ctrl* 8)
       " mask=" (hex *pci-bridge-mask* 8)
       " irqs=" (udec *pci-irqs*)
       " lines=" (hex *pci-irq-lines* 4))
  nil)
