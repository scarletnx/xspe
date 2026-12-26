;;;; enet.lisp - Xbox 360 Fast Ethernet Adapter (ENET) at 0xEA001400.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mapped at PCI BAR0 0xEA001400 (128 bytes, little-endian 32-bit PCI registers)
;;;; ([FREE60]; register offsets & descriptor flags *(unverified: from [XENON-EMU])*):
;;;;   +0x00  TX_DESC_BASE    TX descriptor ring physical address in GDDR3 RAM
;;;;   +0x04  TX_DESC_STATUS  TX ring status / kick
;;;;   +0x08  TX_CONFIG       TX enable & DMA control
;;;;   +0x10  RX_DESC_BASE    RX descriptor ring physical address in GDDR3 RAM
;;;;   +0x14  RX_DESC_STATUS  RX ring status
;;;;   +0x18  RX_CONFIG       RX enable & filter control
;;;;   +0x20  INT_STATUS      interrupt status (W1C: bit 2 TX done, bit 6 RX done)
;;;;   +0x24  INT_MASK        interrupt enable mask -> +SB-IRQ-ENET+ (PRIO_ENET 0x4C)
;;;;   +0x28  CONFIG_0        controller reset / link duplex & speed
;;;;   +0x2C  POWER           power management
;;;;   +0x30  CONFIG_1        buffer / FIFO configuration
;;;;   +0x40  PHY_CONTROL     MDIO read/write trigger (emulates 100BASE-TX PHY link-up)
;;;;   +0x44  PHY_DATA        MDIO data register
;;;;   +0x78  MAC_ADDR_LO     MAC address bytes 0..3 (default 00:12:5A:36:00:01)
;;;;   +0x7C  MAC_ADDR_HI     MAC address bytes 4..5

(in-package :sys.x360.hw)

(declaim (type u32 *enet-tx-base* *enet-tx-stat* *enet-tx-cfg*
                   *enet-rx-base* *enet-rx-stat* *enet-rx-cfg*
                   *enet-int-stat* *enet-int-mask* *enet-cfg0* *enet-power* *enet-cfg1*
                   *enet-phy-ctrl* *enet-phy-data* *enet-mac-lo* *enet-mac-hi*)
         (type u64 *enet-tx-frames*))
(defparameter *enet-tx-base*   0)
(defparameter *enet-tx-stat*   0)
(defparameter *enet-tx-cfg*    0)
(defparameter *enet-rx-base*   0)
(defparameter *enet-rx-stat*   0)
(defparameter *enet-rx-cfg*    0)
(defparameter *enet-int-stat*  0)
(defparameter *enet-int-mask*  0)
(defparameter *enet-cfg0*      0)
(defparameter *enet-power*     0)
(defparameter *enet-cfg1*      0)
(defparameter *enet-phy-ctrl*  0)
(defparameter *enet-phy-data*  0)
(defparameter *enet-mac-lo*    #x365A1200) ; 00:12:5A:36:00:01 (Xbox 360 OUI 00:12:5A)
(defparameter *enet-mac-hi*    #x00000100)
(defparameter *enet-tx-frames* 0)

(defun enet-update-irq ()
  (if (/= (logand *enet-int-stat* *enet-int-mask*) 0)
      (pci-raise-irq +sb-irq-enet+)
      (pci-lower-irq +sb-irq-enet+))
  nil)

(defun enet-phy-exec (v)
  "Handle MDIO PHY control write: report 100BASE-TX full-duplex link-up on standard MII regs."
  (declare (type u32 v))
  (let ((reg (logand (ash v -16) #x1F))
        (is-write (logbitp 26 v)))
    (declare (type u32 reg))
    (unless is-write
      (setq *enet-phy-data*
            (case reg
              (0 #x2100) ; BMCR: 100 Mbps, full duplex
              (1 #x782D) ; BMSR: auto-neg complete, link up, 100BASE-TX FD
              (2 #x001C) ; PHYID1
              (3 #xC816) ; PHYID2
              (4 #x01E1) ; ANAR
              (5 #x45E1) ; ANLPAR (100BASE-TX FD partner)
              (t 0)))))
  ;; Clear busy bit so polling loops complete immediately
  (setq *enet-phy-ctrl* (logand v #x7FFFFFFF))
  nil)

(defun enet-tx-kick ()
  "Walk TX descriptor ring in GDDR3 RAM, retire owned descriptors and signal TX completion."
  (let ((base (logand *enet-tx-base* #x1FFFFFF0))
        (sent 0))
    (declare (type u32 base sent))
    (when (and (/= base 0) (/= (logand *enet-tx-cfg* 1) 0))
      (dotimes (i 16)
        (let ((dpa (+ base (* i 16))))
          (declare (type u32 dpa))
          (when (< (+ dpa 16) +ram-size+)
            (let ((flags (host-wmem-read32 (+ dpa 4))))
              (declare (type u32 flags))
              (when (logbitp 31 flags) ; owned by controller
                (host-wmem-write32 (+ dpa 4) (logand flags #x7FFFFFFF))
                (setq sent (+ sent 1)
                      *enet-tx-frames* (wrap 64 (+ *enet-tx-frames* 1)))))))))
    (when (> sent 0)
      (setq *enet-int-stat* (logior *enet-int-stat* #x04))
      (enet-update-irq)))
  nil)

(defdevice x360-enet :size #x80 :width 32 :order :le)
(defdevreg x360-enet tx-base  #x00 :place *enet-tx-base*)
(defdevreg x360-enet tx-stat  #x04 :place *enet-tx-stat* :write ((enet-tx-kick)))
(defdevreg x360-enet tx-cfg   #x08 :place *enet-tx-cfg*  :write ((enet-tx-kick)))
(defdevreg x360-enet rx-base  #x10 :place *enet-rx-base*)
(defdevreg x360-enet rx-stat  #x14 :place *enet-rx-stat*)
(defdevreg x360-enet rx-cfg   #x18 :place *enet-rx-cfg*)
(defdevreg x360-enet int-stat #x20 :place *enet-int-stat*
  :write ((setq *enet-int-stat* (logand old (lognot v))) (enet-update-irq)))
(defdevreg x360-enet int-mask #x24 :place *enet-int-mask* :write ((enet-update-irq)))
(defdevreg x360-enet cfg0     #x28 :place *enet-cfg0*)
(defdevreg x360-enet power    #x2C :place *enet-power*)
(defdevreg x360-enet cfg1     #x30 :place *enet-cfg1*)
(defdevreg x360-enet phy-ctrl #x40 :place *enet-phy-ctrl* :write ((enet-phy-exec v)))
(defdevreg x360-enet phy-data #x44 :place *enet-phy-data*)
(defdevreg x360-enet mac-lo   #x78 :place *enet-mac-lo*)
(defdevreg x360-enet mac-hi   #x7C :place *enet-mac-hi*)

(define-device-access x360-enet :read enet-r32 :write enet-w32 :reset enet-regs-reset)

(defun enet-reset ()
  (enet-regs-reset)
  (setq *enet-tx-base* 0 *enet-tx-stat* 0 *enet-tx-cfg* 0
        *enet-rx-base* 0 *enet-rx-stat* 0 *enet-rx-cfg* 0
        *enet-int-stat* 0 *enet-int-mask* 0 *enet-cfg0* 0
        *enet-power* 0 *enet-cfg1* 0 *enet-phy-ctrl* 0 *enet-phy-data* 0
        *enet-mac-lo* #x365A1200 *enet-mac-hi* #x00000100
        *enet-tx-frames* 0)
  nil)

(defun enet-read (off bytes)
  (declare (type u64 off) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #x7F)))
         (be-w (bswap 32 (enet-r32 (logand o #x7C)))))
    (declare (type u32 o be-w))
    (case bytes
      (4 be-w)
      (2 (wrap 16 (ash be-w (- (* 8 (- 2 (logand o 2)))))))
      (t (wrap 8  (ash be-w (- (* 8 (- 3 (logand o 3))))))))))

(defun enet-write (off bytes v)
  (declare (type u64 off v) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #x7F)))
         (reg (logand o #x7C))
         (le-v (if (= reg #x20)
                   (mmio-le32-w1c o bytes v)
                   (mmio-le32-merge (enet-r32 reg) o bytes v))))
    (declare (type u32 o reg le-v))
    (enet-w32 reg le-v))
  nil)

(defun say-enet ()
  (say 1 "x360: enet: cfg0=" (hex *enet-cfg0* 8) " tx-frames=" (udec *enet-tx-frames*))
  nil)
