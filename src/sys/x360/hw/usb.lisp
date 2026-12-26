;;;; usb.lisp - Xbox 360 dual OHCI (0xEA002000/4000) and dual EHCI (0xEA003000/5000) USB controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Reuses src/dev/usb/ohci ([OHCI] 1.0a) and src/dev/usb/ehci ([EHCI] 1.0) on the shared
;;;; src/dev/usb/core wide-memory DMA window (PA 0..+RAM-SIZE+ in GDDR3 RAM) ([FREE60]):
;;;;   0xEA002000 (4 KiB)  OHCI 0 -> +SB-IRQ-OHCI0+ (PRIO_OHCI_0 0x2C), HID keyboard on port 0
;;;;   0xEA003000 (4 KiB)  EHCI 0 -> +SB-IRQ-EHCI0+ (PRIO_EHCI_0 0x30)
;;;;   0xEA004000 (4 KiB)  OHCI 1 -> +SB-IRQ-OHCI1+ (PRIO_OHCI_1 0x34)
;;;;   0xEA005000 (4 KiB)  EHCI 1 -> +SB-IRQ-EHCI1+ (PRIO_EHCI_1 0x38)
;;;; PCI MMIO registers are little-endian 32-bit words, byte-swapped at the big-endian PowerPC bus.

(in-package :sys.x360.hw)

(declaim (type dev.usb.ohci:ohci *usb-ohci0* *usb-ohci1*)
         (type dev.usb.ehci:ehci *usb-ehci0* *usb-ehci1*)
         (type u64 *usb-next-ms*)
         (type (simple-array u8 (4)) *usb-lines*))
(defvar *usb-ohci0* (dev.usb.ohci:make-ohci))
(defvar *usb-ohci1* (dev.usb.ohci:make-ohci))
(defvar *usb-ehci0* (dev.usb.ehci:make-ehci))
(defvar *usb-ehci1* (dev.usb.ehci:make-ehci))
(defparameter *usb-next-ms* +ms-ticks+)
(defparameter *usb-lines* (make-array 4 :element-type 'u8 :initial-element 0))

(defun usb-sync-line (idx cur irq-line)
  (declare (type u32 idx cur irq-line))
  (let ((was (aref *usb-lines* idx)))
    (declare (type u8 was))
    (cond
      ((and (= cur 1) (= was 0)) (pci-raise-irq irq-line))
      ((and (= cur 0) (= was 1)) (pci-lower-irq irq-line)))
    (setf (aref *usb-lines* idx) (wrap 8 cur)))
  nil)

(defun usb-sync-all-irqs ()
  (usb-sync-line 0 (dev.usb.ohci:ohci-line *usb-ohci0*) +sb-irq-ohci0+)
  (usb-sync-line 1 (dev.usb.ehci:ehci-line *usb-ehci0*) +sb-irq-ehci0+)
  (usb-sync-line 2 (dev.usb.ohci:ohci-line *usb-ohci1*) +sb-irq-ohci1+)
  (usb-sync-line 3 (dev.usb.ehci:ehci-line *usb-ehci1*) +sb-irq-ehci1+)
  nil)

(defun usb-reset ()
  (dev.usb.ohci:ohci-set-ports *usb-ohci0* 2)
  (dev.usb.ohci:ohci-set-wide-memory *usb-ohci0* 0 +ram-size+)
  (dev.usb.ohci:ohci-attach-hid-kbd *usb-ohci0* 0)
  (dev.usb.ohci:ohci-reset *usb-ohci0*)

  (dev.usb.ohci:ohci-set-ports *usb-ohci1* 2)
  (dev.usb.ohci:ohci-set-wide-memory *usb-ohci1* 0 +ram-size+)
  (dev.usb.ohci:ohci-reset *usb-ohci1*)

  (dev.usb.ehci:ehci-set-ports *usb-ehci0* 2)
  (dev.usb.core:usb-hc-set-wide-memory *usb-ehci0* 0 +ram-size+)
  (dev.usb.ehci:ehci-reset *usb-ehci0*)

  (dev.usb.ehci:ehci-set-ports *usb-ehci1* 2)
  (dev.usb.core:usb-hc-set-wide-memory *usb-ehci1* 0 +ram-size+)
  (dev.usb.ehci:ehci-reset *usb-ehci1*)

  (dotimes (i 4) (setf (aref *usb-lines* i) 0))
  (setq *usb-next-ms* +ms-ticks+)
  nil)

(defun usb-tick ()
  "Advance all four USB controllers by 1 ms (12000 OHCI bit-times, 4000 EHCI 250 ns ticks)."
  (loop while (>= *ticks* *usb-next-ms*) do
    (setq *usb-next-ms* (wrap 64 (+ *usb-next-ms* +ms-ticks+)))
    (dev.usb.ohci:ohci-advance *usb-ohci0* 12000)
    (dev.usb.ohci:ohci-advance *usb-ohci1* 12000)
    (dev.usb.ehci:ehci-advance *usb-ehci0* 4000)
    (dev.usb.ehci:ehci-advance *usb-ehci1* 4000)
    (usb-sync-all-irqs))
  nil)

(defun usb-ohci-rd (hc off bytes)
  (declare (type dev.usb.ohci:ohci hc) (type u64 off) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #xFFF)))
         (be-w (bswap 32 (dev.usb.ohci:ohci-read hc (logand o #xFFC)))))
    (declare (type u32 o be-w))
    (case bytes
      (4 be-w)
      (2 (wrap 16 (ash be-w (- (* 8 (- 2 (logand o 2)))))))
      (t (wrap 8  (ash be-w (- (* 8 (- 3 (logand o 3))))))))))

(defun usb-ohci-wr (hc idx irq-line off bytes v)
  (declare (type dev.usb.ohci:ohci hc) (type u32 idx irq-line bytes) (type u64 off v))
  (let* ((o (wrap 32 (logand off #xFFF)))
         (reg (logand o #xFFC))
         (le-v (mmio-le32-w1c o bytes v))
         (mask (case bytes
                 (4 #xFFFFFFFF)
                 (2 (ash #xFFFF (* 8 (logand o 2))))
                 (t (ash #xFF   (* 8 (logand o 3)))))))
    (declare (type u32 o reg le-v mask))
    (dev.usb.ohci:ohci-write hc reg le-v mask)
    (usb-sync-line idx (dev.usb.ohci:ohci-line hc) irq-line))
  nil)

(defun usb-ehci-rd (hc off bytes)
  (declare (type dev.usb.ehci:ehci hc) (type u64 off) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #xFFF)))
         (be-w (bswap 32 (dev.usb.ehci:ehci-read hc (logand o #xFFC)))))
    (declare (type u32 o be-w))
    (case bytes
      (4 be-w)
      (2 (wrap 16 (ash be-w (- (* 8 (- 2 (logand o 2)))))))
      (t (wrap 8  (ash be-w (- (* 8 (- 3 (logand o 3))))))))))

(defun usb-ehci-wr (hc idx irq-line off bytes v)
  (declare (type dev.usb.ehci:ehci hc) (type u32 idx irq-line bytes) (type u64 off v))
  (let* ((o (wrap 32 (logand off #xFFF)))
         (reg (logand o #xFFC))
         (le-v (mmio-le32-w1c o bytes v))
         (mask (case bytes
                 (4 #xFFFFFFFF)
                 (2 (ash #xFFFF (* 8 (logand o 2))))
                 (t (ash #xFF   (* 8 (logand o 3)))))))
    (declare (type u32 o reg le-v mask))
    (dev.usb.ehci:ehci-write hc reg le-v mask)
    (usb-sync-line idx (dev.usb.ehci:ehci-line hc) irq-line))
  nil)

(defun usb-ohci0-read  (off bytes)   (declare (type u64 off) (type u32 bytes)) (usb-ohci-rd *usb-ohci0* off bytes))
(defun usb-ohci0-write (off bytes v) (declare (type u64 off v) (type u32 bytes)) (usb-ohci-wr *usb-ohci0* 0 +sb-irq-ohci0+ off bytes v))
(defun usb-ehci0-read  (off bytes)   (declare (type u64 off) (type u32 bytes)) (usb-ehci-rd *usb-ehci0* off bytes))
(defun usb-ehci0-write (off bytes v) (declare (type u64 off v) (type u32 bytes)) (usb-ehci-wr *usb-ehci0* 1 +sb-irq-ehci0+ off bytes v))
(defun usb-ohci1-read  (off bytes)   (declare (type u64 off) (type u32 bytes)) (usb-ohci-rd *usb-ohci1* off bytes))
(defun usb-ohci1-write (off bytes v) (declare (type u64 off v) (type u32 bytes)) (usb-ohci-wr *usb-ohci1* 2 +sb-irq-ohci1+ off bytes v))
(defun usb-ehci1-read  (off bytes)   (declare (type u64 off) (type u32 bytes)) (usb-ehci-rd *usb-ehci1* off bytes))
(defun usb-ehci1-write (off bytes v) (declare (type u64 off v) (type u32 bytes)) (usb-ehci-wr *usb-ehci1* 3 +sb-irq-ehci1+ off bytes v))

(defun say-usb ()
  (say 1 "x360: usb: ohci0-ctl=" (hex (dev.usb.ohci:ohci-read *usb-ohci0* #x04) 8)
       " ehci0-cmd=" (hex (dev.usb.ehci:ehci-read *usb-ehci0* #x20) 8)
       " ohci1-ctl=" (hex (dev.usb.ohci:ohci-read *usb-ohci1* #x04) 8)
       " ehci1-cmd=" (hex (dev.usb.ehci:ehci-read *usb-ehci1* #x20) 8))
  nil)
