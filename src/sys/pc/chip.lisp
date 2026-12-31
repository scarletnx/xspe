;;;; chip.lisp - Intel 82441FX PMC, 82371SB PIIX3 ISA/IDE, 82371AB PIIX4 PM, and XenFV platform PCI device.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Chipset PCI functions on Bus 0 ([440FX], [PIIX3], [PIIX4], [QEMU-PC] *(unverified)*):
;;;;   00:00.0 (devfn  0)  Intel 82441FX PMC (8086:1237)
;;;;   00:01.0 (devfn  8)  Intel 82371SB PIIX3 PCI-to-ISA bridge (8086:7000)
;;;;   00:01.1 (devfn  9)  Intel 82371SB PIIX3 IDE controller (8086:7010)
;;;;   00:01.3 (devfn 11)  Intel 82371AB PIIX4 Power Management (8086:7113)
;;;;   00:03.0 (devfn 24)  Xen Platform PCI device (5853:0001, xenfv model only)

(in-package :sys.pc)

(defconstant +devfn-pmc+   0)
(defconstant +devfn-isa+   8)
(defconstant +devfn-ide+   9)
(defconstant +devfn-pm+    11)
(defconstant +devfn-vga+   16)
(defconstant +devfn-xen+   24)

;;; ---- PIIX3 IDE PCI function (00:01.1, 8086:7010, [PIIX3] 3.5) ----

(declaim (type pci-cfg *ide-cfg* *pm-cfg* *xen-cfg*)
         (type u32 *ide-tim0* *ide-tim1* *ide-sidetim* *pm-base* *pm-misc* *pm-reg*
               *xen-flags* *xen-unplug* *xen-log-len*)
         (type (simple-array u8 (256)) *xen-log*))
(defparameter *ide-cfg* (make-pci-cfg))
(defparameter *ide-tim0* #x8000)        ; Primary IDETIM (bit 15 = IDE decode enable)
(defparameter *ide-tim1* #x8000)        ; Secondary IDETIM (bit 15 = IDE decode enable)
(defparameter *ide-sidetim* 0)

(defun ide-decode-p (ch)
  "True when IDE channel CH (0 primary, 1 secondary) decodes its legacy I/O ports."
  (declare (type u32 ch))
  (progn
    (if (pc-has :pci)
        (and (pci-cfg-io-p *ide-cfg*)
             (logbitp 15 (if (= ch 0) *ide-tim0* *ide-tim1*)))
        t)))

(defun ide-bm-base ()
  "PCI Bus Master IDE BAR4 I/O base (16 bytes), or 0 when disabled."
  (if (pci-cfg-io-p *ide-cfg*)
      (logand (pci-cfg-bar-base *ide-cfg* 4) #xFFF0)
      0))

(defun ide-pci-read (reg)
  (declare (type u32 reg))
  (case reg
    (#x40 (logior (logand *ide-tim0* #xFFFF) (ash (logand *ide-tim1* #xFFFF) 16)))
    (#x44 *ide-sidetim*)
    (otherwise (pci-cfg-read *ide-cfg* reg))))

(defun ide-pci-write (reg v mask)
  (declare (type u32 reg v mask))
  (case reg
    (#x40
     (let ((w (dev-merge (logior (logand *ide-tim0* #xFFFF) (ash (logand *ide-tim1* #xFFFF) 16)) v mask)))
       (declare (type u32 w))
       (setq *ide-tim0* (logand w #xFFFF) *ide-tim1* (ash w -16))))
    (#x44 (setq *ide-sidetim* (dev-merge *ide-sidetim* v mask)))
    (otherwise (pci-cfg-write *ide-cfg* reg v mask)))
  nil)

;;; ---- PIIX4 ACPI PM PCI function (00:01.3, 8086:7113, [PIIX4] 7.1) ----

(defparameter *pm-cfg* (make-pci-cfg))
(defparameter *pm-base* #x00000601)     ; 40h PMBA (I/O base 0600h, bit 0 = I/O indicator)
(defparameter *pm-misc* 0)              ; 80h PMREGMISC (bit 0 = PMIOSE)
(defparameter *pm-reg* 0)               ; 5Ch..5Fh DEVRES

(defun pm-base ()
  "Active ACPI PM I/O base address, or 0 when PMIOSE is clear or model lacks ACPI."
  (progn
    (if (and (pc-has :acpi) (logbitp 0 *pm-misc*))
        (logand *pm-base* #xFFC0)
        0)))

(defconstant +devactb+ #x58)            ; Device Activity B ([PIIX4] 7.1): bit 25 APMC_EN

(defun pm-pci-read (reg)
  (declare (type u32 reg))
  (case reg
    (#x40 (logior (logand *pm-base* #xFFC0) 1))
    (#x5C *pm-reg*)
    (#x80 *pm-misc*)
    (otherwise (pci-cfg-read *pm-cfg* reg))))

(defun pm-pci-write (reg v mask)
  (declare (type u32 reg v mask))
  (case reg
    (#x40 (setq *pm-base* (logior (logand (dev-merge *pm-base* v mask) #xFFC0) 1)))
    (#x5C (setq *pm-reg* (dev-merge *pm-reg* v mask)))
    (#x80 (setq *pm-misc* (dev-merge *pm-misc* v mask)))
    (otherwise (pci-cfg-write *pm-cfg* reg v mask)))
  nil)

;;; ---- Xen Platform PCI device (00:03.0, 5853:0001, [QEMU-PC] xenfv *(unverified)*) ----

(defparameter *xen-cfg* (make-pci-cfg))
(defparameter *xen-flags* 0)            ; offset 0: platform flags
(defparameter *xen-unplug* 0)           ; offset 10h: device unplug mask (0x1=IDE, 0x2=NIC, 0x4=aux)
(defparameter *xen-log-len* 0)
(defparameter *xen-log* (make-array 256 :element-type 'u8 :initial-element 0))

(defun xen-io-base ()
  (if (pci-cfg-io-p *xen-cfg*)
      (logand (pci-cfg-bar-base *xen-cfg* 0) #xFF00)
      0))

(defun xen-io-read (off size)
  (declare (type u32 off size) (ignorable size))
  (case off
    (0 *xen-flags*)
    (#x10 #x49D2)                       ; XEN_IOPORT_MAGIC (little-endian 16-bit signature, [QEMU] *(unverified)*)
    (#x12 1)                            ; protocol version 1
    (otherwise #xFF)))

(defun xen-io-write (off size v)
  (declare (type u32 off size v) (ignorable size))
  (case off
    (0 (setq *xen-flags* (logand v #xFF)))
    (#x10 (setq *xen-unplug* (logior *xen-unplug* (logand v #xFFFF))))
    (#x12
     (let ((ch (logand v #xFF)))
       (declare (type u8 ch))
       (when (or (= ch 10) (>= *xen-log-len* 255))
         (setq *xen-log-len* 0))
       (when (and (/= ch 0) (/= ch 10))
         (setf (aref *xen-log* *xen-log-len*) ch)
         (setq *xen-log-len* (+ *xen-log-len* 1)))
       (host-write-char ch)))
    (otherwise nil))
  nil)

;;; ---- Chipset reset ----

(defun chipset-reset ()
  (i440fx-pmc-reset *pmc*)
  (pmc-set-ram-mb *pmc* (wrap 32 (floor *ram-top* #x100000)))
  (piix3-isa-reset *piix3*)
  ;; PIIX3 IDE: 8086:7010, class 010180h (legacy + bus master IDE), BAR4 = 16-byte I/O
  (pci-cfg-init *ide-cfg* #x8086 #x7010 #x00 #x010180 #x0005)
  (pci-cfg-set *ide-cfg* #x04 #x02800005 #x0005)
  (pci-cfg-bar *ide-cfg* 4 +pci-bar-io+ #x10)
  (pci-cfg-write *ide-cfg* #x20 #xC000 #xFFFFFFFF)
  (setq *ide-tim0* #x8000 *ide-tim1* #x8000 *ide-sidetim* 0)
  ;; PIIX4 PM: 8086:7113, class 068000h, IRQ 9
  (pci-cfg-init *pm-cfg* #x8086 #x7113 #x03 #x068000 #x0007)
  (pci-cfg-set *pm-cfg* +devactb+ 0 #xFFFFFFFF)
  (pci-cfg-pin *pm-cfg* 1)
  (pci-cfg-set *pm-cfg* #x3C #x00000109 #x00FF)
  (setq *pm-base* #x00000601 *pm-misc* 1 *pm-reg* 0)
  ;; Xen Platform PCI: 5853:0001, class FF8000h, BAR0 = 256-byte I/O, BAR1 = 16 MiB MMIO
  (progn
    (when (pc-has :xen-platform)
      (pci-cfg-init *xen-cfg* #x5853 #x0001 #x01 #xFF8000 #x0007)
      (pci-cfg-pin *xen-cfg* 1)
      (pci-cfg-bar *xen-cfg* 0 +pci-bar-io+ #x100)
      (pci-cfg-write *xen-cfg* #x10 #xC100 #xFFFFFFFF)
      (pci-cfg-bar *xen-cfg* 1 +pci-bar-mem32+ #x1000000)
      (setq *xen-flags* 0 *xen-unplug* 0 *xen-log-len* 0)))
  nil)
