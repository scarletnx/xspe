;;;; pcie.lisp - Qualcomm SM8975 PCIe Root Complex (PARF + DBI/ECAM).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Models a Qualcomm DesignWare-based PCIe Gen 3/4 Root Complex as present on SM8975
;;;; ("hawi", [MOTMSM-SM8975]; register offsets follow Qualcomm PARF v2.x + Synopsys DBI
;;;; *(unverified)*):
;;;;   - PARF window (4 KiB): PARF_SYS_CTRL (+000h), PARF_PM_CTRL (+020h),
;;;;     PARF_LTSSM (+1B0h: bit 8 XMLH_LINK_UP, bits 5:0 LTSSM L0 = #x11),
;;;;     PARF_DEVICE_TYPE (+1000h -> 4 = Root Complex).
;;;;   - DBI / Root Port configuration space (4 KiB): composes DEV.BUS.PCI:PCI-CFG
;;;;     (Qualcomm vendor 0x17CB, SM8975 RC device 0x0115 *(unverified)*, PCI-to-PCI bridge
;;;;     class 0x060400) and DEV.BUS.PCI:PCI-IRQ.

(in-package :dev.soc.qcom)

(defconstant +qcom-pci-vendor+ #x17CB)       ; Qualcomm PCI SIG vendor ID
(defconstant +qcom-pci-dev-rc+ #x0115)       ; SM8975 Root Complex *(unverified)*

(defstruct (qcom-pcie (:include dev) (:conc-name qpcie-))
  (cfg (make-pci-cfg) :type pci-cfg)
  (irq (make-pci-irq) :type pci-irq)
  (sys-ctrl 0 :type u32)
  (pm-ctrl 0 :type u32)
  (ltssm #x00000111 :type u32)               ; XMLH_LINK_UP (bit 8) | L0 (#x11)
  (dev-type 4 :type u32))                    ; 4 = Root Complex

(defun qpcie-reset (p)
  (declare (type qcom-pcie p))
  (dev-reset p)
  (pci-irq-reset (qpcie-irq p))
  (pci-cfg-init (qpcie-cfg p) +qcom-pci-vendor+ +qcom-pci-dev-rc+ 1 #x060400 #x0407)
  (setf (qpcie-sys-ctrl p) 0
        (qpcie-pm-ctrl p) 0
        (qpcie-ltssm p) #x00000111
        (qpcie-dev-type p) 4)
  nil)

(defun qpcie-link-up-p (p)
  (declare (type qcom-pcie p))
  (if (logbitp 8 (qpcie-ltssm p)) 1 0))

;;; ---- PARF Register Window (16 KiB) -----------------------------------------------------------

(defdevice qpcie-parf :size #x4000 :width 32 :lanes t :state (qcom-pcie p :declared t)
  :rest (dev-read p off)
  :rest-write ((dev-store p off v mask)))

(defdevreg qpcie-parf sys-ctrl #x0000 :place (qpcie-sys-ctrl p))
(defdevreg qpcie-parf pm-ctrl  #x0020 :place (qpcie-pm-ctrl p))
(defdevreg qpcie-parf ltssm    #x01B0 :place (qpcie-ltssm p) :reset #x00000111)
(defdevreg qpcie-parf dev-type #x1000 :place (qpcie-dev-type p) :reset 4)

(define-device-access qpcie-parf :read qpcie-parf-read :write qpcie-parf-write :reset qpcie-parf-reg-reset)

;;; ---- DBI / ECAM Root Complex Configuration Space (4 KiB) -------------------------------------

(defun qpcie-dbi-read (p off)
  (declare (type qcom-pcie p) (type u32 off))
  (if (< off #x100)
      (pci-cfg-read (qpcie-cfg p) off)
      0))

(defun qpcie-dbi-write (p off v mask)
  (declare (type qcom-pcie p) (type u32 off v mask))
  (when (< off #x100)
    (pci-cfg-write (qpcie-cfg p) off v mask))
  nil)
