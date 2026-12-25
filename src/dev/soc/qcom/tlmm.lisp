;;;; tlmm.lisp - Qualcomm Top-Level Mode Multiplexer (TLMM) pin controller and GPIO bank.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Models Qualcomm's per-pin 4 KiB-strided TLMM register layout (SM8975 "hawi" pinctrl
;;;; at 0x0F100000, [MOTMSM-SM8975]; exact pin count up to 256 *(unverified)*):
;;;;   Pin P lies at offset P * #x1000:
;;;;     +0x000 TLMM_GPIO_CFG         pull (1:0), func_sel (5:2), drv_strength (8:6), oe (9)
;;;;     +0x004 TLMM_GPIO_IN_OUT      in (0, RO), out (1, RW)
;;;;     +0x008 TLMM_GPIO_INTR_CFG    enable (0), polarity (1), detect (3:2), raw_status_en (4)
;;;;     +0x00C TLMM_GPIO_INTR_STATUS status (0, W1C)
;;;;     +0x010 TLMM_GPIO_INTR_TARGET summary target CPU (bits 2:0; 3 = APPS)
;;;; Composes DEV.IO.GPIO:GPIO for low-bank compatibility and aggregates summary IRQ onto DEV-IRQ.

(in-package :dev.soc.qcom)

(defconstant +qcom-tlmm-pins+ 256)

(defstruct (qcom-tlmm (:include dev) (:conc-name qtlmm-))
  (gpio (make-gpio) :type gpio)
  (cfg (make-array 256 :element-type 'u32 :initial-element 0) :type (simple-array u32 (256)))
  (out (make-array 256 :element-type 'u8 :initial-element 0) :type (simple-array u8 (256)))
  (ext (make-array 256 :element-type 'u8 :initial-element 0) :type (simple-array u8 (256)))
  (icfg (make-array 256 :element-type 'u32 :initial-element 0) :type (simple-array u32 (256)))
  (ista (make-array 256 :element-type 'u8 :initial-element 0) :type (simple-array u8 (256)))
  (itgt (make-array 256 :element-type 'u32 :initial-element 3) :type (simple-array u32 (256))))

(defun qtlmm-update-irq (tl)
  (declare (type qcom-tlmm tl))
  (let ((any 0))
    (declare (type u32 any))
    (dotimes (p +qcom-tlmm-pins+)
      (when (and (/= (aref (qtlmm-ista tl) p) 0)
                 (logbitp 0 (aref (qtlmm-icfg tl) p)))
        (setq any 1)))
    (setf (dev-irq tl) any))
  nil)

(defun qtlmm-reset (tl)
  (declare (type qcom-tlmm tl))
  (dev-reset tl)
  (gpio-reset (qtlmm-gpio tl))
  (dotimes (p +qcom-tlmm-pins+)
    (setf (aref (qtlmm-cfg tl) p) 0
          (aref (qtlmm-out tl) p) 0
          (aref (qtlmm-ext tl) p) 0
          (aref (qtlmm-icfg tl) p) 0
          (aref (qtlmm-ista tl) p) 0
          (aref (qtlmm-itgt tl) p) 3))
  nil)

(defun qtlmm-pin-level (tl p)
  (declare (type qcom-tlmm tl) (type u32 p))
  (if (logbitp 9 (aref (qtlmm-cfg tl) p))
      (aref (qtlmm-out tl) p)
      (aref (qtlmm-ext tl) p)))

(defun qtlmm-pin-cfg (tl p)
  (declare (type qcom-tlmm tl) (type u32 p))
  (if (< p +qcom-tlmm-pins+) (aref (qtlmm-cfg tl) p) 0))

(defun qtlmm-set-input (tl p level)
  (declare (type qcom-tlmm tl) (type u32 p level))
  (when (< p +qcom-tlmm-pins+)
    (let ((old (aref (qtlmm-ext tl) p))
          (nw (if (/= level 0) 1 0)))
      (declare (type u8 old nw))
      (setf (aref (qtlmm-ext tl) p) nw)
      (when (/= old nw)
        (let ((icfg (aref (qtlmm-icfg tl) p)))
          (declare (type u32 icfg))
          (when (or (logbitp 0 icfg) (logbitp 4 icfg))
            (setf (aref (qtlmm-ista tl) p) 1)
            (qtlmm-update-irq tl))))))
  nil)

;;; ---- Per-pin 4 KiB register block ------------------------------------------------------------

(defdevice qtlmm-pin :size #x1000 :width 32 :lanes t :with ((pin u32)) :state (qcom-tlmm tl :declared t)
  :rest 0)

(defdevreg qtlmm-pin cfg #x000 :place (aref (qtlmm-cfg tl) (logand pin #xFF)) :keep #x3FF)
(defdevreg qtlmm-pin in-out #x004 :keep 0
  :read (logior (qtlmm-pin-level tl (logand pin #xFF))
                (ash (aref (qtlmm-out tl) (logand pin #xFF)) 1))
  :write ((let ((p (logand pin #xFF)))
            (declare (type u32 p))
            (when (logbitp 1 mask)
              (setf (aref (qtlmm-out tl) p) (ldb (byte 1 1) v))))))
(defdevreg qtlmm-pin intr-cfg #x008 :place (aref (qtlmm-icfg tl) (logand pin #xFF)) :keep #x1F
  :write ((qtlmm-update-irq tl)))
(defdevreg qtlmm-pin intr-status #x00C :keep 0 :read (aref (qtlmm-ista tl) (logand pin #xFF))
  :write ((let ((p (logand pin #xFF)))
            (declare (type u32 p))
            (when (logbitp 0 written)
              (setf (aref (qtlmm-ista tl) p) 0)
              (qtlmm-update-irq tl)))))
(defdevreg qtlmm-pin intr-target #x010 :place (aref (qtlmm-itgt tl) (logand pin #xFF)) :keep #x7)

(define-device-access qtlmm-pin :read qtlmm-pin-read :write qtlmm-pin-write :reset qtlmm-pin-reg-reset)

(defun qtlmm-read (tl off)
  (declare (type qcom-tlmm tl) (type u32 off))
  (let ((pin (ash off -12))
        (sub (logand off #xFFF)))
    (declare (type u32 pin sub))
    (if (< pin +qcom-tlmm-pins+)
        (qtlmm-pin-read tl pin sub)
        0)))

(defun qtlmm-write (tl off v mask)
  (declare (type qcom-tlmm tl) (type u32 off v mask))
  (let ((pin (ash off -12))
        (sub (logand off #xFFF)))
    (declare (type u32 pin sub))
    (when (< pin +qcom-tlmm-pins+)
      (qtlmm-pin-write tl pin sub v mask)))
  nil)
