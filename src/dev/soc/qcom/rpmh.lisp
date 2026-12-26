;;;; rpmh.lisp - Qualcomm RPMh Resource State Coordinator (RSC) and Power Domain Controller (PDC).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware model for the SM8975 ("hawi", [MOTMSM-SM8975]) power/sleep fabric:
;;;;   - RPMh RSC (apps-rsc, *(unverified)* exact register offsets beyond RSC v3 layout):
;;;;     ID register (+000h, major=3, minor=0), PRNT_CHLD_CONFIG (+004h: 16 TCS, 16 cmds/TCS),
;;;;     IRQ_ENABLE (+008h), IRQ_STATUS (+00Ch), IRQ_CLEAR (+010h), and 8 TCS banks
;;;;     (stride #x2A0 from #x0D00): CONTROL (trigger completes AMC synchronously and raises
;;;;     completion IRQ), STATUS (bit 0: TCS idle/done = 1), CMD_ENABLE, CMD0_MSGID/ADDR/DATA.
;;;;   - PDC (Power Domain Controller, *(unverified)* offsets): wakeup interrupt enable,
;;;;     polarity/type configuration, and latched wakeup status across 128 wakeup pins.

(in-package :dev.soc.qcom)

(defconstant +rpmh-tcs-count+ 8)
(defconstant +pdc-irq-words+ 4)              ; 128 wakeup pins

(defstruct (qcom-rpmh (:include dev) (:conc-name qrpmh-))
  (irq-en 0 :type u32)
  (irq-st 0 :type u32)
  (tcs-ctrl (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (tcs-en (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (tcs-addr (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (tcs-data (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8))))

(defun qrpmh-update-irq (r)
  (declare (type qcom-rpmh r))
  (setf (dev-irq r) (if (/= (logand (qrpmh-irq-en r) (qrpmh-irq-st r)) 0) 1 0))
  nil)

(defun qrpmh-reset (r)
  (declare (type qcom-rpmh r))
  (dev-reset r)
  (setf (qrpmh-irq-en r) 0
        (qrpmh-irq-st r) 0)
  (dotimes (i +rpmh-tcs-count+)
    (setf (aref (qrpmh-tcs-ctrl r) i) 0
          (aref (qrpmh-tcs-en r) i) 0
          (aref (qrpmh-tcs-addr r) i) 0
          (aref (qrpmh-tcs-data r) i) 0))
  nil)

(defdevice qrpmh :size #x4000 :width 32 :lanes t :state (qcom-rpmh r :declared t)
  :rest (dev-read r off)
  :rest-write ((dev-store r off v mask)))

;; RSC v3 identification & configuration *(unverified)*
(defdevreg qrpmh id #x0000 :access :ro :read #x00030000) ; RSC major 3, minor 0
(defdevreg qrpmh config #x0004 :access :ro :read #x00100008) ; 8 TCS, 16 cmds
(defdevreg qrpmh irq-en #x0008 :place (qrpmh-irq-en r) :write ((qrpmh-update-irq r)))
(defdevreg qrpmh irq-st #x000C :access :ro :read (qrpmh-irq-st r))
(defdevreg qrpmh irq-clr #x0010 :keep 0 :read 0
  :write ((setf (qrpmh-irq-st r) (logand (qrpmh-irq-st r) (wrap 32 (lognot written))))
          (qrpmh-update-irq r)))

;; TCS banks 0..7 at #x0D00, stride #x2A0 *(unverified)*
(defdevreg qrpmh tcs-en (#x0D04 :count 8 :stride #x2A0) :place (aref (qrpmh-tcs-en r) i))
(defdevreg qrpmh tcs-ctrl (#x0D0C :count 8 :stride #x2A0) :place (aref (qrpmh-tcs-ctrl r) i)
  :write ((when (logbitp 24 written) ; AMC_MODE_TRIGGER: complete immediately
            (setf (qrpmh-irq-st r) (logior (qrpmh-irq-st r) (ash 1 i)))
            (qrpmh-update-irq r))))
(defdevreg qrpmh tcs-stat (#x0D10 :count 8 :stride #x2A0) :access :ro :read 1) ; 1 = controller idle
(defdevreg qrpmh tcs-addr (#x0D34 :count 8 :stride #x2A0) :place (aref (qrpmh-tcs-addr r) i))
(defdevreg qrpmh tcs-data (#x0D38 :count 8 :stride #x2A0) :place (aref (qrpmh-tcs-data r) i))

(define-device-access qrpmh :read qrpmh-read :write qrpmh-write :reset qrpmh-reg-reset)

;;; ---- Power Domain Controller (PDC) -----------------------------------------------------------

(defstruct (qcom-pdc (:include dev) (:conc-name qpdc-))
  (en (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (st (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (cfg (make-array 128 :element-type 'u32 :initial-element 0) :type (simple-array u32 (128))))

(defun qpdc-update-irq (p)
  (declare (type qcom-pdc p))
  (let ((any 0))
    (declare (type u32 any))
    (dotimes (w +pdc-irq-words+)
      (when (/= (logand (aref (qpdc-en p) w) (aref (qpdc-st p) w)) 0)
        (setq any 1)))
    (setf (dev-irq p) any))
  nil)

(defun qpdc-reset (p)
  (declare (type qcom-pdc p))
  (dev-reset p)
  (dotimes (w +pdc-irq-words+)
    (setf (aref (qpdc-en p) w) 0
          (aref (qpdc-st p) w) 0))
  (dotimes (i 128)
    (setf (aref (qpdc-cfg p) i) 0))
  nil)

(defun qpdc-set-wakeup (p pin level)
  (declare (type qcom-pdc p) (type u32 pin level))
  (when (< pin 128)
    (let ((w (ash pin -5))
          (b (ash 1 (logand pin 31))))
      (declare (type u32 w b))
      (if (/= level 0)
          (setf (aref (qpdc-st p) w) (logior (aref (qpdc-st p) w) b))
          (setf (aref (qpdc-st p) w) (logand (aref (qpdc-st p) w) (wrap 32 (lognot b)))))
      (qpdc-update-irq p)))
  nil)

(defdevice qpdc :size #x4000 :width 32 :lanes t :state (qcom-pdc p :declared t)
  :rest (dev-read p off)
  :rest-write ((dev-store p off v mask)))

(defdevreg qpdc irq-en (#x0010 :count 4 :stride 4) :place (aref (qpdc-en p) i)
  :write ((qpdc-update-irq p)))
(defdevreg qpdc irq-st (#x0040 :count 4 :stride 4) :keep 0 :read (aref (qpdc-st p) i)
  :write ((setf (aref (qpdc-st p) i) (logand (aref (qpdc-st p) i) (wrap 32 (lognot written))))
          (qpdc-update-irq p)))
(defdevreg qpdc irq-cfg (#x0110 :count 128 :stride 4) :place (aref (qpdc-cfg p) i) :keep #x7)

(define-device-access qpdc :read qpdc-read :write qpdc-write :reset qpdc-reg-reset)
