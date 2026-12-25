;;;; ipcc.lisp - Qualcomm SM8975 Inter-Processor Communication Controller (IPCC) / GLINK mailbox.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware doorbell fabric linking APPS (Oryon 3) with Hexagon ADSP/LPASS, CDSP, MDSP/MPSS,
;;;; SPSS, AOP, TZ, and WPSS subsystems on SM8975 ("hawi", [MOTMSM-SM8975]; register layout
;;;; follows Qualcomm IPCC v1/v2 MPROC protocol *(unverified)*):
;;;;   +0000h IPCC_REG_VERSION              major (23:16) = 2, minor (15:8) = 0 *(unverified)*
;;;;   +0004h IPCC_REG_CLIENT_CLEAR         clear all pending signals for a client
;;;;   +000Ch IPCC_REG_SEND_ID              bits 31:16 dest client_id, bits 15:0 signal_id
;;;;   +0010h IPCC_REG_RECV_ID              read next pending (client_id << 16 | signal_id), or #xFFFFFFFF
;;;;   +0014h IPCC_REG_RECV_SIGNAL_ENABLE   enable signal from client
;;;;   +0018h IPCC_REG_RECV_SIGNAL_DISABLE  disable signal from client
;;;;   +001Ch IPCC_REG_RECV_SIGNAL_CLEAR    clear pending signal
;;;;   +0020h IPCC_REG_CLIENT_ENABLE        enable all signals for a client
;;;;   +0024h IPCC_REG_CLIENT_DISABLE       disable all signals for a client
;;;;   +0028h IPCC_REG_CLIENT_SIGNAL_STATUS pending signal bitmask for client 0..15

(in-package :dev.soc.qcom)

;; Standard Qualcomm IPCC MPROC client IDs *(unverified exact SM8975 enumeration)*
(defconstant +ipcc-client-aop+   0)
(defconstant +ipcc-client-tz+    1)
(defconstant +ipcc-client-mpss+  2)          ; Modem DSP (MDSP / MPSS)
(defconstant +ipcc-client-lpass+ 3)          ; Audio DSP (Hexagon ADSP / LPASS)
(defconstant +ipcc-client-spss+  5)          ; Secure Processor Subsystem (SPSS)
(defconstant +ipcc-client-apss+  8)          ; Application Processor (Oryon 3)
(defconstant +ipcc-client-cdsp+  6)          ; Compute DSP (Hexagon CDSP / NPU)
(defconstant +ipcc-client-wpss+  13)         ; Wireless Processor Subsystem (WPSS)
(defconstant +ipcc-clients+      16)
(defconstant +ipcc-no-pending+   #xFFFFFFFF)

(defstruct (qcom-ipcc (:include dev) (:conc-name qipcc-))
  ;; Pending and enabled 32-signal bitmasks per source client (0..15) towards APPS
  (pending (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (enabled (make-array 16 :element-type 'u32 :initial-element #xFFFFFFFF) :type (simple-array u32 (16)))
  ;; Outgoing doorbells latched per target client (APPS -> DSP/subsystem)
  (sent (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (last-send 0 :type u32))

(defun qipcc-update-irq (ip)
  (declare (type qcom-ipcc ip))
  (let ((any 0))
    (declare (type u32 any))
    (dotimes (c +ipcc-clients+)
      (when (/= (logand (aref (qipcc-pending ip) c) (aref (qipcc-enabled ip) c)) 0)
        (setq any 1)))
    (setf (dev-irq ip) any))
  nil)

(defun qipcc-reset (ip)
  (declare (type qcom-ipcc ip))
  (dev-reset ip)
  (setf (qipcc-last-send ip) 0)
  (dotimes (c +ipcc-clients+)
    (setf (aref (qipcc-pending ip) c) 0
          (aref (qipcc-enabled ip) c) #xFFFFFFFF
          (aref (qipcc-sent ip) c) 0))
  nil)

(defun qipcc-signal (ip client sig)
  "Raise incoming doorbell signal SIG (0..31) from remote CLIENT (0..15) towards APPS."
  (declare (type qcom-ipcc ip) (type u32 client sig))
  (when (and (< client +ipcc-clients+) (< sig 32))
    (setf (aref (qipcc-pending ip) client)
          (logior (aref (qipcc-pending ip) client) (ash 1 sig)))
    (qipcc-update-irq ip))
  nil)

(defun qipcc-pending-p (ip client sig)
  (declare (type qcom-ipcc ip) (type u32 client sig))
  (if (and (< client +ipcc-clients+) (< sig 32)
           (logbitp sig (aref (qipcc-pending ip) client)))
      1 0))

(defun qipcc-next-recv (ip)
  "Return (client << 16 | sig) for the lowest pending enabled signal, or +IPCC-NO-PENDING+."
  (declare (type qcom-ipcc ip))
  (dotimes (c +ipcc-clients+ +ipcc-no-pending+)
    (let ((m (logand (aref (qipcc-pending ip) c) (aref (qipcc-enabled ip) c))))
      (declare (type u32 m))
      (when (/= m 0)
        (dotimes (s 32)
          (when (logbitp s m)
            (return-from qipcc-next-recv (logior (ash c 16) s))))))))

;;; ---- IPCC MMIO (4 KiB per protocol instance) -------------------------------------------------

(defdevice qipcc :size #x1000 :width 32 :lanes t :state (qcom-ipcc ip :declared t)
  :rest (dev-read ip off)
  :rest-write ((dev-store ip off v mask)))

(defdevreg qipcc version #x0000 :access :ro :read #x00020000) ; IPCC v2.0 *(unverified)*
(defdevreg qipcc client-clear #x0004 :keep 0 :read 0
  :write ((let ((c (ldb (byte 16 16) written)))
            (declare (type u32 c))
            (when (< c +ipcc-clients+)
              (setf (aref (qipcc-pending ip) c) 0)
              (qipcc-update-irq ip)))))
(defdevreg qipcc send-id #x000C :place (qipcc-last-send ip)
  :write ((let ((c (ldb (byte 16 16) (qipcc-last-send ip)))
                (s (ldb (byte 16 0) (qipcc-last-send ip))))
            (declare (type u32 c s))
            (when (and (< c +ipcc-clients+) (< s 32))
              (setf (aref (qipcc-sent ip) c) (logior (aref (qipcc-sent ip) c) (ash 1 s)))
              ;; Self-loopback when targeting APPS
              (when (= c +ipcc-client-apss+)
                (qipcc-signal ip c s))))))
(defdevreg qipcc recv-id #x0010 :access :ro :read-acts t :read (qipcc-next-recv ip))
(defdevreg qipcc recv-sig-en #x0014 :keep 0 :read 0
  :write ((let ((c (ldb (byte 16 16) written)) (s (ldb (byte 16 0) written)))
            (declare (type u32 c s))
            (when (and (< c +ipcc-clients+) (< s 32))
              (setf (aref (qipcc-enabled ip) c) (logior (aref (qipcc-enabled ip) c) (ash 1 s)))
              (qipcc-update-irq ip)))))
(defdevreg qipcc recv-sig-dis #x0018 :keep 0 :read 0
  :write ((let ((c (ldb (byte 16 16) written)) (s (ldb (byte 16 0) written)))
            (declare (type u32 c s))
            (when (and (< c +ipcc-clients+) (< s 32))
              (setf (aref (qipcc-enabled ip) c) (logand (aref (qipcc-enabled ip) c) (wrap 32 (lognot (ash 1 s)))))
              (qipcc-update-irq ip)))))
(defdevreg qipcc recv-sig-clr #x001C :keep 0 :read 0
  :write ((let ((c (ldb (byte 16 16) written)) (s (ldb (byte 16 0) written)))
            (declare (type u32 c s))
            (when (and (< c +ipcc-clients+) (< s 32))
              (setf (aref (qipcc-pending ip) c) (logand (aref (qipcc-pending ip) c) (wrap 32 (lognot (ash 1 s)))))
              (qipcc-update-irq ip)))))
(defdevreg qipcc client-en #x0020 :keep 0 :read 0
  :write ((let ((c (ldb (byte 16 16) written)))
            (declare (type u32 c))
            (when (< c +ipcc-clients+)
              (setf (aref (qipcc-enabled ip) c) #xFFFFFFFF)
              (qipcc-update-irq ip)))))
(defdevreg qipcc client-dis #x0024 :keep 0 :read 0
  :write ((let ((c (ldb (byte 16 16) written)))
            (declare (type u32 c))
            (when (< c +ipcc-clients+)
              (setf (aref (qipcc-enabled ip) c) 0)
              (qipcc-update-irq ip)))))

(define-device-access qipcc :read qipcc-read :write qipcc-write :reset qipcc-reg-reset)
