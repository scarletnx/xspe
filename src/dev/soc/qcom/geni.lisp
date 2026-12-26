;;;; geni.lisp - Qualcomm QUPv3 / GENI Serial Engine (UART / I2C / SPI).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Models Qualcomm's GENI SE v3 register interface as deployed on SM8975 ("hawi",
;;;; [MOTMSM-SM8975]; register offsets follow QUPv3 GENI architecture *(unverified)*):
;;;;   +0040h GENI_STATUS             M_GENI_CMD_ACTIVE (0), S_GENI_CMD_ACTIVE (12)
;;;;   +0064h GENI_SER_M_CLK_CFG      master clock divider
;;;;   +0068h GENI_SER_S_CLK_CFG      secondary clock divider
;;;;   +0080h GENI_FW_REVISION_RO     protocol in bits 11:8 (1=SPI, 2=UART, 3=I2C)
;;;;   +025Ch UART_TX_TRANS_LEN       UART TX transfer byte length
;;;;   +0600h GENI_M_CMD0             master command opcode (bits 31:27)
;;;;   +0604h GENI_M_CMD_CTRL_REG     cancel / abort
;;;;   +0610h GENI_M_IRQ_STATUS       master IRQ status (bit 0 M_CMD_DONE, bit 30 M_TX_FIFO_WATERMARK)
;;;;   +0614h GENI_M_IRQ_ENABLE       master IRQ enable
;;;;   +0618h GENI_M_IRQ_CLEAR        master IRQ W1C
;;;;   +0630h GENI_S_CMD0             secondary command opcode
;;;;   +0640h GENI_S_IRQ_STATUS       secondary IRQ status (bit 26 S_RX_FIFO_WATERMARK)
;;;;   +0644h GENI_S_IRQ_ENABLE       secondary IRQ enable
;;;;   +0648h GENI_S_IRQ_CLEAR        secondary IRQ W1C
;;;;   +0700h GENI_TX_FIFOn           TX FIFO write port (packing 1..4 bytes per word)
;;;;   +0780h GENI_RX_FIFOn           RX FIFO read port
;;;;   +0800h GENI_TX_FIFO_STATUS     TX FIFO word count (0 = empty)
;;;;   +0804h GENI_RX_FIFO_STATUS     RX FIFO word count
;;;;   +080Ch GENI_TX_WATERMARK_REG   TX watermark threshold
;;;;   +0810h GENI_RX_WATERMARK_REG   RX watermark threshold
;;;;   +0900h SE_HW_PARAM_0           TX FIFO depth/width (16 words x 32 bits)
;;;;   +0904h SE_HW_PARAM_1           RX FIFO depth/width (16 words x 32 bits)
;;;; Composes DEV.IO.SERIAL:SERIAL-LINK for UART console output and input injection.

(in-package :dev.soc.qcom)

(defconstant +geni-proto-none+ 0)
(defconstant +geni-proto-spi+  1)
(defconstant +geni-proto-uart+ 2)
(defconstant +geni-proto-i2c+  3)

(defconstant +geni-m-cmd-done+ #x00000001)
(defconstant +geni-m-tx-wm+    #x40000000)
(defconstant +geni-s-rx-wm+    #x04000000)

(defstruct (qcom-geni (:include dev) (:conc-name qgeni-))
  (link (make-serial-link) :type serial-link)
  (proto +geni-proto-uart+ :type u8)
  (tx-len 0 :type u32)
  (tx-rem 0 :type u32)
  (m-cmd 0 :type u32)
  (m-irq-st 0 :type u32)
  (m-irq-en 0 :type u32)
  (s-cmd 0 :type u32)
  (s-irq-st 0 :type u32)
  (s-irq-en 0 :type u32)
  (tx-wm 1 :type u32)
  (rx-wm 1 :type u32)
  (tx-pack #x0000000F :type u32)             ; 1 byte per FIFO word by default
  (m-clk 0 :type u32)
  (s-clk 0 :type u32))

(defun qgeni-update-irq (g)
  (declare (type qcom-geni g))
  (let ((m-act (/= (logand (qgeni-m-irq-st g) (qgeni-m-irq-en g)) 0))
        (s-act (/= (logand (qgeni-s-irq-st g) (qgeni-s-irq-en g)) 0)))
    (setf (dev-irq g) (if (or m-act s-act) 1 0)))
  nil)

(defun qgeni-reset (g)
  (declare (type qcom-geni g))
  (dev-reset g)
  (serial-reset (qgeni-link g))
  (setf (sl-rts (qgeni-link g)) 1)
  (setf (qgeni-tx-len g) 0
        (qgeni-tx-rem g) 0
        (qgeni-m-cmd g) 0
        (qgeni-m-irq-st g) 0
        (qgeni-m-irq-en g) 0
        (qgeni-s-cmd g) 0
        (qgeni-s-irq-st g) 0
        (qgeni-s-irq-en g) 0
        (qgeni-tx-wm g) 1
        (qgeni-rx-wm g) 1
        (qgeni-tx-pack g) #x0000000F
        (qgeni-m-clk g) 0
        (qgeni-s-clk g) 0)
  nil)

(defun qgeni-rx-push (g byte)
  "Inject one received byte BYTE from the external peer into the GENI RX FIFO."
  (declare (type qcom-geni g) (type u8 byte))
  (serial-dev-put (qgeni-link g) byte)
  (setf (qgeni-s-irq-st g) (logior (qgeni-s-irq-st g) +geni-s-rx-wm+))
  (qgeni-update-irq g)
  nil)

(defun qgeni-tx-take (g)
  "Pop one transmitted byte from the GENI TX link, or #x100 when empty."
  (declare (type qcom-geni g))
  (if (= (serial-dev-n (qgeni-link g)) 0)
      #x100
      (serial-dev-take (qgeni-link g))))

(defun qgeni-tx-word (g word)
  (declare (type qcom-geni g) (type u32 word))
  (let ((n (if (> (qgeni-tx-rem g) 0) (min 4 (qgeni-tx-rem g)) 1)))
    (declare (type u32 n))
    (dotimes (b n)
      (let ((ch (ldb (byte 8 (* b 8)) word)))
        (declare (type u8 ch))
        (serial-host-put (qgeni-link g) ch)))
    (when (> (qgeni-tx-rem g) 0)
      (setf (qgeni-tx-rem g) (if (> (qgeni-tx-rem g) n) (- (qgeni-tx-rem g) n) 0))
      (when (= (qgeni-tx-rem g) 0)
        (setf (qgeni-m-irq-st g) (logior (qgeni-m-irq-st g) +geni-m-cmd-done+)))))
  (qgeni-update-irq g)
  nil)

(defun qgeni-rx-word (g)
  (declare (type qcom-geni g))
  (if (= (serial-host-ready (qgeni-link g)) 0)
      0
      (let ((ch (serial-host-take (qgeni-link g))))
        (declare (type u8 ch))
        (when (= (serial-host-ready (qgeni-link g)) 0)
          (setf (qgeni-s-irq-st g) (logand (qgeni-s-irq-st g) (wrap 32 (lognot +geni-s-rx-wm+))))
          (qgeni-update-irq g))
        ch)))

;;; ---- GENI SE MMIO (16 KiB) -------------------------------------------------------------------

(defdevice qgeni :size #x4000 :width 32 :lanes t :state (qcom-geni g :declared t)
  :rest (dev-read g off)
  :rest-write ((dev-store g off v mask)))

(defdevreg qgeni status #x0040 :access :ro :read 0) ; idle once synchronous command finishes
(defdevreg qgeni m-clk-cfg #x0064 :place (qgeni-m-clk g))
(defdevreg qgeni s-clk-cfg #x0068 :place (qgeni-s-clk g))
(defdevreg qgeni fw-rev #x0080 :access :ro
  :read (logior (ash (qgeni-proto g) 8) #x00030001)) ; GENI v3, protocol in bits 11:8
(defdevreg qgeni tx-pack #x0260 :place (qgeni-tx-pack g))
(defdevreg qgeni tx-trans-len #x0270 :place (qgeni-tx-len g)
  :write ((setf (qgeni-tx-rem g) (qgeni-tx-len g))))
(defdevreg qgeni m-cmd0 #x0600 :place (qgeni-m-cmd g)
  :write ((when (/= (ash (qgeni-m-cmd g) -27) 0)
            (when (= (qgeni-tx-rem g) 0)
              (setf (qgeni-tx-rem g) (qgeni-tx-len g)))
            (setf (qgeni-m-irq-st g)
                  (logior (qgeni-m-irq-st g)
                          (if (> (qgeni-tx-rem g) 0) +geni-m-tx-wm+ +geni-m-cmd-done+)))
            (qgeni-update-irq g))))
(defdevreg qgeni m-cmd-ctrl #x0604 :keep 0 :read 0
  :write ((when (/= (logand written 3) 0)
            (setf (qgeni-tx-rem g) 0
                  (qgeni-m-irq-st g) (logior (qgeni-m-irq-st g) +geni-m-cmd-done+))
            (qgeni-update-irq g))))
(defdevreg qgeni m-irq-st #x0610 :access :ro :read (qgeni-m-irq-st g))
(defdevreg qgeni m-irq-en #x0614 :place (qgeni-m-irq-en g) :write ((qgeni-update-irq g)))
(defdevreg qgeni m-irq-clr #x0618 :keep 0 :read 0
  :write ((setf (qgeni-m-irq-st g) (logand (qgeni-m-irq-st g) (wrap 32 (lognot written))))
          (qgeni-update-irq g)))
(defdevreg qgeni s-cmd0 #x0630 :place (qgeni-s-cmd g))
(defdevreg qgeni s-irq-st #x0640 :access :ro :read (qgeni-s-irq-st g))
(defdevreg qgeni s-irq-en #x0644 :place (qgeni-s-irq-en g) :write ((qgeni-update-irq g)))
(defdevreg qgeni s-irq-clr #x0648 :keep 0 :read 0
  :write ((setf (qgeni-s-irq-st g) (logand (qgeni-s-irq-st g) (wrap 32 (lognot written))))
          (qgeni-update-irq g)))
(defdevreg qgeni tx-fifo #x0700 :keep 0 :read 0
  :write ((qgeni-tx-word g (logand v mask))))
(defdevreg qgeni rx-fifo #x0780 :access :ro :read-acts t :read (qgeni-rx-word g))
(defdevreg qgeni tx-fifo-st #x0800 :access :ro :read 0) ; TX drains immediately into serial-link
(defdevreg qgeni rx-fifo-st #x0804 :access :ro :read (serial-host-ready (qgeni-link g)))
(defdevreg qgeni tx-wm #x080C :place (qgeni-tx-wm g))
(defdevreg qgeni rx-wm #x0810 :place (qgeni-rx-wm g))
(defdevreg qgeni hw-param0 #x0900 :access :ro :read #x00210000) ; 16-word x 32-bit TX FIFO *(unverified)*
(defdevreg qgeni hw-param1 #x0904 :access :ro :read #x00210000) ; 16-word x 32-bit RX FIFO *(unverified)*

(define-device-access qgeni :read qgeni-read :write qgeni-write :reset qgeni-reg-reset)
