;;;; serial.lisp - Sunplus SPG290 UART, SPI Master, and I2C Master (spg290_i2c).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Serial peripherals mapped under the SPG290 peripheral space (`0x080E0000`
;;;; UART +0000h, SPI +1000h, I2C +2000h *(unverified base/offsets)*).
;;;; The I2C controller (`spg290_i2c` [MAME]) connects to the HyperScan's
;;;; 13.56 MHz ISO-15693 RFID card reader (`src/sys/hyperscan/rfid.lisp`).

(in-package :dev.soc.spg290)

;;; ---- UART (+0000h, 4 KiB) --------------------------------------------------

(defstruct (spg-uart (:include dev) (:conc-name suart-))
  (ctrl    3 :type u32)                      ; bit 0 TX en, bit 1 RX en, bit 2 RX irq, bit 3 TX irq
  (baud    #x0000003B :type u32)             ; 115200 baud divider default *(unverified)*
  (status  1 :type u32)                      ; bit 0 TX empty/ready, bit 1 RX data ready
  (rx-buf  (make-array 16 :element-type 'u8 :initial-element 0) :type (simple-array u8 (16)))
  (rx-head 0 :type u8)
  (rx-tail 0 :type u8)
  (rx-cnt  0 :type u8)
  (tx-cnt  0 :type u64))

(defun suart-sync-irq (u)
  (declare (type spg-uart u))
  (let* ((rx-rdy (if (> (suart-rx-cnt u) 0) 2 0))
         (st (logior 1 rx-rdy))
         (irq (if (and (/= rx-rdy 0) (logbitp 2 (suart-ctrl u))) 1 0)))
    (declare (type u32 rx-rdy st irq))
    (setf (suart-status u) st
          (dev-irq u) irq))
  nil)

(defun suart-reset (u)
  (declare (type spg-uart u))
  (dev-reset u)
  (setf (suart-ctrl u) 3
        (suart-baud u) #x3B
        (suart-status u) 1
        (suart-rx-head u) 0
        (suart-rx-tail u) 0
        (suart-rx-cnt u) 0
        (suart-tx-cnt u) 0)
  (dotimes (i 16) (setf (aref (suart-rx-buf u) i) 0))
  nil)

(defun suart-rx-push (u byte)
  (declare (type spg-uart u) (type u8 byte))
  (when (< (suart-rx-cnt u) 16)
    (setf (aref (suart-rx-buf u) (suart-rx-tail u)) byte
          (suart-rx-tail u) (logand (+ (suart-rx-tail u) 1) 15)
          (suart-rx-cnt u) (+ (suart-rx-cnt u) 1))
    (suart-sync-irq u))
  nil)

(defun suart-rx-pop (u)
  (declare (type spg-uart u))
  (if (= (suart-rx-cnt u) 0)
      0
      (let ((b (aref (suart-rx-buf u) (suart-rx-head u))))
        (declare (type u8 b))
        (setf (suart-rx-head u) (logand (+ (suart-rx-head u) 1) 15)
              (suart-rx-cnt u) (- (suart-rx-cnt u) 1))
        (suart-sync-irq u)
        b)))

(defun suart-tx-count (u)
  (declare (type spg-uart u))
  (suart-tx-cnt u))

(defdevice spg-uart-regs :size #x1000 :width 32 :lanes t :state (spg-uart u :declared t)
  :rest (dev-read u off)
  :rest-write ((dev-store u off v mask)))

(defdevreg spg-uart-regs data #x0000 :keep 0 :read-acts t :moves t :read (suart-rx-pop u)
  :write ((when (logbitp 0 (suart-ctrl u))
            (setf (suart-tx-cnt u) (wrap 64 (+ (suart-tx-cnt u) 1)))
            (when (>= *fmt-verbose* 2)
              (host-write-char (logand written #xFF))))))
(defdevreg spg-uart-regs ctrl   #x0004 :place (suart-ctrl u) :reset 3 :write ((suart-sync-irq u)))
(defdevreg spg-uart-regs baud   #x0008 :place (suart-baud u) :reset #x3B)
(defdevreg spg-uart-regs status #x000C :access :ro :moves t :read (suart-status u))

(define-device-access spg-uart-regs :read suart-read :write suart-write :reset suart-reg-reset)

;;; ---- SPI Master (+1000h, 4 KiB) --------------------------------------------

(defstruct (spg-spi (:include dev) (:conc-name sspi-))
  (ctrl    0 :type u32)                      ; bit 0 en, bit 1 master, bit 2 irq-en, bits 7:4 div
  (cs      #xFF :type u32)                   ; active-low chip selects
  (tx-data 0 :type u32)
  (rx-data #xFF :type u32)
  (status  1 :type u32))                     ; bit 0 TX/transfer complete

(defun sspi-reset (s)
  (declare (type spg-spi s))
  (dev-reset s)
  (setf (sspi-ctrl s) 0
        (sspi-cs s) #xFF
        (sspi-tx-data s) 0
        (sspi-rx-data s) #xFF
        (sspi-status s) 1)
  nil)

(defun sspi-set-rx-byte (s byte)
  (declare (type spg-spi s) (type u8 byte))
  (setf (sspi-rx-data s) byte)
  nil)

(defdevice spg-spi-regs :size #x1000 :width 32 :lanes t :state (spg-spi s :declared t)
  :rest (dev-read s off)
  :rest-write ((dev-store s off v mask)))

(defdevreg spg-spi-regs ctrl   #x0000 :place (sspi-ctrl s) :reset 0)
(defdevreg spg-spi-regs cs     #x0004 :place (sspi-cs s) :reset #xFF)
(defdevreg spg-spi-regs data   #x0008 :keep 0 :read-acts t :read (sspi-rx-data s)
  :write ((setf (sspi-tx-data s) (logand written #xFF)
                (sspi-status s) (logior (sspi-status s) 1))
          (when (logbitp 2 (sspi-ctrl s))
            (setf (dev-irq s) 1))))
(defdevreg spg-spi-regs status #x000C :place (sspi-status s) :reset 1
  :fields ((sts 0 32 :w1c))
  :write ((when (= (logand (sspi-status s) 1) 0) (setf (dev-irq s) 0))))

(define-device-access spg-spi-regs :read sspi-read :write sspi-write :reset sspi-reg-reset)

;;; ---- I2C Master / spg290_i2c (+2000h, 4 KiB) -------------------------------
;;; Models the SPG290 I2C master interface (`spg290_i2c` [MAME]). External slave
;;; devices (HyperScan ISO-15693 RFID reader) service pending events via
;;; SI2C-CMD-EVENT: 0=none, 1=START, 2=TX-BYTE, 3=RX-BYTE, 4=STOP.

(defstruct (spg-i2c (:include dev) (:conc-name si2c-))
  (ctrl       0 :type u32)                   ; bit 0 en, bit 1 irq-en, bit 2 ack-out, bit 4 start, bit 5 stop, bit 6 tx, bit 7 rx
  (clk-div    #x0064 :type u32)              ; SCL clock divider
  (slave-addr 0 :type u32)                   ; 7-bit address in bits 7:1, R/W in bit 0
  (tx-byte    0 :type u8)
  (rx-byte    #xFF :type u8)
  (status     0 :type u32)                   ; bit 0 busy, bit 1 int/done, bit 2 ack-received, bit 3 rx-valid
  (tx-ready   0 :type u8)
  (cmd-event  0 :type u8))                   ; 0=none, 1=START, 2=TX, 3=RX, 4=STOP

(defun si2c-reset (i2c)
  (declare (type spg-i2c i2c))
  (dev-reset i2c)
  (setf (si2c-ctrl i2c) 0
        (si2c-clk-div i2c) #x64
        (si2c-slave-addr i2c) 0
        (si2c-tx-byte i2c) 0
        (si2c-rx-byte i2c) #xFF
        (si2c-status i2c) 0
        (si2c-tx-ready i2c) 0
        (si2c-cmd-event i2c) 0)
  nil)

(defun si2c-clear-event (i2c)
  (declare (type spg-i2c i2c))
  (setf (si2c-cmd-event i2c) 0
        (si2c-tx-ready i2c) 0)
  nil)

(defun si2c-ack (i2c acked)
  "Complete an I2C START/TX phase: ACKED=1 sets ACK-received & INT flag."
  (declare (type spg-i2c i2c) (type u8 acked))
  (let ((st (logior (logand (si2c-status i2c) #xFFFFFFF1) 2 (if (/= acked 0) 4 0))))
    (declare (type u32 st))
    (setf (si2c-status i2c) st)
    (when (logbitp 1 (si2c-ctrl i2c))
      (setf (dev-irq i2c) 1)))
  nil)

(defun si2c-push-rx (i2c byte)
  "Deliver one byte read from the addressed I2C slave into RX-BYTE."
  (declare (type spg-i2c i2c) (type u8 byte))
  (setf (si2c-rx-byte i2c) byte
        (si2c-status i2c) (logior (si2c-status i2c) #x0E)) ; int + ack + rx-valid
  (when (logbitp 1 (si2c-ctrl i2c))
    (setf (dev-irq i2c) 1))
  nil)

(defdevice spg-i2c-regs :size #x1000 :width 32 :lanes t :state (spg-i2c i2c :declared t)
  :rest (dev-read i2c off)
  :rest-write ((dev-store i2c off v mask)))

(defdevreg spg-i2c-regs ctrl #x0000 :place (si2c-ctrl i2c) :reset 0
  :write ((cond
            ((logbitp 4 written)             ; START
             (setf (si2c-status i2c) (logior (si2c-status i2c) 1)
                   (si2c-cmd-event i2c) 1))
            ((logbitp 5 written)             ; STOP
             (setf (si2c-status i2c) (logand (si2c-status i2c) #xFFFFFFFE)
                   (si2c-cmd-event i2c) 4))
            ((logbitp 6 written)             ; TX byte
             (setf (si2c-tx-ready i2c) 1
                   (si2c-cmd-event i2c) 2))
            ((logbitp 7 written)             ; RX byte
             (setf (si2c-cmd-event i2c) 3)))))
(defdevreg spg-i2c-regs clk-div    #x0004 :place (si2c-clk-div i2c) :reset #x64)
(defdevreg spg-i2c-regs slave-addr #x0008 :place (si2c-slave-addr i2c) :reset 0)
(defdevreg spg-i2c-regs tx-data    #x000C :keep 0 :read (si2c-tx-byte i2c)
  :write ((setf (si2c-tx-byte i2c) (logand written #xFF)
                (si2c-tx-ready i2c) 1
                (si2c-cmd-event i2c) 2)))
(defdevreg spg-i2c-regs rx-data    #x0010 :access :ro :read-acts t :moves t
  :read (progn
          (setf (si2c-status i2c) (logand (si2c-status i2c) #xFFFFFFF7))
          (si2c-rx-byte i2c)))
(defdevreg spg-i2c-regs status     #x0014 :keep 0 :moves t :read (si2c-status i2c)
  :write ((when (logbitp 1 written)
            (setf (si2c-status i2c) (logand (si2c-status i2c) #xFFFFFFFD)
                  (dev-irq i2c) 0))))

(define-device-access spg-i2c-regs :read si2c-read :write si2c-write :reset si2c-reg-reset)
