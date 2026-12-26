;;;; smc.lisp - Xbox 360 System Management Controller (SMC): 16-byte FIFO, UART, RTC and ANA I2C.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mapped at PCI BAR0 0xEA001000 (256 bytes, little-endian PCI registers; byte-swapped
;;;; at the big-endian PowerPC bus boundary) ([FREE60]; UART & IRQ details
;;;; *(unverified: from [XENON-EMU])*):
;;;;
;;;;   +0x10  UART_RX_DATA    serial receive byte
;;;;   +0x14  UART_TX_DATA    serial transmit byte (line-buffered to SAY)
;;;;   +0x18  UART_STATUS     bit 24 (0x01000000) RX ready, bit 25 (0x02000000) TX ready
;;;;   +0x1C  UART_CONTROL    baud / line control
;;;;   +0x50  SMC_IRQ_STATUS  pending SMC interrupt status
;;;;   +0x58  SMC_IRQ_MASK    SMC interrupt enable mask
;;;;   +0x80  SMC_TX_DATA     16-byte outbound command FIFO (4 x u32)
;;;;   +0x84  SMC_TX_STATUS   bit 2 = TX FIFO ready; write 4 start, write 4 dwords, write 0 commit
;;;;   +0x90  SMC_RX_DATA     16-byte inbound reply FIFO (4 x u32)
;;;;   +0x94  SMC_RX_STATUS   bit 2 = RX reply available; write 4 start, read 4 dwords, write 0 done
;;;;
;;;; Implemented SMC commands (byte 0 of 16-byte packet, [FREE60]):
;;;;   0x01  Query power-on reason      0x04  Get RTC (5-byte counter)
;;;;   0x07  Query thermal sensors      0x0A  Query DVD tray state
;;;;   0x0F  Query AV pack              0x11  Read ANA/HANA register via I2C
;;;;   0x12  Query SMC version (rev)    0x16  Query IR / front-panel state
;;;;   0x17  Query tilt / hw status     0x1E  Query SMC config block
;;;;   0x82  Power / halt / reboot      0x85  Set RTC
;;;;   0x88/0x89/0x94  Fan control      0x8B  DVD tray control
;;;;   0x8C/0x99  Frontpanel ROL LEDs   0x8D  Audio mute
;;;;   0x91  Write ANA/HANA register via I2C

(in-package :sys.x360.hw)

(declaim (type (simple-array u8 (16)) *smc-tx* *smc-rx*)
         (type (simple-array u8 (256)) *smc-uart-buf*)
         (type u32 *smc-tx-idx* *smc-rx-idx* *smc-rx-ready* *smc-irq-stat* *smc-irq-mask*
                   *smc-uart-ctrl* *smc-uart-n* *smc-uart-stage* *smc-tray-state* *smc-led-state*
                   *smc-fan-cpu* *smc-fan-gpu* *smc-audio-mute* *smc-power-off* *smc-reset-req*)
         (type u64 *smc-rtc-ms* *smc-rtc-next-tick* *smc-cmds*))
(defparameter *smc-tx*            (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *smc-rx*            (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *smc-uart-buf*      (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *smc-tx-idx*        0)
(defparameter *smc-rx-idx*        0)
(defparameter *smc-rx-ready*      0)
(defparameter *smc-irq-stat*      0)
(defparameter *smc-irq-mask*      0)
(defparameter *smc-uart-ctrl*     0)
(defparameter *smc-uart-n*        0)
(defparameter *smc-uart-stage*    0)
(defparameter *smc-tray-state*    #x60) ; closed, media present
(defparameter *smc-led-state*     #x01)
(defparameter *smc-fan-cpu*       #x32)
(defparameter *smc-fan-gpu*       #x32)
(defparameter *smc-audio-mute*    0)
(defparameter *smc-power-off*     0)
(defparameter *smc-reset-req*     0)
(defparameter *smc-rtc-ms*        #x000000B000000000) ; monotonic RTC counter (1 ms ticks since 2000-01-01)
(defparameter *smc-rtc-next-tick* +ms-ticks+)
(defparameter *smc-cmds*          0)

(defun smc-reset ()
  (dotimes (i 16) (setf (aref *smc-tx* i) 0 (aref *smc-rx* i) 0))
  (setq *smc-tx-idx* 0
        *smc-rx-idx* 0
        *smc-rx-ready* 0
        *smc-irq-stat* 0
        *smc-irq-mask* 0
        *smc-uart-ctrl* 0
        *smc-uart-n* 0
        *smc-uart-stage* 0
        *smc-tray-state* #x60
        *smc-led-state* #x01
        *smc-fan-cpu* #x32
        *smc-fan-gpu* #x32
        *smc-audio-mute* 0
        *smc-power-off* 0
        *smc-reset-req* 0
        *smc-rtc-ms* #x000000B000000000
        *smc-rtc-next-tick* +ms-ticks+
        *smc-cmds* 0)
  nil)

(defun smc-tick ()
  "Advance SMC RTC by 1 ms per virtual millisecond."
  (loop while (>= *ticks* *smc-rtc-next-tick*) do
    (setq *smc-rtc-next-tick* (wrap 64 (+ *smc-rtc-next-tick* +ms-ticks+))
          *smc-rtc-ms* (wrap 64 (+ *smc-rtc-ms* 1))))
  nil)

;;; ---- Serial UART output (0xEA001014) ------------------------------------------------------

(defun smc-uart-flush ()
  (when (> *smc-uart-n* 0)
    (when (= *smc-uart-stage* 0) (setq *smc-uart-stage* (stage-alloc 256)))
    (when (/= *smc-uart-stage* 0)
      (dotimes (i *smc-uart-n*)
        (mem-write 8 (wrap 32 (+ *smc-uart-stage* i)) (aref *smc-uart-buf* i)))
      (say 0 "x360: uart: " (text *smc-uart-stage* *smc-uart-n*)))
    (setq *smc-uart-n* 0))
  nil)

(defun smc-uart-put (ch)
  (declare (type u8 ch))
  (cond
    ((= ch 13) nil) ; ignore CR
    ((= ch 10) (smc-uart-flush))
    (t
     (when (>= *smc-uart-n* 255) (smc-uart-flush))
     (setf (aref *smc-uart-buf* *smc-uart-n*) ch)
     (setq *smc-uart-n* (+ *smc-uart-n* 1))))
  nil)

;;; ---- SMC 16-byte command dispatch ---------------------------------------------------------

(defun smc-clear-rx ()
  (dotimes (i 16) (setf (aref *smc-rx* i) 0))
  nil)

(defun smc-exec-cmd ()
  "Process the 16-byte command packet in *smc-tx* and populate reply in *smc-rx* when required."
  (let ((cmd (aref *smc-tx* 0))
        (has-reply 0))
    (declare (type u8 cmd has-reply))
    (setq *smc-cmds* (wrap 64 (+ *smc-cmds* 1)))
    (smc-clear-rx)
    (setf (aref *smc-rx* 0) cmd)
    (case cmd
      ;; 0x01: Query power-on reason (0x11 = front power button)
      (#x01
       (setf (aref *smc-rx* 1) #x11)
       (setq has-reply 1))
      ;; 0x04: Get RTC (5 little-endian bytes of 1 ms counter)
      (#x04
       (let ((rtc *smc-rtc-ms*))
         (declare (type u64 rtc))
         (setf (aref *smc-rx* 1) (wrap 8 rtc)
               (aref *smc-rx* 2) (wrap 8 (ash rtc -8))
               (aref *smc-rx* 3) (wrap 8 (ash rtc -16))
               (aref *smc-rx* 4) (wrap 8 (ash rtc -24))
               (aref *smc-rx* 5) (wrap 8 (ash rtc -32))))
       (setq has-reply 1))
      ;; 0x07: Query temperatures (CPU 48C, GPU 52C, eDRAM 50C, chassis 32C in 8.8 fixed-point)
      (#x07
       (setf (aref *smc-rx* 1) #x00 (aref *smc-rx* 2) #x30  ; CPU 48.0 C
             (aref *smc-rx* 3) #x00 (aref *smc-rx* 4) #x34  ; GPU 52.0 C
             (aref *smc-rx* 5) #x00 (aref *smc-rx* 6) #x32  ; eDRAM 50.0 C
             (aref *smc-rx* 7) #x00 (aref *smc-rx* 8) #x20) ; Board 32.0 C
       (setq has-reply 1))
      ;; 0x0A: Query tray state
      (#x0A
       (setf (aref *smc-rx* 1) (wrap 8 *smc-tray-state*))
       (setq has-reply 1))
      ;; 0x0F: Query AV pack (0x1F = HDMI on Zephyr+, 0x0F = Component HD on Xenon)
      (#x0F
       (setf (aref *smc-rx* 1) (if (= (hw-rev-has-hdmi) 1) #x1F #x0F))
       (setq has-reply 1))
      ;; 0x11: Read ANA/HANA register via SMC I2C bridge
      (#x11
       (let ((v (ana-read-reg (aref *smc-tx* 1))))
         (declare (type u32 v))
         (setf (aref *smc-rx* 1) 0
               (aref *smc-rx* 2) (wrap 8 v)
               (aref *smc-rx* 3) (wrap 8 (ash v -8))
               (aref *smc-rx* 4) (wrap 8 (ash v -16))
               (aref *smc-rx* 5) (wrap 8 (ash v -24))))
       (setq has-reply 1))
      ;; 0x12: Query SMC version (board revision + major/minor from X360HW defmodel)
      (#x12
       (setf (aref *smc-rx* 1) (wrap 8 (ash (hw-rev-board-id) 4))
             (aref *smc-rx* 2) (hw-rev-smc-major)
             (aref *smc-rx* 3) (hw-rev-smc-minor))
       (setq has-reply 1))
      ;; 0x16 / 0x17: Query IR / tilt / hardware status
      ((#x16 #x17)
       (setf (aref *smc-rx* 1) 0)
       (setq has-reply 1))
      ;; 0x1E: Query SMC config / DVD region
      (#x1E
       (setf (aref *smc-rx* 1) #x01 (aref *smc-rx* 2) #x00)
       (setq has-reply 1))
      ;; 0x82: Power management (halt / reboot)
      (#x82
       (let ((action (aref *smc-tx* 1)))
         (declare (type u8 action))
         (if (= action #x04)
             (setq *smc-reset-req* 1)
             (setq *smc-power-off* 1 *hw-stop* 2))))
      ;; 0x85: Set RTC
      (#x85
       (setq *smc-rtc-ms*
             (logior (wrap 64 (aref *smc-tx* 1))
                     (ash (wrap 64 (aref *smc-tx* 2)) 8)
                     (ash (wrap 64 (aref *smc-tx* 3)) 16)
                     (ash (wrap 64 (aref *smc-tx* 4)) 24)
                     (ash (wrap 64 (aref *smc-tx* 5)) 32))))
      ;; 0x88 / 0x89 / 0x94: Fan speed control
      (#x88 (setq *smc-fan-cpu* (aref *smc-tx* 1)))
      (#x89 (setq *smc-fan-gpu* (aref *smc-tx* 1)))
      (#x94 (setq *smc-fan-cpu* (aref *smc-tx* 1) *smc-fan-gpu* (aref *smc-tx* 2)))
      ;; 0x8B: DVD tray control
      (#x8B (setq *smc-tray-state* (if (= (aref *smc-tx* 1) #x60) #x60 #x62)))
      ;; 0x8C / 0x99: Frontpanel Ring of Light LEDs
      ((#x8C #x99) (setq *smc-led-state* (aref *smc-tx* 1)))
      ;; 0x8D: Audio mute
      (#x8D (setq *smc-audio-mute* (aref *smc-tx* 1)))
      ;; 0x91: Write ANA/HANA register via SMC I2C bridge
      (#x91
       (let ((val (logior (wrap 32 (aref *smc-tx* 2))
                          (ash (wrap 32 (aref *smc-tx* 3)) 8)
                          (ash (wrap 32 (aref *smc-tx* 4)) 16)
                          (ash (wrap 32 (aref *smc-tx* 5)) 24))))
         (declare (type u32 val))
         (ana-write-reg (aref *smc-tx* 1) val)))
      (t
       ;; Commands < 0x80 expect a reply packet
       (when (< cmd #x80) (setq has-reply 1))))
    (when (= has-reply 1)
      (setq *smc-rx-ready* 1
            *smc-rx-idx* 0
            *smc-irq-stat* (logior *smc-irq-stat* #x10000000))
      (when (/= *smc-irq-mask* 0)
        (pci-raise-irq +sb-irq-smc+))))
  nil)

;;; ---- SMC MMIO register interface (0xEA001000, 256 bytes) ----------------------------------

(defun smc-read-le32 (off)
  (declare (type u32 off))
  (case off
    (#x10 0)                                                  ; UART RX data
    (#x18 #x00000002)                                         ; UART status: TX ready (BE 0x02000000)
    (#x1C *smc-uart-ctrl*)
    (#x50 *smc-irq-stat*)
    (#x58 *smc-irq-mask*)
    (#x84 #x00000004)                                         ; TX FIFO always ready
    (#x90                                                     ; RX FIFO data word (4 x u32)
     (let* ((idx (logand *smc-rx-idx* 12))
            (w (logior (wrap 32 (aref *smc-rx* idx))
                       (ash (wrap 32 (aref *smc-rx* (+ idx 1))) 8)
                       (ash (wrap 32 (aref *smc-rx* (+ idx 2))) 16)
                       (ash (wrap 32 (aref *smc-rx* (+ idx 3))) 24))))
       (declare (type u32 idx w))
       (setq *smc-rx-idx* (logand (+ *smc-rx-idx* 4) 15))
       w))
    (#x94 (if (= *smc-rx-ready* 1) #x00000004 0))             ; RX FIFO status (bit 2 = data ready)
    (t 0)))

(defun smc-write-le32 (off v)
  (declare (type u32 off v))
  (case off
    (#x14 (smc-uart-put (wrap 8 v)))                          ; UART TX byte (LE low byte = BE high byte)
    (#x1C (setq *smc-uart-ctrl* v))
    (#x50
     (setq *smc-irq-stat* (logand *smc-irq-stat* (lognot v)))
     (when (= *smc-irq-stat* 0) (pci-lower-irq +sb-irq-smc+)))
    (#x58 (setq *smc-irq-mask* v))
    (#x80                                                     ; TX FIFO data word
     (let ((idx (logand *smc-tx-idx* 12)))
       (declare (type u32 idx))
       (setf (aref *smc-tx* idx)       (wrap 8 v)
             (aref *smc-tx* (+ idx 1)) (wrap 8 (ash v -8))
             (aref *smc-tx* (+ idx 2)) (wrap 8 (ash v -16))
             (aref *smc-tx* (+ idx 3)) (wrap 8 (ash v -24)))
       (setq *smc-tx-idx* (+ *smc-tx-idx* 4))))
    (#x84                                                     ; TX FIFO control
     (cond ((= v 4) (setq *smc-tx-idx* 0))
           ((= v 0) (smc-exec-cmd) (setq *smc-tx-idx* 0))))
    (#x94                                                     ; RX FIFO control
     (cond ((= v 4) (setq *smc-rx-idx* 0))
           ((= v 0) (setq *smc-rx-ready* 0 *smc-rx-idx* 0))))
    (t nil))
  nil)

(defun smc-read (off bytes)
  (declare (type u64 off) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #xFF)))
         (be-w (bswap 32 (smc-read-le32 (logand o #xFC)))))
    (declare (type u32 o be-w))
    (case bytes
      (4 be-w)
      (2 (wrap 16 (ash be-w (- (* 8 (- 2 (logand o 2)))))))
      (t (wrap 8  (ash be-w (- (* 8 (- 3 (logand o 3))))))))))

(defun smc-write (off bytes v)
  (declare (type u64 off v) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #xFF)))
         (reg (logand o #xFC)))
    (declare (type u32 o reg))
    (cond
      ;; Single-byte UART TX convenience (libxenon/Linux write byte directly to 0xEA001014)
      ((and (= reg #x14) (= bytes 1))
       (smc-uart-put (wrap 8 v)))
      ((or (= reg #x1C) (= reg #x58))
       (smc-write-le32 reg (mmio-le32-merge (smc-read-le32 reg) o bytes v)))
      (t
       (smc-write-le32 reg (mmio-le32-w1c o bytes v)))))
  nil)

(defun say-smc ()
  (say 1 "x360: smc: rev=" (udec (hw-rev-smc-major)) "." (udec (hw-rev-smc-minor))
       " cmds=" (udec *smc-cmds*) " rtc=" (udec *smc-rtc-ms*)
       " tray=" (hex *smc-tray-state* 2) " led=" (hex *smc-led-state* 2))
  nil)
