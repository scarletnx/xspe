;;;; mc6850.lisp - Motorola MC6850 Asynchronous Communications Interface Adapter (ACIA).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modelled from [SIMH] (AltairZ80/altairz80_sio.c, SWTP6800/swtp6800/mp-s.c)
;;;; and Motorola MC6850 ACIA Datasheet (DS9494) *(unverified: details checked
;;;; from memory and SIMH)*.
;;;;
;;;; Two 8-bit registers (RS = offset 0..1):
;;;;   0  Read  Status: RDRF(0), TDRE(1), DCD(2), CTS(3), FE(4), OVRN(5), PE(6), IRQ(7)
;;;;      Write Control: CR1:0 clock divide (11 = Master Reset), CR4:2 word select,
;;;;                     CR6:5 transmitter ctrl (00=RTS low/TIE off, 01=RTS low/TIE on,
;;;;                     10=RTS high/TIE off, 11=RTS low/break), CR7 RIE
;;;;   1  Read  RDR (Receive Data Register: pops RX, clears RDRF/errors/latched DCD)
;;;;      Write TDR (Transmit Data Register: pushes TX)

(in-package :dev.io.mc6850)

;; Status register bits
(defconstant +mc6850-st-rdrf+ #x01)
(defconstant +mc6850-st-tdre+ #x02)
(defconstant +mc6850-st-dcd+ #x04)
(defconstant +mc6850-st-cts+ #x08)
(defconstant +mc6850-st-fe+ #x10)
(defconstant +mc6850-st-ovrn+ #x20)
(defconstant +mc6850-st-pe+ #x40)
(defconstant +mc6850-st-irq+ #x80)

(defmacro m6850-arr (n)
  `(make-array ,n :element-type 'u8 :initial-element 0))

(defstruct (mc6850 (:include dev))
  (ctrl-reg 0 :type u8)
  (master-rst 1 :type u8)               ; 1 while held in CR1:0 = 11 Master Reset
  (dcd-pin 0 :type u8)                  ; active-low DCD input (0=carrier present, 1=lost)
  (dcd-latch 0 :type u8)                ; latched high-going DCD transition
  (dcd-armed 0 :type u8)                ; status read saw DCD latch, next RDR read clears it
  (cts-pin 0 :type u8)                  ; active-low CTS input (0=clear to send, 1=blocked)
  (fe 0 :type u8)
  (ovrn 0 :type u8)
  (pe 0 :type u8)
  (tdre 1 :type u8)
  (tx-timer 0 :type u32)
  ;; 16-byte RX & TX FIFOs
  (rx-buf (m6850-arr 16) :type (simple-array u8 (16)))
  (rx-h 0 :type u32)
  (rx-n 0 :type u32)
  (tx-buf (m6850-arr 16) :type (simple-array u8 (16)))
  (tx-h 0 :type u32)
  (tx-n 0 :type u32))

(defun mc6850-ctrl (d)
  (declare (type mc6850 d))
  (mc6850-ctrl-reg d))

(defun mc6850-rts-p (d)
  "RTS output pin level: 1 = active (low on pin), 0 = inactive (high on pin, CR6:5 = 10)."
  (declare (type mc6850 d))
  (if (= (logand (ash (mc6850-ctrl-reg d) -5) 3) 2) 0 1))

(defun mc6850-compute-irq (d)
  (declare (type mc6850 d))
  (if (/= (mc6850-master-rst d) 0)
      0
      (let* ((cr (mc6850-ctrl-reg d))
             (rie (logbitp 7 cr))
             (tie (= (logand (ash cr -5) 3) 1))
             (rx-evt (or (> (mc6850-rx-n d) 0) (/= (mc6850-ovrn d) 0) (/= (mc6850-dcd-latch d) 0)))
             (tx-evt (and (/= (mc6850-tdre d) 0) (= (mc6850-cts-pin d) 0))))
        (declare (type u32 cr))
        (if (or (and rie rx-evt) (and tie tx-evt)) 1 0))))

(defun mc6850-update-irq (d)
  (declare (type mc6850 d))
  (setf (dev-irq d) (mc6850-compute-irq d))
  nil)

(defun mc6850-status (d)
  "Compute 8-bit MC6850 Status Register (without side effects)."
  (declare (type mc6850 d))
  (let* ((dcd (if (or (/= (mc6850-dcd-pin d) 0) (/= (mc6850-dcd-latch d) 0)) 1 0))
         (cts (if (/= (mc6850-cts-pin d) 0) 1 0))
         (rdrf (if (and (= dcd 0) (> (mc6850-rx-n d) 0)) 1 0))
         (tdre (if (and (= cts 0) (/= (mc6850-tdre d) 0)) 1 0))
         (irq (mc6850-compute-irq d)))
    (declare (type u32 dcd cts rdrf tdre irq))
    (logior (if (/= rdrf 0) +mc6850-st-rdrf+ 0)
            (if (/= tdre 0) +mc6850-st-tdre+ 0)
            (if (/= dcd 0) +mc6850-st-dcd+ 0)
            (if (/= cts 0) +mc6850-st-cts+ 0)
            (if (/= (mc6850-fe d) 0) +mc6850-st-fe+ 0)
            (if (/= (mc6850-ovrn d) 0) +mc6850-st-ovrn+ 0)
            (if (/= (mc6850-pe d) 0) +mc6850-st-pe+ 0)
            (if (/= irq 0) +mc6850-st-irq+ 0))))

(defun mc6850-status-read (d)
  "Read Status Register: arms DCD-latch clearing on subsequent RDR read."
  (declare (type mc6850 d))
  (when (/= (mc6850-dcd-latch d) 0)
    (setf (mc6850-dcd-armed d) 1))
  (mc6850-status d))

(defun mc6850-ctrl-write (d v)
  (declare (type mc6850 d) (type u8 v))
  (setf (mc6850-ctrl-reg d) v)
  (if (= (logand v #x03) #x03)
      ;; Master Reset
      (setf (mc6850-master-rst d) 1
            (mc6850-rx-h d) 0 (mc6850-rx-n d) 0
            (mc6850-fe d) 0 (mc6850-ovrn d) 0 (mc6850-pe d) 0
            (mc6850-dcd-latch d) 0 (mc6850-dcd-armed d) 0
            (mc6850-tdre d) (if (= (mc6850-cts-pin d) 0) 1 0))
      (setf (mc6850-master-rst d) 0))
  (mc6850-update-irq d)
  nil)

(defun mc6850-rdr-read (d)
  (declare (type mc6850 d))
  (let ((b 0))
    (declare (type u32 b))
    (when (> (mc6850-rx-n d) 0)
      (let ((h (mc6850-rx-h d)))
        (declare (type u32 h))
        (setq b (aref (mc6850-rx-buf d) h))
        (setf (mc6850-rx-h d) (logand (+ h 1) 15)
              (mc6850-rx-n d) (- (mc6850-rx-n d) 1))))
    (setf (mc6850-ovrn d) 0 (mc6850-fe d) 0 (mc6850-pe d) 0)
    (when (/= (mc6850-dcd-armed d) 0)
      (setf (mc6850-dcd-armed d) 0)
      (when (= (mc6850-dcd-pin d) 0)
        (setf (mc6850-dcd-latch d) 0)))
    (mc6850-update-irq d)
    b))

(defun mc6850-tdr-write (d v)
  (declare (type mc6850 d) (type u8 v))
  (when (and (= (mc6850-master-rst d) 0) (< (mc6850-tx-n d) 16))
    (let* ((word-sel (logand (ash (mc6850-ctrl-reg d) -2) 7))
           (mask (if (< word-sel 4) #x7F #xFF))
           (pos (logand (+ (mc6850-tx-h d) (mc6850-tx-n d)) 15)))
      (declare (type u32 word-sel mask pos))
      (setf (aref (mc6850-tx-buf d) pos) (wrap 8 (logand v mask))
            (mc6850-tx-n d) (+ (mc6850-tx-n d) 1)
            (mc6850-tdre d) (if (< (mc6850-tx-n d) 16) 1 0))
      (mc6850-update-irq d)))
  nil)

(defun mc6850-receive (d byte)
  "Push received BYTE into ACIA RX FIFO. Returns 1 accepted, 0 overrun/reset/carrier-lost."
  (declare (type mc6850 d) (type u32 byte))
  (if (or (/= (mc6850-master-rst d) 0) (/= (mc6850-dcd-pin d) 0))
      0
      (if (>= (mc6850-rx-n d) 16)
          (progn
            (setf (mc6850-ovrn d) 1)
            (mc6850-update-irq d)
            0)
          (let* ((word-sel (logand (ash (mc6850-ctrl-reg d) -2) 7))
                 (mask (if (< word-sel 4) #x7F #xFF))
                 (pos (logand (+ (mc6850-rx-h d) (mc6850-rx-n d)) 15)))
            (declare (type u32 word-sel mask pos))
            (setf (aref (mc6850-rx-buf d) pos) (wrap 8 (logand byte mask))
                  (mc6850-rx-n d) (+ (mc6850-rx-n d) 1))
            (mc6850-update-irq d)
            1))))

(defun mc6850-take-tx (d)
  "Pop oldest transmitted byte -> byte + 256, or 0 if TX FIFO empty."
  (declare (type mc6850 d))
  (if (= (mc6850-tx-n d) 0)
      0
      (let* ((h (mc6850-tx-h d))
             (b (aref (mc6850-tx-buf d) h)))
        (declare (type u32 h b))
        (setf (mc6850-tx-h d) (logand (+ h 1) 15)
              (mc6850-tx-n d) (- (mc6850-tx-n d) 1)
              (mc6850-tdre d) 1)
        (mc6850-update-irq d)
        (+ b 256))))

(defun mc6850-set-dcd (d val)
  "Set active-low DCD pin (0 = carrier present, 1 = carrier lost; rising edge latches DCD & clears RX)."
  (declare (type mc6850 d) (type u32 val))
  (let ((lvl (if (/= val 0) 1 0))
        (prev (mc6850-dcd-pin d)))
    (declare (type u32 lvl prev))
    (setf (mc6850-dcd-pin d) (wrap 8 lvl))
    (when (and (= prev 0) (= lvl 1))
      (setf (mc6850-dcd-latch d) 1
            (mc6850-rx-h d) 0
            (mc6850-rx-n d) 0))
    (mc6850-update-irq d))
  nil)

(defun mc6850-set-cts (d val)
  "Set active-low CTS pin (0 = clear to send, 1 = inhibited)."
  (declare (type mc6850 d) (type u32 val))
  (setf (mc6850-cts-pin d) (if (/= val 0) 1 0))
  (mc6850-update-irq d)
  nil)

(defun mc6850-set-errors (d fe pe)
  (declare (type mc6850 d) (type u32 fe pe))
  (when (/= fe 0) (setf (mc6850-fe d) 1))
  (when (/= pe 0) (setf (mc6850-pe d) 1))
  nil)

(defdevice mc6850 :size 2 :width 8 :state (mc6850 d :declared t))

(defdevreg mc6850 stat 0 :access :ro :read (mc6850-status-read d) :read-acts t)
(defdevreg mc6850 ctrl 0 :access :wo :keep 0 :write ((mc6850-ctrl-write d v)))
(defdevreg mc6850 rdr  1 :access :ro :read (mc6850-rdr-read d) :read-acts t)
(defdevreg mc6850 tdr  1 :access :wo :keep 0 :write ((mc6850-tdr-write d v)))

(define-device-access mc6850)

(defun mc6850-reset (d)
  (declare (type mc6850 d))
  (dev-reset d)
  (mc6850-registers-reset d)
  (setf (mc6850-ctrl-reg d) #x03 (mc6850-master-rst d) 1
        (mc6850-dcd-latch d) 0 (mc6850-dcd-armed d) 0
        (mc6850-fe d) 0 (mc6850-ovrn d) 0 (mc6850-pe d) 0
        (mc6850-tdre d) 1 (mc6850-tx-timer d) 0
        (mc6850-rx-h d) 0 (mc6850-rx-n d) 0
        (mc6850-tx-h d) 0 (mc6850-tx-n d) 0)
  nil)

(defun mc6850-tick (d cycles)
  (declare (type mc6850 d) (type u32 cycles))
  (let ((rem (mc6850-tx-timer d)))
    (declare (type u32 rem))
    (when (> rem 0)
      (if (<= rem cycles)
          (progn (setf (mc6850-tx-timer d) 0 (mc6850-tdre d) 1)
                 (mc6850-update-irq d))
          (setf (mc6850-tx-timer d) (- rem cycles)))))
  nil)

(defun mc6850-irq-p (d)
  (declare (type mc6850 d))
  (if (/= (dev-irq d) 0) 1 0))
