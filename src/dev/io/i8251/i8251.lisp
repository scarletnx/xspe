;;;; i8251.lisp - Intel 8251 / 8251A Programmable Communication Interface (USART).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modelled from [SIMH] (Intel-Systems/i8251.c) and Intel 8251A Programmable
;;;; Communication Interface Datasheet (205222) *(unverified: timing and bit
;;;; details checked from memory and SIMH)*.
;;;;
;;;; Two 8-bit registers (C/nD = offset 0..1):
;;;;   0  Data: Read pops RX buffer (clears RxRDY); Write loads TX buffer
;;;;   1  Status (Read):  bit 0 TxRDY, 1 RxRDY, 2 TxE, 3 PE, 4 OE, 5 FE,
;;;;                      6 SYNDET/BRKDET, 7 DSR
;;;;      Control (Write): state machine Mode -> [Sync1 -> [Sync2]] -> Command.
;;;;      Command bit 6 (IR = Internal Reset) returns state machine to Mode.

(in-package :dev.io.i8251)

;; Status register bits
(defconstant +i8251-st-txrdy+ #x01)
(defconstant +i8251-st-rxrdy+ #x02)
(defconstant +i8251-st-txe+ #x04)
(defconstant +i8251-st-pe+ #x08)
(defconstant +i8251-st-oe+ #x10)
(defconstant +i8251-st-fe+ #x20)
(defconstant +i8251-st-syndet+ #x40)
(defconstant +i8251-st-dsr+ #x80)

;; Command instruction bits
(defconstant +i8251-cmd-txen+ #x01)
(defconstant +i8251-cmd-dtr+ #x02)
(defconstant +i8251-cmd-rxe+ #x04)
(defconstant +i8251-cmd-sbrk+ #x08)
(defconstant +i8251-cmd-er+ #x10)
(defconstant +i8251-cmd-rts+ #x20)
(defconstant +i8251-cmd-ir+ #x40)
(defconstant +i8251-cmd-eh+ #x80)

;; Control write state machine states
(defconstant +st-mode+ 0)
(defconstant +st-sync1+ 1)
(defconstant +st-sync2+ 2)
(defconstant +st-cmd+ 3)

(defmacro i8251-arr (n)
  `(make-array ,n :element-type 'u8 :initial-element 0))

(defstruct (i8251 (:include dev))
  (state +st-mode+ :type u8)            ; 0=mode, 1=sync1, 2=sync2, 3=command
  (mode-reg 0 :type u8)                 ; Mode instruction
  (cmd-reg 0 :type u8)                  ; Command instruction
  (sync1 0 :type u8)                    ; Sync character 1
  (sync2 0 :type u8)                    ; Sync character 2
  (sync-match 0 :type u8)               ; 1 after matching sync1 in double-sync mode
  (err-flags 0 :type u8)                ; PE (0x08), OE (0x10), FE (0x20), SYNDET/BRKDET (0x40)
  (dsr 1 :type u8)                      ; DSR input line (active high in status bit 7)
  (tx-empty 1 :type u8)                 ; TxE (shift register empty)
  (tx-ready 1 :type u8)                 ; TxRDY holding buffer empty
  (tx-timer 0 :type u32)                ; optional transmit shift countdown
  (irq-mask #x02 :type u8)              ; bit 0: TxRDY IRQ, bit 1: RxRDY IRQ (default RxRDY)
  ;; 16-byte RX & TX FIFOs
  (rx-buf (i8251-arr 16) :type (simple-array u8 (16)))
  (rx-h 0 :type u32)
  (rx-n 0 :type u32)
  (tx-buf (i8251-arr 16) :type (simple-array u8 (16)))
  (tx-h 0 :type u32)
  (tx-n 0 :type u32))

(defun i8251-sync-mode-p (d)
  "1 when configured in synchronous mode (Mode bits 1:0 = 00), else 0."
  (declare (type i8251 d))
  (if (= (logand (i8251-mode-reg d) #x03) 0) 1 0))

(defun i8251-status (d)
  "Compute 8-bit 8251A Status Register."
  (declare (type i8251 d))
  (let ((txen (logbitp 0 (i8251-cmd-reg d))))
    (logior (if (and txen (/= (i8251-tx-ready d) 0)) +i8251-st-txrdy+ 0)
            (if (> (i8251-rx-n d) 0) +i8251-st-rxrdy+ 0)
            (if (/= (i8251-tx-empty d) 0) +i8251-st-txe+ 0)
            (logand (i8251-err-flags d) #x78)
            (if (/= (i8251-dsr d) 0) +i8251-st-dsr+ 0))))

(defun i8251-update-irq (d)
  (declare (type i8251 d))
  (let* ((st (i8251-status d))
         (m (i8251-irq-mask d)))
    (declare (type u32 st m))
    (setf (dev-irq d) (if (/= (logand st m) 0) 1 0)))
  nil)

(defun i8251-receive (d byte)
  "Feed received BYTE into the 8251A receiver. Returns 1 accepted, 0 overrun/disabled."
  (declare (type i8251 d) (type u32 byte))
  (if (not (logbitp 2 (i8251-cmd-reg d))) ; RxE must be enabled
      0
      (let* ((char-bits (+ 5 (logand (ash (i8251-mode-reg d) -2) 3)))
             (mask (- (ash 1 char-bits) 1))
             (b (logand byte mask)))
        (declare (type u32 char-bits mask b))
        ;; Synchronous hunt / SYNDET handling
        (when (= (i8251-sync-mode-p d) 1)
          (if (logbitp 7 (i8251-mode-reg d))
              ;; Single sync character
              (when (= b (i8251-sync1 d))
                (setf (i8251-err-flags d) (logior (i8251-err-flags d) +i8251-st-syndet+)))
              ;; Double sync characters
              (if (= (i8251-sync-match d) 0)
                  (when (= b (i8251-sync1 d)) (setf (i8251-sync-match d) 1))
                  (if (= b (i8251-sync2 d))
                      (setf (i8251-err-flags d) (logior (i8251-err-flags d) +i8251-st-syndet+)
                            (i8251-sync-match d) 0)
                      (setf (i8251-sync-match d) 0)))))
        (if (>= (i8251-rx-n d) 16)
            (progn
              (setf (i8251-err-flags d) (logior (i8251-err-flags d) +i8251-st-oe+))
              (i8251-update-irq d)
              0)
            (let ((pos (logand (+ (i8251-rx-h d) (i8251-rx-n d)) 15)))
              (declare (type u32 pos))
              (setf (aref (i8251-rx-buf d) pos) (wrap 8 b)
                    (i8251-rx-n d) (+ (i8251-rx-n d) 1))
              (i8251-update-irq d)
              1)))))

(defun i8251-take-tx (d)
  "Pop oldest transmitted byte from TX FIFO -> byte + 256, or 0 when empty."
  (declare (type i8251 d))
  (if (= (i8251-tx-n d) 0)
      0
      (let* ((h (i8251-tx-h d))
             (b (aref (i8251-tx-buf d) h)))
        (declare (type u32 h b))
        (setf (i8251-tx-h d) (logand (+ h 1) 15)
              (i8251-tx-n d) (- (i8251-tx-n d) 1))
        (when (= (i8251-tx-n d) 0)
          (setf (i8251-tx-ready d) 1 (i8251-tx-empty d) 1))
        (i8251-update-irq d)
        (+ b 256))))

(defun i8251-set-dsr (d val)
  (declare (type i8251 d) (type u32 val))
  (setf (i8251-dsr d) (if (/= val 0) 1 0))
  nil)

(defun i8251-set-errors (d pe fe brk)
  (declare (type i8251 d) (type u32 pe fe brk))
  (setf (i8251-err-flags d)
        (logior (i8251-err-flags d)
                (if (/= pe 0) +i8251-st-pe+ 0)
                (if (/= fe 0) +i8251-st-fe+ 0)
                (if (/= brk 0) +i8251-st-syndet+ 0)))
  nil)

(defun i8251-set-irq-mask (d mask)
  (declare (type i8251 d) (type u32 mask))
  (setf (i8251-irq-mask d) (wrap 8 (logand mask #x03)))
  (i8251-update-irq d)
  nil)

(defun i8251-dtr-p (d) (declare (type i8251 d)) (if (logbitp 1 (i8251-cmd-reg d)) 1 0))
(defun i8251-rts-p (d) (declare (type i8251 d)) (if (logbitp 5 (i8251-cmd-reg d)) 1 0))

;;; ---- Register read/write actions ------------------------------------------

(defun i8251-rx-pop (d)
  (declare (type i8251 d))
  (if (= (i8251-rx-n d) 0)
      0
      (let* ((h (i8251-rx-h d))
             (b (aref (i8251-rx-buf d) h)))
        (declare (type u32 h b))
        (setf (i8251-rx-h d) (logand (+ h 1) 15)
              (i8251-rx-n d) (- (i8251-rx-n d) 1))
        (i8251-update-irq d)
        b)))

(defun i8251-tx-push (d b)
  (declare (type i8251 d) (type u8 b))
  (when (and (logbitp 0 (i8251-cmd-reg d)) (< (i8251-tx-n d) 16))
    (let* ((char-bits (+ 5 (logand (ash (i8251-mode-reg d) -2) 3)))
           (mask (- (ash 1 char-bits) 1))
           (pos (logand (+ (i8251-tx-h d) (i8251-tx-n d)) 15)))
      (declare (type u32 char-bits mask pos))
      (setf (aref (i8251-tx-buf d) pos) (wrap 8 (logand b mask))
            (i8251-tx-n d) (+ (i8251-tx-n d) 1)
            ;; Ready immediately unless FIFO is full
            (i8251-tx-ready d) (if (< (i8251-tx-n d) 16) 1 0)
            (i8251-tx-empty d) 1)
      (i8251-update-irq d)))
  nil)

(defun i8251-ctrl-write (d v)
  "Handle Control port write according to 8251A Mode -> Sync1 -> Sync2 -> Command state machine."
  (declare (type i8251 d) (type u8 v))
  (let ((st (i8251-state d)))
    (declare (type u32 st))
    (cond
      ((= st +st-mode+)
       (setf (i8251-mode-reg d) v
             (i8251-sync-match d) 0)
       (if (= (logand v #x03) 0)
           (setf (i8251-state d) +st-sync1+)
           (setf (i8251-state d) +st-cmd+)))
      ((= st +st-sync1+)
       (setf (i8251-sync1 d) v)
       ;; Mode bit 7: 1 = single sync char, 0 = double sync char
       (setf (i8251-state d) (if (logbitp 7 (i8251-mode-reg d)) +st-cmd+ +st-sync2+)))
      ((= st +st-sync2+)
       (setf (i8251-sync2 d) v
             (i8251-state d) +st-cmd+))
      (t
       ;; Command instruction
       (if (logbitp 6 v)
           ;; Internal Reset (IR)
           (setf (i8251-state d) +st-mode+
                 (i8251-cmd-reg d) 0
                 (i8251-err-flags d) 0
                 (i8251-sync-match d) 0
                 (i8251-tx-ready d) 1
                 (i8251-tx-empty d) 1)
           (progn
             (setf (i8251-cmd-reg d) v)
             (when (logbitp 4 v)        ; Error Reset (PE/OE/FE)
               (setf (i8251-err-flags d) (logand (i8251-err-flags d) #xC7)))
             (when (logbitp 7 v)        ; Enter Hunt Mode (clear SYNDET)
               (setf (i8251-err-flags d) (logand (i8251-err-flags d) #xBF)
                     (i8251-sync-match d) 0))))))
    (i8251-update-irq d))
  nil)

(defdevice i8251 :size 2 :width 8 :state (i8251 d :declared t))

(defdevreg i8251 rxd  0 :access :ro :read (i8251-rx-pop d) :read-acts t)
(defdevreg i8251 txd  0 :access :wo :keep 0 :write ((i8251-tx-push d v)))
(defdevreg i8251 stat 1 :access :ro :read (i8251-status d))
(defdevreg i8251 ctrl 1 :access :wo :keep 0 :write ((i8251-ctrl-write d v)))

(define-device-access i8251)

(defun i8251-reset (d)
  (declare (type i8251 d))
  (dev-reset d)
  (i8251-registers-reset d)
  (setf (i8251-state d) +st-mode+ (i8251-mode-reg d) 0 (i8251-cmd-reg d) 0
        (i8251-sync1 d) 0 (i8251-sync2 d) 0 (i8251-sync-match d) 0
        (i8251-err-flags d) 0 (i8251-tx-empty d) 1 (i8251-tx-ready d) 1
        (i8251-tx-timer d) 0 (i8251-rx-h d) 0 (i8251-rx-n d) 0
        (i8251-tx-h d) 0 (i8251-tx-n d) 0)
  nil)

(defun i8251-tick (d cycles)
  (declare (type i8251 d) (type u32 cycles))
  (let ((rem (i8251-tx-timer d)))
    (declare (type u32 rem))
    (when (> rem 0)
      (if (<= rem cycles)
          (progn
            (setf (i8251-tx-timer d) 0 (i8251-tx-ready d) 1 (i8251-tx-empty d) 1)
            (i8251-update-irq d))
          (setf (i8251-tx-timer d) (- rem cycles)))))
  nil)

(defun i8251-irq-p (d)
  (declare (type i8251 d))
  (if (/= (dev-irq d) 0) 1 0))
