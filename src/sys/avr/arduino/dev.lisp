;;;; dev.lisp - Arduino AVR peripherals: USART0..3, Timer/Counter 0..5, and GPIO ports A..L.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Described from [ATMEGA328P] (Ch. 14 I/O-Ports, Ch. 15/16/18 Timers 0/1/2,
;;;; Ch. 20 USART0) and [ATMEGA2560] (Ch. 13 I/O-Ports, Ch. 16/17/20 Timers 0..5,
;;;; Ch. 22 USART0..3).

(in-package :sys.avr.arduino)

(declaim (type avr *cpu*)
         (type gpio *gpio*)
         (type u64 *ard-cycles* *ard-insns* *ard-frames*)
         (type u8 *ard-stop*)
         (type u32 *ard-status*))

(defparameter *cpu* (make-avr))
(defparameter *gpio* (make-gpio))
(defparameter *ard-cycles* 0)
(defparameter *ard-insns* 0)
(defparameter *ard-frames* 0)
(defparameter *ard-stop* 0)
(defparameter *ard-status* 0)

;;; ---- USART0..3 (ATmega328P: 0; ATmega1280/2560: 0..3) ----------------------

(defconstant +usart-max+ 4)
(defconstant +usart-rx-cap+ 64)

(declaim (type (simple-array u8 (4)) *us-a* *us-b* *us-c* *us-ubrrl* *us-ubrrh*)
         (type (simple-array u8 (256)) *us-rx*)
         (type (simple-array u8 (4)) *us-rxh* *us-rxn*)
         (type u64 *us-tx-chars*))

(defparameter *us-a* (make-array 4 :element-type 'u8 :initial-element #x20)) ; UDRE0 set at reset
(defparameter *us-b* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *us-c* (make-array 4 :element-type 'u8 :initial-element #x06)) ; 8N1 default
(defparameter *us-ubrrl* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *us-ubrrh* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *us-rx* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *us-rxh* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *us-rxn* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *us-tx-chars* 0)

(defun usart-irq-vec (u kind)
  "Interrupt vector number for USART U (0..3) and KIND (0=RX, 1=UDRE, 2=TX)."
  (declare (type u8 u kind))
  (with-machine-model (arduino)
    (feature-case
      (:atmega328p
       (if (= u 0) (+ 18 kind) 0))
      (t
       (case u
         (0 (+ 25 kind))
         (1 (+ 36 kind))
         (2 (+ 51 kind))
         (t (+ 54 kind)))))))

(defun usart-update-irqs (u)
  (declare (type u8 u))
  (let ((a (aref *us-a* u)) (b (aref *us-b* u)))
    (declare (type u8 a b))
    ;; RXCIE (bit 7) & RXC (bit 7)
    (let ((vrx (usart-irq-vec u 0)))
      (when (/= vrx 0)
        (if (and (logbitp 7 b) (logbitp 7 a))
            (avr-raise-irq *cpu* vrx)
            (avr-clear-irq *cpu* vrx))))
    ;; UDRIE (bit 5) & UDRE (bit 5)
    (let ((vud (usart-irq-vec u 1)))
      (when (/= vud 0)
        (if (and (logbitp 5 b) (logbitp 5 a))
            (avr-raise-irq *cpu* vud)
            (avr-clear-irq *cpu* vud))))
    ;; TXCIE (bit 6) & TXC (bit 6)
    (let ((vtx (usart-irq-vec u 2)))
      (when (/= vtx 0)
        (if (and (logbitp 6 b) (logbitp 6 a))
            (avr-raise-irq *cpu* vtx)
            (avr-clear-irq *cpu* vtx)))))
  nil)

(defun ard-usart-rx (u byte)
  "Push received BYTE into USART U's 64-byte receive FIFO."
  (declare (type u8 u byte))
  (let ((n (aref *us-rxn* u)))
    (declare (type u8 n))
    (when (< n +usart-rx-cap+)
      (let ((pos (logand (+ (aref *us-rxh* u) n) 63)))
        (declare (type u8 pos))
        (setf (aref *us-rx* (+ (ash u 6) pos)) byte
              (aref *us-rxn* u) (+ n 1)
              (aref *us-a* u) (logior (aref *us-a* u) #x80)))
      (usart-update-irqs u)))
  nil)

(defun usart-read (u reg)
  "Read USART U register REG (0=UCSRnA, 1=UCSRnB, 2=UCSRnC, 4=UBRRnL, 5=UBRRnH, 6=UDRn)."
  (declare (type u8 u reg))
  (case reg
    (0 (aref *us-a* u))
    (1 (aref *us-b* u))
    (2 (aref *us-c* u))
    (4 (aref *us-ubrrl* u))
    (5 (aref *us-ubrrh* u))
    (6 (let ((n (aref *us-rxn* u)))
         (declare (type u8 n))
         (if (= n 0)
             0
             (let* ((h (aref *us-rxh* u))
                    (b (aref *us-rx* (+ (ash u 6) h))))
               (declare (type u8 h b))
               (setf (aref *us-rxh* u) (logand (+ h 1) 63)
                     (aref *us-rxn* u) (- n 1))
               (when (= (- n 1) 0)
                 (setf (aref *us-a* u) (logandc2 (aref *us-a* u) #x80)))
               (usart-update-irqs u)
               b))))
    (t 0)))

(defun usart-write (u reg val)
  "Write VAL to USART U register REG (0..6)."
  (declare (type u8 u reg val))
  (case reg
    ;; UCSRnA: TXC (bit 6) is W1C; U2X (bit 1) and MPCM (bit 0) are writable
    (0 (let ((cur (aref *us-a* u)))
         (declare (type u8 cur))
         (when (logbitp 6 val) (setq cur (logandc2 cur #x40)))
         (setf (aref *us-a* u) (logior (logand cur #xFC) (logand val #x03)))
         (usart-update-irqs u)))
    (1 (setf (aref *us-b* u) val)
       (usart-update-irqs u))
    (2 (setf (aref *us-c* u) val))
    (4 (setf (aref *us-ubrrl* u) val))
    (5 (setf (aref *us-ubrrh* u) (logand val #x0F)))
    (6 (host-write-char val)
       (setq *us-tx-chars* (wrap 64 (+ *us-tx-chars* 1)))
       (setf (aref *us-a* u) (logior (aref *us-a* u) #x60)) ; UDRE + TXC
       (usart-update-irqs u))
    (t nil))
  nil)

;;; ---- Timer/Counter 0..5 (8-bit: T0, T2; 16-bit: T1, T3, T4, T5) ------------

(declaim (type (simple-array u8 (6)) *tm-a* *tm-b* *tm-c* *tm-tifr* *tm-timsk* *tm-tmp*)
         (type (simple-array u16 (6)) *tm-cnt* *tm-ocra* *tm-ocrb* *tm-icr* *tm-presc*))

(defparameter *tm-a* (make-array 6 :element-type 'u8 :initial-element 0))
(defparameter *tm-b* (make-array 6 :element-type 'u8 :initial-element 0))
(defparameter *tm-c* (make-array 6 :element-type 'u8 :initial-element 0))
(defparameter *tm-tifr* (make-array 6 :element-type 'u8 :initial-element 0))
(defparameter *tm-timsk* (make-array 6 :element-type 'u8 :initial-element 0))
(defparameter *tm-tmp* (make-array 6 :element-type 'u8 :initial-element 0))
(defparameter *tm-cnt* (make-array 6 :element-type 'u16 :initial-element 0))
(defparameter *tm-ocra* (make-array 6 :element-type 'u16 :initial-element 0))
(defparameter *tm-ocrb* (make-array 6 :element-type 'u16 :initial-element 0))
(defparameter *tm-icr* (make-array 6 :element-type 'u16 :initial-element 0))
(defparameter *tm-presc* (make-array 6 :element-type 'u16 :initial-element 0))

(defun timer-16bit-p (idx)
  (declare (type u8 idx))
  (and (/= idx 0) (/= idx 2)))

(defun timer-prescale (idx cs)
  "Clock prescaler divisor for timer IDX and CS[2:0]."
  (declare (type u8 idx cs))
  (if (= idx 2)
      ;; Timer2 asynchronous prescaler table [ATMEGA328P] Table 18-9
      (case cs (1 1) (2 8) (3 32) (4 64) (5 128) (6 256) (7 1024) (t 0))
      ;; Timer0/1/3/4/5 prescaler table [ATMEGA328P] Table 15-9
      (case cs (1 1) (2 8) (3 64) (4 256) (5 1024) (t 0))))

(defun timer-irq-vec (idx kind)
  "Interrupt vector for timer IDX (0..5) and KIND (0=OVF, 1=COMPA, 2=COMPB)."
  (declare (type u8 idx kind))
  (with-machine-model (arduino)
    (feature-case
      (:atmega328p
       (case idx
         (0 (case kind (0 16) (1 14) (t 15)))
         (1 (case kind (0 13) (1 11) (t 12)))
         (2 (case kind (0 9)  (1 7)  (t 8)))
         (t 0)))
      (t
       (case idx
         (0 (case kind (0 23) (1 21) (t 22)))
         (1 (case kind (0 20) (1 17) (t 18)))
         (2 (case kind (0 15) (1 13) (t 14)))
         (3 (case kind (0 35) (1 32) (t 33)))
         (4 (case kind (0 45) (1 42) (t 43)))
         (t (case kind (0 50) (1 47) (t 48))))))))

(defun timer-sync-irq (idx)
  (declare (type u8 idx))
  (let ((fl (aref *tm-tifr* idx)) (en (aref *tm-timsk* idx)))
    (declare (type u8 fl en))
    (dotimes (k 3)
      (let ((vec (timer-irq-vec idx k)))
        (when (/= vec 0)
          (if (and (logbitp k fl) (logbitp k en))
              (avr-raise-irq *cpu* vec)
              (avr-clear-irq *cpu* vec))))))
  nil)

(defun timer-tick-one (idx cycles)
  (declare (type u8 idx) (type u32 cycles))
  (let ((div (timer-prescale idx (logand (aref *tm-b* idx) 7))))
    (declare (type u16 div))
    (when (> div 0)
      (let* ((acc (+ (aref *tm-presc* idx) cycles))
             (steps (floor acc div)))
        (declare (type u32 acc steps))
        (setf (aref *tm-presc* idx) (wrap 16 (mod acc div)))
        (when (> steps 0)
          (let* ((w16 (timer-16bit-p idx))
                 (mask (if w16 #xFFFF #xFF))
                 (ocra (aref *tm-ocra* idx))
                 (ocrb (aref *tm-ocrb* idx))
                 ;; CTC mode (WGM01=bit 1 for 8-bit; WGMn2=bit 3 of TCCRnB for 16-bit)
                 (ctc (if w16 (logbitp 3 (aref *tm-b* idx)) (logbitp 1 (aref *tm-a* idx))))
                 (cur (aref *tm-cnt* idx))
                 (fl (aref *tm-tifr* idx)))
            (declare (type u16 mask ocra ocrb cur) (type u8 fl))
            (dotimes (s (min steps 65536))
              (declare (ignore s))
              (let ((nxt (logand (+ cur 1) mask)))
                (declare (type u16 nxt))
                (when (= nxt ocra)
                  (setq fl (logior fl #x02))
                  (when (and ctc (> ocra 0)) (setq nxt 0)))
                (when (= nxt ocrb)
                  (setq fl (logior fl #x04)))
                (when (= nxt 0)
                  (setq fl (logior fl #x01)))
                (setq cur nxt)))
            (setf (aref *tm-cnt* idx) cur
                  (aref *tm-tifr* idx) fl)
            (timer-sync-irq idx))))))
  nil)

(defun ard-tick-timers (cycles)
  (declare (type u32 cycles))
  (let ((nt (with-machine-model (arduino) (model-value :timer-count))))
    (declare (type u8 nt))
    (dotimes (i nt)
      (timer-tick-one i cycles)))
  nil)

;;; ---- 16-bit timer register block helpers (T1 #x80, T3 #x90, T4 #xA0, T5 #x120)

(defun timer16-read (idx off)
  (declare (type u8 idx off))
  (case off
    (0 (aref *tm-a* idx))
    (1 (aref *tm-b* idx))
    (2 (aref *tm-c* idx))
    (4 (let ((v (aref *tm-cnt* idx)))
         (setf (aref *tm-tmp* idx) (ldb (byte 8 8) v))
         (ldb (byte 8 0) v)))
    (5 (aref *tm-tmp* idx))
    (6 (let ((v (aref *tm-icr* idx)))
         (setf (aref *tm-tmp* idx) (ldb (byte 8 8) v))
         (ldb (byte 8 0) v)))
    (7 (aref *tm-tmp* idx))
    (8 (ldb (byte 8 0) (aref *tm-ocra* idx)))
    (9 (ldb (byte 8 8) (aref *tm-ocra* idx)))
    (10 (ldb (byte 8 0) (aref *tm-ocrb* idx)))
    (11 (ldb (byte 8 8) (aref *tm-ocrb* idx)))
    (t 0)))

(defun timer16-write (idx off val)
  (declare (type u8 idx off val))
  (case off
    (0 (setf (aref *tm-a* idx) val))
    (1 (setf (aref *tm-b* idx) val))
    (2 (setf (aref *tm-c* idx) val))
    (4 (setf (aref *tm-cnt* idx) (logior (ash (aref *tm-tmp* idx) 8) val)))
    (5 (setf (aref *tm-tmp* idx) val))
    (6 (setf (aref *tm-icr* idx) (logior (ash (aref *tm-tmp* idx) 8) val)))
    (7 (setf (aref *tm-tmp* idx) val))
    (8 (setf (aref *tm-ocra* idx) (logior (ash (aref *tm-tmp* idx) 8) val)))
    (9 (setf (aref *tm-tmp* idx) val))
    (10 (setf (aref *tm-ocrb* idx) (logior (ash (aref *tm-tmp* idx) 8) val)))
    (11 (setf (aref *tm-tmp* idx) val))
    (t nil))
  nil)

;;; ---- GPIO Ports A..L (over dev.io.gpio) ------------------------------------

(defun gpio-port-read (port sub)
  "SUB: 0=PINx, 1=DDRx, 2=PORTx."
  (declare (type u8 port sub))
  (case sub
    (0 (wrap 8 (gpio-level *gpio* port)))
    (1 (wrap 8 (aref (gpio-oe *gpio*) port)))
    (t (wrap 8 (aref (gpio-out *gpio*) port)))))

(defun gpio-port-write (port sub val)
  "SUB: 0=PINx (writing 1 toggles PORTx per ATmega spec), 1=DDRx, 2=PORTx."
  (declare (type u8 port sub val))
  (case sub
    (0 (setf (aref (gpio-out *gpio*) port)
             (logand #xFF (logxor (aref (gpio-out *gpio*) port) val))))
    (1 (setf (aref (gpio-oe *gpio*) port) val))
    (t (setf (aref (gpio-out *gpio*) port) val)))
  (gpio-update *gpio* port)
  nil)

;;; ---- Peripheral reset ------------------------------------------------------

(defun ard-dev-reset ()
  (gpio-reset *gpio*)
  (dotimes (p 16)
    (setf (aref (gpio-cnf *gpio*) p) #xFF))
  (dotimes (u +usart-max+)
    (setf (aref *us-a* u) #x20 (aref *us-b* u) 0 (aref *us-c* u) #x06
          (aref *us-ubrrl* u) 0 (aref *us-ubrrh* u) 0
          (aref *us-rxh* u) 0 (aref *us-rxn* u) 0))
  (dotimes (i 6)
    (setf (aref *tm-a* i) 0 (aref *tm-b* i) 0 (aref *tm-c* i) 0
          (aref *tm-tifr* i) 0 (aref *tm-timsk* i) 0 (aref *tm-tmp* i) 0
          (aref *tm-cnt* i) 0 (aref *tm-ocra* i) 0 (aref *tm-ocrb* i) 0
          (aref *tm-icr* i) 0 (aref *tm-presc* i) 0))
  (setq *us-tx-chars* 0)
  nil)
