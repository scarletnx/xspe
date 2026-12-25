;;;; dmc11.lisp - DEC DMC11/DMR11 synchronous DDCMP link and DUP11/KMC11 synchronous serial.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DEC-DMC11] (EK-DMC11-TM), [DEC-DUP11] (EK-DUP11-MM), and [SIMH]
;;;; (PDP11/pdp11_dmc.c, PDP11/pdp11_dup.c):
;;;;   - DMC11 / DMR11: 8-byte BSEL0..BSEL7 interface implementing the microcoded
;;;;     BASEI / CNTLI / BA-CC input commands and BAO / CNTLO output queues,
;;;;     DMA buffer descriptors, maintenance loopback, and DDCMP framing.
;;;;   - DUP11 / KMC11: 8-byte synchronous bit/byte serial interface with
;;;;     RXCSR (+00), RXDBUF/PARCSR (+02), TXCSR (+04), TXDBUF (+06).

(in-package :dev.net.dmc11)

;;; =============================================================================================
;;; Part 1: DMC11 / DMR11 Synchronous DDCMP Network Link
;;; =============================================================================================

(defconstant +dmc-qcap+ 16)
(defconstant +dmc-max-pkt+ 4096)

;; BSEL0 bits ([DEC-DMC11])
(defconstant +b0-rqi+  #x20)
(defconstant +b0-iei+  #x40)
(defconstant +b0-rdyi+ #x80)

;; BSEL1 bits
(defconstant +b1-mclr+ #x40)
(defconstant +b1-run+  #x80)

;; BSEL2 bits
(defconstant +b2-ieo+  #x40)
(defconstant +b2-rdyo+ #x80)

;; Command types (bits 1:0 of BSEL0 / BSEL2)
(defconstant +dmc-bacc+  0)              ; Buffer Address / Character Count
(defconstant +dmc-cntl+  1)              ; Control In / Control Out
(defconstant +dmc-base+  3)              ; Base Table Address

(defstruct (dmc11 (:include dev))
  (bsel0 0 :type u8)
  (bsel1 #x80 :type u8)                  ; RUN
  (bsel2 0 :type u8)
  (bsel3 0 :type u8)
  (port45 0 :type u16)
  (port67 0 :type u16)
  (base-pa 0 :type u32)
  (mode 0 :type u16)                     ; bit 8 = MAINT loopback
  ;; Queued RX buffers (pa + max len)
  (rx-pa (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (rx-len (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (rx-head 0 :type u32)
  (rx-cnt 0 :type u32)
  ;; Output completion queue (typeo, port45, port67)
  (out-type (make-array 16 :element-type 'u8 :initial-element 0) :type (simple-array u8 (16)))
  (out-p45 (make-array 16 :element-type 'u16 :initial-element 0) :type (simple-array u16 (16)))
  (out-p67 (make-array 16 :element-type 'u16 :initial-element 0) :type (simple-array u16 (16)))
  (out-head 0 :type u32)
  (out-cnt 0 :type u32)
  ;; TX buffer & counters
  (tx-buf (make-array 4096 :element-type 'u8 :initial-element 0) :type (simple-array u8 (4096)))
  (tx-frames 0 :type u64)
  (rx-frames 0 :type u64))

(declaim (notinline dmc11-dma-read8 dmc11-dma-write8 dmc11-tx-hook))

(defun dmc11-dma-read8 (d pa)
  (declare (type dmc11 d) (type u64 pa) (ignore d))
  (dev-dma-read8 pa))

(defun dmc11-dma-write8 (d pa v)
  (declare (type dmc11 d) (type u64 pa) (type u32 v) (ignore d))
  (dev-dma-write8 pa (logand v #xFF))
  nil)

(defun dmc11-tx-hook (d len)
  (declare (type dmc11 d) (type u32 len) (ignore d len))
  nil)

(defun dmc-update-irq (d)
  (declare (type dmc11 d))
  (let ((i-irq (and (logbitp 6 (dmc11-bsel0 d)) (logbitp 7 (dmc11-bsel0 d))))
        (o-irq (and (logbitp 6 (dmc11-bsel2 d)) (logbitp 7 (dmc11-bsel2 d)))))
    (setf (dev-irq d) (if (or i-irq o-irq) 1 0)))
  nil)

(defun dmc11-irq-p (d)
  (declare (type dmc11 d))
  (if (/= (dev-irq d) 0) 1 0))

(defun dmc-pop-out (d)
  "Present next queued output completion in BSEL2/PORT45/PORT67 if RDYO=0."
  (declare (type dmc11 d))
  (when (and (not (logbitp 7 (dmc11-bsel2 d))) (> (dmc11-out-cnt d) 0))
    (let ((h (dmc11-out-head d)))
      (declare (type u32 h))
      (setf (dmc11-bsel2 d) (logior (logand (dmc11-bsel2 d) +b2-ieo+)
                                    +b2-rdyo+
                                    (logand (aref (dmc11-out-type d) h) #x07))
            (dmc11-port45 d) (aref (dmc11-out-p45 d) h)
            (dmc11-port67 d) (aref (dmc11-out-p67 d) h)
            (dmc11-out-head d) (logand (+ h 1) (- +dmc-qcap+ 1))
            (dmc11-out-cnt d) (- (dmc11-out-cnt d) 1))
      (dmc-update-irq d)))
  nil)

(defun dmc-push-out (d typeo p45 p67)
  (declare (type dmc11 d) (type u32 typeo p45 p67))
  (when (< (dmc11-out-cnt d) +dmc-qcap+)
    (let ((tail (logand (+ (dmc11-out-head d) (dmc11-out-cnt d)) (- +dmc-qcap+ 1))))
      (declare (type u32 tail))
      (setf (aref (dmc11-out-type d) tail) (logand typeo #x07)
            (aref (dmc11-out-p45 d) tail) (logand p45 #xFFFF)
            (aref (dmc11-out-p67 d) tail) (logand p67 #xFFFF)
            (dmc11-out-cnt d) (+ (dmc11-out-cnt d) 1))))
  (dmc-pop-out d)
  nil)

(defun dmc11-receive (d buf len)
  "Deliver incoming DDCMP payload BUF[0..LEN) into next queued DMC11 RX buffer -> 1 or 0."
  (declare (type dmc11 d) (type (simple-array u8 (4096)) buf) (type u32 len))
  (when (or (= (dmc11-rx-cnt d) 0) (= len 0) (> len +dmc-max-pkt+))
    (return-from dmc11-receive 0))
  (let* ((h (dmc11-rx-head d))
         (pa (aref (dmc11-rx-pa d) h))
         (cap (aref (dmc11-rx-len d) h))
         (copy (min len cap)))
    (declare (type u32 h cap copy) (type u64 pa))
    (dotimes (i copy) (dmc11-dma-write8 d (+ pa i) (aref buf i)))
    (setf (dmc11-rx-head d) (logand (+ h 1) (- +dmc-qcap+ 1))
          (dmc11-rx-cnt d) (- (dmc11-rx-cnt d) 1)
          (dmc11-rx-frames d) (+ (dmc11-rx-frames d) 1))
    ;; Emit RX BAO completion (INOO=1 -> bit 2 = 4, TYPEO=0)
    (dmc-push-out d #x04 (logand pa #xFFFF)
                  (logior (ash (logand (ash pa -16) 3) 14) (logand copy #x3FFF)))
    1))

(defun dmc-exec-input (d)
  (declare (type dmc11 d))
  (let* ((b0 (dmc11-bsel0 d))
         (typei (logand b0 3))
         (inio (logbitp 2 b0))
         (p45 (dmc11-port45 d))
         (p67 (dmc11-port67 d))
         (pa (logior (ash (ldb (byte 2 14) p67) 16) p45)))
    (declare (type u32 b0 typei p45 p67) (type u64 pa))
    (cond
      ((= typei +dmc-base+)
       (setf (dmc11-base-pa d) (logand pa #x3FFFF)))
      ((= typei +dmc-cntl+)
       (setf (dmc11-mode d) (logand p67 #xFFFF)))
      ((= typei +dmc-bacc+)
       (let ((cc (logand p67 #x3FFF)))
         (declare (type u32 cc))
         (if inio                        ; Queue RX buffer
             (when (< (dmc11-rx-cnt d) +dmc-qcap+)
               (let ((tail (logand (+ (dmc11-rx-head d) (dmc11-rx-cnt d)) (- +dmc-qcap+ 1))))
                 (declare (type u32 tail))
                 (setf (aref (dmc11-rx-pa d) tail) (logand pa #x3FFFF)
                       (aref (dmc11-rx-len d) tail) (min cc +dmc-max-pkt+)
                       (dmc11-rx-cnt d) (+ (dmc11-rx-cnt d) 1))))
             ;; Execute TX buffer DMA
             (let ((n (min cc +dmc-max-pkt+))
                   (tbuf (dmc11-tx-buf d)))
               (declare (type u32 n) (type (simple-array u8 (4096)) tbuf))
               (dotimes (i n) (setf (aref tbuf i) (dmc11-dma-read8 d (+ pa i))))
               (setf (dmc11-tx-frames d) (+ (dmc11-tx-frames d) 1))
               (dmc11-tx-hook d n)
               ;; Emit TX BAO completion (INOO=0, TYPEO=0)
               (dmc-push-out d #x00 p45 p67)
               (when (logbitp 8 (dmc11-mode d)) ; MAINT loopback
                 (dmc11-receive d tbuf n))))))))
  nil)

(defdevice dmc11 :size 8 :width 16 :order :le :lanes t :state (dmc11 d :declared t)
  :rest 0)

(defdevreg dmc11 bsel01 #x00 :access :ro
  :read (logior (dmc11-bsel0 d) (ash (dmc11-bsel1 d) 8))
  :write ((when (/= (logand mask #x00FF) 0)
            (let ((old0 (dmc11-bsel0 d))
                  (v0 (logand v #xFF)))
              (declare (type u32 old0 v0))
              ;; Store TYPEI(1:0), INIO(2), RQI(5), IEI(6)
              (setf (dmc11-bsel0 d) (logior (logand old0 #x80) (logand v0 #x67)))
              ;; Setting RQI sets RDYI immediately
              (when (and (logbitp 5 v0) (not (logbitp 7 old0)))
                (setf (dmc11-bsel0 d) (logior (dmc11-bsel0 d) +b0-rdyi+)))
              ;; Clearing RDYI (writing 0 to bit 7 while it was 1) executes input command
              (when (and (logbitp 7 old0) (not (logbitp 7 v0)))
                (setf (dmc11-bsel0 d) (logand (dmc11-bsel0 d) (lognot +b0-rdyi+)))
                (dmc-exec-input d))))
          (when (/= (logand mask #xFF00) 0)
            (let ((v1 (ldb (byte 8 8) v)))
              (declare (type u32 v1))
              (if (logbitp 6 v1)         ; MCLR
                  (dmc11-reset d)
                  (setf (dmc11-bsel1 d) (logand v1 #xBF)))))
          (dmc-update-irq d)))

(defdevreg dmc11 bsel23 #x02 :access :ro
  :read (logior (dmc11-bsel2 d) (ash (dmc11-bsel3 d) 8))
  :write ((when (/= (logand mask #x00FF) 0)
            (let ((old2 (dmc11-bsel2 d))
                  (v2 (logand v #xFF)))
              (declare (type u32 old2 v2))
              (setf (dmc11-bsel2 d) (logior (logand old2 #x87) (logand v2 +b2-ieo+)))
              ;; Clearing RDYO acknowledges output completion
              (when (and (logbitp 7 old2) (not (logbitp 7 v2)))
                (setf (dmc11-bsel2 d) (logand (dmc11-bsel2 d) (lognot +b2-rdyo+)))
                (dmc-pop-out d))))
          (dmc-update-irq d)))

(defdevreg dmc11 port45 #x04 :place (dmc11-port45 d))
(defdevreg dmc11 port67 #x06 :place (dmc11-port67 d))

(define-device-access dmc11 :read dmc11-read :write dmc11-write
  :parts (dmc11-read-part dmc11-write-part))

(defun dmc11-tick (d)
  (declare (type dmc11 d))
  (dmc-pop-out d)
  nil)

(defun dmc11-reset (d)
  (declare (type dmc11 d))
  (dev-reset d)
  (setf (dmc11-bsel0 d) 0 (dmc11-bsel1 d) +b1-run+ (dmc11-bsel2 d) 0 (dmc11-bsel3 d) 0
        (dmc11-port45 d) 0 (dmc11-port67 d) 0 (dmc11-base-pa d) 0 (dmc11-mode d) 0
        (dmc11-rx-head d) 0 (dmc11-rx-cnt d) 0
        (dmc11-out-head d) 0 (dmc11-out-cnt d) 0)
  (dmc-update-irq d)
  nil)

;;; =============================================================================================
;;; Part 2: DUP11 / KMC11 Synchronous Bit/Byte Serial Interface
;;; =============================================================================================

(defconstant +dup-qcap+ 64)

(defstruct (dup11 (:include dev))
  (rxcsr #x1200 :type u16)               ; CTS | DCD
  (rxdbuf 0 :type u16)
  (parcsr 0 :type u16)
  (txcsr #x0080 :type u16)               ; TXDONE
  (txdbuf 0 :type u16)
  (rx-q (make-array 64 :element-type 'u16 :initial-element 0) :type (simple-array u16 (64)))
  (rx-head 0 :type u32)
  (rx-cnt 0 :type u32))

(declaim (notinline dup11-tx-hook))

(defun dup11-tx-hook (u word)
  "Called when host writes a transmit byte/flag word to TXDBUF."
  (declare (type dup11 u) (type u32 word) (ignore u word))
  nil)

(defun dup-update-irq (u)
  (declare (type dup11 u))
  (let ((rx-irq (and (logbitp 6 (dup11-rxcsr u)) (logbitp 7 (dup11-rxcsr u))))
        (tx-irq (and (logbitp 6 (dup11-txcsr u)) (logbitp 7 (dup11-txcsr u)))))
    (setf (dev-irq u) (if (or rx-irq tx-irq) 1 0)))
  nil)

(defun dup11-irq-p (u)
  (declare (type dup11 u))
  (if (/= (dev-irq u) 0) 1 0))

(defun dup11-receive-byte (u byte flags)
  "Inject received byte + status flags (SOM/EOM/CRC) into DUP11 RX queue."
  (declare (type dup11 u) (type u32 byte flags))
  (when (logbitp 4 (dup11-rxcsr u))      ; RCVEN
    (let ((w (logior (logand flags #xFF00) (logand byte #xFF))))
      (declare (type u32 w))
      (when (< (dup11-rx-cnt u) +dup-qcap+)
        (let ((tail (logand (+ (dup11-rx-head u) (dup11-rx-cnt u)) (- +dup-qcap+ 1))))
          (declare (type u32 tail))
          (setf (aref (dup11-rx-q u) tail) (logand w #xFFFF)
                (dup11-rx-cnt u) (+ (dup11-rx-cnt u) 1))))
      (setf (dup11-rxcsr u) (logior (dup11-rxcsr u) #x0080))
      (dup-update-irq u)))
  nil)

(defun dup-rxdbuf-read (u)
  (declare (type dup11 u))
  (if (= (dup11-rx-cnt u) 0)
      (dup11-rxdbuf u)
      (let* ((h (dup11-rx-head u))
             (w (aref (dup11-rx-q u) h)))
        (declare (type u32 h) (type u16 w))
        (setf (dup11-rxdbuf u) w
              (dup11-rx-head u) (logand (+ h 1) (- +dup-qcap+ 1))
              (dup11-rx-cnt u) (- (dup11-rx-cnt u) 1))
        (when (= (dup11-rx-cnt u) 0)
          (setf (dup11-rxcsr u) (logand (dup11-rxcsr u) #xFF7F)))
        (dup-update-irq u)
        w)))

(defdevice dup11 :size 8 :width 16 :order :le :lanes t :state (dup11 u :declared t)
  :rest 0)

(defdevreg dup11 rxcsr #x00 :place (dup11-rxcsr u) :reset #x1200 :keep #x0176
  :write ((dup-update-irq u)))
(defdevreg dup11 rxdbuf-parcsr #x02 :access :ro :read-acts t
  :read (dup-rxdbuf-read u)
  :write ((setf (dup11-parcsr u) (logand v #xFFFF))))
(defdevreg dup11 txcsr #x04 :place (dup11-txcsr u) :reset #x0080 :keep #x0D50
  :write ((when (logbitp 8 written) (dup11-reset u))
          (dup-update-irq u)))
(defdevreg dup11 txdbuf #x06 :place (dup11-txdbuf u)
  :write ((let ((w (dup11-txdbuf u)))
            (declare (type u32 w))
            (dup11-tx-hook u w)
            (when (/= (ldb (byte 2 11) (dup11-txcsr u)) 0) ; MAINT loopback
              (dup11-receive-byte u (logand w #xFF) (logand w #x0300)))
            (setf (dup11-txcsr u) (logior (dup11-txcsr u) #x0080))
            (dup-update-irq u))))

(define-device-access dup11 :read dup11-read :write dup11-write
  :parts (dup11-read-part dup11-write-part))

(defun dup11-tick (u)
  (declare (type dup11 u) (ignore u))
  nil)

(defun dup11-reset (u)
  (declare (type dup11 u))
  (dev-reset u)
  (dup11-registers-reset u)
  (setf (dup11-rx-head u) 0 (dup11-rx-cnt u) 0)
  (dup-update-irq u)
  nil)
