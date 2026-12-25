;;;; dl11.lisp - DEC DL11 / KL11 / DLV11 asynchronous serial console & line interface.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [SIMH] (PDP11/pdp11_stddev.c, PDP11/pdp11_dl.c), [DL11] *(unverified)*,
;;;; and [PDP11PER] *(unverified)*:
;;;;   00h  RCSR  Receiver Status (RDR-ENB 0, DTR 1, RTS 2, SEC-TX 3, DIE 5, RIE 6, DONE 7 RO,
;;;;              SEC-RX 10 RO, RCVR-ACT 11 RO, CD 12 RO, CTS 13 RO, RI 14 RO, DS-CHG 15 RO)
;;;;   02h  RBUF  Receiver Data Buffer (RO, read-acts: DATA 7:0, PERR 12, FERR 13, OVR 14, ERR 15)
;;;;   04h  XCSR  Transmitter Status (BRK 0, MAINT 2, XIE 6, RDY 7 RO; reset 0080h)
;;;;   06h  XBUF  Transmitter Data Buffer (WO: DATA 7:0; loops back to RX in MAINT mode)
;;;;
;;;; DEV-IRQ bits: 0 = RX IRQ (RIE & DONE), 1 = TX IRQ (XIE & RDY), 2 = Dataset IRQ (DIE & DS-CHG).

(in-package :dev.io.dl11)

(defconstant +dl-fifo-size+ 64)
(defconstant +dl-fifo-mask+ 63)

;; RCSR bits
(defconstant +rcsr-die+    #x0020)
(defconstant +rcsr-rie+    #x0040)
(defconstant +rcsr-done+   #x0080)
(defconstant +rcsr-cd+     #x1000)
(defconstant +rcsr-cts+    #x2000)
(defconstant +rcsr-ri+     #x4000)
(defconstant +rcsr-ds-chg+ #x8000)

;; RBUF error bits
(defconstant +dl-err-perr+ #x1000)
(defconstant +dl-err-ferr+ #x2000)
(defconstant +dl-err-ovr+  #x4000)
(defconstant +dl-err-any+  #x8000)

;; XCSR bits
(defconstant +xcsr-brk+    #x0001)
(defconstant +xcsr-maint+  #x0004)
(defconstant +xcsr-xie+    #x0040)
(defconstant +xcsr-rdy+    #x0080)

(defstruct (dl11 (:include dev) (:conc-name dl11-))
  (rcsr 0 :type u16)
  (rbuf 0 :type u16)
  (xcsr +xcsr-rdy+ :type u16)
  ;; 64-entry RX ring (16-bit entries: data 7:0, error bits 15:12) and TX ring (8-bit bytes)
  (rx-buf (make-array 64 :element-type 'u16 :initial-element 0) :type (simple-array u16 (64)))
  (rx-head 0 :type u32)
  (rx-cnt 0 :type u32)
  (rx-overrun 0 :type u8)
  (tx-buf (make-array 64 :element-type 'u8 :initial-element 0) :type (simple-array u8 (64)))
  (tx-head 0 :type u32)
  (tx-cnt 0 :type u32)
  ;; Optional transmit completion delay (0 = immediate ready on XBUF write)
  (tx-delay 0 :type u32)
  (tx-timer 0 :type u32)
  (chars-sent 0 :type u64)
  (chars-recv 0 :type u64))

(defun dl11-refresh-irq (d)
  (declare (type dl11 d))
  (let ((irq 0))
    (declare (type u32 irq))
    (when (and (/= (logand (dl11-rcsr d) +rcsr-rie+) 0)
               (/= (logand (dl11-rcsr d) +rcsr-done+) 0))
      (setq irq (logior irq 1)))
    (when (and (/= (logand (dl11-xcsr d) +xcsr-xie+) 0)
               (/= (logand (dl11-xcsr d) +xcsr-rdy+) 0))
      (setq irq (logior irq 2)))
    (when (and (/= (logand (dl11-rcsr d) +rcsr-die+) 0)
               (/= (logand (dl11-rcsr d) +rcsr-ds-chg+) 0))
      (setq irq (logior irq 4)))
    (setf (dev-irq d) irq))
  nil)

(defun dl11-rx-count (d) (declare (type dl11 d)) (dl11-rx-cnt d))
(defun dl11-tx-count (d) (declare (type dl11 d)) (dl11-tx-cnt d))

(defun dl11-set-tx-delay (d cycles)
  (declare (type dl11 d) (type u32 cycles))
  (setf (dl11-tx-delay d) cycles)
  nil)

(defun dl11-set-modem (d cd cts ri)
  "Update modem input lines CD, CTS, RI (0 or 1); latch DS-CHG if any state changes."
  (declare (type dl11 d) (type u32 cd cts ri))
  (let* ((old (dl11-rcsr d))
         (bits (logior (if (/= cd 0) +rcsr-cd+ 0)
                       (if (/= cts 0) +rcsr-cts+ 0)
                       (if (/= ri 0) +rcsr-ri+ 0)))
         (prev (logand old (logior +rcsr-cd+ +rcsr-cts+ +rcsr-ri+)))
         (chg (if (/= bits prev) +rcsr-ds-chg+ 0)))
    (declare (type u16 old bits prev chg))
    (setf (dl11-rcsr d)
          (wrap 16 (logior (logand old (logxor #xFFFF (logior +rcsr-cd+ +rcsr-cts+ +rcsr-ri+)))
                           bits chg)))
    (dl11-refresh-irq d))
  nil)

(defun dl11-receive (d byte err-flags)
  "Push received BYTE with optional RBUF error bits (PERR/FERR/OVR) -> 1 accepted, 0 overrun."
  (declare (type dl11 d) (type u32 byte err-flags))
  (let ((errs (logand err-flags (logior +dl-err-perr+ +dl-err-ferr+ +dl-err-ovr+))))
    (declare (type u32 errs))
    (when (/= (dl11-rx-overrun d) 0)
      (setq errs (logior errs +dl-err-ovr+))
      (setf (dl11-rx-overrun d) 0))
    (if (>= (dl11-rx-cnt d) +dl-fifo-size+)
        (progn
          (setf (dl11-rx-overrun d) 1)
          0)
        (let* ((tail (logand (+ (dl11-rx-head d) (dl11-rx-cnt d)) +dl-fifo-mask+))
               (word (logior (logand byte #xFF) errs (if (/= errs 0) +dl-err-any+ 0))))
          (declare (type u32 tail word))
          (setf (aref (dl11-rx-buf d) tail) (wrap 16 word)
                (dl11-rx-cnt d) (+ (dl11-rx-cnt d) 1)
                (dl11-chars-recv d) (+ (dl11-chars-recv d) 1)
                (dl11-rcsr d) (logior (dl11-rcsr d) +rcsr-done+))
          (dl11-refresh-irq d)
          1))))

(defun dl11-receive-break (d)
  "Inject a serial break condition (NUL byte with FERR + ERR set)."
  (declare (type dl11 d))
  (dl11-receive d 0 +dl-err-ferr+))

(defun dl11-rbuf-read (d)
  (declare (type dl11 d))
  (if (= (dl11-rx-cnt d) 0)
      (dl11-rbuf d)
      (let ((w (aref (dl11-rx-buf d) (dl11-rx-head d))))
        (declare (type u16 w))
        (setf (dl11-rx-head d) (logand (+ (dl11-rx-head d) 1) +dl-fifo-mask+)
              (dl11-rx-cnt d) (- (dl11-rx-cnt d) 1)
              (dl11-rbuf d) w)
        (when (= (dl11-rx-cnt d) 0)
          (setf (dl11-rcsr d) (logand (dl11-rcsr d) (logxor #xFFFF +rcsr-done+))))
        (dl11-refresh-irq d)
        w)))

(defun dl11-take-tx (d)
  "Pop oldest transmitted byte from TX FIFO -> byte + 256, or 0 when empty."
  (declare (type dl11 d))
  (if (= (dl11-tx-cnt d) 0)
      0
      (let ((b (aref (dl11-tx-buf d) (dl11-tx-head d))))
        (declare (type u8 b))
        (setf (dl11-tx-head d) (logand (+ (dl11-tx-head d) 1) +dl-fifo-mask+)
              (dl11-tx-cnt d) (- (dl11-tx-cnt d) 1))
        (+ b 256))))

(defun dl11-xbuf-write (d written)
  (declare (type dl11 d) (type u16 written))
  (let ((b (logand written #xFF))
        (xcsr (dl11-xcsr d)))
    (declare (type u32 b) (type u16 xcsr))
    (cond
      ((/= (logand xcsr +xcsr-maint+) 0)
       ;; Maintenance loopback feeds TX back into RX (with framing error if BRK set)
       (if (/= (logand xcsr +xcsr-brk+) 0)
           (dl11-receive d 0 +dl-err-ferr+)
           (dl11-receive d b 0)))
      ((< (dl11-tx-cnt d) +dl-fifo-size+)
       (let ((tail (logand (+ (dl11-tx-head d) (dl11-tx-cnt d)) +dl-fifo-mask+)))
         (declare (type u32 tail))
         (setf (aref (dl11-tx-buf d) tail) (wrap 8 b)
               (dl11-tx-cnt d) (+ (dl11-tx-cnt d) 1)
               (dl11-chars-sent d) (+ (dl11-chars-sent d) 1)))))
    (if (= (dl11-tx-delay d) 0)
        (setf (dl11-xcsr d) (logior (dl11-xcsr d) +xcsr-rdy+))
        (setf (dl11-xcsr d) (logand (dl11-xcsr d) (logxor #xFFFF +xcsr-rdy+))
              (dl11-tx-timer d) (dl11-tx-delay d)))
    (dl11-refresh-irq d))
  nil)

(defun dl11-rcsr-read (d)
  (declare (type dl11 d))
  (let ((v (dl11-rcsr d)))
    (declare (type u16 v))
    ;; Reading RCSR clears latched DS-CHG bit
    (when (/= (logand v +rcsr-ds-chg+) 0)
      (setf (dl11-rcsr d) (logand v (logxor #xFFFF +rcsr-ds-chg+)))
      (dl11-refresh-irq d))
    v))

(defdevice dl11 :size 8 :width 16 :order :le :lanes t :state (dl11 d :declared t) :rest 0)

(defdevreg dl11 rcsr #x00
  :fields ((rdr-enb 0 1) (dtr 1 1) (rts 2 1) (sec-tx 3 1) (die 5 1) (rie 6 1)
           (done 7 1 :ro) (sec-rx 10 1 :ro) (rcvr-act 11 1 :ro)
           (cd 12 1 :ro) (cts 13 1 :ro) (ri 14 1 :ro) (ds-chg 15 1 :ro))
  :read (dl11-rcsr-read d) :read-acts t
  :write ((dl11-refresh-irq d)))
(defdevreg dl11 rbuf #x02 :access :ro :read (dl11-rbuf-read d) :read-acts t)
(defdevreg dl11 xcsr #x04 :reset #x0080
  :fields ((brk 0 1) (maint 2 1) (xie 6 1) (rdy 7 1 :ro))
  :write ((dl11-refresh-irq d)))
(defdevreg dl11 xbuf #x06 :access :wo :keep 0 :write ((dl11-xbuf-write d written)))

(define-device-access dl11)

(defun dl11-reset (d)
  (declare (type dl11 d))
  (dev-reset d)
  (dl11-registers-reset d)
  (setf (dl11-rbuf d) 0
        (dl11-rx-head d) 0 (dl11-rx-cnt d) 0 (dl11-rx-overrun d) 0
        (dl11-tx-head d) 0 (dl11-tx-cnt d) 0
        (dl11-tx-timer d) 0)
  (dl11-refresh-irq d)
  nil)

(defun dl11-tick (d cycles)
  (declare (type dl11 d) (type u32 cycles))
  (when (and (> (dl11-tx-timer d) 0) (> cycles 0))
    (if (> (dl11-tx-timer d) cycles)
        (setf (dl11-tx-timer d) (- (dl11-tx-timer d) cycles))
        (progn
          (setf (dl11-tx-timer d) 0
                (dl11-xcsr d) (logior (dl11-xcsr d) +xcsr-rdy+))
          (dl11-refresh-irq d))))
  nil)

(defun dl11-rx-irq-p (d) (declare (type dl11 d)) (logbitp 0 (dev-irq d)))
(defun dl11-tx-irq-p (d) (declare (type dl11 d)) (logbitp 1 (dev-irq d)))
(defun dl11-irq-p (d)    (declare (type dl11 d)) (/= (dev-irq d) 0))
