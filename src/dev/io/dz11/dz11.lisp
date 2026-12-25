;;;; dz11.lisp - DEC DZ11 / DZV11 / DZQ11 4/8-line asynchronous serial multiplexer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [SIMH] (PDP11/pdp11_dz.c), [DZ11] *(unverified)*, and [DZV11] *(unverified)*:
;;;;   00h  CSR   Control/Status (MAINT 3, CLR 4, MSE 5, RIE 6, RDONE 7 RO,
;;;;              TLINE 10:8 RO, SAE 12, SA 13 RO, TIE 14, TRDY 15 RO)
;;;;   02h  RBUF  Receive Buffer (RO, read-acts: CHAR 7:0, RXLINE 10:8, OERR 12, FERR 13, PERR 14, DVAL 15)
;;;;   02h  LPR   Line Parameter Register (WO: LINE 2:0, CHARLEN 4:3, STOP 5, PAREN 6, ODDPAR 7,
;;;;              SPEED 11:8, RXON 12)
;;;;   04h  TCR   Transmit Control Register (RW: TEN 7:0, DTR 15:8)
;;;;   06h  MSR   Modem Status Register (RO: RING 7:0, CO 15:8)
;;;;   06h  TDR   Transmit Data Register (WO: TBUF 7:0, BRK 15:8)
;;;;
;;;; 64-entry receive silo with alarm threshold at 16 entries (when SAE=1).
;;;; DEV-IRQ bits: 0 = RX IRQ (RIE & [SA if SAE else RDONE]), 1 = TX IRQ (TIE & TRDY).

(in-package :dev.io.dz11)

(defconstant +dz-max-lines+ 8)
(defconstant +dz-silo-size+ 64)
(defconstant +dz-silo-mask+ 63)
(defconstant +dz-alarm-level+ 16)
(defconstant +dz-tx-depth+ 16)

;; CSR bits
(defconstant +csr-maint+ #x0008)
(defconstant +csr-clr+   #x0010)
(defconstant +csr-mse+   #x0020)
(defconstant +csr-rie+   #x0040)
(defconstant +csr-rdone+ #x0080)
(defconstant +csr-sae+   #x1000)
(defconstant +csr-sa+    #x2000)
(defconstant +csr-tie+   #x4000)
(defconstant +csr-trdy+  #x8000)

;; RBUF bits
(defconstant +dz-err-oerr+ #x1000)
(defconstant +dz-err-ferr+ #x2000)
(defconstant +dz-err-perr+ #x4000)
(defconstant +rbuf-dval+   #x8000)

;; LPR bits
(defconstant +lpr-rxon+    #x1000)

(defstruct (dz11 (:include dev) (:conc-name dz11-))
  (lines 8 :type u32)                           ; 8 for DZ11, 4 for DZV11/DZQ11
  (csr 0 :type u16)
  (tcr 0 :type u16)
  (brk 0 :type u8)                              ; TDR[15:8] per-line break mask
  ;; Per-line LPR and modem inputs
  (lpr (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (ring 0 :type u8)                             ; MSR[7:0]
  (co 0 :type u8)                               ; MSR[15:8]
  ;; 64-entry receive silo
  (silo (make-array 64 :element-type 'u16 :initial-element 0) :type (simple-array u16 (64)))
  (silo-head 0 :type u32)
  (silo-cnt 0 :type u32)
  (silo-alarm-cnt 0 :type u32)                  ; arrivals since last RBUF read / SAE enable
  (silo-ovr 0 :type u8)
  ;; Round-robin TX scanner cursor + per-line 16-byte TX queues (8 x 16 = 128 bytes)
  (scan-pos 0 :type u32)
  (tx-buf (make-array 128 :element-type 'u8 :initial-element 0) :type (simple-array u8 (128)))
  (tx-head (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (tx-cnt (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (ticks 0 :type u64))

(defun dz11-line-mask (d)
  (declare (type dz11 d))
  (if (<= (dz11-lines d) 4) #x0F #xFF))

(defun dz11-silo-count (d)
  (declare (type dz11 d))
  (dz11-silo-cnt d))

(defun dz11-refresh-irq (d)
  (declare (type dz11 d))
  (let* ((csr (dz11-csr d))
         (rx-rdy (if (/= (logand csr +csr-sae+) 0)
                     (/= (logand csr +csr-sa+) 0)
                     (/= (logand csr +csr-rdone+) 0)))
         (rx-irq (and (/= (logand csr +csr-rie+) 0) rx-rdy))
         (tx-irq (and (/= (logand csr +csr-tie+) 0) (/= (logand csr +csr-trdy+) 0))))
    (declare (type u16 csr))
    (setf (dev-irq d) (logior (if rx-irq 1 0) (if tx-irq 2 0))))
  nil)

(defun dz11-scan (d)
  "Advance round-robin TX scanner when MSE=1; latch TLINE and TRDY if an enabled line is ready."
  (declare (type dz11 d))
  (let ((csr (dz11-csr d)))
    (declare (type u16 csr))
    (if (= (logand csr +csr-mse+) 0)
        (setf (dz11-csr d) (logand csr (logxor #xFFFF +csr-trdy+)))
        (let* ((n (dz11-lines d))
               (ten (logand (dz11-tcr d) (dz11-line-mask d)))
               (found 0)
               (picked 0))
          (declare (type u32 n ten found picked))
          (when (= (logand csr +csr-trdy+) 0)
            (dotimes (k n)
              (let ((line (mod (+ (dz11-scan-pos d) k) n)))
                (declare (type u32 line))
                (when (and (= found 0) (logbitp line ten)
                           (< (aref (dz11-tx-cnt d) line) +dz-tx-depth+))
                  (setq found 1 picked line)
                  (setf (dz11-scan-pos d) (mod (+ line 1) n)))))
            (when (/= found 0)
              (setf (dz11-csr d)
                    (wrap 16 (logior (logand csr #xF8FF) (ash picked 8) +csr-trdy+))))))))
  (dz11-refresh-irq d)
  nil)

(defun dz11-set-lines (d count)
  "Configure line count: 4 (DZV11/DZQ11) or 8 (DZ11)."
  (declare (type dz11 d) (type u32 count))
  (setf (dz11-lines d) (if (<= count 4) 4 8))
  nil)

(defun dz11-set-modem (d line cd ri)
  "Drive Carrier Detect (CD) and Ring Indicator (RI) for LINE."
  (declare (type dz11 d) (type u32 line cd ri))
  (when (< line (dz11-lines d))
    (let ((bit (ash 1 line)))
      (declare (type u32 bit))
      (setf (dz11-co d) (wrap 8 (if (/= cd 0) (logior (dz11-co d) bit)
                                    (logand (dz11-co d) (logxor #xFF bit))))
            (dz11-ring d) (wrap 8 (if (/= ri 0) (logior (dz11-ring d) bit)
                                      (logand (dz11-ring d) (logxor #xFF bit)))))))
  nil)

(defun dz11-receive (d line byte err-flags)
  "Push BYTE from LINE into 64-entry receive silo -> 1 accepted, 0 rejected/overrun."
  (declare (type dz11 d) (type u32 line byte err-flags))
  (if (or (>= line (dz11-lines d))
          (= (logand (aref (dz11-lpr d) line) +lpr-rxon+) 0))
      0
      (if (>= (dz11-silo-cnt d) +dz-silo-size+)
          (progn
            (setf (dz11-silo-ovr d) 1)
            0)
          (let* ((errs (logand err-flags (logior +dz-err-oerr+ +dz-err-ferr+ +dz-err-perr+)))
                 (errs (if (/= (dz11-silo-ovr d) 0) (logior errs +dz-err-oerr+) errs))
                 (tail (logand (+ (dz11-silo-head d) (dz11-silo-cnt d)) +dz-silo-mask+))
                 (word (logior (logand byte #xFF) (ash (logand line 7) 8) errs +rbuf-dval+)))
            (declare (type u32 errs tail word))
            (setf (dz11-silo-ovr d) 0
                  (aref (dz11-silo d) tail) (wrap 16 word)
                  (dz11-silo-cnt d) (+ (dz11-silo-cnt d) 1)
                  (dz11-silo-alarm-cnt d) (+ (dz11-silo-alarm-cnt d) 1)
                  (dz11-csr d) (logior (dz11-csr d) +csr-rdone+))
            (when (and (/= (logand (dz11-csr d) +csr-sae+) 0)
                       (>= (dz11-silo-alarm-cnt d) +dz-alarm-level+))
              (setf (dz11-csr d) (logior (dz11-csr d) +csr-sa+)))
            (dz11-refresh-irq d)
            1))))

(defun dz11-rbuf-read (d)
  (declare (type dz11 d))
  (setf (dz11-silo-alarm-cnt d) 0
        (dz11-csr d) (logand (dz11-csr d) (logxor #xFFFF +csr-sa+)))
  (if (= (dz11-silo-cnt d) 0)
      (progn
        (setf (dz11-csr d) (logand (dz11-csr d) (logxor #xFFFF +csr-rdone+)))
        (dz11-refresh-irq d)
        0)
      (let ((w (aref (dz11-silo d) (dz11-silo-head d))))
        (declare (type u16 w))
        (setf (dz11-silo-head d) (logand (+ (dz11-silo-head d) 1) +dz-silo-mask+)
              (dz11-silo-cnt d) (- (dz11-silo-cnt d) 1))
        (when (= (dz11-silo-cnt d) 0)
          (setf (dz11-csr d) (logand (dz11-csr d) (logxor #xFFFF +csr-rdone+))))
        (dz11-refresh-irq d)
        w)))

(defun dz11-take-tx (d line)
  "Pop oldest transmitted byte on LINE -> byte + 256, or 0 when empty."
  (declare (type dz11 d) (type u32 line))
  (if (or (>= line (dz11-lines d)) (= (aref (dz11-tx-cnt d) line) 0))
      0
      (let* ((head (aref (dz11-tx-head d) line))
             (b (aref (dz11-tx-buf d) (+ (* line +dz-tx-depth+) head))))
        (declare (type u32 head) (type u8 b))
        (setf (aref (dz11-tx-head d) line) (logand (+ head 1) 15)
              (aref (dz11-tx-cnt d) line) (- (aref (dz11-tx-cnt d) line) 1))
        (dz11-scan d)
        (+ b 256))))

(defun dz11-master-clear (d)
  (declare (type dz11 d))
  (setf (dz11-csr d) 0
        (dz11-tcr d) 0
        (dz11-brk d) 0
        (dz11-silo-head d) 0
        (dz11-silo-cnt d) 0
        (dz11-silo-alarm-cnt d) 0
        (dz11-silo-ovr d) 0
        (dz11-scan-pos d) 0)
  (dotimes (i +dz-max-lines+)
    (setf (aref (dz11-lpr d) i) 0
          (aref (dz11-tx-head d) i) 0
          (aref (dz11-tx-cnt d) i) 0))
  (dz11-refresh-irq d)
  nil)

(defun dz11-csr-write (d written)
  (declare (type dz11 d) (type u16 written))
  (if (/= (logand written +csr-clr+) 0)
      (dz11-master-clear d)
      (progn
        (when (= (logand (dz11-csr d) +csr-sae+) 0)
          (setf (dz11-csr d) (logand (dz11-csr d) (logxor #xFFFF +csr-sa+))
                (dz11-silo-alarm-cnt d) 0))
        (dz11-scan d)))
  nil)

(defun dz11-lpr-write (d written)
  (declare (type dz11 d) (type u16 written))
  (let ((line (logand written 7)))
    (declare (type u32 line))
    (when (< line (dz11-lines d))
      (setf (aref (dz11-lpr d) line) (logand written #x1FFF))))
  nil)

(defun dz11-msr-read (d)
  (declare (type dz11 d))
  (let ((lmask (dz11-line-mask d)))
    (declare (type u32 lmask))
    (if (/= (logand (dz11-csr d) +csr-maint+) 0)
        ;; Maintenance loopback reflects TCR DTR (15:8) onto CO (15:8) and RING (7:0)
        (let ((dtr (logand (ldb (byte 8 8) (dz11-tcr d)) lmask)))
          (declare (type u32 dtr))
          (wrap 16 (logior dtr (ash dtr 8))))
        (wrap 16 (logior (logand (dz11-ring d) lmask)
                         (ash (logand (dz11-co d) lmask) 8))))))

(defun dz11-tdr-write (d written mask)
  (declare (type dz11 d) (type u16 written mask))
  ;; High byte updates per-line break mask
  (when (/= (logand mask #xFF00) 0)
    (setf (dz11-brk d) (wrap 8 (logand (ldb (byte 8 8) written) (dz11-line-mask d)))))
  ;; Low byte transmits character on currently selected TLINE
  (when (/= (logand mask #x00FF) 0)
    (let ((line (ldb (byte 3 8) (dz11-csr d)))
          (b (logand written #xFF)))
      (declare (type u32 line b))
      (when (< line (dz11-lines d))
        (if (/= (logand (dz11-csr d) +csr-maint+) 0)
            (dz11-receive d line b (if (logbitp line (dz11-brk d)) +dz-err-ferr+ 0))
            (when (< (aref (dz11-tx-cnt d) line) +dz-tx-depth+)
              (let ((tail (logand (+ (aref (dz11-tx-head d) line) (aref (dz11-tx-cnt d) line)) 15)))
                (declare (type u32 tail))
                (setf (aref (dz11-tx-buf d) (+ (* line +dz-tx-depth+) tail)) (wrap 8 b)
                      (aref (dz11-tx-cnt d) line) (+ (aref (dz11-tx-cnt d) line) 1))))))
      (setf (dz11-csr d) (logand (dz11-csr d) (logxor #xFFFF +csr-trdy+)))
      (dz11-scan d)))
  nil)

(defdevice dz11 :size 8 :width 16 :order :le :lanes t :state (dz11 d :declared t) :rest 0)

(defdevreg dz11 csr  #x00
  :fields ((maint 3 1) (mse 5 1) (rie 6 1) (rdone 7 1 :ro) (tline 8 3 :ro)
           (sae 12 1) (sa 13 1 :ro) (tie 14 1) (trdy 15 1 :ro))
  :write ((dz11-csr-write d written)))
(defdevreg dz11 rbuf #x02 :access :ro :read (dz11-rbuf-read d) :read-acts t)
(defdevreg dz11 lpr  #x02 :access :wo :keep 0 :write ((dz11-lpr-write d written)))
(defdevreg dz11 tcr  #x04 :write ((dz11-scan d)))
(defdevreg dz11 msr  #x06 :access :ro :read (dz11-msr-read d))
(defdevreg dz11 tdr  #x06 :access :wo :keep 0 :write ((dz11-tdr-write d written mask)))

(define-device-access dz11)

(defun dz11-reset (d)
  (declare (type dz11 d))
  (dev-reset d)
  (dz11-registers-reset d)
  (dz11-master-clear d)
  (setf (dz11-ring d) 0 (dz11-co d) 0 (dz11-ticks d) 0)
  nil)

(defun dz11-tick (d cycles)
  (declare (type dz11 d) (type u32 cycles))
  (setf (dz11-ticks d) (wrap 64 (+ (dz11-ticks d) cycles)))
  (dz11-scan d)
  nil)

(defun dz11-rx-irq-p (d) (declare (type dz11 d)) (logbitp 0 (dev-irq d)))
(defun dz11-tx-irq-p (d) (declare (type dz11 d)) (logbitp 1 (dev-irq d)))
(defun dz11-irq-p (d)    (declare (type dz11 d)) (/= (dev-irq d) 0))
