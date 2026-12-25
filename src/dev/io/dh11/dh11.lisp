;;;; dh11.lisp - DEC DH11 / DHU11 / DHV11 / VH11 8/16-line DMA asynchronous serial multiplexer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [SIMH] (PDP11/pdp11_vh.c), [DHU11] *(unverified)*, and [DHV11] *(unverified)*:
;;;;   00h  SCR     Control/Status (LINE 3:0, SKIP 4, MRESET 5, RIE 6, RDA 7 RO,
;;;;                TXLINE 11:8 RO, TXDMAERR 12 RO, DIAGFAIL 13 RO, TIE 14, TXACT 15 RO)
;;;;   02h  RBUF    Receive Buffer (RO, read-acts: DATA 7:0, LINE 11:8, PE 12, FE 13, OE 14, DVAL 15;
;;;;                diagnostic record has bits 14:12 = 111b)
;;;;   02h  TXCHAR  Programmed I/O TX Character (WO: DATA 7:0, TXDATA-VALID 15)
;;;;   04h  LPR     Line Parameter Register (RW per SCR.LINE)
;;;;   06h  STAT    Line Status Register (RO per SCR.LINE: CTS 7, DHU 8, DCD 12, RI 14, DSR 15)
;;;;   08h  LCTRL   Line Control Register (RW per SCR.LINE: TXABORT 0, RXENA 2, BREAK 3,
;;;;                MAINT 4, FORCE-XOFF 5, OAUTO 6, IAUTO 7, LINK 8, DTR 9, RTS 12)
;;;;   0Ah  BAR1    DMA Buffer Address Low 16 bits (RW per SCR.LINE)
;;;;   0Ch  BAR2    DMA Buffer Address High 5:0 + TXENA 7 + TXSTART 15 (RW per SCR.LINE)
;;;;   0Eh  BCR     DMA Buffer Byte Count (RW per SCR.LINE)
;;;;
;;;; DEV-IRQ bits: 0 = RX IRQ (RIE & RDA), 1 = TX IRQ (TIE & TXACT).

(in-package :dev.io.dh11)

(defconstant +dh-max-lines+ 16)
(defconstant +dh-silo-size+ 256)
(defconstant +dh-silo-mask+ 255)
(defconstant +dh-tx-depth+  32)

;; SCR bits
(defconstant +scr-skip+   #x0010)
(defconstant +scr-mreset+ #x0020)
(defconstant +scr-rie+    #x0040)
(defconstant +scr-rda+    #x0080)
(defconstant +scr-tie+    #x4000)
(defconstant +scr-txact+  #x8000)

;; RBUF bits & diagnostic codes ([SIMH] pdp11_vh.c, [DHU11] *(unverified)*)
(defconstant +dh-err-pe+   #x1000)
(defconstant +dh-err-fe+   #x2000)
(defconstant +dh-err-oe+   #x4000)
(defconstant +rbuf-dval+   #x8000)
(defconstant +dh-diag-ok+   #x7001)             ; self-test passed (bits 14:12=111, code 01)
(defconstant +dh-diag-skip+ #x7003)             ; self-test skipped

;; LCTRL bits
(defconstant +lctrl-txabort+ #x0001)
(defconstant +lctrl-rxena+   #x0004)
(defconstant +lctrl-break+   #x0008)
(defconstant +lctrl-maint+   #x0010)

;; STAT bits
(defconstant +stat-cts+ #x0080)
(defconstant +stat-dhu+ #x0100)
(defconstant +stat-dcd+ #x1000)
(defconstant +stat-ri+  #x4000)
(defconstant +stat-dsr+ #x8000)

;; BAR2 bits
(defconstant +bar2-txena+   #x0080)
(defconstant +bar2-txstart+ #x8000)

(defstruct (dh11 (:include dev) (:conc-name dh11-))
  (lines 16 :type u32)                          ; 16 for DH11/DHU11, 8 for DHV11/VH11
  (scr 0 :type u16)
  ;; Per-line registers (16 lines max)
  (lpr (make-array 16 :element-type 'u16 :initial-element 0) :type (simple-array u16 (16)))
  (stat (make-array 16 :element-type 'u16 :initial-element #x9180) :type (simple-array u16 (16)))
  (lctrl (make-array 16 :element-type 'u16 :initial-element 0) :type (simple-array u16 (16)))
  (bar1 (make-array 16 :element-type 'u16 :initial-element 0) :type (simple-array u16 (16)))
  (bar2 (make-array 16 :element-type 'u16 :initial-element 0) :type (simple-array u16 (16)))
  (bcr (make-array 16 :element-type 'u16 :initial-element 0) :type (simple-array u16 (16)))
  ;; 256-entry RX silo
  (silo (make-array 256 :element-type 'u16 :initial-element 0) :type (simple-array u16 (256)))
  (silo-head 0 :type u32)
  (silo-cnt 0 :type u32)
  (silo-ovr 0 :type u8)
  ;; Per-line 32-byte TX queues (16 x 32 = 512 bytes)
  (tx-buf (make-array 512 :element-type 'u8 :initial-element 0) :type (simple-array u8 (512)))
  (tx-head (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (tx-cnt (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (ticks 0 :type u64))

(defun dh11-selected-line (d)
  (declare (type dh11 d))
  (let ((ln (logand (dh11-scr d) #x0F)))
    (declare (type u32 ln))
    (if (< ln (dh11-lines d)) ln (logand ln 7))))

(defun dh11-silo-count (d) (declare (type dh11 d)) (dh11-silo-cnt d))

(defun dh11-refresh-irq (d)
  (declare (type dh11 d))
  (let* ((scr (dh11-scr d))
         (rx-irq (and (/= (logand scr +scr-rie+) 0) (/= (logand scr +scr-rda+) 0)))
         (tx-irq (and (/= (logand scr +scr-tie+) 0) (/= (logand scr +scr-txact+) 0))))
    (declare (type u16 scr))
    (setf (dev-irq d) (logior (if rx-irq 1 0) (if tx-irq 2 0))))
  nil)

(defun dh11-silo-push (d word)
  (declare (type dh11 d) (type u16 word))
  (if (>= (dh11-silo-cnt d) +dh-silo-size+)
      (progn
        (setf (dh11-silo-ovr d) 1)
        0)
      (let ((tail (logand (+ (dh11-silo-head d) (dh11-silo-cnt d)) +dh-silo-mask+)))
        (declare (type u32 tail))
        (setf (aref (dh11-silo d) tail) word
              (dh11-silo-cnt d) (+ (dh11-silo-cnt d) 1)
              (dh11-scr d) (logior (dh11-scr d) +scr-rda+))
        (dh11-refresh-irq d)
        1)))

(defun dh11-set-lines (d count)
  "Configure line count: 8 (DHV11/VH11) or 16 (DH11/DHU11)."
  (declare (type dh11 d) (type u32 count))
  (setf (dh11-lines d) (if (<= count 8) 8 16))
  (dotimes (i +dh-max-lines+)
    (let ((st (logand (aref (dh11-stat d) i) (logxor #xFFFF +stat-dhu+))))
      (declare (type u16 st))
      (setf (aref (dh11-stat d) i) (if (> (dh11-lines d) 8) (logior st +stat-dhu+) st))))
  nil)

(defun dh11-set-modem (d line cts dcd ri dsr)
  (declare (type dh11 d) (type u32 line cts dcd ri dsr))
  (when (< line (dh11-lines d))
    (let ((dhu (if (> (dh11-lines d) 8) +stat-dhu+ 0)))
      (declare (type u16 dhu))
      (setf (aref (dh11-stat d) line)
            (wrap 16 (logior dhu
                             (if (/= cts 0) +stat-cts+ 0)
                             (if (/= dcd 0) +stat-dcd+ 0)
                             (if (/= ri 0) +stat-ri+ 0)
                             (if (/= dsr 0) +stat-dsr+ 0))))))
  nil)

(defun dh11-receive (d line byte err-flags)
  "Push received BYTE on LINE into 256-entry RX silo -> 1 accepted, 0 rejected/overrun."
  (declare (type dh11 d) (type u32 line byte err-flags))
  (if (or (>= line (dh11-lines d))
          (= (logand (aref (dh11-lctrl d) line) +lctrl-rxena+) 0))
      0
      (let* ((errs (logand err-flags (logior +dh-err-pe+ +dh-err-fe+ +dh-err-oe+)))
             (errs (if (/= (dh11-silo-ovr d) 0) (logior errs +dh-err-oe+) errs))
             (word (wrap 16 (logior (logand byte #xFF) (ash (logand line #x0F) 8) errs +rbuf-dval+))))
        (declare (type u32 errs) (type u16 word))
        (setf (dh11-silo-ovr d) 0)
        (dh11-silo-push d word))))

(defun dh11-tx-emit (d line byte)
  "Emit BYTE on LINE (loop back to RX silo if LCTRL.MAINT set, else enqueue to TX ring)."
  (declare (type dh11 d) (type u32 line byte))
  (if (/= (logand (aref (dh11-lctrl d) line) +lctrl-maint+) 0)
      (let ((err (if (/= (logand (aref (dh11-lctrl d) line) +lctrl-break+) 0) +dh-err-fe+ 0)))
        (declare (type u32 err))
        (dh11-silo-push d (wrap 16 (logior (logand byte #xFF) (ash (logand line #x0F) 8) err +rbuf-dval+))))
      (when (< (aref (dh11-tx-cnt d) line) +dh-tx-depth+)
        (let ((tail (logand (+ (aref (dh11-tx-head d) line) (aref (dh11-tx-cnt d) line)) 31)))
          (declare (type u32 tail))
          (setf (aref (dh11-tx-buf d) (+ (* line +dh-tx-depth+) tail)) (wrap 8 (logand byte #xFF))
                (aref (dh11-tx-cnt d) line) (+ (aref (dh11-tx-cnt d) line) 1)))))
  nil)

(defun dh11-take-tx (d line)
  "Pop oldest transmitted byte on LINE -> byte + 256, or 0 when empty."
  (declare (type dh11 d) (type u32 line))
  (if (or (>= line (dh11-lines d)) (= (aref (dh11-tx-cnt d) line) 0))
      0
      (let* ((head (aref (dh11-tx-head d) line))
             (b (aref (dh11-tx-buf d) (+ (* line +dh-tx-depth+) head))))
        (declare (type u32 head) (type u8 b))
        (setf (aref (dh11-tx-head d) line) (logand (+ head 1) 31)
              (aref (dh11-tx-cnt d) line) (- (aref (dh11-tx-cnt d) line) 1))
        (+ b 256))))

(defun dh11-dma-step (d line max-bytes)
  "Run up to MAX-BYTES of active DMA transmit on LINE from guest physical memory -> bytes moved."
  (declare (type dh11 d) (type u32 line max-bytes))
  (let ((moved 0))
    (declare (type u32 moved))
    (when (< line (dh11-lines d))
      (let ((b2 (aref (dh11-bar2 d) line)))
        (declare (type u16 b2))
        (when (and (/= (logand b2 +bar2-txstart+) 0)
                   (/= (logand b2 +bar2-txena+) 0))
          (let ((cnt (aref (dh11-bcr d) line))
                (addr (logior (aref (dh11-bar1 d) line) (ash (logand b2 #x3F) 16))))
            (declare (type u32 cnt addr))
            (loop while (and (> cnt 0) (< moved max-bytes)) do
              (let ((b (dev-dma-read8 addr)))
                (declare (type u8 b))
                (dh11-tx-emit d line b)
                (setq addr (logand (+ addr 1) #x3FFFFF)
                      cnt (- cnt 1)
                      moved (+ moved 1))))
            (setf (aref (dh11-bar1 d) line) (wrap 16 (logand addr #xFFFF))
                  (aref (dh11-bar2 d) line) (wrap 16 (logior (logand b2 #xFFC0) (ldb (byte 6 16) addr)))
                  (aref (dh11-bcr d) line) (wrap 16 cnt))
            (when (= cnt 0)
              ;; DMA descriptor complete: clear TXSTART, latch TXLINE and TXACT, assert TX IRQ
              (setf (aref (dh11-bar2 d) line) (logand (aref (dh11-bar2 d) line) (logxor #xFFFF +bar2-txstart+))
                    (dh11-scr d) (wrap 16 (logior (logand (dh11-scr d) #xF0FF) (ash (logand line #x0F) 8) +scr-txact+)))
              (dh11-refresh-irq d))))))
    moved))

;;; ---- Register handlers --------------------------------------------------------------------

(defun dh11-master-reset (d skip)
  "Run DHU11/DHV11 master reset and push self-test diagnostic status into RX silo."
  (declare (type dh11 d) (type u32 skip))
  (setf (dh11-scr d) 0
        (dh11-silo-head d) 0
        (dh11-silo-cnt d) 0
        (dh11-silo-ovr d) 0)
  (dotimes (i +dh-max-lines+)
    (setf (aref (dh11-lpr d) i) 0
          (aref (dh11-lctrl d) i) 0
          (aref (dh11-bar1 d) i) 0
          (aref (dh11-bar2 d) i) 0
          (aref (dh11-bcr d) i) 0
          (aref (dh11-tx-head d) i) 0
          (aref (dh11-tx-cnt d) i) 0))
  ;; Push self-test completion code into RX silo (OS probes read RBUF after MRESET)
  (dh11-silo-push d (if (/= skip 0) +dh-diag-skip+ +dh-diag-ok+))
  nil)

(defun dh11-scr-read (d)
  (declare (type dh11 d))
  (let ((v (dh11-scr d)))
    (declare (type u16 v))
    ;; Reading SCR clears latched TXACT (per DHU11/DHV11 spec)
    (when (/= (logand v +scr-txact+) 0)
      (setf (dh11-scr d) (logand v (logxor #xFFFF +scr-txact+)))
      (dh11-refresh-irq d))
    v))

(defun dh11-scr-write (d written)
  (declare (type dh11 d) (type u16 written))
  (if (/= (logand written +scr-mreset+) 0)
      (dh11-master-reset d (if (/= (logand written +scr-skip+) 0) 1 0))
      (dh11-refresh-irq d))
  nil)

(defun dh11-rbuf-read (d)
  (declare (type dh11 d))
  (if (= (dh11-silo-cnt d) 0)
      (progn
        (setf (dh11-scr d) (logand (dh11-scr d) (logxor #xFFFF +scr-rda+)))
        (dh11-refresh-irq d)
        0)
      (let ((w (aref (dh11-silo d) (dh11-silo-head d))))
        (declare (type u16 w))
        (setf (dh11-silo-head d) (logand (+ (dh11-silo-head d) 1) +dh-silo-mask+)
              (dh11-silo-cnt d) (- (dh11-silo-cnt d) 1))
        (when (= (dh11-silo-cnt d) 0)
          (setf (dh11-scr d) (logand (dh11-scr d) (logxor #xFFFF +scr-rda+))))
        (dh11-refresh-irq d)
        w)))

(defun dh11-txchar-write (d written)
  (declare (type dh11 d) (type u16 written))
  (when (logbitp 15 written)
    (let ((line (dh11-selected-line d)))
      (declare (type u32 line))
      (dh11-tx-emit d line (logand written #xFF))
      (setf (dh11-scr d) (wrap 16 (logior (logand (dh11-scr d) #xF0FF) (ash line 8) +scr-txact+)))
      (dh11-refresh-irq d)))
  nil)

(defun dh11-lctrl-write (d v mask)
  (declare (type dh11 d) (type u16 v mask))
  (let* ((line (dh11-selected-line d))
         (nv (wrap 16 (dev-merge (aref (dh11-lctrl d) line) v mask))))
    (declare (type u32 line) (type u16 nv))
    (setf (aref (dh11-lctrl d) line) nv)
    (when (/= (logand nv +lctrl-txabort+) 0)
      (setf (aref (dh11-bar2 d) line) (logand (aref (dh11-bar2 d) line) (logxor #xFFFF +bar2-txstart+))
            (aref (dh11-bcr d) line) 0
            (dh11-scr d) (wrap 16 (logior (logand (dh11-scr d) #xF0FF) (ash line 8) +scr-txact+)))
      (dh11-refresh-irq d)))
  nil)

(defun dh11-bar2-write (d v mask)
  (declare (type dh11 d) (type u16 v mask))
  (let* ((line (dh11-selected-line d))
         (nv (wrap 16 (logand (dev-merge (aref (dh11-bar2 d) line) v mask) #x80BF))))
    (declare (type u32 line) (type u16 nv))
    (setf (aref (dh11-bar2 d) line) nv)
    ;; Start DMA descriptor transfer immediately if TXSTART=1 & TXENA=1
    (when (and (/= (logand nv +bar2-txstart+) 0)
               (/= (logand nv +bar2-txena+) 0))
      (dh11-dma-step d line 65536)))
  nil)

(defdevice dh11 :size 16 :width 16 :order :le :lanes t :state (dh11 d :declared t) :rest 0)

(defdevreg dh11 scr    #x00
  :fields ((line 0 4) (skip 4 1) (rie 6 1) (rda 7 1 :ro) (txline 8 4 :ro)
           (txdmaerr 12 1 :ro) (diagfail 13 1 :ro) (tie 14 1) (txact 15 1 :ro))
  :read (dh11-scr-read d) :read-acts t
  :write ((dh11-scr-write d written)))
(defdevreg dh11 rbuf   #x02 :access :ro :read (dh11-rbuf-read d) :read-acts t)
(defdevreg dh11 txchar #x02 :access :wo :keep 0 :write ((dh11-txchar-write d written)))
(defdevreg dh11 lpr    #x04 :keep 0
  :read (aref (dh11-lpr d) (dh11-selected-line d))
  :write ((let ((ln (dh11-selected-line d)))
            (declare (type u32 ln))
            (setf (aref (dh11-lpr d) ln) (wrap 16 (dev-merge (aref (dh11-lpr d) ln) v mask))))))
(defdevreg dh11 stat   #x06 :access :ro :read (aref (dh11-stat d) (dh11-selected-line d)))
(defdevreg dh11 lctrl  #x08 :keep 0
  :read (aref (dh11-lctrl d) (dh11-selected-line d))
  :write ((dh11-lctrl-write d v mask)))
(defdevreg dh11 bar1   #x0A :keep 0
  :read (aref (dh11-bar1 d) (dh11-selected-line d))
  :write ((let ((ln (dh11-selected-line d)))
            (declare (type u32 ln))
            (setf (aref (dh11-bar1 d) ln) (wrap 16 (dev-merge (aref (dh11-bar1 d) ln) v mask))))))
(defdevreg dh11 bar2   #x0C :keep 0
  :read (aref (dh11-bar2 d) (dh11-selected-line d))
  :write ((dh11-bar2-write d v mask)))
(defdevreg dh11 bcr    #x0E :keep 0
  :read (aref (dh11-bcr d) (dh11-selected-line d))
  :write ((let ((ln (dh11-selected-line d)))
            (declare (type u32 ln))
            (setf (aref (dh11-bcr d) ln) (wrap 16 (dev-merge (aref (dh11-bcr d) ln) v mask))))))

(define-device-access dh11)

(defun dh11-reset (d)
  (declare (type dh11 d))
  (dev-reset d)
  (dh11-registers-reset d)
  (dh11-set-lines d (dh11-lines d))
  (dh11-master-reset d 0)
  (setf (dh11-ticks d) 0)
  nil)

(defun dh11-tick (d cycles)
  (declare (type dh11 d) (type u32 cycles))
  (setf (dh11-ticks d) (wrap 64 (+ (dh11-ticks d) cycles)))
  (dotimes (ln (dh11-lines d))
    (when (/= (logand (aref (dh11-bar2 d) ln) +bar2-txstart+) 0)
      (dh11-dma-step d ln 64)))
  nil)

(defun dh11-rx-irq-p (d) (declare (type dh11 d)) (logbitp 0 (dev-irq d)))
(defun dh11-tx-irq-p (d) (declare (type dh11 d)) (logbitp 1 (dev-irq d)))
(defun dh11-irq-p (d)    (declare (type dh11 d)) (/= (dev-irq d) 0))
