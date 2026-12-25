;;;; cr11.lisp - DEC CR11/CD11 Hollerith punched-card reader and LP11/LPV11 132-column line printer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [SIMH] (PDP11/pdp11_cr.c, PDP11/pdp11_lp.c), [CR11] *(unverified)*,
;;;; [CD11] *(unverified)*, and [LP11] *(unverified)*:
;;;;   * CR11 / CD11 16-bit register window (32 bytes; also mirrors LPCS/LPDB at 10h/12h):
;;;;       00h  CRS   Card Reader Status (READ 0 WO, EJECT 1, IE 6, CDONE 7 RO, HOPPER 8 RO,
;;;;                  ONLINE-TRANS 9 RO, BUSY 10 RO, READY 11 RO, TIMING 12 RO, MOTION 13 RO,
;;;;                  CARD-DONE 14 RO, ERR 15 RO)
;;;;       02h  CRB1  12-bit Hollerith column image (RO, read-acts: bit 11=row 12, 10=row 11, 9..0=rows 0..9)
;;;;       04h  CRB2  8-bit DEC compressed Hollerith column (RO, read-acts)
;;;;       06h  CRBA  CD11 DMA Bus Address (RW)
;;;;       08h  CRDB  CD11 DMA 2's-complement Column Count (RW)
;;;;       10h  LPCS  Embedded LP11 Control/Status (IE 6, DONE 7 RO, ERR 15 RO)
;;;;       12h  LPDB  Embedded LP11 Data Buffer (WO: bits 6:0 ASCII)
;;;;   * Standalone LP11 / LPV11 16-bit register window (4 bytes: LP11-READ / LP11-WRITE):
;;;;       00h  LPCS  Line Printer Status (IE 6, DONE 7 RO, ERR 15 RO)
;;;;       02h  LPDB  Line Printer Data Buffer (WO: bits 6:0 ASCII)

(in-package :dev.io.cr11)

(defconstant +cr11-cols+      80)
(defconstant +cr11-max-cards+ 16)
(defconstant +lp11-cols+      132)
(defconstant +lp11-out-size+  256)
(defconstant +lp11-out-mask+  255)

;; CRS bits
(defconstant +crs-read+      #x0001)
(defconstant +crs-eject+     #x0002)
(defconstant +crs-ie+        #x0040)
(defconstant +crs-cdone+     #x0080)
(defconstant +crs-hopper+    #x0100)
(defconstant +crs-online-tr+ #x0200)
(defconstant +crs-busy+      #x0400)
(defconstant +crs-ready+     #x0800)
(defconstant +crs-timing+    #x1000)
(defconstant +crs-motion+    #x2000)
(defconstant +crs-card-done+ #x4000)
(defconstant +crs-err+       #x8000)

;; LPCS bits
(defconstant +lpcs-ie+   #x0040)
(defconstant +lpcs-done+ #x0080)
(defconstant +lpcs-err+  #x8000)

;;; ==========================================================================================
;;; Part 1: Standalone LP11 / LPV11 132-column Line Printer
;;; ==========================================================================================

(defstruct (lp11 (:include dev) (:conc-name lp11-))
  (lpcs +lpcs-done+ :type u16)
  (online 1 :type u8)
  ;; 132-column print line buffer
  (line-buf (make-array 132 :element-type 'u8 :initial-element 32) :type (simple-array u8 (132)))
  (col 0 :type u32)
  (lines 0 :type u64)
  (pages 0 :type u64)
  ;; 256-byte drained output ring for machine/test consumption
  (out-buf (make-array 256 :element-type 'u8 :initial-element 0) :type (simple-array u8 (256)))
  (out-head 0 :type u32)
  (out-cnt 0 :type u32)
  (delay 0 :type u32)
  (timer 0 :type u32))

(defun lp11-refresh-irq (lp)
  (declare (type lp11 lp))
  (let ((cs (lp11-lpcs lp)))
    (declare (type u16 cs))
    (setf (dev-irq lp)
          (if (and (/= (logand cs +lpcs-ie+) 0)
                   (/= (logand cs (logior +lpcs-done+ +lpcs-err+)) 0))
              1 0)))
  nil)

(defun lp11-out-push (lp byte)
  (declare (type lp11 lp) (type u32 byte))
  (when (< (lp11-out-cnt lp) +lp11-out-size+)
    (let ((tail (logand (+ (lp11-out-head lp) (lp11-out-cnt lp)) +lp11-out-mask+)))
      (declare (type u32 tail))
      (setf (aref (lp11-out-buf lp) tail) (wrap 8 (logand byte #x7F))
            (lp11-out-cnt lp) (+ (lp11-out-cnt lp) 1))))
  nil)

(defun lp11-clear-line (lp)
  (declare (type lp11 lp))
  (dotimes (i +lp11-cols+) (setf (aref (lp11-line-buf lp) i) 32))
  (setf (lp11-col lp) 0)
  nil)

(defun lp11-set-online (lp on)
  (declare (type lp11 lp) (type u32 on))
  (if (/= on 0)
      (setf (lp11-online lp) 1
            (lp11-lpcs lp) (logior (logand (lp11-lpcs lp) (logxor #xFFFF +lpcs-err+)) +lpcs-done+))
      (setf (lp11-online lp) 0
            (lp11-lpcs lp) (logior (logand (lp11-lpcs lp) (logxor #xFFFF +lpcs-done+)) +lpcs-err+)))
  (lp11-refresh-irq lp)
  nil)

(defun lp11-set-delay (lp cycles)
  (declare (type lp11 lp) (type u32 cycles))
  (setf (lp11-delay lp) cycles)
  nil)

(defun lp11-take-char (lp)
  "Pop oldest printed character -> byte + 256, or 0 when empty."
  (declare (type lp11 lp))
  (if (= (lp11-out-cnt lp) 0)
      0
      (let ((b (aref (lp11-out-buf lp) (lp11-out-head lp))))
        (declare (type u8 b))
        (setf (lp11-out-head lp) (logand (+ (lp11-out-head lp) 1) +lp11-out-mask+)
              (lp11-out-cnt lp) (- (lp11-out-cnt lp) 1))
        (+ b 256))))

(defun lp11-lpdb-write (lp written)
  (declare (type lp11 lp) (type u16 written))
  (if (= (lp11-online lp) 0)
      (setf (lp11-lpcs lp) (logior (lp11-lpcs lp) +lpcs-err+))
      (let ((ch (logand written #x7F)))
        (declare (type u32 ch))
        (lp11-out-push lp ch)
        (cond
          ((= ch 13) ; CR
           (setf (lp11-col lp) 0))
          ((= ch 10) ; LF
           (setf (lp11-lines lp) (+ (lp11-lines lp) 1))
           (lp11-clear-line lp))
          ((= ch 12) ; FF (form feed)
           (setf (lp11-pages lp) (+ (lp11-pages lp) 1)
                 (lp11-lines lp) (+ (lp11-lines lp) 1))
           (lp11-clear-line lp))
          ((>= ch 32)
           (when (< (lp11-col lp) +lp11-cols+)
             (setf (aref (lp11-line-buf lp) (lp11-col lp)) (wrap 8 ch)
                   (lp11-col lp) (+ (lp11-col lp) 1)))))
        (if (= (lp11-delay lp) 0)
            (setf (lp11-lpcs lp) (logior (lp11-lpcs lp) +lpcs-done+))
            (setf (lp11-lpcs lp) (logand (lp11-lpcs lp) (logxor #xFFFF +lpcs-done+))
                  (lp11-timer lp) (lp11-delay lp)))))
  (lp11-refresh-irq lp)
  nil)

(defdevice lp11 :size 4 :width 16 :order :le :lanes t :state (lp11 lp :declared t) :rest 0)

(defdevreg lp11 lpcs #x00 :reset #x0080
  :fields ((ie 6 1) (done 7 1 :ro) (err 15 1 :ro))
  :write ((lp11-refresh-irq lp)))
(defdevreg lp11 lpdb #x02 :access :wo :keep 0 :write ((lp11-lpdb-write lp written)))

(define-device-access lp11)

(defun lp11-reset (lp)
  (declare (type lp11 lp))
  (dev-reset lp)
  (lp11-registers-reset lp)
  (lp11-clear-line lp)
  (setf (lp11-out-head lp) 0 (lp11-out-cnt lp) 0
        (lp11-lines lp) 0 (lp11-pages lp) 0
        (lp11-timer lp) 0)
  (when (= (lp11-online lp) 0)
    (setf (lp11-lpcs lp) (logior (logand (lp11-lpcs lp) (logxor #xFFFF +lpcs-done+)) +lpcs-err+)))
  (lp11-refresh-irq lp)
  nil)

(defun lp11-tick (lp cycles)
  (declare (type lp11 lp) (type u32 cycles))
  (when (and (> (lp11-timer lp) 0) (> cycles 0))
    (if (> (lp11-timer lp) cycles)
        (setf (lp11-timer lp) (- (lp11-timer lp) cycles))
        (progn
          (setf (lp11-timer lp) 0
                (lp11-lpcs lp) (logior (lp11-lpcs lp) +lpcs-done+))
          (lp11-refresh-irq lp))))
  nil)

(defun lp11-irq-p (lp) (declare (type lp11 lp)) (/= (dev-irq lp) 0))

;;; ==========================================================================================
;;; Part 2: CR11 / CD11 Hollerith Punched-Card Reader (with embedded LP11 helper)
;;; ==========================================================================================

(defun cr11-ascii-to-hollerith (ch)
  "Encode uppercase ASCII character CH to 12-bit DEC 029 Hollerith column (bit 11=row 12, 10=row 11, 9..0=rows 0..9)."
  (declare (type u32 ch))
  (let ((c (logand ch #x7F)))
    (declare (type u32 c))
    (cond
      ((= c 32) #x000)                                        ; space (no punches)
      ((and (>= c 48) (<= c 57)) (wrap 16 (ash 1 (- 9 (- c 48))))) ; '0'..'9' -> rows 0..9
      ((and (>= c 65) (<= c 73)) (wrap 16 (logior #x800 (ash 1 (- 9 (+ 1 (- c 65))))))) ; 'A'..'I' -> 12 + 1..9
      ((and (>= c 74) (<= c 82)) (wrap 16 (logior #x400 (ash 1 (- 9 (+ 1 (- c 74))))))) ; 'J'..'R' -> 11 + 1..9
      ((and (>= c 83) (<= c 90)) (wrap 16 (logior #x200 (ash 1 (- 9 (+ 2 (- c 83))))))) ; 'S'..'Z' -> 0 + 2..9
      ((= c 45) #x400)                                        ; '-' -> row 11
      ((= c 47) #x280)                                        ; '/' -> 0 + 1
      ((= c 46) #x806)                                        ; '.' -> 12 + 3 + 8
      ((= c 44) #x206)                                        ; ',' -> 0 + 3 + 8
      (t #x000))))

(defun cr11-compress-hollerith (hol)
  "DEC CR11 CRB2 8-bit compressed Hollerith encoding: bits 7:5=zone (12,11,0), bit 4=row 9, bit 3=row 8, bits 2:0=row 1..7."
  (declare (type u16 hol))
  (let ((zone (logior (if (logbitp 11 hol) #x80 0)
                      (if (logbitp 10 hol) #x40 0)
                      (if (logbitp 9 hol)  #x20 0)))
        (r9 (if (logbitp 0 hol) #x10 0))
        (r8 (if (logbitp 1 hol) #x08 0))
        (dig 0))
    (declare (type u32 zone r9 r8 dig))
    ;; Rows 1..7 correspond to bits 8..2 in 12-bit Hollerith
    (dotimes (k 7)
      (when (logbitp (- 8 k) hol) (setq dig (+ k 1))))
    (wrap 16 (logior zone r9 r8 dig))))

(defstruct (cr11 (:include dev) (:conc-name cr11-))
  (cd11-mode 0 :type u8)                        ; 0=CR11 programmed I/O, 1=CD11 DMA
  (crs (logior +crs-hopper+ +crs-err+) :type u16)
  (crba 0 :type u16)
  (crdb 0 :type u16)
  ;; 16-card x 80-column Hollerith deck (1280 x u16) + staging card (80 x u16)
  (deck (make-array 1280 :element-type 'u16 :initial-element 0) :type (simple-array u16 (1280)))
  (stage (make-array 80 :element-type 'u16 :initial-element 0) :type (simple-array u16 (80)))
  (deck-head 0 :type u32)
  (deck-cnt 0 :type u32)
  ;; Active card state
  (in-card 0 :type u8)
  (cur-col 0 :type u32)
  (cur-val 0 :type u16)
  ;; Embedded LP11 instance (also exposed at CR11 offsets 10h/12h)
  (lp (make-lp11) :type lp11)
  (ticks 0 :type u64))

(defun cr11-refresh-irq (c)
  (declare (type cr11 c))
  (let* ((crs (cr11-crs c))
         (err-bits (logand crs (logior +crs-hopper+ +crs-online-tr+ +crs-timing+ +crs-motion+ +crs-card-done+)))
         (crs (if (/= err-bits 0) (logior crs +crs-err+) (logand crs (logxor #xFFFF +crs-err+))))
         (cr-irq (and (/= (logand crs +crs-ie+) 0)
                      (/= (logand crs (logior +crs-cdone+ +crs-err+)) 0)))
         (lp-irq (if (lp11-irq-p (cr11-lp c)) 2 0)))
    (declare (type u16 crs err-bits) (type u32 lp-irq))
    (setf (cr11-crs c) crs
          (dev-irq c) (logior (if cr-irq 1 0) lp-irq)))
  nil)

(defun cr11-set-cd11 (c enable)
  (declare (type cr11 c) (type u32 enable))
  (setf (cr11-cd11-mode c) (if (/= enable 0) 1 0))
  nil)

(defun cr11-cards-rem (c) (declare (type cr11 c)) (cr11-deck-cnt c))

(defun cr11-load-col (c col hollerith)
  "Write 12-bit HOLLERITH image into staging card column COL (0..79)."
  (declare (type cr11 c) (type u32 col) (type u16 hollerith))
  (when (< col +cr11-cols+)
    (setf (aref (cr11-stage c) col) (logand hollerith #x0FFF)))
  nil)

(defun cr11-commit-card (c)
  "Push staging card onto card hopper deck -> 1 accepted, 0 full."
  (declare (type cr11 c))
  (if (>= (cr11-deck-cnt c) +cr11-max-cards+)
      0
      (let* ((slot (logand (+ (cr11-deck-head c) (cr11-deck-cnt c)) (- +cr11-max-cards+ 1)))
             (base (* slot +cr11-cols+)))
        (declare (type u32 slot base))
        (dotimes (i +cr11-cols+)
          (setf (aref (cr11-deck c) (+ base i)) (aref (cr11-stage c) i)
                (aref (cr11-stage c) i) 0))
        (setf (cr11-deck-cnt c) (+ (cr11-deck-cnt c) 1)
              (cr11-crs c) (logior (logand (cr11-crs c) (logxor #xFFFF +crs-hopper+)) +crs-ready+))
        (cr11-refresh-irq c)
        1)))

(defun cr11-read-col-from-deck (c col)
  (declare (type cr11 c) (type u32 col))
  (aref (cr11-deck c) (+ (* (cr11-deck-head c) +cr11-cols+) col)))

(defun cr11-finish-card (c)
  (declare (type cr11 c))
  (setf (cr11-in-card c) 0
        (cr11-cur-col c) 0
        (cr11-deck-head c) (logand (+ (cr11-deck-head c) 1) (- +cr11-max-cards+ 1))
        (cr11-deck-cnt c) (if (> (cr11-deck-cnt c) 0) (- (cr11-deck-cnt c) 1) 0)
        (cr11-crs c) (logior (logand (cr11-crs c) (logxor #xFFFF (logior +crs-busy+ +crs-cdone+)))
                             +crs-card-done+))
  (when (= (cr11-deck-cnt c) 0)
    (setf (cr11-crs c) (logior (logand (cr11-crs c) (logxor #xFFFF +crs-ready+)) +crs-hopper+)))
  (cr11-refresh-irq c)
  nil)

(defun cr11-advance-col (c)
  "Consume current column and advance to next column (or finish card at column 80)."
  (declare (type cr11 c))
  (let ((val (cr11-cur-val c)))
    (declare (type u16 val))
    (when (/= (cr11-in-card c) 0)
      (let ((next (+ (cr11-cur-col c) 1)))
        (declare (type u32 next))
        (if (>= next +cr11-cols+)
            (cr11-finish-card c)
            (setf (cr11-cur-col c) next
                  (cr11-cur-val c) (cr11-read-col-from-deck c next)
                  (cr11-crs c) (logior (cr11-crs c) +crs-cdone+)))))
    (cr11-refresh-irq c)
    val))

(defun cr11-start-card (c)
  (declare (type cr11 c))
  (if (= (cr11-deck-cnt c) 0)
      (setf (cr11-crs c) (logior (cr11-crs c) +crs-hopper+))
      (if (/= (cr11-cd11-mode c) 0)
          ;; CD11 DMA mode: transfer columns directly into guest RAM at CRBA until CRDB reaches 0 or 80 cols
          (let ((ba (cr11-crba c))
                (cnt (cr11-crdb c))
                (col 0))
            (declare (type u16 ba cnt) (type u32 col))
            (setf (cr11-crs c) (logand (cr11-crs c) (logxor #xFFFF (logior +crs-card-done+ +crs-timing+))))
            (loop while (and (< col +cr11-cols+) (/= cnt 0)) do
              (let ((w (cr11-read-col-from-deck c col)))
                (declare (type u16 w))
                (dev-dma-write8 ba (wrap 8 (logand w #xFF)))
                (dev-dma-write8 (wrap 32 (+ ba 1)) (wrap 8 (ldb (byte 8 8) w)))
                (setq ba (wrap 16 (+ ba 2))
                      cnt (wrap 16 (+ cnt 1))
                      col (+ col 1))))
            (setf (cr11-crba c) ba
                  (cr11-crdb c) cnt)
            (cr11-finish-card c)
            (setf (cr11-crs c) (logior (cr11-crs c) +crs-cdone+)))
          ;; CR11 programmed I/O mode: load column 0 and raise CDONE
          (setf (cr11-in-card c) 1
                (cr11-cur-col c) 0
                (cr11-cur-val c) (cr11-read-col-from-deck c 0)
                (cr11-crs c) (logior (logand (cr11-crs c) (logxor #xFFFF (logior +crs-card-done+ +crs-timing+)))
                                     +crs-busy+ +crs-cdone+))))
  (cr11-refresh-irq c)
  nil)

(defun cr11-crs-write (c written)
  (declare (type cr11 c) (type u16 written))
  (when (/= (logand written +crs-read+) 0)
    (cr11-start-card c))
  (cr11-refresh-irq c)
  nil)

(defdevice cr11 :size 32 :width 16 :order :le :lanes t :state (cr11 c :declared t) :rest 0)

(defdevreg cr11 crs  #x00 :reset #x8100
  :fields ((eject 1 1) (ie 6 1) (cdone 7 1 :ro) (hopper 8 1 :ro) (online-tr 9 1 :ro)
           (busy 10 1 :ro) (ready 11 1 :ro) (timing 12 1 :ro) (motion 13 1 :ro)
           (card-done 14 1 :ro) (err 15 1 :ro))
  :write ((cr11-crs-write c written)))
(defdevreg cr11 crb1 #x02 :access :ro :read (cr11-advance-col c) :read-acts t)
(defdevreg cr11 crb2 #x04 :access :ro :read (cr11-compress-hollerith (cr11-advance-col c)) :read-acts t)
(defdevreg cr11 crba #x06 :keep #xFFFE)
(defdevreg cr11 crdb #x08)
;; Embedded LP11 registers at 10h/12h for unified unit-record wiring
(defdevreg cr11 lpcs #x10 :keep 0
  :read (lp11-read (cr11-lp c) 0)
  :write ((lp11-write (cr11-lp c) 0 v mask) (cr11-refresh-irq c)))
(defdevreg cr11 lpdb #x12 :access :wo :keep 0
  :write ((lp11-write (cr11-lp c) 2 v mask) (cr11-refresh-irq c)))

(define-device-access cr11)

(defun cr11-lp-take-char (c)       (declare (type cr11 c)) (lp11-take-char (cr11-lp c)))
(defun cr11-lp-set-online (c on)   (declare (type cr11 c) (type u32 on)) (lp11-set-online (cr11-lp c) on) (cr11-refresh-irq c) nil)
(defun cr11-lp-irq-p (c)           (declare (type cr11 c)) (lp11-irq-p (cr11-lp c)))

(defun cr11-reset (c)
  (declare (type cr11 c))
  (dev-reset c)
  (cr11-registers-reset c)
  (lp11-reset (cr11-lp c))
  (setf (cr11-in-card c) 0
        (cr11-cur-col c) 0
        (cr11-cur-val c) 0
        (cr11-ticks c) 0)
  (when (> (cr11-deck-cnt c) 0)
    (setf (cr11-crs c) (logior (logand (cr11-crs c) (logxor #xFFFF +crs-hopper+)) +crs-ready+)))
  (cr11-refresh-irq c)
  nil)

(defun cr11-tick (c cycles)
  (declare (type cr11 c) (type u32 cycles))
  (setf (cr11-ticks c) (wrap 64 (+ (cr11-ticks c) cycles)))
  (lp11-tick (cr11-lp c) cycles)
  (cr11-refresh-irq c)
  nil)

(defun cr11-irq-p (c) (declare (type cr11 c)) (/= (dev-irq c) 0))
