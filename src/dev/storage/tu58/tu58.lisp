;;;; tu58.lisp - DEC TU58 DECtape II (RSP) and TC11 / TU56 classic DECtape controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DEC-TU58] (EK-0TU58-UG), [DEC-TC11] (DEC-11-HTCA-D), and [SIMH]
;;;; (PDP11/pdp11_td.c, PDP11/pdp11_tc.c):
;;;;   - TU58: 2 drives x 512 blocks x 512 bytes (256 KiB each), Radial Serial
;;;;     Protocol (RSP): INIT, BOOT, DATA, CMD (NOP/INIT/READ/WRITE/POSITION/
;;;;     GETSTAT/SETSTAT), END packets with 16-bit end-around-carry checksum.
;;;;   - TC11 / TU56: 8 drives x 578 blocks x 256 words (512B/block),
;;;;     bidirectional block-addressed tape: TCST (+00), TCCM (+02), TCWC (+04),
;;;;     TCBA (+06), TCDT (+08).

(in-package :dev.storage.tu58)

;;; =============================================================================================
;;; Part 1: TU58 DECtape II (Radial Serial Protocol)
;;; =============================================================================================

(defconstant +tu58-blocks+ 512)
(defconstant +tu58-qcap+ 1024)

;; RSP packet flag bytes ([DEC-TU58])
(defconstant +rsp-data+ #x01)
(defconstant +rsp-cmd+  #x02)
(defconstant +rsp-init+ #x04)
(defconstant +rsp-boot+ #x08)
(defconstant +rsp-cont+ #x10)

;; RSP opcodes
(defconstant +op-nop+   #x00)
(defconstant +op-init+  #x01)
(defconstant +op-read+  #x02)
(defconstant +op-write+ #x03)
(defconstant +op-pos+   #x05)
(defconstant +op-diag+  #x07)
(defconstant +op-gstat+ #x08)
(defconstant +op-sstat+ #x09)
(defconstant +op-end+   #x40)

;; RSP end packet status codes
(defconstant +tu-ok+    #x00)
(defconstant +tu-badu+  #xF8)            ; Bad unit (-8)
(defconstant +tu-nocart+ #xF7)           ; No cartridge (-9)
(defconstant +tu-wprot+ #xF5)            ; Write protected (-11)
(defconstant +tu-badb+  #xC9)            ; Bad block (-55)

;; Receiver FSM states
(defconstant +rx-idle+  0)
(defconstant +rx-boot+  1)
(defconstant +rx-cmd+   2)
(defconstant +rx-wdata+ 3)

(defstruct (tu58 (:include dev))
  ;; DL11-compatible serial CSRs
  (rcsr 0 :type u16)                     ; bit 6 = RIE, bit 7 = RDONE
  (xcsr #x0080 :type u16)                ; bit 6 = XIE, bit 7 = XRDY
  ;; Output FIFO (TU58 -> Host)
  (out-q (make-array 1024 :element-type 'u8 :initial-element 0) :type (simple-array u8 (1024)))
  (out-head 0 :type u32)
  (out-cnt 0 :type u32)
  ;; Input packet assembly (Host -> TU58)
  (rx-state +rx-idle+ :type u32)
  (pkt (make-array 140 :element-type 'u8 :initial-element 0) :type (simple-array u8 (140)))
  (pkt-pos 0 :type u32)
  (pkt-want 0 :type u32)
  ;; Active WRITE transfer state
  (wr-unit 0 :type u32)
  (wr-blk 0 :type u32)
  (wr-rem 0 :type u32)
  (wr-off 0 :type u32)
  (wr-total 0 :type u32)
  ;; 2 tape drives
  (blk0 (make-blk) :type blk)
  (blk1 (make-blk) :type blk)
  (present (make-array 2 :element-type 'u8 :initial-element 0) :type (simple-array u8 (2)))
  (wp (make-array 2 :element-type 'u8 :initial-element 0) :type (simple-array u8 (2)))
  (cur-blk (make-array 2 :element-type 'u32 :initial-element 0) :type (simple-array u32 (2)))
  (stage 0 :type u32))

(defun tu58-unit-blk (t5 u)
  (declare (type tu58 t5) (type u32 u))
  (if (= (logand u 1) 0) (tu58-blk0 t5) (tu58-blk1 t5)))

(defun tu58-ensure-stage (t5)
  (declare (type tu58 t5))
  (when (= (tu58-stage t5) 0) (setf (tu58-stage t5) (stage-alloc 512)))
  (tu58-stage t5))

(defun tu58-attach (t5 u m)
  (declare (type tu58 t5) (type u32 u) (type blk m))
  (let ((idx (logand u 1)))
    (declare (type u32 idx))
    (blk-share (tu58-unit-blk t5 idx) m)
    (setf (aref (tu58-present t5) idx) (if (blk-present-p m) 1 0)
          (aref (tu58-cur-blk t5) idx) 0))
  nil)

(defun tu58-detach (t5 u)
  (declare (type tu58 t5) (type u32 u))
  (setf (aref (tu58-present t5) (logand u 1)) 0)
  nil)

(defun tu58-set-wp (t5 u wp)
  (declare (type tu58 t5) (type u32 u wp))
  (setf (aref (tu58-wp t5) (logand u 1)) (if (/= wp 0) 1 0))
  nil)

(defun tu58-update-irq (t5)
  (declare (type tu58 t5))
  (let* ((rdone (if (> (tu58-out-cnt t5) 0) #x0080 0))
         (rcsr (logior (logand (tu58-rcsr t5) #x0040) rdone))
         (xcsr (logior (logand (tu58-xcsr t5) #x0040) #x0080))
         (irq (if (or (and (logbitp 6 rcsr) (/= rdone 0))
                      (logbitp 6 xcsr))
                  1 0)))
    (declare (type u32 rdone rcsr xcsr irq))
    (setf (tu58-rcsr t5) (logand rcsr #xFFFF)
          (tu58-xcsr t5) (logand xcsr #xFFFF)
          (dev-irq t5) irq))
  nil)

(defun tu58-irq-p (t5)
  (declare (type tu58 t5))
  (if (/= (dev-irq t5) 0) 1 0))

(defun tu58-rx-ready-p (t5)
  "1 when a response byte is available from TU58 to host."
  (declare (type tu58 t5))
  (if (> (tu58-out-cnt t5) 0) 1 0))

(defun tu58-push (t5 b)
  (declare (type tu58 t5) (type u32 b))
  (when (< (tu58-out-cnt t5) +tu58-qcap+)
    (let ((tail (logand (+ (tu58-out-head t5) (tu58-out-cnt t5)) (- +tu58-qcap+ 1))))
      (declare (type u32 tail))
      (setf (aref (tu58-out-q t5) tail) (logand b #xFF)
            (tu58-out-cnt t5) (+ (tu58-out-cnt t5) 1))))
  (tu58-update-irq t5)
  nil)

(defun tu58-recv-byte (t5)
  "Pop next byte sent by TU58 to host (0 if empty)."
  (declare (type tu58 t5))
  (if (= (tu58-out-cnt t5) 0)
      0
      (let* ((h (tu58-out-head t5))
             (b (aref (tu58-out-q t5) h)))
        (declare (type u32 h b))
        (setf (tu58-out-head t5) (logand (+ h 1) (- +tu58-qcap+ 1))
              (tu58-out-cnt t5) (- (tu58-out-cnt t5) 1))
        (tu58-update-irq t5)
        b)))

(defun tu58-checksum (buf n)
  "16-bit end-around-carry checksum over BUF[0..N) ([DEC-TU58])."
  (declare (type (simple-array u8 (140)) buf) (type u32 n))
  (let ((sum 0) (i 0))
    (declare (type u32 sum i))
    (loop while (< i n) do
      (let* ((lo (aref buf i))
             (hi (if (< (+ i 1) n) (aref buf (+ i 1)) 0))
             (w (logior lo (ash hi 8))))
        (declare (type u32 lo hi w))
        (setq sum (+ sum w))
        (when (> sum #xFFFF) (setq sum (+ (logand sum #xFFFF) 1)))
        (setq i (+ i 2))))
    (logand sum #xFFFF)))

(defun tu58-push-end (t5 code unit bcnt)
  "Enqueue a 14-byte RSP END packet."
  (declare (type tu58 t5) (type u32 code unit bcnt))
  (let ((tmp (make-array 140 :element-type 'u8 :initial-element 0)))
    (setf (aref tmp 0) +rsp-cmd+
          (aref tmp 1) 10
          (aref tmp 2) +op-end+
          (aref tmp 3) (logand code #xFF)
          (aref tmp 4) (logand unit #xFF)
          (aref tmp 5) 0
          (aref tmp 6) 0
          (aref tmp 7) 0
          (aref tmp 8) (logand bcnt #xFF)
          (aref tmp 9) (ldb (byte 8 8) bcnt)
          (aref tmp 10) 0
          (aref tmp 11) 0)
    (let ((chk (tu58-checksum tmp 12)))
      (declare (type u32 chk))
      (setf (aref tmp 12) (logand chk #xFF)
            (aref tmp 13) (ldb (byte 8 8) chk)))
    (dotimes (i 14) (tu58-push t5 (aref tmp i))))
  nil)

(defun tu58-exec-cmd (t5)
  (declare (type tu58 t5))
  (let* ((p (tu58-pkt t5))
         (op (aref p 2))
         (unit (aref p 4))
         (bcnt (logior (aref p 8) (ash (aref p 9) 8)))
         (blkno (logior (aref p 10) (ash (aref p 11) 8)))
         (ea (tu58-ensure-stage t5)))
    (declare (type u32 op unit bcnt blkno ea))
    (cond
      ((or (= op +op-nop+) (= op +op-init+) (= op +op-diag+) (= op +op-gstat+) (= op +op-sstat+))
       (tu58-push-end t5 +tu-ok+ unit 0))
      ((>= unit 2) (tu58-push-end t5 +tu-badu+ unit 0))
      ((= (aref (tu58-present t5) unit) 0) (tu58-push-end t5 +tu-nocart+ unit 0))
      ((>= blkno +tu58-blocks+) (tu58-push-end t5 +tu-badb+ unit 0))
      ((= op +op-pos+)
       (setf (aref (tu58-cur-blk t5) unit) blkno)
       (tu58-push-end t5 +tu-ok+ unit 0))
      ((= op +op-read+)
       (let ((m (tu58-unit-blk t5 unit))
             (rem bcnt)
             (cur-b blkno)
             (boff 0)
             (sent 0)
             (dpkt (make-array 140 :element-type 'u8 :initial-element 0)))
         (declare (type u32 rem cur-b boff sent))
         (loop while (and (> rem 0) (< cur-b +tu58-blocks+)) do
           (let ((n (min rem 128)))
             (declare (type u32 n))
             (when (= boff 0) (blk-read m cur-b ea))
             (setf (aref dpkt 0) +rsp-data+ (aref dpkt 1) n)
             (dotimes (i n)
               (when (= boff 512)
                 (setq cur-b (+ cur-b 1) boff 0)
                 (when (< cur-b +tu58-blocks+) (blk-read m cur-b ea)))
               (setf (aref dpkt (+ 2 i)) (if (< cur-b +tu58-blocks+) (mem-read 8 (+ ea boff)) 0))
               (setq boff (+ boff 1)))
             (let ((chk (tu58-checksum dpkt (+ 2 n))))
               (declare (type u32 chk))
               (dotimes (i (+ 2 n)) (tu58-push t5 (aref dpkt i)))
               (tu58-push t5 (logand chk #xFF))
               (tu58-push t5 (ldb (byte 8 8) chk)))
             (setq rem (- rem n) sent (+ sent n))))
         (setf (aref (tu58-cur-blk t5) unit) (min cur-b (- +tu58-blocks+ 1)))
         (tu58-push-end t5 +tu-ok+ unit sent)))
      ((= op +op-write+)
       (let ((m (tu58-unit-blk t5 unit)))
         (if (or (/= (aref (tu58-wp t5) unit) 0) (not (blk-writable-p m)))
             (tu58-push-end t5 +tu-wprot+ unit 0)
             (progn
               (setf (tu58-wr-unit t5) unit
                     (tu58-wr-blk t5) blkno
                     (tu58-wr-rem t5) bcnt
                     (tu58-wr-off t5) 0
                     (tu58-wr-total t5) 0
                     (tu58-rx-state t5) +rx-wdata+
                     (tu58-pkt-pos t5) 0
                     (tu58-pkt-want t5) 2)
               (blk-read m blkno ea)
               (tu58-push t5 +rsp-cont+)))))
      (t (tu58-push-end t5 +tu-ok+ unit 0))))
  nil)

(defun tu58-send-byte (t5 byte)
  "Feed one byte from host to TU58 serial receiver."
  (declare (type tu58 t5) (type u32 byte))
  (let ((b (logand byte #xFF))
        (st (tu58-rx-state t5)))
    (declare (type u32 b st))
    (cond
      ((= st +rx-idle+)
       (cond
         ((= b +rsp-init+) (tu58-push t5 +rsp-cont+))
         ((= b +rsp-boot+) (setf (tu58-rx-state t5) +rx-boot+))
         ((= b +rsp-cmd+)
          (setf (aref (tu58-pkt t5) 0) b
                (tu58-pkt-pos t5) 1
                (tu58-pkt-want t5) 14
                (tu58-rx-state t5) +rx-cmd+))))
      ((= st +rx-boot+)
       (setf (tu58-rx-state t5) +rx-idle+)
       (let ((u (logand b 1))
             (ea (tu58-ensure-stage t5)))
         (declare (type u32 u ea))
         (when (/= (aref (tu58-present t5) u) 0)
           (blk-read (tu58-unit-blk t5 u) 0 ea)
           (dotimes (i 512) (tu58-push t5 (mem-read 8 (+ ea i)))))))
      ((= st +rx-cmd+)
       (let ((pos (tu58-pkt-pos t5)))
         (declare (type u32 pos))
         (when (< pos 140)
           (setf (aref (tu58-pkt t5) pos) b
                 (tu58-pkt-pos t5) (+ pos 1)))
         (when (>= (tu58-pkt-pos t5) (tu58-pkt-want t5))
           (setf (tu58-rx-state t5) +rx-idle+)
           (tu58-exec-cmd t5))))
      ((= st +rx-wdata+)
       (let ((pos (tu58-pkt-pos t5)))
         (declare (type u32 pos))
         (when (< pos 140)
           (setf (aref (tu58-pkt t5) pos) b
                 (tu58-pkt-pos t5) (+ pos 1)))
         (when (= (tu58-pkt-pos t5) 2)
           (let ((dlen (aref (tu58-pkt t5) 1)))
             (declare (type u32 dlen))
             (setf (tu58-pkt-want t5) (+ 2 (min dlen 128) 2))))
         (when (and (>= (tu58-pkt-pos t5) 4) (>= (tu58-pkt-pos t5) (tu58-pkt-want t5)))
           (let* ((dlen (min (aref (tu58-pkt t5) 1) 128))
                  (u (tu58-wr-unit t5))
                  (m (tu58-unit-blk t5 u))
                  (ea (tu58-ensure-stage t5))
                  (cur-b (tu58-wr-blk t5))
                  (boff (tu58-wr-off t5)))
             (declare (type u32 dlen u ea cur-b boff))
             (dotimes (i dlen)
               (when (< cur-b +tu58-blocks+)
                 (mem-write 8 (+ ea boff) (aref (tu58-pkt t5) (+ 2 i)))
                 (setq boff (+ boff 1))
                 (when (= boff 512)
                   (blk-write m cur-b ea)
                   (setq cur-b (+ cur-b 1) boff 0)
                   (when (< cur-b +tu58-blocks+) (blk-read m cur-b ea)))))
             (when (and (> boff 0) (< cur-b +tu58-blocks+))
               (blk-write m cur-b ea))
             (let ((nrem (if (>= (tu58-wr-rem t5) dlen) (- (tu58-wr-rem t5) dlen) 0)))
               (declare (type u32 nrem))
               (setf (tu58-wr-blk t5) cur-b
                     (tu58-wr-off t5) boff
                     (tu58-wr-rem t5) nrem
                     (tu58-wr-total t5) (+ (tu58-wr-total t5) dlen)
                     (tu58-pkt-pos t5) 0
                     (tu58-pkt-want t5) 2)
               (if (= nrem 0)
                   (progn
                     (setf (tu58-rx-state t5) +rx-idle+)
                     (tu58-push-end t5 +tu-ok+ u (tu58-wr-total t5)))
                   (tu58-push t5 +rsp-cont+)))))))))
  nil)

(defdevice tu58 :size 8 :width 16 :order :le :lanes t :state (tu58 t5 :declared t)
  :rest 0)

(defdevreg tu58 rcsr #x00 :place (tu58-rcsr t5) :keep #x0040
  :write ((tu58-update-irq t5)))
(defdevreg tu58 rbuf #x02 :access :ro :read-acts t
  :read (tu58-recv-byte t5))
(defdevreg tu58 xcsr #x04 :place (tu58-xcsr t5) :reset #x0080 :keep #x0040
  :write ((tu58-update-irq t5)))
(defdevreg tu58 xbuf #x06 :access :wo :keep 0
  :write ((tu58-send-byte t5 (logand v #xFF))))

(define-device-access tu58 :read tu58-read :write tu58-write
  :parts (tu58-read-part tu58-write-part))

(defun tu58-tick (t5)
  (declare (type tu58 t5) (ignore t5))
  nil)

(defun tu58-reset (t5)
  (declare (type tu58 t5))
  (dev-reset t5)
  (tu58-registers-reset t5)
  (setf (tu58-out-head t5) 0 (tu58-out-cnt t5) 0
        (tu58-rx-state t5) +rx-idle+ (tu58-pkt-pos t5) 0 (tu58-pkt-want t5) 0)
  (tu58-update-irq t5)
  nil)

;;; =============================================================================================
;;; Part 2: TC11 / TU56 Classic DECtape Controller
;;; =============================================================================================

(defconstant +tc-units+ 8)
(defconstant +tc-blocks+ 578)
(defconstant +tc-blk-words+ 256)

;; TCCM bits ([DEC-TC11])
(defconstant +tccm-do+   #x0001)
(defconstant +tccm-ie+   #x0040)
(defconstant +tccm-rdy+  #x0080)
(defconstant +tccm-rev+  #x0800)
(defconstant +tccm-err+  #x8000)

;; TCCM function codes (bits 3:1)
(defconstant +tc-fn-sat+   0)            ; Stop all transports
(defconstant +tc-fn-rall+  1)            ; Read all
(defconstant +tc-fn-rdata+ 2)            ; Read data
(defconstant +tc-fn-rnum+  3)            ; Read block number
(defconstant +tc-fn-wdata+ 4)            ; Write data
(defconstant +tc-fn-wall+  5)            ; Write all
(defconstant +tc-fn-wtm+   6)            ; Write timing & mark track

(defstruct (tc11 (:include dev))
  (st 0 :type u16)
  (cm #x0080 :type u16)
  (wc 0 :type u16)
  (ba 0 :type u16)
  (dt 0 :type u16)
  (blk0 (make-blk) :type blk)
  (blk1 (make-blk) :type blk)
  (blk2 (make-blk) :type blk)
  (blk3 (make-blk) :type blk)
  (blk4 (make-blk) :type blk)
  (blk5 (make-blk) :type blk)
  (blk6 (make-blk) :type blk)
  (blk7 (make-blk) :type blk)
  (present (make-array 8 :element-type 'u8 :initial-element 0) :type (simple-array u8 (8)))
  (wp (make-array 8 :element-type 'u8 :initial-element 0) :type (simple-array u8 (8)))
  (pos (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (stage 0 :type u32))

(declaim (notinline tc11-dma-read8 tc11-dma-write8))

(defun tc11-dma-read8 (c pa)
  (declare (type tc11 c) (type u64 pa) (ignore c))
  (dev-dma-read8 pa))

(defun tc11-dma-write8 (c pa v)
  (declare (type tc11 c) (type u64 pa) (type u32 v) (ignore c))
  (dev-dma-write8 pa (logand v #xFF))
  nil)

(defun tc-unit-blk (c u)
  (declare (type tc11 c) (type u32 u))
  (case (logand u 7)
    (0 (tc11-blk0 c)) (1 (tc11-blk1 c)) (2 (tc11-blk2 c)) (3 (tc11-blk3 c))
    (4 (tc11-blk4 c)) (5 (tc11-blk5 c)) (6 (tc11-blk6 c)) (t (tc11-blk7 c))))

(defun tc-ensure-stage (c)
  (declare (type tc11 c))
  (when (= (tc11-stage c) 0) (setf (tc11-stage c) (stage-alloc 512)))
  (tc11-stage c))

(defun tc11-attach (c u m)
  (declare (type tc11 c) (type u32 u) (type blk m))
  (when (< u +tc-units+)
    (blk-share (tc-unit-blk c u) m)
    (setf (aref (tc11-present c) u) (if (blk-present-p m) 1 0)
          (aref (tc11-pos c) u) 0))
  nil)

(defun tc11-detach (c u)
  (declare (type tc11 c) (type u32 u))
  (when (< u +tc-units+) (setf (aref (tc11-present c) u) 0))
  nil)

(defun tc11-set-wp (c u wp)
  (declare (type tc11 c) (type u32 u wp))
  (when (< u +tc-units+) (setf (aref (tc11-wp c) u) (if (/= wp 0) 1 0)))
  nil)

(defun tc11-irq-p (c)
  (declare (type tc11 c))
  (if (/= (dev-irq c) 0) 1 0))

(defun tc-finish (c st-err)
  (declare (type tc11 c) (type u32 st-err))
  (setf (tc11-st c) (logand st-err #xFFFF)
        (tc11-cm c) (logand (logior (logand (tc11-cm c) #x7FFE) +tccm-rdy+
                                    (if (/= st-err 0) +tccm-err+ 0))
                            #xFFFF))
  (when (logbitp 6 (tc11-cm c)) (setf (dev-irq c) 1))
  nil)

(defun tc-exec-cmd (c)
  (declare (type tc11 c))
  (let* ((cm (tc11-cm c))
         (fn (ldb (byte 3 1) cm))
         (u (ldb (byte 3 8) cm))
         (rev (logbitp 11 cm)))
    (declare (type u32 cm fn u))
    (setf (dev-irq c) 0
          (tc11-cm c) (logand cm #x7FFE))
    (cond
      ((= fn +tc-fn-sat+) (tc-finish c 0))
      ((= (aref (tc11-present c) u) 0) (tc-finish c #x0040)) ; SEL error
      ((= fn +tc-fn-rnum+)
       (let ((p (aref (tc11-pos c) u)))
         (declare (type u32 p))
         (if rev
             (if (= p 0)
                 (tc-finish c #x8000)    ; ENDZ
                 (progn
                   (setq p (- p 1))
                   (setf (aref (tc11-pos c) u) p (tc11-dt c) (logand p #xFFFF))
                   (tc-finish c 0)))
             (if (>= p +tc-blocks+)
                 (tc-finish c #x8000)
                 (progn
                   (setf (tc11-dt c) (logand p #xFFFF)
                         (aref (tc11-pos c) u) (+ p 1))
                   (tc-finish c 0))))))
      ((or (= fn +tc-fn-rdata+) (= fn +tc-fn-rall+) (= fn +tc-fn-wdata+) (= fn +tc-fn-wall+))
       (let* ((m (tc-unit-blk c u))
              (ea (tc-ensure-stage c))
              (wc (logand (- #x10000 (tc11-wc c)) #xFFFF))
              (words (if (= wc 0) #x10000 wc))
              (pa (logior (ash (ldb (byte 2 4) cm) 16) (logand (tc11-ba c) #xFFFE)))
              (p (aref (tc11-pos c) u))
              (err 0))
         (declare (type u32 ea wc words p err) (type u64 pa))
         (when (and (or (= fn +tc-fn-wdata+) (= fn +tc-fn-wall+))
                    (or (/= (aref (tc11-wp c) u) 0) (not (blk-writable-p m))))
           (tc-finish c #x0100)          ; ILO / write protect
           (return-from tc-exec-cmd nil))
         (loop while (> words 0) do
           (when (or (and rev (= p 0)) (and (not rev) (>= p +tc-blocks+)))
             (setq err #x8000)
             (return))
           (let* ((bno (if rev (- p 1) p))
                  (sw (min words +tc-blk-words+)))
             (declare (type u32 bno sw))
             (cond
               ((or (= fn +tc-fn-rdata+) (= fn +tc-fn-rall+))
                (blk-read m bno ea)
                (dotimes (w sw)
                  (let* ((wi (if rev (- +tc-blk-words+ 1 w) w))
                         (val (logior (mem-read 8 (+ ea (* wi 2)))
                                      (ash (mem-read 8 (+ ea (* wi 2) 1)) 8))))
                    (declare (type u32 wi val))
                    (setf (tc11-dt c) (logand val #xFFFF))
                    (tc11-dma-write8 c (+ pa (* w 2)) (logand val #xFF))
                    (tc11-dma-write8 c (+ pa (* w 2) 1) (ldb (byte 8 8) val)))))
               (t
                (dotimes (w +tc-blk-words+)
                  (let* ((wi (if rev (- +tc-blk-words+ 1 w) w))
                         (val (if (< w sw)
                                  (logior (tc11-dma-read8 c (+ pa (* w 2)))
                                          (ash (tc11-dma-read8 c (+ pa (* w 2) 1)) 8))
                                  0)))
                    (declare (type u32 wi val))
                    (setf (tc11-dt c) (logand val #xFFFF))
                    (mem-write 8 (+ ea (* wi 2)) (logand val #xFF))
                    (mem-write 8 (+ ea (* wi 2) 1) (ldb (byte 8 8) val))))
                (blk-write m bno ea)))
             (setq pa (+ pa (* sw 2))
                   words (- words sw)
                   p (if rev (- p 1) (+ p 1)))))
         (setf (aref (tc11-pos c) u) p
               (tc11-ba c) (logand pa #xFFFE)
               (tc11-cm c) (dpb (logand (ash pa -16) 3) (byte 2 4) (tc11-cm c))
               (tc11-wc c) (logand (- #x10000 words) #xFFFF))
         (tc-finish c err)))
      (t (tc-finish c 0))))
  nil)

(defdevice tc11 :size 16 :width 16 :order :le :lanes t :state (tc11 c :declared t)
  :rest 0)

(defdevreg tc11 tcst #x00 :place (tc11-st c) :access :ro)
(defdevreg tc11 tccm #x02 :place (tc11-cm c) :reset #x0080 :keep #x7F7F
  :write ((when (not (logbitp 6 (tc11-cm c))) (setf (dev-irq c) 0))
          (when (logbitp 0 written) (tc-exec-cmd c))))
(defdevreg tc11 tcwc #x04 :place (tc11-wc c))
(defdevreg tc11 tcba #x06 :place (tc11-ba c) :keep #xFFFE)
(defdevreg tc11 tcdt #x08 :place (tc11-dt c))

(define-device-access tc11 :read tc11-read :write tc11-write
  :parts (tc11-read-part tc11-write-part))

(defun tc11-tick (c)
  (declare (type tc11 c) (ignore c))
  nil)

(defun tc11-reset (c)
  (declare (type tc11 c))
  (dev-reset c)
  (tc11-registers-reset c)
  (dotimes (u +tc-units+) (setf (aref (tc11-pos c) u) 0))
  nil)
