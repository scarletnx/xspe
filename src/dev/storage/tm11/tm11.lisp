;;;; tm11.lisp - DEC TM11/TU10 and TS11/TSV05/TS05 magnetic tape controllers (SIMH .tap framing).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DEC-TM11] (DEC-11-HTMAA-D), [DEC-TS11] (EK-TS11-UG), and [SIMH]
;;;; (PDP11/pdp11_tm.c, PDP11/pdp11_ts.c, sim_tape.c):
;;;;   - SIMH .tap container format over DEV.STORAGE.BLK:
;;;;     4-byte LE record length L, even-padded payload, 4-byte trailing L;
;;;;     0x00000000 = tape mark (EOF), 0xFFFFFFFF = end of medium (EOM),
;;;;     0xFFFFFFFE = erase gap.
;;;;   - TM11 / TU10: MTS (+00), MTC (+02), MTBRC (+04), MTCMA (+06), MTD (+08),
;;;;     MTRD (+0A); 8 drives; OFFL/READ/WRITE/WEOF/SPACEF/SPACER/WIRG/REW.
;;;;   - TS11 / TSV05 / TS05: TSDB (+00), TSSR (+02); command packets & 7-word
;;;;     status message buffer in host memory.

(in-package :dev.storage.tm11)

(defconstant +tm-units+ 8)
(defconstant +tap-tm+  #x00000000)
(defconstant +tap-eom+ #xFFFFFFFF)
(defconstant +tap-gap+ #xFFFFFFFE)
(defconstant +tap-max-rec+ 65536)

;; Tape I/O result codes
(defconstant +tap-ok+  0)
(defconstant +tap-eof+ 1)
(defconstant +tap-eom-res+ 2)
(defconstant +tap-bot-res+ 3)
(defconstant +tap-err+ 4)

;;; ---- SIMH .tap Byte-Stream Framing Helpers over BLK -----------------------------------------

(defun tap-rd8 (m ea pos)
  (declare (type blk m) (type u32 ea) (type u64 pos))
  (let ((bno (ash pos -9))
        (off (logand pos 511)))
    (declare (type u64 bno) (type u32 off))
    (blk-read m bno ea)
    (mem-read 8 (+ ea off))))

(defun tap-wr8 (m ea pos v)
  (declare (type blk m) (type u32 ea v) (type u64 pos))
  (let ((bno (ash pos -9))
        (off (logand pos 511)))
    (declare (type u64 bno) (type u32 off))
    (blk-read m bno ea)
    (mem-write 8 (+ ea off) (logand v #xFF))
    (blk-write m bno ea))
  nil)

(defun tap-rd32 (m ea pos)
  (declare (type blk m) (type u32 ea) (type u64 pos))
  (logior (tap-rd8 m ea pos)
          (ash (tap-rd8 m ea (+ pos 1)) 8)
          (ash (tap-rd8 m ea (+ pos 2)) 16)
          (ash (tap-rd8 m ea (+ pos 3)) 24)))

(defun tap-wr32 (m ea pos v)
  (declare (type blk m) (type u32 ea v) (type u64 pos))
  (tap-wr8 m ea pos (logand v #xFF))
  (tap-wr8 m ea (+ pos 1) (ldb (byte 8 8) v))
  (tap-wr8 m ea (+ pos 2) (ldb (byte 8 16) v))
  (tap-wr8 m ea (+ pos 3) (ldb (byte 8 24) v))
  nil)

(defun tap-even (n)
  (declare (type u32 n))
  (logand (+ n 1) #xFFFFFFFE))

;;; =============================================================================================
;;; Part 1: TM11 / TU10 Magnetic Tape Controller
;;; =============================================================================================

;; MTS bits ([DEC-TM11])
(defconstant +mts-tur+  #x0001)           ; Tape unit ready
(defconstant +mts-rws+  #x0002)           ; Rewind status
(defconstant +mts-wrl+  #x0004)           ; Write lock
(defconstant +mts-bot+  #x0020)           ; Beginning of tape
(defconstant +mts-selr+ #x0040)           ; Select remote
(defconstant +mts-rle+  #x0200)           ; Record length error
(defconstant +mts-eot+  #x0400)           ; End of tape
(defconstant +mts-eof+  #x4000)           ; End of file (tape mark)
(defconstant +mts-ilc+  #x8000)           ; Illegal command

;; MTC bits ([DEC-TM11])
(defconstant +mtc-go+   #x0001)
(defconstant +mtc-ie+   #x0040)
(defconstant +mtc-rdy+  #x0080)
(defconstant +mtc-pclr+ #x1000)
(defconstant +mtc-err+  #x8000)

;; MTC functions (bits 3:1)
(defconstant +tm-fn-offl+   0)
(defconstant +tm-fn-read+   1)
(defconstant +tm-fn-write+  2)
(defconstant +tm-fn-weof+   3)
(defconstant +tm-fn-spacef+ 4)
(defconstant +tm-fn-spacer+ 5)
(defconstant +tm-fn-wirg+   6)
(defconstant +tm-fn-rew+    7)

(defstruct (tm11 (:include dev))
  (mts #x0061 :type u16)                 ; SELR | BOT | TUR
  (mtc #x0080 :type u16)                 ; CUR/RDY
  (brc 0 :type u16)
  (cma 0 :type u16)
  (mtd 0 :type u16)
  (mtrd 0 :type u16)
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
  (pos (make-array 8 :element-type 'u64 :initial-element 0) :type (simple-array u64 (8)))
  (eot (make-array 8 :element-type 'u8 :initial-element 0) :type (simple-array u8 (8)))
  (stage 0 :type u32))

(declaim (notinline tm11-dma-read8 tm11-dma-write8))

(defun tm11-dma-read8 (tm pa)
  (declare (type tm11 tm) (type u64 pa) (ignore tm))
  (dev-dma-read8 pa))

(defun tm11-dma-write8 (tm pa v)
  (declare (type tm11 tm) (type u64 pa) (type u32 v) (ignore tm))
  (dev-dma-write8 pa (logand v #xFF))
  nil)

(defun tm-unit-blk (tm u)
  (declare (type tm11 tm) (type u32 u))
  (case (logand u 7)
    (0 (tm11-blk0 tm)) (1 (tm11-blk1 tm)) (2 (tm11-blk2 tm)) (3 (tm11-blk3 tm))
    (4 (tm11-blk4 tm)) (5 (tm11-blk5 tm)) (6 (tm11-blk6 tm)) (t (tm11-blk7 tm))))

(defun tm-ensure-stage (tm)
  (declare (type tm11 tm))
  (when (= (tm11-stage tm) 0) (setf (tm11-stage tm) (stage-alloc 512)))
  (tm11-stage tm))

(defun tm11-attach (tm u m)
  (declare (type tm11 tm) (type u32 u) (type blk m))
  (when (< u +tm-units+)
    (blk-share (tm-unit-blk tm u) m)
    (setf (aref (tm11-present tm) u) (if (blk-present-p m) 1 0)
          (aref (tm11-pos tm) u) 0
          (aref (tm11-eot tm) u) 0))
  nil)

(defun tm11-detach (tm u)
  (declare (type tm11 tm) (type u32 u))
  (when (< u +tm-units+)
    (setf (aref (tm11-present tm) u) 0 (aref (tm11-pos tm) u) 0))
  nil)

(defun tm11-set-wp (tm u wp)
  (declare (type tm11 tm) (type u32 u wp))
  (when (< u +tm-units+) (setf (aref (tm11-wp tm) u) (if (/= wp 0) 1 0)))
  nil)

(defun tm11-rewind (tm u)
  (declare (type tm11 tm) (type u32 u))
  (when (< u +tm-units+)
    (setf (aref (tm11-pos tm) u) 0 (aref (tm11-eot tm) u) 0))
  nil)

(defun tm11-irq-p (tm)
  (declare (type tm11 tm))
  (if (/= (dev-irq tm) 0) 1 0))

(defun tm-finish (tm err-bits)
  (declare (type tm11 tm) (type u32 err-bits))
  (setf (tm11-mts tm) (logand (logior (logand (tm11-mts tm) #x007F) err-bits) #xFFFF)
        (tm11-mtc tm) (logand (logior (logand (tm11-mtc tm) #x7FFE) +mtc-rdy+
                                      (if (/= (logand err-bits #xFF80) 0) +mtc-err+ 0))
                              #xFFFF))
  (when (logbitp 6 (tm11-mtc tm)) (setf (dev-irq tm) 1))
  nil)

(defun tm-exec-cmd (tm)
  (declare (type tm11 tm))
  (let* ((mtc (tm11-mtc tm))
         (fn (ldb (byte 3 1) mtc))
         (u (ldb (byte 3 8) mtc))
         (m (tm-unit-blk tm u))
         (ea (tm-ensure-stage tm)))
    (declare (type u32 mtc fn u ea))
    (setf (dev-irq tm) 0
          (tm11-mtc tm) (logand mtc #x7FFE)
          (tm11-mts tm) (logand (tm11-mts tm) #x007F))
    (when (= (aref (tm11-present tm) u) 0)
      (tm-finish tm +mts-ilc+)
      (return-from tm-exec-cmd nil))
    (cond
      ((= fn +tm-fn-offl+)
       (setf (aref (tm11-pos tm) u) 0 (aref (tm11-eot tm) u) 0)
       (tm-finish tm 0))
      ((= fn +tm-fn-rew+)
       (setf (aref (tm11-pos tm) u) 0 (aref (tm11-eot tm) u) 0)
       (tm-finish tm 0))
      ((= fn +tm-fn-read+)
       (let* ((p (aref (tm11-pos tm) u))
              (hdr (if (< (+ p 4) (blk-bytes m)) (tap-rd32 m ea p) +tap-eom+))
              (bc (logand (- #x10000 (tm11-brc tm)) #xFFFF))
              (req (if (= bc 0) #x10000 bc))
              (pa (logior (ash (ldb (byte 2 4) mtc) 16) (tm11-cma tm))))
         (declare (type u64 p pa) (type u32 hdr bc req))
         (cond
           ((= hdr +tap-tm+)
            (setf (aref (tm11-pos tm) u) (+ p 4))
            (tm-finish tm +mts-eof+))
           ((= hdr +tap-eom+)
            (setf (aref (tm11-eot tm) u) 1)
            (tm-finish tm +mts-eot+))
           (t
            (let* ((rlen (min (logand hdr #x00FFFFFF) +tap-max-rec+))
                   (copy (min rlen req)))
              (declare (type u32 rlen copy))
              (dotimes (i copy)
                (let ((b (tap-rd8 m ea (+ p 4 i))))
                  (declare (type u32 b))
                  (setf (tm11-mtd tm) b)
                  (tm11-dma-write8 tm (+ pa i) b)))
              (setf (aref (tm11-pos tm) u) (+ p 4 (tap-even rlen) 4)
                    (tm11-cma tm) (logand (+ pa copy) #xFFFF)
                    (tm11-mtc tm) (dpb (logand (ash (+ pa copy) -16) 3) (byte 2 4) (tm11-mtc tm))
                    (tm11-brc tm) (logand (+ (tm11-brc tm) copy) #xFFFF))
              (tm-finish tm (if (> rlen req) +mts-rle+ 0)))))))
      ((or (= fn +tm-fn-write+) (= fn +tm-fn-wirg+))
       (if (or (/= (aref (tm11-wp tm) u) 0) (not (blk-writable-p m)))
           (tm-finish tm +mts-ilc+)
           (let* ((p (aref (tm11-pos tm) u))
                  (bc (logand (- #x10000 (tm11-brc tm)) #xFFFF))
                  (n (if (= bc 0) #x10000 bc))
                  (en (tap-even n))
                  (pa (logior (ash (ldb (byte 2 4) mtc) 16) (tm11-cma tm))))
             (declare (type u64 p pa) (type u32 bc n en))
             (tap-wr32 m ea p n)
             (dotimes (i n)
               (let ((b (tm11-dma-read8 tm (+ pa i))))
                 (declare (type u32 b))
                 (setf (tm11-mtd tm) b)
                 (tap-wr8 m ea (+ p 4 i) b)))
             (when (> en n) (tap-wr8 m ea (+ p 4 n) 0))
             (tap-wr32 m ea (+ p 4 en) n)
             (let ((np (+ p 4 en 4)))
               (declare (type u64 np))
               (tap-wr32 m ea np +tap-eom+)
               (setf (aref (tm11-pos tm) u) np
                     (tm11-cma tm) (logand (+ pa n) #xFFFF)
                     (tm11-mtc tm) (dpb (logand (ash (+ pa n) -16) 3) (byte 2 4) (tm11-mtc tm))
                     (tm11-brc tm) 0))
             (tm-finish tm 0))))
      ((= fn +tm-fn-weof+)
       (if (or (/= (aref (tm11-wp tm) u) 0) (not (blk-writable-p m)))
           (tm-finish tm +mts-ilc+)
           (let ((p (aref (tm11-pos tm) u)))
             (declare (type u64 p))
             (tap-wr32 m ea p +tap-tm+)
             (tap-wr32 m ea (+ p 4) +tap-eom+)
             (setf (aref (tm11-pos tm) u) (+ p 4))
             (tm-finish tm 0))))
      ((= fn +tm-fn-spacef+)
       (let ((cnt (logand (- #x10000 (tm11-brc tm)) #xFFFF))
             (err 0))
         (declare (type u32 cnt err))
         (when (= cnt 0) (setq cnt #x10000))
         (loop while (> cnt 0) do
           (let* ((p (aref (tm11-pos tm) u))
                  (hdr (if (< (+ p 4) (blk-bytes m)) (tap-rd32 m ea p) +tap-eom+)))
             (declare (type u64 p) (type u32 hdr))
             (cond
               ((= hdr +tap-tm+)
                (setf (aref (tm11-pos tm) u) (+ p 4))
                (setq cnt (- cnt 1) err +mts-eof+)
                (return))
               ((= hdr +tap-eom+)
                (setf (aref (tm11-eot tm) u) 1)
                (setq err +mts-eot+)
                (return))
               (t
                (let ((rlen (min (logand hdr #x00FFFFFF) +tap-max-rec+)))
                  (declare (type u32 rlen))
                  (setf (aref (tm11-pos tm) u) (+ p 4 (tap-even rlen) 4))
                  (setq cnt (- cnt 1)))))))
         (setf (tm11-brc tm) (logand (- #x10000 cnt) #xFFFF))
         (tm-finish tm err)))
      ((= fn +tm-fn-spacer+)
       (let ((cnt (logand (- #x10000 (tm11-brc tm)) #xFFFF))
             (err 0))
         (declare (type u32 cnt err))
         (when (= cnt 0) (setq cnt #x10000))
         (loop while (> cnt 0) do
           (let ((p (aref (tm11-pos tm) u)))
             (declare (type u64 p))
             (when (< p 4) (return))
             (let ((trl (tap-rd32 m ea (- p 4))))
               (declare (type u32 trl))
               (cond
                 ((= trl +tap-tm+)
                  (setf (aref (tm11-pos tm) u) (- p 4))
                  (setq cnt (- cnt 1) err +mts-eof+)
                  (return))
                 (t
                  (let ((step (+ 4 (tap-even (min (logand trl #x00FFFFFF) +tap-max-rec+)) 4)))
                    (declare (type u32 step))
                    (setf (aref (tm11-pos tm) u) (if (>= p step) (- p step) 0))
                    (setq cnt (- cnt 1))))))))
         (setf (tm11-brc tm) (logand (- #x10000 cnt) #xFFFF))
         (tm-finish tm err)))
      (t (tm-finish tm +mts-ilc+))))
  nil)

(defdevice tm11 :size 16 :width 16 :order :le :lanes t :state (tm11 tm :declared t)
  :rest 0)

(defdevreg tm11 mts #x00 :access :ro
  :read (let* ((u (ldb (byte 3 8) (tm11-mtc tm)))
               (pres (/= (aref (tm11-present tm) u) 0))
               (wp (/= (aref (tm11-wp tm) u) 0))
               (bot (= (aref (tm11-pos tm) u) 0))
               (eot (/= (aref (tm11-eot tm) u) 0)))
          (declare (type u32 u))
          (logand (logior (logand (tm11-mts tm) #xFF80)
                          (if pres (logior +mts-tur+ +mts-selr+) 0)
                          (if wp +mts-wrl+ 0)
                          (if bot +mts-bot+ 0)
                          (if eot +mts-eot+ 0))
                  #xFFFF)))
(defdevreg tm11 mtc #x02 :place (tm11-mtc tm) :reset #x0080 :keep #x7F7F
  :write ((when (logbitp 12 written) (tm11-reset tm))
          (when (not (logbitp 6 (tm11-mtc tm))) (setf (dev-irq tm) 0))
          (when (logbitp 0 written) (tm-exec-cmd tm))))
(defdevreg tm11 mtbrc #x04 :place (tm11-brc tm))
(defdevreg tm11 mtcma #x06 :place (tm11-cma tm))
(defdevreg tm11 mtd   #x08 :place (tm11-mtd tm))
(defdevreg tm11 mtrd  #x0A :place (tm11-mtrd tm) :access :ro)

(define-device-access tm11 :read tm11-read :write tm11-write
  :parts (tm11-read-part tm11-write-part))

(defun tm11-tick (tm)
  (declare (type tm11 tm) (ignore tm))
  nil)

(defun tm11-reset (tm)
  (declare (type tm11 tm))
  (dev-reset tm)
  (tm11-registers-reset tm)
  (setf (tm11-mts tm) #x0061)
  nil)

;;; =============================================================================================
;;; Part 2: TS11 / TSV05 / TS05 Packet-Mode Magnetic Tape Controller
;;; =============================================================================================

;; TSSR bits ([DEC-TS11])
(defconstant +tssr-sc+  #x8000)          ; Special condition
(defconstant +tssr-rmr+ #x1000)          ; Register modification refused
(defconstant +tssr-ssr+ #x0080)          ; Subsystem ready
(defconstant +tssr-ofl+ #x0040)          ; Off-line

;; TS11 command codes (cmd header bits 4:0)
(defconstant +ts-read+   #x01)
(defconstant +ts-setchr+ #x04)
(defconstant +ts-write+  #x05)
(defconstant +ts-wsm+    #x06)           ; Write tape mark
(defconstant +ts-pos+    #x08)           ; Position (space/rewind)
(defconstant +ts-format+ #x09)
(defconstant +ts-ctl+    #x0A)
(defconstant +ts-init+   #x0B)
(defconstant +ts-gstat+  #x0F)

;; Extended status word 0 (XS0) bits
(defconstant +xs0-tmk+  #x8000)          ; Tape mark detected
(defconstant +xs0-rls+  #x4000)          ; Record length short
(defconstant +xs0-rll+  #x0400)          ; Record length long
(defconstant +xs0-wlk+  #x0200)          ; Write locked
(defconstant +xs0-eot+  #x0080)          ; End of tape
(defconstant +xs0-bot+  #x0040)          ; Beginning of tape
(defconstant +xs0-onl+  #x0020)          ; On-line

(defstruct (ts11 (:include dev))
  (tsdb 0 :type u16)
  (tssr #x0080 :type u16)                ; SSR
  (msg-pa 0 :type u64)                   ; Message buffer address from SETCHR
  (msg-len 14 :type u32)
  (chr-mode 0 :type u16)
  (present 0 :type u32)
  (wp 0 :type u32)
  (pos 0 :type u64)
  (eot 0 :type u32)
  (blk (make-blk) :type blk)
  (stage 0 :type u32))

(declaim (notinline ts11-dma-read8 ts11-dma-write8))

(defun ts11-dma-read8 (ts pa)
  (declare (type ts11 ts) (type u64 pa) (ignore ts))
  (dev-dma-read8 pa))

(defun ts11-dma-write8 (ts pa v)
  (declare (type ts11 ts) (type u64 pa) (type u32 v) (ignore ts))
  (dev-dma-write8 pa (logand v #xFF))
  nil)

(defun ts-rd16 (ts pa)
  (declare (type ts11 ts) (type u64 pa))
  (logior (ts11-dma-read8 ts pa) (ash (ts11-dma-read8 ts (+ pa 1)) 8)))

(defun ts-wr16 (ts pa v)
  (declare (type ts11 ts) (type u64 pa) (type u32 v))
  (ts11-dma-write8 ts pa (logand v #xFF))
  (ts11-dma-write8 ts (+ pa 1) (ldb (byte 8 8) v))
  nil)

(defun ts-ensure-stage (ts)
  (declare (type ts11 ts))
  (when (= (ts11-stage ts) 0) (setf (ts11-stage ts) (stage-alloc 512)))
  (ts11-stage ts))

(defun ts11-attach (ts m)
  (declare (type ts11 ts) (type blk m))
  (blk-share (ts11-blk ts) m)
  (setf (ts11-present ts) (if (blk-present-p m) 1 0)
        (ts11-pos ts) 0 (ts11-eot ts) 0)
  nil)

(defun ts11-detach (ts)
  (declare (type ts11 ts))
  (setf (ts11-present ts) 0 (ts11-pos ts) 0)
  nil)

(defun ts11-set-wp (ts wp)
  (declare (type ts11 ts) (type u32 wp))
  (setf (ts11-wp ts) (if (/= wp 0) 1 0))
  nil)

(defun ts11-rewind (ts)
  (declare (type ts11 ts))
  (setf (ts11-pos ts) 0 (ts11-eot ts) 0)
  nil)

(defun ts11-irq-p (ts)
  (declare (type ts11 ts))
  (if (/= (dev-irq ts) 0) 1 0))

(defun ts-write-msg (ts hdr xs0 rbpcr tc ie)
  (declare (type ts11 ts) (type u32 hdr xs0 rbpcr tc ie))
  (let ((mpa (ts11-msg-pa ts))
        (full-xs0 (logior xs0
                          (if (/= (ts11-present ts) 0) +xs0-onl+ 0)
                          (if (= (ts11-pos ts) 0) +xs0-bot+ 0)
                          (if (/= (ts11-eot ts) 0) +xs0-eot+ 0)
                          (if (/= (ts11-wp ts) 0) +xs0-wlk+ 0))))
    (declare (type u64 mpa) (type u32 full-xs0))
    (when (/= mpa 0)
      (ts-wr16 ts mpa (logior #x8000 (logand hdr #x001F))) ; msghdr
      (ts-wr16 ts (+ mpa 2) 14)                             ; msglen
      (ts-wr16 ts (+ mpa 4) (logand full-xs0 #xFFFF))       ; xs0
      (ts-wr16 ts (+ mpa 6) 0)                              ; xs1
      (ts-wr16 ts (+ mpa 8) 0)                              ; xs2
      (ts-wr16 ts (+ mpa 10) 0)                             ; xs3
      (ts-wr16 ts (+ mpa 12) (logand rbpcr #xFFFF)))        ; residual count
    (setf (ts11-tssr ts) (logand (logior +tssr-ssr+ (ash (logand tc 7) 1)
                                         (if (/= tc 0) +tssr-sc+ 0)
                                         (if (= (ts11-present ts) 0) +tssr-ofl+ 0))
                                 #xFFFF))
    (when (/= ie 0) (setf (dev-irq ts) 1)))
  nil)

(defun ts-exec-pkt (ts db-word)
  (declare (type ts11 ts) (type u32 db-word))
  ;; TSDB encodes 18-bit command packet address: bits 15:2 = A15:2, bits 1:0 = A17:16
  (let* ((pkt-pa (logior (ash (logand db-word 3) 16) (logand db-word #xFFFC)))
         (hdr (ts-rd16 ts pkt-pa))
         (ba-lo (ts-rd16 ts (+ pkt-pa 2)))
         (ba-hi (ts-rd16 ts (+ pkt-pa 4)))
         (cnt (ts-rd16 ts (+ pkt-pa 6)))
         (buf-pa (logior (ash (logand ba-hi #x003F) 16) ba-lo))
         (ccode (logand hdr #x1F))
         (cmode (ldb (byte 3 8) hdr))
         (ie (if (logbitp 7 hdr) 1 0))
         (m (ts11-blk ts))
         (ea (ts-ensure-stage ts)))
    (declare (type u64 pkt-pa buf-pa) (type u32 hdr ba-lo ba-hi cnt ccode cmode ie ea))
    (setf (dev-irq ts) 0)
    (cond
      ((= ccode +ts-setchr+)
       (let ((c-lo (ts-rd16 ts buf-pa))
             (c-hi (ts-rd16 ts (+ buf-pa 2)))
             (mlen (ts-rd16 ts (+ buf-pa 4)))
             (mode (ts-rd16 ts (+ buf-pa 6))))
         (declare (type u32 c-lo c-hi mlen mode))
         (setf (ts11-msg-pa ts) (logior (ash (logand c-hi #x003F) 16) c-lo)
               (ts11-msg-len ts) mlen
               (ts11-chr-mode ts) (logand mode #xFFFF))
         (ts-write-msg ts hdr 0 0 0 ie)))
      ((= ccode +ts-init+)
       (setf (ts11-pos ts) 0 (ts11-eot ts) 0)
       (ts-write-msg ts hdr 0 0 0 ie))
      ((= ccode +ts-gstat+)
       (ts-write-msg ts hdr 0 0 0 ie))
      ((= (ts11-present ts) 0)
       (ts-write-msg ts hdr 0 cnt 2 ie))
      ((= ccode +ts-read+)
       (let* ((p (ts11-pos ts))
              (rhdr (if (< (+ p 4) (blk-bytes m)) (tap-rd32 m ea p) +tap-eom+)))
         (declare (type u64 p) (type u32 rhdr))
         (cond
           ((= rhdr +tap-tm+)
            (setf (ts11-pos ts) (+ p 4))
            (ts-write-msg ts hdr +xs0-tmk+ cnt 1 ie))
           ((= rhdr +tap-eom+)
            (setf (ts11-eot ts) 1)
            (ts-write-msg ts hdr +xs0-eot+ cnt 1 ie))
           (t
            (let* ((rlen (min (logand rhdr #x00FFFFFF) +tap-max-rec+))
                   (copy (min rlen cnt))
                   (xs0 (cond ((< rlen cnt) +xs0-rls+)
                              ((> rlen cnt) +xs0-rll+)
                              (t 0)))
                   (tc (if (> rlen cnt) 1 0)))
              (declare (type u32 rlen copy xs0 tc))
              (dotimes (i copy) (ts11-dma-write8 ts (+ buf-pa i) (tap-rd8 m ea (+ p 4 i))))
              (setf (ts11-pos ts) (+ p 4 (tap-even rlen) 4))
              (ts-write-msg ts hdr xs0 (if (>= cnt copy) (- cnt copy) 0) tc ie))))))
      ((= ccode +ts-write+)
       (if (or (/= (ts11-wp ts) 0) (not (blk-writable-p m)))
           (ts-write-msg ts hdr +xs0-wlk+ cnt 3 ie)
           (let* ((p (ts11-pos ts))
                  (en (tap-even cnt)))
             (declare (type u64 p) (type u32 en))
             (tap-wr32 m ea p cnt)
             (dotimes (i cnt) (tap-wr8 m ea (+ p 4 i) (ts11-dma-read8 ts (+ buf-pa i))))
             (when (> en cnt) (tap-wr8 m ea (+ p 4 cnt) 0))
             (tap-wr32 m ea (+ p 4 en) cnt)
             (tap-wr32 m ea (+ p 4 en 4) +tap-eom+)
             (setf (ts11-pos ts) (+ p 4 en 4))
             (ts-write-msg ts hdr 0 0 0 ie))))
      ((= ccode +ts-wsm+)
       (if (or (/= (ts11-wp ts) 0) (not (blk-writable-p m)))
           (ts-write-msg ts hdr +xs0-wlk+ 0 3 ie)
           (let ((p (ts11-pos ts)))
             (declare (type u64 p))
             (tap-wr32 m ea p +tap-tm+)
             (tap-wr32 m ea (+ p 4) +tap-eom+)
             (setf (ts11-pos ts) (+ p 4))
             (ts-write-msg ts hdr 0 0 0 ie))))
      ((or (= ccode +ts-pos+) (= ccode +ts-ctl+))
       (cond
         ((or (= ccode +ts-ctl+) (= cmode 2)) ; Rewind
          (setf (ts11-pos ts) 0 (ts11-eot ts) 0)
          (ts-write-msg ts hdr 0 0 0 ie))
         ((= cmode 0)                    ; Space records forward
          (let ((rem cnt) (xs0 0) (tc 0))
            (declare (type u32 rem xs0 tc))
            (loop while (> rem 0) do
              (let* ((p (ts11-pos ts))
                     (rhdr (if (< (+ p 4) (blk-bytes m)) (tap-rd32 m ea p) +tap-eom+)))
                (declare (type u64 p) (type u32 rhdr))
                (cond
                  ((= rhdr +tap-tm+)
                   (setf (ts11-pos ts) (+ p 4))
                   (setq rem (- rem 1) xs0 +xs0-tmk+ tc 1) (return))
                  ((= rhdr +tap-eom+)
                   (setf (ts11-eot ts) 1)
                   (setq xs0 +xs0-eot+ tc 1) (return))
                  (t
                   (let ((rlen (min (logand rhdr #x00FFFFFF) +tap-max-rec+)))
                     (declare (type u32 rlen))
                     (setf (ts11-pos ts) (+ p 4 (tap-even rlen) 4))
                     (setq rem (- rem 1)))))))
            (ts-write-msg ts hdr xs0 rem tc ie)))
         (t                              ; Space records reverse
          (let ((rem cnt) (xs0 0) (tc 0))
            (declare (type u32 rem xs0 tc))
            (loop while (> rem 0) do
              (let ((p (ts11-pos ts)))
                (declare (type u64 p))
                (when (< p 4) (setq xs0 +xs0-bot+ tc 1) (return))
                (let ((trl (tap-rd32 m ea (- p 4))))
                  (declare (type u32 trl))
                  (if (= trl +tap-tm+)
                      (progn (setf (ts11-pos ts) (- p 4))
                             (setq rem (- rem 1) xs0 +xs0-tmk+ tc 1) (return))
                      (let ((step (+ 4 (tap-even (min (logand trl #x00FFFFFF) +tap-max-rec+)) 4)))
                        (declare (type u32 step))
                        (setf (ts11-pos ts) (if (>= p step) (- p step) 0))
                        (setq rem (- rem 1)))))))
            (ts-write-msg ts hdr xs0 rem tc ie)))))
      (t (ts-write-msg ts hdr 0 0 0 ie))))
  nil)

(defdevice ts11 :size 4 :width 16 :order :le :lanes t :state (ts11 ts :declared t)
  :rest 0)

(defdevreg ts11 tsdb #x00 :place (ts11-tsdb ts)
  :write ((ts-exec-pkt ts (ts11-tsdb ts))))
(defdevreg ts11 tssr #x02 :place (ts11-tssr ts) :reset #x0080 :access :ro
  :write ((ts11-reset ts)))

(define-device-access ts11 :read ts11-read :write ts11-write
  :parts (ts11-read-part ts11-write-part))

(defun ts11-tick (ts)
  (declare (type ts11 ts) (ignore ts))
  nil)

(defun ts11-reset (ts)
  (declare (type ts11 ts))
  (dev-reset ts)
  (setf (ts11-tsdb ts) 0
        (ts11-tssr ts) (logior +tssr-ssr+ (if (= (ts11-present ts) 0) +tssr-ofl+ 0))
        (ts11-msg-pa ts) 0)
  nil)
