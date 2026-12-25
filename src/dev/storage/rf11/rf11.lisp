;;;; rf11.lisp - DEC RF11 (RS11) and RC11 (RS64) fixed-head disk controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DEC-RF11] (DEC-11-HRFA-D), [DEC-RC11] (DEC-11-HRCA-D), and [SIMH]
;;;; (PDP11/pdp11_rf.c, PDP11/pdp11_rc.c):
;;;;   - RF11 / RS11: word-addressed fixed-head disk, 262,144 words (512 KiB)
;;;;     per RS11 platter, up to 8 platters (2,097,152 words = 4 MiB).
;;;;     Registers: DCS (+00), WC (+02), CMA (+04), DAR (+06), DAE (+08),
;;;;     DBR (+0A), MA (+0C), ADS (+0E).
;;;;   - RC11 / RS64: 32-word (64-byte) sector fixed-head disk, 65,536 words
;;;;     (128 KiB) per RS64 platter, up to 4 platters (262,144 words = 512 KiB).
;;;;     Registers: RCLA (+00), RCDA (+02), RCER (+04), RCCS (+06), RCWC (+08),
;;;;     RCCA (+0A), RCMN (+0C), RCDB (+0E).

(in-package :dev.storage.rf11)

;;; =============================================================================================
;;; Part 1: RF11 / RS11 Fixed-Head Disk Controller
;;; =============================================================================================

(defconstant +rf-platter-words+ 262144)  ; 512 KiB per RS11 platter

;; DCS bits ([DEC-RF11])
(defconstant +dcs-go+   #x0001)
(defconstant +dcs-ie+   #x0040)
(defconstant +dcs-rdy+  #x0080)
(defconstant +dcs-dclr+ #x0100)
(defconstant +dcs-wce+  #x0400)
(defconstant +dcs-wlo+  #x0800)
(defconstant +dcs-ned+  #x1000)
(defconstant +dcs-err+  #x8000)

(defstruct (rf11 (:include dev))
  (dcs #x0080 :type u16)
  (wc 0 :type u16)
  (cma 0 :type u16)
  (dar 0 :type u16)
  (dae 0 :type u16)
  (dbr 0 :type u16)
  (ma 0 :type u16)
  (ads 0 :type u16)
  (platters 1 :type u32)                 ; 1..8 RS11 platters
  (wp 0 :type u32)
  (present 0 :type u32)
  (blk (make-blk) :type blk)
  (stage 0 :type u32))

(declaim (notinline rf11-dma-read8 rf11-dma-write8))

(defun rf11-dma-read8 (r pa)
  (declare (type rf11 r) (type u64 pa) (ignore r))
  (dev-dma-read8 pa))

(defun rf11-dma-write8 (r pa v)
  (declare (type rf11 r) (type u64 pa) (type u32 v) (ignore r))
  (dev-dma-write8 pa (logand v #xFF))
  nil)

(defun rf-rd16 (r pa)
  (declare (type rf11 r) (type u64 pa))
  (logior (rf11-dma-read8 r pa) (ash (rf11-dma-read8 r (+ pa 1)) 8)))

(defun rf-wr16 (r pa v)
  (declare (type rf11 r) (type u64 pa) (type u32 v))
  (rf11-dma-write8 r pa (logand v #xFF))
  (rf11-dma-write8 r (+ pa 1) (ldb (byte 8 8) v))
  nil)

(defun rf-ensure-stage (r)
  (declare (type rf11 r))
  (when (= (rf11-stage r) 0) (setf (rf11-stage r) (stage-alloc 512)))
  (rf11-stage r))

(defun rf11-attach (r m)
  (declare (type rf11 r) (type blk m))
  (blk-share (rf11-blk r) m)
  (setf (rf11-present r) (if (blk-present-p m) 1 0))
  nil)

(defun rf11-detach (r)
  (declare (type rf11 r))
  (setf (rf11-present r) 0)
  nil)

(defun rf11-set-platters (r n)
  (declare (type rf11 r) (type u32 n))
  (setf (rf11-platters r) (max 1 (min 8 n)))
  nil)

(defun rf11-set-wp (r wp)
  (declare (type rf11 r) (type u32 wp))
  (setf (rf11-wp r) (if (/= wp 0) 1 0))
  nil)

(defun rf11-irq-p (r)
  (declare (type rf11 r))
  (if (/= (dev-irq r) 0) 1 0))

(defun rf-exec-cmd (r)
  (declare (type rf11 r))
  (let* ((dcs (rf11-dcs r))
         (fn (ldb (byte 2 1) dcs))       ; 0=NOP, 1=WRITE, 2=READ, 3=WCHK
         (maxw (* (rf11-platters r) +rf-platter-words+))
         (da (logior (ash (logand (rf11-dae r) #x1F) 16) (rf11-dar r)))
         (wc (logand (- #x10000 (rf11-wc r)) #xFFFF))
         (words (if (= wc 0) #x10000 wc))
         (pa (logior (ash (ldb (byte 2 4) dcs) 16) (logand (rf11-cma r) #xFFFE)))
         (m (rf11-blk r))
         (ea (rf-ensure-stage r))
         (err 0))
    (declare (type u32 dcs fn maxw da wc words ea err) (type u64 pa))
    (setf (dev-irq r) 0
          (rf11-dcs r) (logand dcs #x00FE))
    (cond
      ((= fn 0) nil)
      ((or (= (rf11-present r) 0) (>= da maxw))
       (setq err +dcs-ned+))
      ((and (= fn 1) (or (/= (rf11-wp r) 0) (not (blk-writable-p m))))
       (setq err +dcs-wlo+))
      (t
       (let ((cur-blk #xFFFFFFFF))
         (declare (type u32 cur-blk))
         (loop while (> words 0) do
           (when (>= da maxw)
             (setq err +dcs-ned+)
             (return))
           (let* ((blk-no (ash da -8))   ; 256 words per 512B block
                  (woff (logand da #xFF))
                  (chunk (min words (- 256 woff))))
             (declare (type u32 blk-no woff chunk))
             (when (/= blk-no cur-blk)
               (blk-read m blk-no ea)
               (setq cur-blk blk-no))
             (cond
               ((= fn 2)                 ; READ
                (dotimes (k chunk)
                  (let ((val (logior (mem-read 8 (+ ea (* (+ woff k) 2)))
                                     (ash (mem-read 8 (+ ea (* (+ woff k) 2) 1)) 8))))
                    (declare (type u32 val))
                    (setf (rf11-dbr r) (logand val #xFFFF))
                    (rf-wr16 r (+ pa (* k 2)) val))))
               ((= fn 1)                 ; WRITE
                (dotimes (k chunk)
                  (let ((val (rf-rd16 r (+ pa (* k 2)))))
                    (declare (type u32 val))
                    (setf (rf11-dbr r) (logand val #xFFFF))
                    (mem-write 8 (+ ea (* (+ woff k) 2)) (logand val #xFF))
                    (mem-write 8 (+ ea (* (+ woff k) 2) 1) (ldb (byte 8 8) val))))
                (blk-write m blk-no ea))
               (t                        ; WCHK
                (dotimes (k chunk)
                  (let ((dw (logior (mem-read 8 (+ ea (* (+ woff k) 2)))
                                    (ash (mem-read 8 (+ ea (* (+ woff k) 2) 1)) 8)))
                        (mw (rf-rd16 r (+ pa (* k 2)))))
                    (declare (type u32 dw mw))
                    (when (/= dw mw) (setq err +dcs-wce+) (return))))))
             (setq pa (+ pa (* chunk 2))
                   da (+ da chunk)
                   words (- words chunk))
             (when (/= err 0) (return))))
         (setf (rf11-dar r) (logand da #xFFFF)
               (rf11-dae r) (dpb (logand (ash da -16) #x1F) (byte 5 0) (rf11-dae r))
               (rf11-cma r) (logand pa #xFFFE)
               (rf11-wc r) (logand (- #x10000 words) #xFFFF)
               (rf11-ads r) (logand (ash da -11) #x7F)
               (rf11-dcs r) (dpb (logand (ash pa -16) 3) (byte 2 4) (rf11-dcs r))))))
    (setf (rf11-dcs r) (logior (logand (rf11-dcs r) #x00FE) +dcs-rdy+ err
                               (if (/= err 0) +dcs-err+ 0)))
    (when (logbitp 6 (rf11-dcs r)) (setf (dev-irq r) 1)))
  nil)

(defdevice rf11 :size 16 :width 16 :order :le :lanes t :state (rf11 r :declared t)
  :rest 0)

(defdevreg rf11 dcs #x00 :place (rf11-dcs r) :reset #x0080 :keep #x017F
  :write ((when (logbitp 8 written) (rf11-reset r))
          (when (not (logbitp 6 (rf11-dcs r))) (setf (dev-irq r) 0))
          (when (logbitp 0 written) (rf-exec-cmd r))))
(defdevreg rf11 wc  #x02 :place (rf11-wc r))
(defdevreg rf11 cma #x04 :place (rf11-cma r) :keep #xFFFE)
(defdevreg rf11 dar #x06 :place (rf11-dar r))
(defdevreg rf11 dae #x08 :place (rf11-dae r) :keep #x00FF)
(defdevreg rf11 dbr #x0A :place (rf11-dbr r))
(defdevreg rf11 ma  #x0C :place (rf11-ma r))
(defdevreg rf11 ads #x0E :place (rf11-ads r) :access :ro)

(define-device-access rf11 :read rf11-read :write rf11-write
  :parts (rf11-read-part rf11-write-part))

(defun rf11-tick (r)
  (declare (type rf11 r) (ignore r))
  nil)

(defun rf11-reset (r)
  (declare (type rf11 r))
  (dev-reset r)
  (rf11-registers-reset r)
  nil)

;;; =============================================================================================
;;; Part 2: RC11 / RS64 Fixed-Head Disk Controller
;;; =============================================================================================

(defconstant +rc-platter-words+ 65536)   ; 128 KiB per RS64 platter

(defstruct (rc11 (:include dev))
  (la 0 :type u16)
  (da 0 :type u16)
  (er 0 :type u16)
  (cs #x0080 :type u16)
  (wc 0 :type u16)
  (ca 0 :type u16)
  (mn 0 :type u16)
  (db 0 :type u16)
  (platters 1 :type u32)                 ; 1..4 RS64 platters
  (wp 0 :type u32)
  (present 0 :type u32)
  (blk (make-blk) :type blk)
  (stage 0 :type u32))

(declaim (notinline rc11-dma-read8 rc11-dma-write8))

(defun rc11-dma-read8 (c pa)
  (declare (type rc11 c) (type u64 pa) (ignore c))
  (dev-dma-read8 pa))

(defun rc11-dma-write8 (c pa v)
  (declare (type rc11 c) (type u64 pa) (type u32 v) (ignore c))
  (dev-dma-write8 pa (logand v #xFF))
  nil)

(defun rc-rd16 (c pa)
  (declare (type rc11 c) (type u64 pa))
  (logior (rc11-dma-read8 c pa) (ash (rc11-dma-read8 c (+ pa 1)) 8)))

(defun rc-wr16 (c pa v)
  (declare (type rc11 c) (type u64 pa) (type u32 v))
  (rc11-dma-write8 c pa (logand v #xFF))
  (rc11-dma-write8 c (+ pa 1) (ldb (byte 8 8) v))
  nil)

(defun rc-ensure-stage (c)
  (declare (type rc11 c))
  (when (= (rc11-stage c) 0) (setf (rc11-stage c) (stage-alloc 512)))
  (rc11-stage c))

(defun rc11-attach (c m)
  (declare (type rc11 c) (type blk m))
  (blk-share (rc11-blk c) m)
  (setf (rc11-present c) (if (blk-present-p m) 1 0))
  nil)

(defun rc11-detach (c)
  (declare (type rc11 c))
  (setf (rc11-present c) 0)
  nil)

(defun rc11-set-platters (c n)
  (declare (type rc11 c) (type u32 n))
  (setf (rc11-platters c) (max 1 (min 4 n)))
  nil)

(defun rc11-set-wp (c wp)
  (declare (type rc11 c) (type u32 wp))
  (setf (rc11-wp c) (if (/= wp 0) 1 0))
  nil)

(defun rc11-irq-p (c)
  (declare (type rc11 c))
  (if (/= (dev-irq c) 0) 1 0))

(defun rc-exec-cmd (c)
  (declare (type rc11 c))
  (let* ((cs (rc11-cs c))
         (fn (ldb (byte 2 1) cs))        ; 0=NOP, 1=WRITE, 2=READ, 3=WCHK
         (sec (logand (rc11-da c) #x1FFF)) ; 2048 sectors/platter * 4 = 8192 sectors of 32 words
         (da (ash sec 5))                ; word address (32 words per sector)
         (maxw (* (rc11-platters c) +rc-platter-words+))
         (wc (logand (- #x10000 (rc11-wc c)) #xFFFF))
         (words (if (= wc 0) #x10000 wc))
         (pa (logior (ash (ldb (byte 2 4) cs) 16) (logand (rc11-ca c) #xFFFE)))
         (m (rc11-blk c))
         (ea (rc-ensure-stage c))
         (er 0))
    (declare (type u32 cs fn sec da maxw wc words ea er) (type u64 pa))
    (setf (dev-irq c) 0
          (rc11-er c) 0
          (rc11-cs c) (logand cs #x00FE))
    (cond
      ((= fn 0) nil)
      ((or (= (rc11-present c) 0) (>= da maxw))
       (setq er #x0002))                 ; NED
      ((and (= fn 1) (or (/= (rc11-wp c) 0) (not (blk-writable-p m))))
       (setq er #x0400))                 ; WLO
      (t
       (let ((cur-blk #xFFFFFFFF))
         (declare (type u32 cur-blk))
         (loop while (> words 0) do
           (when (>= da maxw) (setq er #x0002) (return))
           (let* ((blk-no (ash da -8))
                  (woff (logand da #xFF))
                  (chunk (min words (- 256 woff))))
             (declare (type u32 blk-no woff chunk))
             (when (/= blk-no cur-blk) (blk-read m blk-no ea) (setq cur-blk blk-no))
             (cond
               ((= fn 2)
                (dotimes (k chunk)
                  (let ((val (logior (mem-read 8 (+ ea (* (+ woff k) 2)))
                                     (ash (mem-read 8 (+ ea (* (+ woff k) 2) 1)) 8))))
                    (declare (type u32 val))
                    (setf (rc11-db c) (logand val #xFFFF))
                    (rc-wr16 c (+ pa (* k 2)) val))))
               ((= fn 1)
                (dotimes (k chunk)
                  (let ((val (rc-rd16 c (+ pa (* k 2)))))
                    (declare (type u32 val))
                    (setf (rc11-db c) (logand val #xFFFF))
                    (mem-write 8 (+ ea (* (+ woff k) 2)) (logand val #xFF))
                    (mem-write 8 (+ ea (* (+ woff k) 2) 1) (ldb (byte 8 8) val))))
                (blk-write m blk-no ea))
               (t
                (dotimes (k chunk)
                  (let ((dw (logior (mem-read 8 (+ ea (* (+ woff k) 2)))
                                    (ash (mem-read 8 (+ ea (* (+ woff k) 2) 1)) 8)))
                        (mw (rc-rd16 c (+ pa (* k 2)))))
                    (declare (type u32 dw mw))
                    (when (/= dw mw) (setq er #x0001) (return))))))
             (setq pa (+ pa (* chunk 2)) da (+ da chunk) words (- words chunk))
             (when (/= er 0) (return))))
         (setf (rc11-da c) (logand (ash da -5) #x1FFF)
               (rc11-ca c) (logand pa #xFFFE)
               (rc11-wc c) (logand (- #x10000 words) #xFFFF)
               (rc11-cs c) (dpb (logand (ash pa -16) 3) (byte 2 4) (rc11-cs c))))))
    (setf (rc11-er c) (logand er #xFFFF)
          (rc11-cs c) (logior (logand (rc11-cs c) #x00FE) #x0080 (if (/= er 0) #x8000 0)))
    (when (logbitp 6 (rc11-cs c)) (setf (dev-irq c) 1)))
  nil)

(defdevice rc11 :size 16 :width 16 :order :le :lanes t :state (rc11 c :declared t)
  :rest 0)

(defdevreg rc11 rcla #x00 :place (rc11-la c) :access :ro)
(defdevreg rc11 rcda #x02 :place (rc11-da c) :keep #x1FFF)
(defdevreg rc11 rcer #x04 :place (rc11-er c) :access :ro)
(defdevreg rc11 rccs #x06 :place (rc11-cs c) :reset #x0080 :keep #x007F
  :write ((when (not (logbitp 6 (rc11-cs c))) (setf (dev-irq c) 0))
          (when (logbitp 0 written) (rc-exec-cmd c))))
(defdevreg rc11 rcwc #x08 :place (rc11-wc c))
(defdevreg rc11 rcca #x0A :place (rc11-ca c) :keep #xFFFE)
(defdevreg rc11 rcmn #x0C :place (rc11-mn c))
(defdevreg rc11 rcdb #x0E :place (rc11-db c))

(define-device-access rc11 :read rc11-read :write rc11-write
  :parts (rc11-read-part rc11-write-part))

(defun rc11-tick (c)
  (declare (type rc11 c) (ignore c))
  nil)

(defun rc11-reset (c)
  (declare (type rc11 c))
  (dev-reset c)
  (rc11-registers-reset c)
  nil)
