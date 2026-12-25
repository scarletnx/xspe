;;;; rx11.lisp - DEC RX11/RXV11 (RX01) and RX211/RXV21 (RX02) floppy disk controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DEC-RX11] (EK-RX01-MM), [DEC-RX211] (EK-RX02-UG), and [SIMH]
;;;; (PDP11/pdp11_rx.c, PDP11/pdp11_ry.c):
;;;;   - RX11 / RXV11 (RX01): 2 drives, 77 tracks x 26 sectors x 128 bytes,
;;;;     PIO fill/empty buffer, write/read sector, read status, write deleted
;;;;     data, read error code via RXCS (+00) and RXDB (+02).
;;;;   - RX211 / RXV21 (RX02): 2 drives, single-density (128B) or double-density
;;;;     (256B) sectors, 18-bit/22-bit DMA fill/empty buffer, set media density
;;;;     via RX2CS (+00) and RX2DB (+02).

(in-package :dev.storage.rx11)

(defconstant +rx-tracks+ 77)
(defconstant +rx-spt+ 26)
(defconstant +rx01-sec-bytes+ 128)
(defconstant +rx02-sec-bytes+ 256)

;; RXCS / RX2CS bits ([DEC-RX11], [DEC-RX211])
(defconstant +rxcs-go+   #x0001)
(defconstant +rxcs-unit+ #x0010)
(defconstant +rxcs-done+ #x0020)
(defconstant +rxcs-ie+   #x0040)
(defconstant +rxcs-tr+   #x0080)
(defconstant +rxcs-den+  #x0100)
(defconstant +rxcs-rx02+ #x0800)
(defconstant +rxcs-init+ #x4000)
(defconstant +rxcs-err+  #x8000)

;; Function codes (CS bits 3:1)
(defconstant +fn-fill+   0)
(defconstant +fn-empty+  1)
(defconstant +fn-write+  2)
(defconstant +fn-read+   3)
(defconstant +fn-setden+ 4)
(defconstant +fn-rdstat+ 5)
(defconstant +fn-wrdel+  6)
(defconstant +fn-rderr+  7)

;; FSM states
(defconstant +st-idle+   0)
(defconstant +st-fill+   1)
(defconstant +st-empty+  2)
(defconstant +st-rw-sa+  3)
(defconstant +st-rw-ta+  4)
(defconstant +st-wc+     5)
(defconstant +st-ba+     6)
(defconstant +st-den+    7)

;; Error status bits (ES)
(defconstant +es-crc+    #x0001)
(defconstant +es-init+   #x0004)
(defconstant +es-den+    #x0020)
(defconstant +es-del+    #x0040)
(defconstant +es-rdy+    #x0080)
(defconstant +es-dd+     #x0010)         ; Double density flag (RX02)

;;; =============================================================================================
;;; Part 1: RX11 / RXV11 (RX01 Single-Density Floppy Controller)
;;; =============================================================================================

(defstruct (rx11 (:include dev))
  (cs #x0020 :type u16)                  ; DONE=1
  (db 0 :type u16)
  (es #x0084 :type u16)                  ; DRVRDY | INITDONE
  (errcode 0 :type u16)
  (state +st-idle+ :type u32)
  (func 0 :type u32)
  (unit 0 :type u32)
  (sa 1 :type u32)
  (ta 0 :type u32)
  (bptr 0 :type u32)
  (sbuf (make-array 128 :element-type 'u8 :initial-element 0) :type (simple-array u8 (128)))
  (blk0 (make-blk) :type blk)
  (blk1 (make-blk) :type blk)
  (present (make-array 2 :element-type 'u8 :initial-element 0) :type (simple-array u8 (2)))
  (wp (make-array 2 :element-type 'u8 :initial-element 0) :type (simple-array u8 (2)))
  (stage 0 :type u32))

(defun rx1-unit-blk (r u)
  (declare (type rx11 r) (type u32 u))
  (if (= (logand u 1) 0) (rx11-blk0 r) (rx11-blk1 r)))

(defun rx1-ensure-stage (r)
  (declare (type rx11 r))
  (when (= (rx11-stage r) 0) (setf (rx11-stage r) (stage-alloc 512)))
  (rx11-stage r))

(defun rx11-attach (r u m)
  (declare (type rx11 r) (type u32 u) (type blk m))
  (let ((idx (logand u 1)))
    (declare (type u32 idx))
    (blk-share (rx1-unit-blk r idx) m)
    (setf (aref (rx11-present r) idx) (if (blk-present-p m) 1 0)))
  nil)

(defun rx11-detach (r u)
  (declare (type rx11 r) (type u32 u))
  (setf (aref (rx11-present r) (logand u 1)) 0)
  nil)

(defun rx11-set-wp (r u wp)
  (declare (type rx11 r) (type u32 u wp))
  (setf (aref (rx11-wp r) (logand u 1)) (if (/= wp 0) 1 0))
  nil)

(defun rx11-irq-p (r)
  (declare (type rx11 r))
  (if (/= (dev-irq r) 0) 1 0))

(defun rx1-done (r err ec)
  (declare (type rx11 r) (type u32 err ec))
  (let* ((u (rx11-unit r))
         (rdy (if (/= (aref (rx11-present r) u) 0) +es-rdy+ 0)))
    (declare (type u32 u rdy))
    (setf (rx11-state r) +st-idle+
          (rx11-errcode r) (logand ec #xFFFF)
          (rx11-es r) (logand (logior rdy (if (= ec 0) 0 #x0000)) #xFFFF)
          (rx11-db r) (rx11-es r)
          (rx11-cs r) (logand (logior (logand (rx11-cs r) #x7F5E) +rxcs-done+
                                      (if (/= err 0) +rxcs-err+ 0))
                              #xFFFF))
    (when (logbitp 6 (rx11-cs r)) (setf (dev-irq r) 1)))
  nil)

(defun rx1-exec-rw (r)
  (declare (type rx11 r))
  (let ((u (rx11-unit r))
        (ta (rx11-ta r))
        (sa (rx11-sa r))
        (fn (rx11-func r)))
    (declare (type u32 u ta sa fn))
    (cond
      ((= (aref (rx11-present r) u) 0) (rx1-done r 1 #x00B0))
      ((or (>= ta +rx-tracks+) (= sa 0) (> sa +rx-spt+)) (rx1-done r 1 #x0040))
      (t
       (let* ((lsec (+ (* ta +rx-spt+) (- sa 1)))
              (blk-no (ash lsec -2))
              (off (ash (logand lsec 3) 7))
              (m (rx1-unit-blk r u))
              (ea (rx1-ensure-stage r)))
         (declare (type u32 lsec blk-no off ea))
         (cond
           ((= fn +fn-read+)
            (blk-read m blk-no ea)
            (dotimes (i +rx01-sec-bytes+)
              (setf (aref (rx11-sbuf r) i) (mem-read 8 (+ ea off i))))
            (rx1-done r 0 0))
           ((or (= fn +fn-write+) (= fn +fn-wrdel+))
            (if (or (/= (aref (rx11-wp r) u) 0) (not (blk-writable-p m)))
                (rx1-done r 1 #x00B0)
                (progn
                  (blk-read m blk-no ea)
                  (dotimes (i +rx01-sec-bytes+)
                    (mem-write 8 (+ ea off i) (aref (rx11-sbuf r) i)))
                  (blk-write m blk-no ea)
                  (rx1-done r 0 0))))
           (t (rx1-done r 0 0)))))))
  nil)

(defun rx1-start (r)
  (declare (type rx11 r))
  (let* ((cs (rx11-cs r))
         (fn (ldb (byte 3 1) cs))
         (u (ldb (byte 1 4) cs)))
    (declare (type u32 cs fn u))
    (setf (dev-irq r) 0
          (rx11-func r) fn
          (rx11-unit r) u
          (rx11-cs r) (logand cs (lognot (logior +rxcs-go+ +rxcs-done+ +rxcs-tr+ +rxcs-err+))))
    (cond
      ((= fn +fn-fill+)
       (setf (rx11-state r) +st-fill+ (rx11-bptr r) 0
             (rx11-cs r) (logior (rx11-cs r) +rxcs-tr+)))
      ((= fn +fn-empty+)
       (setf (rx11-state r) +st-empty+ (rx11-bptr r) 1
             (rx11-db r) (aref (rx11-sbuf r) 0)
             (rx11-cs r) (logior (rx11-cs r) +rxcs-tr+)))
      ((or (= fn +fn-read+) (= fn +fn-write+) (= fn +fn-wrdel+))
       (setf (rx11-state r) +st-rw-sa+
             (rx11-cs r) (logior (rx11-cs r) +rxcs-tr+)))
      ((= fn +fn-rdstat+)
       (rx1-done r 0 0))
      ((= fn +fn-rderr+)
       (setf (rx11-db r) (rx11-errcode r)
             (rx11-state r) +st-idle+
             (rx11-cs r) (logior (rx11-cs r) +rxcs-done+))
       (when (logbitp 6 (rx11-cs r)) (setf (dev-irq r) 1)))
      (t (rx1-done r 0 0))))
  nil)

(defun rx1-db-read (r)
  (declare (type rx11 r))
  (let ((val (rx11-db r)))
    (declare (type u16 val))
    (when (= (rx11-state r) +st-empty+)
      (let ((p (rx11-bptr r)))
        (declare (type u32 p))
        (if (< p +rx01-sec-bytes+)
            (setf (rx11-db r) (aref (rx11-sbuf r) p)
                  (rx11-bptr r) (+ p 1)
                  (rx11-cs r) (logior (rx11-cs r) +rxcs-tr+))
            (rx1-done r 0 0))))
    val))

(defun rx1-db-write (r v)
  (declare (type rx11 r) (type u32 v))
  (let ((st (rx11-state r))
        (b (logand v #xFF)))
    (declare (type u32 st b))
    (cond
      ((= st +st-fill+)
       (let ((p (rx11-bptr r)))
         (declare (type u32 p))
         (when (< p +rx01-sec-bytes+)
           (setf (aref (rx11-sbuf r) p) b
                 (rx11-bptr r) (+ p 1)))
         (if (>= (rx11-bptr r) +rx01-sec-bytes+)
             (rx1-done r 0 0)
             (setf (rx11-cs r) (logior (rx11-cs r) +rxcs-tr+)))))
      ((= st +st-rw-sa+)
       (setf (rx11-sa r) (logand b #x1F)
             (rx11-state r) +st-rw-ta+
             (rx11-cs r) (logior (rx11-cs r) +rxcs-tr+)))
      ((= st +st-rw-ta+)
       (setf (rx11-ta r) (logand b #x7F))
       (rx1-exec-rw r))))
  nil)

(defdevice rx11 :size 4 :width 16 :order :le :lanes t :state (rx11 r :declared t)
  :rest 0)

(defdevreg rx11 rxcs #x00 :place (rx11-cs r) :reset #x0020 :keep #x405F
  :write ((when (logbitp 14 written) (rx11-reset r))
          (when (not (logbitp 6 (rx11-cs r))) (setf (dev-irq r) 0))
          (when (and (logbitp 0 written) (logbitp 5 old)) (rx1-start r))))
(defdevreg rx11 rxdb #x02 :access :ro :read-acts t
  :read (rx1-db-read r)
  :write ((rx1-db-write r v)))

(define-device-access rx11 :read rx11-read :write rx11-write
  :parts (rx11-read-part rx11-write-part))

(defun rx11-tick (r)
  (declare (type rx11 r) (ignore r))
  nil)

(defun rx11-reset (r)
  (declare (type rx11 r))
  (dev-reset r)
  (setf (rx11-cs r) +rxcs-done+
        (rx11-es r) (logior +es-init+ (if (/= (aref (rx11-present r) 0) 0) +es-rdy+ 0))
        (rx11-db r) (rx11-es r)
        (rx11-errcode r) 0
        (rx11-state r) +st-idle+
        (rx11-bptr r) 0)
  nil)

;;; =============================================================================================
;;; Part 2: RX211 / RXV21 (RX02 Double-Density DMA Floppy Controller)
;;; =============================================================================================

(defstruct (rx211 (:include dev))
  (cs #x0820 :type u16)                  ; RX02 | DONE
  (db 0 :type u16)
  (es #x0084 :type u16)
  (errcode 0 :type u16)
  (state +st-idle+ :type u32)
  (func 0 :type u32)
  (unit 0 :type u32)
  (wc 0 :type u32)
  (ba 0 :type u32)
  (sa 1 :type u32)
  (ta 0 :type u32)
  (sbuf (make-array 256 :element-type 'u8 :initial-element 0) :type (simple-array u8 (256)))
  (blk0 (make-blk) :type blk)
  (blk1 (make-blk) :type blk)
  (present (make-array 2 :element-type 'u8 :initial-element 0) :type (simple-array u8 (2)))
  (wp (make-array 2 :element-type 'u8 :initial-element 0) :type (simple-array u8 (2)))
  (dd (make-array 2 :element-type 'u8 :initial-element 1) :type (simple-array u8 (2)))
  (stage 0 :type u32))

(declaim (notinline rx211-dma-read8 rx211-dma-write8))

(defun rx211-dma-read8 (r pa)
  (declare (type rx211 r) (type u64 pa) (ignore r))
  (dev-dma-read8 pa))

(defun rx211-dma-write8 (r pa v)
  (declare (type rx211 r) (type u64 pa) (type u32 v) (ignore r))
  (dev-dma-write8 pa (logand v #xFF))
  nil)

(defun rx2-unit-blk (r u)
  (declare (type rx211 r) (type u32 u))
  (if (= (logand u 1) 0) (rx211-blk0 r) (rx211-blk1 r)))

(defun rx2-ensure-stage (r)
  (declare (type rx211 r))
  (when (= (rx211-stage r) 0) (setf (rx211-stage r) (stage-alloc 512)))
  (rx211-stage r))

(defun rx211-attach (r u m)
  (declare (type rx211 r) (type u32 u) (type blk m))
  (let ((idx (logand u 1)))
    (declare (type u32 idx))
    (blk-share (rx2-unit-blk r idx) m)
    (setf (aref (rx211-present r) idx) (if (blk-present-p m) 1 0)))
  nil)

(defun rx211-detach (r u)
  (declare (type rx211 r) (type u32 u))
  (setf (aref (rx211-present r) (logand u 1)) 0)
  nil)

(defun rx211-set-wp (r u wp)
  (declare (type rx211 r) (type u32 u wp))
  (setf (aref (rx211-wp r) (logand u 1)) (if (/= wp 0) 1 0))
  nil)

(defun rx211-set-density (r u dd)
  "Set media density of unit U (0=single 128B, 1=double 256B)."
  (declare (type rx211 r) (type u32 u dd))
  (setf (aref (rx211-dd r) (logand u 1)) (if (/= dd 0) 1 0))
  nil)

(defun rx211-irq-p (r)
  (declare (type rx211 r))
  (if (/= (dev-irq r) 0) 1 0))

(defun rx2-done (r err ec)
  (declare (type rx211 r) (type u32 err ec))
  (let* ((u (rx211-unit r))
         (rdy (if (/= (aref (rx211-present r) u) 0) +es-rdy+ 0))
         (dd (if (/= (aref (rx211-dd r) u) 0) +es-dd+ 0)))
    (declare (type u32 u rdy dd))
    (setf (rx211-state r) +st-idle+
          (rx211-errcode r) (logand ec #xFFFF)
          (rx211-es r) (logand (logior rdy dd) #xFFFF)
          (rx211-db r) (rx211-es r)
          (rx211-cs r) (logand (logior (logand (rx211-cs r) #x7F5E) +rxcs-rx02+ +rxcs-done+
                                       (if (/= err 0) +rxcs-err+ 0))
                               #xFFFF))
    (when (logbitp 6 (rx211-cs r)) (setf (dev-irq r) 1)))
  nil)

(defun rx2-exec-dma (r)
  (declare (type rx211 r))
  (let* ((den (logbitp 8 (rx211-cs r)))
         (maxw (if den 128 64))
         (wc (min (rx211-wc r) maxw))
         (bae (ldb (byte 2 12) (rx211-cs r)))
         (pa (logior (ash bae 16) (logand (rx211-ba r) #xFFFE))))
    (declare (type u32 maxw wc bae) (type u64 pa))
    (if (> (rx211-wc r) maxw)
        (rx2-done r 1 #x0230)            ; Word count overflow
        (progn
          (if (= (rx211-func r) +fn-fill+)
              (progn
                (dotimes (i (* wc 2))
                  (setf (aref (rx211-sbuf r) i) (rx211-dma-read8 r (+ pa i))))
                (let ((i (* wc 2)))
                  (declare (type u32 i))
                  (loop while (< i (* maxw 2)) do
                    (setf (aref (rx211-sbuf r) i) 0)
                    (setq i (+ i 1)))))
              (dotimes (i (* wc 2))
                (rx211-dma-write8 r (+ pa i) (aref (rx211-sbuf r) i))))
          (rx2-done r 0 0))))
  nil)

(defun rx2-exec-rw (r)
  (declare (type rx211 r))
  (let* ((u (rx211-unit r))
         (ta (rx211-ta r))
         (sa (rx211-sa r))
         (fn (rx211-func r))
         (req-dd (if (logbitp 8 (rx211-cs r)) 1 0))
         (med-dd (aref (rx211-dd r) u)))
    (declare (type u32 u ta sa fn req-dd med-dd))
    (cond
      ((= (aref (rx211-present r) u) 0) (rx2-done r 1 #x00B0))
      ((/= req-dd med-dd)
       (setf (rx211-es r) (logior (rx211-es r) +es-den+))
       (rx2-done r 1 #x0240))            ; Density mismatch
      ((or (>= ta +rx-tracks+) (= sa 0) (> sa +rx-spt+)) (rx2-done r 1 #x0040))
      (t
       (let* ((lsec (+ (* ta +rx-spt+) (- sa 1)))
              (sbytes (if (/= med-dd 0) +rx02-sec-bytes+ +rx01-sec-bytes+))
              (blk-no (if (/= med-dd 0) (ash lsec -1) (ash lsec -2)))
              (off (if (/= med-dd 0) (ash (logand lsec 1) 8) (ash (logand lsec 3) 7)))
              (m (rx2-unit-blk r u))
              (ea (rx2-ensure-stage r)))
         (declare (type u32 lsec sbytes blk-no off ea))
         (cond
           ((= fn +fn-read+)
            (blk-read m blk-no ea)
            (dotimes (i sbytes) (setf (aref (rx211-sbuf r) i) (mem-read 8 (+ ea off i))))
            (rx2-done r 0 0))
           ((or (= fn +fn-write+) (= fn +fn-wrdel+))
            (if (or (/= (aref (rx211-wp r) u) 0) (not (blk-writable-p m)))
                (rx2-done r 1 #x00B0)
                (progn
                  (blk-read m blk-no ea)
                  (dotimes (i sbytes) (mem-write 8 (+ ea off i) (aref (rx211-sbuf r) i)))
                  (blk-write m blk-no ea)
                  (rx2-done r 0 0))))
           (t (rx2-done r 0 0)))))))
  nil)

(defun rx2-start (r)
  (declare (type rx211 r))
  (let* ((cs (rx211-cs r))
         (fn (ldb (byte 3 1) cs))
         (u (ldb (byte 1 4) cs)))
    (declare (type u32 cs fn u))
    (setf (dev-irq r) 0
          (rx211-func r) fn
          (rx211-unit r) u
          (rx211-cs r) (logand cs (lognot (logior +rxcs-go+ +rxcs-done+ +rxcs-tr+ +rxcs-err+))))
    (cond
      ((or (= fn +fn-fill+) (= fn +fn-empty+))
       (setf (rx211-state r) +st-wc+
             (rx211-cs r) (logior (rx211-cs r) +rxcs-tr+)))
      ((or (= fn +fn-read+) (= fn +fn-write+) (= fn +fn-wrdel+))
       (setf (rx211-state r) +st-rw-sa+
             (rx211-cs r) (logior (rx211-cs r) +rxcs-tr+)))
      ((= fn +fn-setden+)
       (setf (rx211-state r) +st-den+
             (rx211-cs r) (logior (rx211-cs r) +rxcs-tr+)))
      ((= fn +fn-rdstat+) (rx2-done r 0 0))
      ((= fn +fn-rderr+)
       (setf (rx211-db r) (rx211-errcode r)
             (rx211-state r) +st-idle+
             (rx211-cs r) (logior (rx211-cs r) +rxcs-done+))
       (when (logbitp 6 (rx211-cs r)) (setf (dev-irq r) 1)))
      (t (rx2-done r 0 0))))
  nil)

(defun rx2-db-write (r v)
  (declare (type rx211 r) (type u32 v))
  (let ((st (rx211-state r)))
    (declare (type u32 st))
    (cond
      ((= st +st-wc+)
       (setf (rx211-wc r) (logand v #xFF)
             (rx211-state r) +st-ba+
             (rx211-cs r) (logior (rx211-cs r) +rxcs-tr+)))
      ((= st +st-ba+)
       (setf (rx211-ba r) (logand v #xFFFF))
       (rx2-exec-dma r))
      ((= st +st-rw-sa+)
       (setf (rx211-sa r) (logand v #x1F)
             (rx211-state r) +st-rw-ta+
             (rx211-cs r) (logior (rx211-cs r) +rxcs-tr+)))
      ((= st +st-rw-ta+)
       (setf (rx211-ta r) (logand v #x7F))
       (rx2-exec-rw r))
      ((= st +st-den+)
       (if (= (logand v #xFF) #x49)      ; ASCII 'I' key ([DEC-RX211])
           (progn
             (setf (aref (rx211-dd r) (rx211-unit r)) (if (logbitp 8 (rx211-cs r)) 1 0))
             (rx2-done r 0 0))
           (rx2-done r 1 #x0250)))))
  nil)

(defdevice rx211 :size 4 :width 16 :order :le :lanes t :state (rx211 r :declared t)
  :rest 0)

(defdevreg rx211 rx2cs #x00 :place (rx211-cs r) :reset #x0820 :keep #x715F
  :write ((when (logbitp 14 written) (rx211-reset r))
          (when (not (logbitp 6 (rx211-cs r))) (setf (dev-irq r) 0))
          (when (and (logbitp 0 written) (logbitp 5 old)) (rx2-start r))))
(defdevreg rx211 rx2db #x02 :place (rx211-db r) :access :ro
  :write ((rx2-db-write r v)))

(define-device-access rx211 :read rx211-read :write rx211-write
  :parts (rx211-read-part rx211-write-part))

(defun rx211-tick (r)
  (declare (type rx211 r) (ignore r))
  nil)

(defun rx211-reset (r)
  (declare (type rx211 r))
  (dev-reset r)
  (setf (rx211-cs r) (logior +rxcs-rx02+ +rxcs-done+)
        (rx211-es r) (logior +es-init+
                             (if (/= (aref (rx211-present r) 0) 0) +es-rdy+ 0)
                             (if (/= (aref (rx211-dd r) 0) 0) +es-dd+ 0))
        (rx211-db r) (rx211-es r)
        (rx211-errcode r) 0
        (rx211-state r) +st-idle+)
  nil)
