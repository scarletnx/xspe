;;;; rp11.lisp - DEC MASSBUS RP/RM (RP04..07, RM02/03/05/80) and RP11-C (RP02/03) disk controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DEC-RP06] (EK-RP056-UG), [DEC-RP11] (EK-RP11C-MM), and [SIMH]
;;;; (PDP11/pdp11_rp.c):
;;;;   - MASSBUS RP/RM (RPCS1..RPCS3, 22-bit RH70 or 18-bit RH11 DMA):
;;;;     8 drives supporting RP04, RP05, RP06, RP07, RM02, RM03, RM05, RM80
;;;;     with exact drive-type codes (RPDT), cylinder/track/sector addressing,
;;;;     offset, search, pack-ack, read, write, write-check, and read-header.
;;;;   - Classic RP11-C: 8 drives supporting RP02 (203 cyl) and RP03 (406 cyl),
;;;;     20 surfaces x 10 sectors/track x 512 bytes/sector.

(in-package :dev.storage.rp11)

(defconstant +rp-units+ 8)
(defconstant +rp-sec-words+ 256)

;; MASSBUS drive types
(defconstant +rp-type-rp04+ 0)
(defconstant +rp-type-rp05+ 1)
(defconstant +rp-type-rp06+ 2)
(defconstant +rp-type-rp07+ 3)
(defconstant +rp-type-rm02+ 4)
(defconstant +rp-type-rm03+ 5)
(defconstant +rp-type-rm05+ 6)
(defconstant +rp-type-rm80+ 7)

;; RPCS1 bits ([DEC-RP06])
(defconstant +cs1-go+   #x0001)
(defconstant +cs1-ie+   #x0040)
(defconstant +cs1-rdy+  #x0080)
(defconstant +cs1-dva+  #x0800)
(defconstant +cs1-tre+  #x4000)
(defconstant +cs1-sc+   #x8000)

;; RPCS2 bits
(defconstant +cs2-bai+  #x0008)
(defconstant +cs2-clr+  #x0020)
(defconstant +cs2-ir+   #x0040)
(defconstant +cs2-or+   #x0080)
(defconstant +cs2-ned+  #x1000)
(defconstant +cs2-wce+  #x4000)

;; RPDS bits
(defconstant +ds-vv+    #x0040)
(defconstant +ds-dry+   #x0080)
(defconstant +ds-dpr+   #x0100)
(defconstant +ds-wrl+   #x0800)
(defconstant +ds-mol+   #x1000)
(defconstant +ds-err+   #x4000)
(defconstant +ds-ata+   #x8000)

;; RPER1 bits
(defconstant +er1-ilf+  #x0001)
(defconstant +er1-iae+  #x0400)
(defconstant +er1-aoe+  #x0200)
(defconstant +er1-wle+  #x0800)

;; MASSBUS function codes (RPCS1 bits 5:1)
(defconstant +fn-nop+    #x00)
(defconstant +fn-unload+ #x01)
(defconstant +fn-seek+   #x02)
(defconstant +fn-recal+  #x03)
(defconstant +fn-dclr+   #x04)
(defconstant +fn-rel+    #x05)
(defconstant +fn-offset+ #x06)
(defconstant +fn-rtc+    #x07)
(defconstant +fn-preset+ #x08)
(defconstant +fn-pack+   #x09)
(defconstant +fn-search+ #x0C)
(defconstant +fn-wcd+    #x14)
(defconstant +fn-wch+    #x15)
(defconstant +fn-write+  #x18)
(defconstant +fn-whd+    #x19)
(defconstant +fn-read+   #x1C)
(defconstant +fn-rhd+    #x1D)

(defstruct (rp11 (:include dev))
  (rh70 1 :type u32)
  (cs1 #x0880 :type u16)                 ; DVA | RDY
  (wc 0 :type u16)
  (ba 0 :type u16)
  (cs2 #x0040 :type u16)                 ; IR
  (as 0 :type u16)
  (db 0 :type u16)
  (bae 0 :type u16)
  (cs3 0 :type u16)
  ;; Per-drive registers & media
  (blk0 (make-blk) :type blk)
  (blk1 (make-blk) :type blk)
  (blk2 (make-blk) :type blk)
  (blk3 (make-blk) :type blk)
  (blk4 (make-blk) :type blk)
  (blk5 (make-blk) :type blk)
  (blk6 (make-blk) :type blk)
  (blk7 (make-blk) :type blk)
  (present (make-array 8 :element-type 'u8 :initial-element 0) :type (simple-array u8 (8)))
  (dtype (make-array 8 :element-type 'u8 :initial-element +rp-type-rp06+) :type (simple-array u8 (8)))
  (wp (make-array 8 :element-type 'u8 :initial-element 0) :type (simple-array u8 (8)))
  (vv (make-array 8 :element-type 'u8 :initial-element 0) :type (simple-array u8 (8)))
  (da (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (dc (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (cc (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (of (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (mr (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (er1 (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (er2 (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (er3 (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (ec1 (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (ec2 (make-array 8 :element-type 'u16 :initial-element 0) :type (simple-array u16 (8)))
  (stage 0 :type u32))

;;; ---- DMA Hooks & Geometries -----------------------------------------------------------------

(declaim (notinline rp11-dma-read8 rp11-dma-write8))

(defun rp11-dma-read8 (r pa)
  (declare (type rp11 r) (type u64 pa) (ignore r))
  (dev-dma-read8 pa))

(defun rp11-dma-write8 (r pa v)
  (declare (type rp11 r) (type u64 pa) (type u32 v) (ignore r))
  (dev-dma-write8 pa (logand v #xFF))
  nil)

(defun rp-rd16 (r pa)
  (declare (type rp11 r) (type u64 pa))
  (logior (rp11-dma-read8 r pa) (ash (rp11-dma-read8 r (+ pa 1)) 8)))

(defun rp-wr16 (r pa v)
  (declare (type rp11 r) (type u64 pa) (type u32 v))
  (rp11-dma-write8 r pa (logand v #xFF))
  (rp11-dma-write8 r (+ pa 1) (ldb (byte 8 8) v))
  nil)

(defun rp-dt-code (dt)
  "DEC MASSBUS RPDT value (bit 13 = MOH moving head) ([DEC-RP06], [SIMH])."
  (declare (type u32 dt))
  (logior #x2000
          (case dt
            (#.+rp-type-rp04+ #x0010)    ; octal 020
            (#.+rp-type-rp05+ #x0011)    ; octal 021
            (#.+rp-type-rp06+ #x0012)    ; octal 022
            (#.+rp-type-rp07+ #x0022)    ; octal 042
            (#.+rp-type-rm02+ #x0015)    ; octal 025
            (#.+rp-type-rm03+ #x0014)    ; octal 024
            (#.+rp-type-rm05+ #x0017)    ; octal 027
            (#.+rp-type-rm80+ #x0016)    ; octal 026
            (t #x0012))))

(defun rp-cyls (dt)
  (declare (type u32 dt))
  (case dt
    (#.+rp-type-rp04+ 411) (#.+rp-type-rp05+ 411) (#.+rp-type-rp06+ 815)
    (#.+rp-type-rp07+ 630) (#.+rp-type-rm02+ 823) (#.+rp-type-rm03+ 823)
    (#.+rp-type-rm05+ 823) (#.+rp-type-rm80+ 559) (t 815)))

(defun rp-surfs (dt)
  (declare (type u32 dt))
  (case dt
    (#.+rp-type-rp04+ 19) (#.+rp-type-rp05+ 19) (#.+rp-type-rp06+ 19)
    (#.+rp-type-rp07+ 32) (#.+rp-type-rm02+ 5)  (#.+rp-type-rm03+ 5)
    (#.+rp-type-rm05+ 19) (#.+rp-type-rm80+ 14) (t 19)))

(defun rp-spt (dt)
  (declare (type u32 dt))
  (case dt
    (#.+rp-type-rp04+ 22) (#.+rp-type-rp05+ 22) (#.+rp-type-rp06+ 22)
    (#.+rp-type-rp07+ 50) (#.+rp-type-rm02+ 32) (#.+rp-type-rm03+ 32)
    (#.+rp-type-rm05+ 32) (#.+rp-type-rm80+ 31) (t 22)))

(defun rp-unit-blk (r u)
  (declare (type rp11 r) (type u32 u))
  (case (logand u 7)
    (0 (rp11-blk0 r)) (1 (rp11-blk1 r)) (2 (rp11-blk2 r)) (3 (rp11-blk3 r))
    (4 (rp11-blk4 r)) (5 (rp11-blk5 r)) (6 (rp11-blk6 r)) (t (rp11-blk7 r))))

(defun rp-ensure-stage (r)
  (declare (type rp11 r))
  (when (= (rp11-stage r) 0) (setf (rp11-stage r) (stage-alloc 512)))
  (rp11-stage r))

(defun rp11-set-rh70 (r en)
  (declare (type rp11 r) (type u32 en))
  (setf (rp11-rh70 r) (if (/= en 0) 1 0))
  nil)

(defun rp11-attach (r u m dtype)
  (declare (type rp11 r) (type u32 u dtype) (type blk m))
  (when (< u +rp-units+)
    (blk-share (rp-unit-blk r u) m)
    (setf (aref (rp11-present r) u) (if (blk-present-p m) 1 0)
          (aref (rp11-dtype r) u) (logand dtype 7)
          (aref (rp11-vv r) u) 0
          (aref (rp11-cc r) u) 0
          (aref (rp11-er1 r) u) 0))
  nil)

(defun rp11-detach (r u)
  (declare (type rp11 r) (type u32 u))
  (when (< u +rp-units+)
    (setf (aref (rp11-present r) u) 0 (aref (rp11-vv r) u) 0))
  nil)

(defun rp11-set-wp (r u wp)
  (declare (type rp11 r) (type u32 u wp))
  (when (< u +rp-units+) (setf (aref (rp11-wp r) u) (if (/= wp 0) 1 0)))
  nil)

(defun rp11-irq-p (r)
  (declare (type rp11 r))
  (if (/= (dev-irq r) 0) 1 0))

;;; ---- Command Execution ----------------------------------------------------------------------

(defun rp-update-cs1 (r)
  (declare (type rp11 r))
  (let* ((tre (if (/= (logand (rp11-cs2 r) #xFF00) 0) +cs1-tre+ 0))
         (sc (if (or (/= tre 0) (/= (rp11-as r) 0)) +cs1-sc+ 0)))
    (declare (type u32 tre sc))
    (setf (rp11-cs1 r) (logior (logand (rp11-cs1 r) #x3FFE) +cs1-dva+ +cs1-rdy+ tre sc))
    (when (and (logbitp 6 (rp11-cs1 r)) (or (/= sc 0) (logbitp 7 (rp11-cs1 r))))
      (setf (dev-irq r) 1)))
  nil)

(defun rp-clr (r)
  (declare (type rp11 r))
  (setf (rp11-cs1 r) (logior +cs1-dva+ +cs1-rdy+)
        (rp11-wc r) 0 (rp11-ba r) 0 (rp11-cs2 r) +cs2-ir+
        (rp11-as r) 0 (rp11-db r) 0 (rp11-bae r) 0 (rp11-cs3 r) 0
        (dev-irq r) 0)
  (dotimes (u +rp-units+)
    (setf (aref (rp11-er1 r) u) 0 (aref (rp11-er2 r) u) 0 (aref (rp11-er3 r) u) 0))
  nil)

(defun rp-exec-rw (r u fn)
  (declare (type rp11 r) (type u32 u fn))
  (let* ((dt (aref (rp11-dtype r) u))
         (maxc (rp-cyls dt))
         (surfs (rp-surfs dt))
         (spt (rp-spt dt))
         (cyl (logand (aref (rp11-dc r) u) #x3FF))
         (da (aref (rp11-da r) u))
         (trk (ldb (byte 5 8) da))
         (sec (logand da #x3F))
         (m (rp-unit-blk r u))
         (ea (rp-ensure-stage r)))
    (declare (type u32 dt maxc surfs spt cyl da trk sec ea))
    (when (or (>= cyl maxc) (>= trk surfs) (>= sec spt))
      (setf (aref (rp11-er1 r) u) (logior (aref (rp11-er1 r) u) +er1-iae+)
            (rp11-as r) (logior (rp11-as r) (ash 1 u)))
      (rp-update-cs1 r)
      (return-from rp-exec-rw nil))
    (when (and (or (= fn +fn-write+) (= fn +fn-whd+))
               (or (/= (aref (rp11-wp r) u) 0) (not (blk-writable-p m))))
      (setf (aref (rp11-er1 r) u) (logior (aref (rp11-er1 r) u) +er1-wle+)
            (rp11-as r) (logior (rp11-as r) (ash 1 u)))
      (rp-update-cs1 r)
      (return-from rp-exec-rw nil))
    (let* ((lba (+ (* (+ (* cyl surfs) trk) spt) sec))
           (max-lba (* maxc surfs spt))
           (wc (logand (- #x10000 (rp11-wc r)) #xFFFF))
           (words (if (= wc 0) #x10000 wc))
           (bae (logand (rp11-bae r) (if (/= (rp11-rh70 r) 0) #x3F #x03)))
           (pa (logior (ash bae 16) (logand (rp11-ba r) #xFFFE)))
           (bai (logbitp 3 (rp11-cs2 r)))
           (wce 0)
           (aoe 0))
      (declare (type u32 lba max-lba wc words bae wce aoe) (type u64 pa))
      (loop while (> words 0) do
        (when (>= lba max-lba)
          (setq aoe 1)
          (return))
        (let ((hdr-words (if (or (= fn +fn-rhd+) (= fn +fn-whd+) (= fn +fn-wch+)) 2 0)))
          (declare (type u32 hdr-words))
          ;; Optional 2-word sector header for RHD / WHD / WCH
          (when (> hdr-words 0)
            (let* ((c0 (floor (floor lba spt) surfs))
                   (t0 (mod (floor lba spt) surfs))
                   (s0 (mod lba spt))
                   (hw0 (logior #x1000 (logand c0 #x3FF)))
                   (hw1 (logior (ash t0 8) s0)))
              (declare (type u32 c0 t0 s0 hw0 hw1))
              (when (and (= fn +fn-rhd+) (>= words 1))
                (rp-wr16 r pa hw0) (unless bai (setq pa (+ pa 2))) (setq words (- words 1)))
              (when (and (= fn +fn-rhd+) (>= words 1))
                (rp-wr16 r pa hw1) (unless bai (setq pa (+ pa 2))) (setq words (- words 1)))
              (when (and (or (= fn +fn-whd+) (= fn +fn-wch+)) (>= words 2))
                (unless bai (setq pa (+ pa 4))) (setq words (- words 2)))))
          (when (= words 0) (return))
          (let ((sw (min words +rp-sec-words+)))
            (declare (type u32 sw))
            (cond
              ((or (= fn +fn-read+) (= fn +fn-rhd+))
               (blk-read m lba ea)
               (dotimes (w sw)
                 (let ((val (logior (mem-read 8 (+ ea (* w 2)))
                                    (ash (mem-read 8 (+ ea (* w 2) 1)) 8))))
                   (declare (type u32 val))
                   (setf (rp11-db r) (logand val #xFFFF))
                   (rp-wr16 r pa val)
                   (unless bai (setq pa (+ pa 2))))))
              ((or (= fn +fn-write+) (= fn +fn-whd+))
               (dotimes (w sw)
                 (let ((val (rp-rd16 r pa)))
                   (declare (type u32 val))
                   (setf (rp11-db r) (logand val #xFFFF))
                   (mem-write 8 (+ ea (* w 2)) (logand val #xFF))
                   (mem-write 8 (+ ea (* w 2) 1) (ldb (byte 8 8) val))
                   (unless bai (setq pa (+ pa 2)))))
               (let ((w sw))
                 (declare (type u32 w))
                 (loop while (< w +rp-sec-words+) do
                   (mem-write 8 (+ ea (* w 2)) 0)
                   (mem-write 8 (+ ea (* w 2) 1) 0)
                   (setq w (+ w 1))))
               (blk-write m lba ea))
              (t ; +fn-wcd+ / +fn-wch+
               (blk-read m lba ea)
               (dotimes (w sw)
                 (let ((dw (logior (mem-read 8 (+ ea (* w 2)))
                                   (ash (mem-read 8 (+ ea (* w 2) 1)) 8)))
                       (mw (rp-rd16 r pa)))
                   (declare (type u32 dw mw))
                   (unless bai (setq pa (+ pa 2)))
                   (when (/= dw mw) (setq wce 1) (return))))))
            (setq words (- words sw) lba (+ lba 1))
            (when (/= wce 0) (return)))))
      (let* ((nlba (min lba (- max-lba 1)))
             (nsec (mod nlba spt))
             (ntrk (floor nlba spt))
             (nsurf (mod ntrk surfs))
             (ncyl (floor ntrk surfs)))
        (declare (type u32 nlba nsec ntrk nsurf ncyl))
        (setf (aref (rp11-cc r) u) (logand ncyl #x3FF)
              (aref (rp11-dc r) u) (logand ncyl #x3FF)
              (aref (rp11-da r) u) (logior (ash nsurf 8) nsec)
              (rp11-ba r) (logand pa #xFFFE)
              (rp11-bae r) (logand (ash pa -16) (if (/= (rp11-rh70 r) 0) #x3F #x03))
              (rp11-cs1 r) (dpb (logand (rp11-bae r) 3) (byte 2 8) (rp11-cs1 r))
              (rp11-wc r) (logand (- #x10000 words) #xFFFF)))
      (when (/= wce 0) (setf (rp11-cs2 r) (logior (rp11-cs2 r) +cs2-wce+)))
      (when (/= aoe 0)
        (setf (aref (rp11-er1 r) u) (logior (aref (rp11-er1 r) u) +er1-aoe+)
              (rp11-as r) (logior (rp11-as r) (ash 1 u))))
      (rp-update-cs1 r)))
  nil)

(defun rp-exec-cmd (r)
  (declare (type rp11 r))
  (let* ((cs1 (rp11-cs1 r))
         (fn (ldb (byte 5 1) cs1))
         (u (logand (rp11-cs2 r) 7)))
    (declare (type u32 cs1 fn u))
    (setf (dev-irq r) 0
          (rp11-cs1 r) (logand cs1 (lognot +cs1-go+)))
    (when (= (aref (rp11-present r) u) 0)
      (setf (rp11-cs2 r) (logior (rp11-cs2 r) +cs2-ned+))
      (rp-update-cs1 r)
      (return-from rp-exec-cmd nil))
    (cond
      ((or (= fn +fn-nop+) (= fn +fn-rel+))
       (rp-update-cs1 r))
      ((= fn +fn-dclr+)
       (setf (aref (rp11-er1 r) u) 0 (aref (rp11-er2 r) u) 0 (aref (rp11-er3 r) u) 0
             (rp11-as r) (logand (rp11-as r) (lognot (ash 1 u))))
       (rp-update-cs1 r))
      ((= fn +fn-pack+)
       (setf (aref (rp11-vv r) u) 1)
       (rp-update-cs1 r))
      ((= fn +fn-preset+)
       (setf (aref (rp11-vv r) u) 1 (aref (rp11-dc r) u) 0 (aref (rp11-da r) u) 0
             (aref (rp11-of r) u) 0)
       (rp-update-cs1 r))
      ((or (= fn +fn-unload+) (= fn +fn-recal+) (= fn +fn-offset+) (= fn +fn-rtc+))
       (when (= fn +fn-recal+) (setf (aref (rp11-cc r) u) 0 (aref (rp11-dc r) u) 0))
       (setf (rp11-as r) (logior (rp11-as r) (ash 1 u)))
       (rp-update-cs1 r))
      ((or (= fn +fn-seek+) (= fn +fn-search+))
       (let ((dc (logand (aref (rp11-dc r) u) #x3FF))
             (maxc (rp-cyls (aref (rp11-dtype r) u))))
         (declare (type u32 dc maxc))
         (if (>= dc maxc)
             (setf (aref (rp11-er1 r) u) (logior (aref (rp11-er1 r) u) +er1-iae+))
             (setf (aref (rp11-cc r) u) dc))
         (setf (rp11-as r) (logior (rp11-as r) (ash 1 u)))
         (rp-update-cs1 r)))
      ((or (= fn +fn-read+) (= fn +fn-rhd+) (= fn +fn-write+) (= fn +fn-whd+)
           (= fn +fn-wcd+) (= fn +fn-wch+))
       (rp-exec-rw r u fn))
      (t
       (setf (aref (rp11-er1 r) u) (logior (aref (rp11-er1 r) u) +er1-ilf+)
             (rp11-as r) (logior (rp11-as r) (ash 1 u)))
       (rp-update-cs1 r))))
  nil)

;;; ---- Declarative MASSBUS Register Map -------------------------------------------------------

(defdevice rp11 :size 64 :width 16 :order :le :lanes t :state (rp11 r :declared t)
  :rest 0)

(defdevreg rp11 rpcs1 #x00 :place (rp11-cs1 r) :reset #x0880 :keep #x037F
  :write ((when (/= (logand mask #xFF00) 0)
            (setf (rp11-bae r) (dpb (ldb (byte 2 8) (rp11-cs1 r)) (byte 2 0) (rp11-bae r))))
          (when (logbitp 14 written)
            (setf (rp11-cs2 r) (logand (rp11-cs2 r) #x00FF)
                  (rp11-cs1 r) (logand (rp11-cs1 r) (lognot +cs1-tre+))))
          (when (not (logbitp 6 (rp11-cs1 r))) (setf (dev-irq r) 0))
          (when (logbitp 0 written) (rp-exec-cmd r))))
(defdevreg rp11 rpwc  #x02 :place (rp11-wc r))
(defdevreg rp11 rpba  #x04 :place (rp11-ba r) :keep #xFFFE)
(defdevreg rp11 rpda  #x06 :access :ro
  :read (aref (rp11-da r) (logand (rp11-cs2 r) 7))
  :write ((let ((u (logand (rp11-cs2 r) 7)))
            (declare (type u32 u))
            (setf (aref (rp11-da r) u)
                  (logand (logior (logand (aref (rp11-da r) u) (lognot mask)) (logand v mask)) #x1F3F)))))
(defdevreg rp11 rpcs2 #x08 :place (rp11-cs2 r) :reset #x0040 :keep #x003F
  :write ((when (logbitp 5 written) (rp-clr r))))
(defdevreg rp11 rpds  #x0A :access :ro
  :read (let* ((u (logand (rp11-cs2 r) 7))
               (pres (/= (aref (rp11-present r) u) 0))
               (vv (/= (aref (rp11-vv r) u) 0))
               (wp (/= (aref (rp11-wp r) u) 0))
               (err (/= (aref (rp11-er1 r) u) 0))
               (ata (logbitp u (rp11-as r))))
          (declare (type u32 u))
          (logand (logior (if pres (logior +ds-dpr+ +ds-mol+ +ds-dry+) 0)
                          (if vv +ds-vv+ 0) (if wp +ds-wrl+ 0)
                          (if err +ds-err+ 0) (if ata +ds-ata+ 0))
                  #xFFFF)))
(defdevreg rp11 rper1 #x0C :access :ro
  :read (aref (rp11-er1 r) (logand (rp11-cs2 r) 7))
  :write ((setf (aref (rp11-er1 r) (logand (rp11-cs2 r) 7)) (logand v #xFFFF))))
(defdevreg rp11 rpas  #x0E :place (rp11-as r) :access :ro
  :write ((setf (rp11-as r) (logand (rp11-as r) (lognot (logand written #x00FF))))
          (rp-update-cs1 r)))
(defdevreg rp11 rpla  #x10 :access :ro :read 0)
(defdevreg rp11 rpdb  #x12 :place (rp11-db r))
(defdevreg rp11 rpmr  #x14 :access :ro
  :read (aref (rp11-mr r) (logand (rp11-cs2 r) 7))
  :write ((setf (aref (rp11-mr r) (logand (rp11-cs2 r) 7)) (logand v #xFFFF))))
(defdevreg rp11 rpdt  #x16 :access :ro
  :read (rp-dt-code (aref (rp11-dtype r) (logand (rp11-cs2 r) 7))))
(defdevreg rp11 rpsn  #x18 :access :ro :read (+ #x0010 (logand (rp11-cs2 r) 7)))
(defdevreg rp11 rpof  #x1A :access :ro
  :read (aref (rp11-of r) (logand (rp11-cs2 r) 7))
  :write ((setf (aref (rp11-of r) (logand (rp11-cs2 r) 7)) (logand v #x1CFF))))
(defdevreg rp11 rpdc  #x1C :access :ro
  :read (aref (rp11-dc r) (logand (rp11-cs2 r) 7))
  :write ((setf (aref (rp11-dc r) (logand (rp11-cs2 r) 7)) (logand v #x03FF))))
(defdevreg rp11 rpcc  #x1E :access :ro
  :read (aref (rp11-cc r) (logand (rp11-cs2 r) 7)))
(defdevreg rp11 rper2 #x20 :access :ro :read (aref (rp11-er2 r) (logand (rp11-cs2 r) 7)))
(defdevreg rp11 rper3 #x22 :access :ro :read (aref (rp11-er3 r) (logand (rp11-cs2 r) 7)))
(defdevreg rp11 rpec1 #x24 :access :ro :read (aref (rp11-ec1 r) (logand (rp11-cs2 r) 7)))
(defdevreg rp11 rpec2 #x26 :access :ro :read (aref (rp11-ec2 r) (logand (rp11-cs2 r) 7)))
(defdevreg rp11 rpbae #x28 :place (rp11-bae r) :keep #x003F
  :read (if (/= (rp11-rh70 r) 0) (logand (rp11-bae r) #x003F) 0)
  :write ((when (/= (rp11-rh70 r) 0)
            (setf (rp11-cs1 r) (dpb (logand (rp11-bae r) 3) (byte 2 8) (rp11-cs1 r))))))
(defdevreg rp11 rpcs3 #x2A :place (rp11-cs3 r) :keep #x007F)

(define-device-access rp11 :read rp11-read :write rp11-write
  :parts (rp11-read-part rp11-write-part))

(defun rp11-tick (r)
  (declare (type rp11 r) (ignore r))
  nil)

(defun rp11-reset (r)
  (declare (type rp11 r))
  (dev-reset r)
  (rp11-registers-reset r)
  (rp-clr r)
  (dotimes (u +rp-units+)
    (setf (aref (rp11-vv r) u) 0 (aref (rp11-cc r) u) 0
          (aref (rp11-dc r) u) 0 (aref (rp11-da r) u) 0 (aref (rp11-of r) u) 0))
  nil)

;;; =============================================================================================
;;; Part 2: Classic RP11-C (RP02 / RP03 UNIBUS Disk Controller)
;;; =============================================================================================

(defconstant +rp11c-type-rp02+ 0)
(defconstant +rp11c-type-rp03+ 1)
(defconstant +rp11c-surfs+ 20)
(defconstant +rp11c-spt+ 10)

(defstruct (rp11c (:include dev))
  (er 0 :type u16)
  (cs #x0080 :type u16)
  (wc 0 :type u16)
  (ba 0 :type u16)
  (ca 0 :type u16)
  (da 0 :type u16)
  (blk0 (make-blk) :type blk)
  (blk1 (make-blk) :type blk)
  (blk2 (make-blk) :type blk)
  (blk3 (make-blk) :type blk)
  (blk4 (make-blk) :type blk)
  (blk5 (make-blk) :type blk)
  (blk6 (make-blk) :type blk)
  (blk7 (make-blk) :type blk)
  (present (make-array 8 :element-type 'u8 :initial-element 0) :type (simple-array u8 (8)))
  (dtype (make-array 8 :element-type 'u8 :initial-element +rp11c-type-rp03+) :type (simple-array u8 (8)))
  (wp (make-array 8 :element-type 'u8 :initial-element 0) :type (simple-array u8 (8)))
  (cyl (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (stage 0 :type u32))

(declaim (notinline rp11c-dma-read8 rp11c-dma-write8))

(defun rp11c-dma-read8 (c pa)
  (declare (type rp11c c) (type u64 pa) (ignore c))
  (dev-dma-read8 pa))

(defun rp11c-dma-write8 (c pa v)
  (declare (type rp11c c) (type u64 pa) (type u32 v) (ignore c))
  (dev-dma-write8 pa (logand v #xFF))
  nil)

(defun rpc-unit-blk (c u)
  (declare (type rp11c c) (type u32 u))
  (case (logand u 7)
    (0 (rp11c-blk0 c)) (1 (rp11c-blk1 c)) (2 (rp11c-blk2 c)) (3 (rp11c-blk3 c))
    (4 (rp11c-blk4 c)) (5 (rp11c-blk5 c)) (6 (rp11c-blk6 c)) (t (rp11c-blk7 c))))

(defun rpc-ensure-stage (c)
  (declare (type rp11c c))
  (when (= (rp11c-stage c) 0) (setf (rp11c-stage c) (stage-alloc 512)))
  (rp11c-stage c))

(defun rp11c-attach (c u m dtype)
  (declare (type rp11c c) (type u32 u dtype) (type blk m))
  (when (< u +rp-units+)
    (blk-share (rpc-unit-blk c u) m)
    (setf (aref (rp11c-present c) u) (if (blk-present-p m) 1 0)
          (aref (rp11c-dtype c) u) (if (= dtype +rp11c-type-rp02+) +rp11c-type-rp02+ +rp11c-type-rp03+)
          (aref (rp11c-cyl c) u) 0))
  nil)

(defun rp11c-detach (c u)
  (declare (type rp11c c) (type u32 u))
  (when (< u +rp-units+) (setf (aref (rp11c-present c) u) 0))
  nil)

(defun rp11c-set-wp (c u wp)
  (declare (type rp11c c) (type u32 u wp))
  (when (< u +rp-units+) (setf (aref (rp11c-wp c) u) (if (/= wp 0) 1 0)))
  nil)

(defun rp11c-irq-p (c)
  (declare (type rp11c c))
  (if (/= (dev-irq c) 0) 1 0))

(defun rpc-exec-cmd (c)
  (declare (type rp11c c))
  (let* ((cs (rp11c-cs c))
         (fn (ldb (byte 3 1) cs))
         (u (ldb (byte 3 8) cs))
         (maxc (if (= (aref (rp11c-dtype c) u) +rp11c-type-rp02+) 203 406))
         (cyl (logand (rp11c-ca c) #x1FF))
         (surf (ldb (byte 5 8) (rp11c-da c)))
         (sec (logand (rp11c-da c) #x0F)))
    (declare (type u32 cs fn u maxc cyl surf sec))
    (setf (dev-irq c) 0
          (rp11c-cs c) (logand cs #x7FFE))
    (cond
      ((= fn 0) nil)                     ; Idle
      ((= (aref (rp11c-present c) u) 0)
       (setf (rp11c-er c) (logior (rp11c-er c) #x0001)
             (rp11c-cs c) (logior (rp11c-cs c) #x8080)))
      ((= fn 4) (setf (aref (rp11c-cyl c) u) (min cyl (- maxc 1)))) ; Seek
      ((= fn 6) (setf (aref (rp11c-cyl c) u) 0))                    ; Home seek
      ((or (= fn 1) (= fn 2) (= fn 3))   ; 1=Write, 2=Read, 3=Wchk
       (if (or (>= cyl maxc) (>= surf +rp11c-surfs+) (>= sec +rp11c-spt+))
           (setf (rp11c-er c) (logior (rp11c-er c) #x0100)
                 (rp11c-cs c) (logior (rp11c-cs c) #x8080))
           (let* ((m (rpc-unit-blk c u))
                  (ea (rpc-ensure-stage c))
                  (lba (+ (* (+ (* cyl +rp11c-surfs+) surf) +rp11c-spt+) sec))
                  (max-lba (* maxc +rp11c-surfs+ +rp11c-spt+))
                  (wc (logand (- #x10000 (rp11c-wc c)) #xFFFF))
                  (words (if (= wc 0) #x10000 wc))
                  (pa (logior (ash (ldb (byte 2 4) cs) 16) (logand (rp11c-ba c) #xFFFE))))
             (declare (type u32 ea lba max-lba wc words) (type u64 pa))
             (loop while (and (> words 0) (< lba max-lba)) do
               (let ((sw (min words +rp-sec-words+)))
                 (declare (type u32 sw))
                 (cond
                   ((= fn 2)
                    (blk-read m lba ea)
                    (dotimes (w sw)
                      (rp11c-dma-write8 c (+ pa (* w 2)) (mem-read 8 (+ ea (* w 2))))
                      (rp11c-dma-write8 c (+ pa (* w 2) 1) (mem-read 8 (+ ea (* w 2) 1)))))
                   ((= fn 1)
                    (dotimes (w sw)
                      (mem-write 8 (+ ea (* w 2)) (rp11c-dma-read8 c (+ pa (* w 2))))
                      (mem-write 8 (+ ea (* w 2) 1) (rp11c-dma-read8 c (+ pa (* w 2) 1))))
                    (blk-write m lba ea))
                   (t (blk-read m lba ea)))
                 (setq pa (+ pa (* sw 2)) words (- words sw) lba (+ lba 1))))
             (setf (rp11c-ba c) (logand pa #xFFFE)
                   (rp11c-wc c) (logand (- #x10000 words) #xFFFF))))))
    (setf (rp11c-cs c) (logior (rp11c-cs c) #x0080))
    (when (logbitp 6 (rp11c-cs c)) (setf (dev-irq c) 1)))
  nil)

(defdevice rp11c :size 16 :width 16 :order :le :lanes t :state (rp11c c :declared t)
  :rest 0)

(defdevreg rp11c rpds #x00 :access :ro
  :read (let* ((u (ldb (byte 3 8) (rp11c-cs c)))
               (pres (/= (aref (rp11c-present c) u) 0))
               (rp03 (= (aref (rp11c-dtype c) u) +rp11c-type-rp03+))
               (wp (/= (aref (rp11c-wp c) u) 0)))
          (declare (type u32 u))
          (logand (logior (if pres #xC000 0) (if rp03 #x0400 0) (if wp #x1000 0)) #xFFFF)))
(defdevreg rp11c rper #x02 :place (rp11c-er c) :access :ro)
(defdevreg rp11c rpcs #x04 :place (rp11c-cs c) :reset #x0080 :keep #x3F7F
  :write ((when (not (logbitp 6 (rp11c-cs c))) (setf (dev-irq c) 0))
          (when (logbitp 0 written) (rpc-exec-cmd c))))
(defdevreg rp11c rpwc #x06 :place (rp11c-wc c))
(defdevreg rp11c rpba #x08 :place (rp11c-ba c) :keep #xFFFE)
(defdevreg rp11c rpca #x0A :place (rp11c-ca c) :keep #x01FF)
(defdevreg rp11c rpda #x0C :place (rp11c-da c) :keep #x1F0F)

(define-device-access rp11c :read rp11c-read :write rp11c-write
  :parts (rp11c-read-part rp11c-write-part))

(defun rp11c-tick (c)
  (declare (type rp11c c) (ignore c))
  nil)

(defun rp11c-reset (c)
  (declare (type rp11c c))
  (dev-reset c)
  (rp11c-registers-reset c)
  (dotimes (u +rp-units+) (setf (aref (rp11c-cyl c) u) 0))
  nil)
