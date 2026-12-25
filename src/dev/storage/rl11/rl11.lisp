;;;; rl11.lisp - DEC RL11 / RLV11 / RLV12 cartridge disk controller (RL01 / RL02).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DEC-RL11] (EK-RL012-UG) and [SIMH] (PDP11/pdp11_rl.c):
;;;;   - Registers: RLCS (+00), RLBA (+02), RLDA (+04), RLMP (+06), RLBAE (+08, RLV12).
;;;;   - 4 drives: RL01 (256 cyl x 2 hd x 40 spt x 256B = 5 MB) and
;;;;     RL02 (512 cyl x 2 hd x 40 spt x 256B = 10 MB).
;;;;   - Commands (RLCS bits 3:1): NOP (0), WCHK (1), GETSTAT (2), SEEK (3),
;;;;     RHDR (4), WRITE (5), READ (6), RNOHDR (7).

(in-package :dev.storage.rl11)

(defconstant +rl-units+ 4)
(defconstant +rl-type-rl01+ 0)
(defconstant +rl-type-rl02+ 1)

;; Geometry ([DEC-RL11])
(defconstant +rl-spt+ 40)
(defconstant +rl-sec-bytes+ 256)
(defconstant +rl-sec-words+ 128)
(defconstant +rl01-cyls+ 256)
(defconstant +rl02-cyls+ 512)

;; RLCS bits ([DEC-RL11])
(defconstant +cs-drdy+ #x0001)
(defconstant +cs-ie+   #x0040)
(defconstant +cs-crdy+ #x0080)
(defconstant +cs-de+   #x4000)
(defconstant +cs-err+  #x8000)

;; RLCS error codes (bits 13:10)
(defconstant +err-opi+  #x0400)           ; Operation incomplete
(defconstant +err-dcr+  #x0800)           ; Data CRC / WCHK error
(defconstant +err-hce+  #x0C00)           ; Header CRC error
(defconstant +err-dl+   #x1000)           ; Data late
(defconstant +err-hfn+  #x1400)           ; Header not found
(defconstant +err-nxm+  #x2000)           ; Non-existent memory
(defconstant +err-mpe+  #x2400)           ; Memory parity error

;; RLCS commands (bits 3:1)
(defconstant +cmd-nop+     0)
(defconstant +cmd-wchk+    1)
(defconstant +cmd-getstat+ 2)
(defconstant +cmd-seek+    3)
(defconstant +cmd-rhdr+    4)
(defconstant +cmd-write+   5)
(defconstant +cmd-read+    6)
(defconstant +cmd-rnohdr+  7)

;; Drive status bits (returned in RLMP on GETSTAT)
(defconstant +ds-lockon+ #x0005)         ; Lock-on state
(defconstant +ds-bh+     #x0008)         ; Brush home
(defconstant +ds-ho+     #x0010)         ; Heads out
(defconstant +ds-co+     #x0020)         ; Cover open
(defconstant +ds-hs+     #x0040)         ; Head select
(defconstant +ds-dt+     #x0080)         ; Drive type (0=RL01, 1=RL02)
(defconstant +ds-dse+    #x0100)         ; Drive select error
(defconstant +ds-vc+     #x0200)         ; Volume check
(defconstant +ds-wge+    #x0400)         ; Write gate error
(defconstant +ds-spe+    #x0800)         ; Spin error
(defconstant +ds-skto+   #x1000)         ; Seek timeout
(defconstant +ds-wl+     #x2000)         ; Write lock
(defconstant +ds-che+    #x4000)         ; Current head error
(defconstant +ds-wde+    #x8000)         ; Write data error

(defstruct (rl11 (:include dev))
  ;; Registers
  (cs #x0081 :type u16)                  ; CRDY=1, DRDY=1
  (ba 0 :type u16)
  (da 0 :type u16)
  (mp 0 :type u16)
  (mp1 0 :type u16)
  (mp2 0 :type u16)
  (bae 0 :type u16)
  (rlv12 1 :type u32)                    ; 1=RLV12 (22-bit RLBAE), 0=RL11/RLV11 (18-bit)
  ;; 4 drives
  (blk0 (make-blk) :type blk)
  (blk1 (make-blk) :type blk)
  (blk2 (make-blk) :type blk)
  (blk3 (make-blk) :type blk)
  (present (make-array 4 :element-type 'u8 :initial-element 0) :type (simple-array u8 (4)))
  (dtype (make-array 4 :element-type 'u8 :initial-element +rl-type-rl02+) :type (simple-array u8 (4)))
  (wp (make-array 4 :element-type 'u8 :initial-element 0) :type (simple-array u8 (4)))
  (cyl (make-array 4 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (hd (make-array 4 :element-type 'u8 :initial-element 0) :type (simple-array u8 (4)))
  (sec (make-array 4 :element-type 'u8 :initial-element 0) :type (simple-array u8 (4)))
  (dstat (make-array 4 :element-type 'u16 :initial-element 0) :type (simple-array u16 (4)))
  (stage 0 :type u32))

;;; ---- DMA Hooks ------------------------------------------------------------------------------

(declaim (notinline rl11-dma-read8 rl11-dma-write8))

(defun rl11-dma-read8 (r pa)
  (declare (type rl11 r) (type u64 pa) (ignore r))
  (dev-dma-read8 pa))

(defun rl11-dma-write8 (r pa v)
  (declare (type rl11 r) (type u64 pa) (type u32 v) (ignore r))
  (dev-dma-write8 pa (logand v #xFF))
  nil)

(defun rl-rd16 (r pa)
  (declare (type rl11 r) (type u64 pa))
  (logior (rl11-dma-read8 r pa) (ash (rl11-dma-read8 r (+ pa 1)) 8)))

(defun rl-wr16 (r pa v)
  (declare (type rl11 r) (type u64 pa) (type u32 v))
  (rl11-dma-write8 r pa (logand v #xFF))
  (rl11-dma-write8 r (+ pa 1) (logand (ash v -8) #xFF))
  nil)

;;; ---- Unit & Media Helpers -------------------------------------------------------------------

(defun rl-unit-blk (r u)
  (declare (type rl11 r) (type u32 u))
  (case (logand u 3)
    (0 (rl11-blk0 r))
    (1 (rl11-blk1 r))
    (2 (rl11-blk2 r))
    (t (rl11-blk3 r))))

(defun rl-ensure-stage (r)
  (declare (type rl11 r))
  (when (= (rl11-stage r) 0)
    (setf (rl11-stage r) (stage-alloc 512)))
  (rl11-stage r))

(defun rl-max-cyl (r u)
  (declare (type rl11 r) (type u32 u))
  (if (= (aref (rl11-dtype r) u) +rl-type-rl01+) +rl01-cyls+ +rl02-cyls+))

(defun rl11-set-rlv12 (r en)
  (declare (type rl11 r) (type u32 en))
  (setf (rl11-rlv12 r) (if (/= en 0) 1 0))
  nil)

(defun rl11-attach (r u m dtype)
  "Attach block medium M to RL unit U (0..3) as RL01 (0) or RL02 (1)."
  (declare (type rl11 r) (type u32 u dtype) (type blk m))
  (when (< u +rl-units+)
    (blk-share (rl-unit-blk r u) m)
    (setf (aref (rl11-present r) u) (if (blk-present-p m) 1 0)
          (aref (rl11-dtype r) u) (if (= dtype +rl-type-rl01+) +rl-type-rl01+ +rl-type-rl02+)
          (aref (rl11-cyl r) u) 0
          (aref (rl11-hd r) u) 0
          (aref (rl11-sec r) u) 0
          (aref (rl11-dstat r) u) (logior +ds-lockon+ +ds-bh+ +ds-ho+ +ds-vc+
                                          (if (= dtype +rl-type-rl02+) +ds-dt+ 0))))
  nil)

(defun rl11-detach (r u)
  (declare (type rl11 r) (type u32 u))
  (when (< u +rl-units+)
    (setf (aref (rl11-present r) u) 0
          (aref (rl11-dstat r) u) +ds-co+))
  nil)

(defun rl11-set-wp (r u wp)
  (declare (type rl11 r) (type u32 u wp))
  (when (< u +rl-units+)
    (setf (aref (rl11-wp r) u) (if (/= wp 0) 1 0)))
  nil)

(defun rl11-irq-p (r)
  (declare (type rl11 r))
  (if (/= (dev-irq r) 0) 1 0))

;;; ---- Sector I/O & CRC-16 --------------------------------------------------------------------

(defun rl-crc16 (w0 w1)
  "CRC-16 (x^16 + x^15 + x^2 + 1) over two 16-bit header words ([SIMH] pdp11_rl.c)."
  (declare (type u32 w0 w1))
  (let ((crc 0))
    (declare (type u32 crc))
    (dotimes (k 2)
      (let ((d (if (= k 0) w0 w1)))
        (declare (type u32 d))
        (dotimes (b 16)
          (let ((bit (logand (logxor crc d) 1)))
            (declare (type u32 bit))
            (setq crc (ash crc -1) d (ash d -1))
            (when (/= bit 0) (setq crc (logxor crc #xA001)))))))
    (logand crc #xFFFF)))

(defun rl-read-sec (r u cyl hd sec ea)
  "Read 256-byte RL sector (CYL, HD, SEC) into flat EA[0..255]."
  (declare (type rl11 r) (type u32 u cyl hd sec ea))
  (let* ((lsec (+ (* (+ (* cyl 2) hd) +rl-spt+) sec))
         (blk-no (ash lsec -1))
         (half (if (logbitp 0 lsec) 256 0)))
    (declare (type u32 lsec blk-no half))
    (blk-read (rl-unit-blk r u) blk-no ea)
    half))

(defun rl-write-sec (r u cyl hd sec ea half)
  "Commit 512-byte staging block at EA back to BLK for RL sector (CYL, HD, SEC)."
  (declare (type rl11 r) (type u32 u cyl hd sec ea half) (ignore half))
  (let* ((lsec (+ (* (+ (* cyl 2) hd) +rl-spt+) sec))
         (blk-no (ash lsec -1)))
    (declare (type u32 lsec blk-no))
    (blk-write (rl-unit-blk r u) blk-no ea))
  nil)

;;; ---- Command Execution ([DEC-RL11]) ---------------------------------------------------------

(defun rl-finish (r err)
  (declare (type rl11 r) (type u32 err))
  (let* ((u (ldb (byte 2 8) (rl11-cs r)))
         (drdy (if (/= (aref (rl11-present r) u) 0) +cs-drdy+ 0))
         (cs (logior (logand (rl11-cs r) #x03FE) +cs-crdy+ drdy err
                     (if (/= err 0) +cs-err+ 0))))
    (declare (type u32 u drdy cs))
    (setf (rl11-cs r) (logand cs #xFFFF))
    (when (logbitp 6 cs) (setf (dev-irq r) 1)))
  nil)

(defun rl-exec-rw (r u cmd)
  (declare (type rl11 r) (type u32 u cmd))
  (let* ((da (rl11-da r))
         (req-cyl (ldb (byte 9 7) da))
         (req-hd (ldb (byte 1 6) da))
         (sec (if (= cmd +cmd-rnohdr+) (aref (rl11-sec r) u) (logand da #x3F)))
         (cur-cyl (aref (rl11-cyl r) u))
         (cur-hd (aref (rl11-hd r) u))
         (m (rl-unit-blk r u))
         (ea (rl-ensure-stage r)))
    (declare (type u32 da req-cyl req-hd sec cur-cyl cur-hd ea))
    ;; Check header match (except RNOHDR)
    (when (and (/= cmd +cmd-rnohdr+)
               (or (/= req-cyl cur-cyl) (/= req-hd cur-hd) (>= sec +rl-spt+)))
      (rl-finish r +err-hfn+)
      (return-from rl-exec-rw nil))
    (when (and (= cmd +cmd-write+)
               (or (/= (aref (rl11-wp r) u) 0) (not (blk-writable-p m))))
      (setf (aref (rl11-dstat r) u) (logior (aref (rl11-dstat r) u) +ds-wge+))
      (rl-finish r (logior +cs-de+ +err-opi+))
      (return-from rl-exec-rw nil))
    (let* ((wc (logand (- #x10000 (rl11-mp r)) #xFFFF))
           (words (if (= wc 0) #x10000 wc))
           (pa (logior (ash (logand (rl11-bae r) (if (/= (rl11-rlv12 r) 0) #x3F #x03)) 16)
                       (logand (rl11-ba r) #xFFFE)))
           (err 0))
      (declare (type u32 wc words err) (type u64 pa))
      (loop while (> words 0) do
        (when (>= sec +rl-spt+)
          (setq err +err-hfn+)
          (return))
        (let ((half (rl-read-sec r u cur-cyl cur-hd sec ea))
              (sw (min words +rl-sec-words+)))
          (declare (type u32 half sw))
          (cond
            ((or (= cmd +cmd-read+) (= cmd +cmd-rnohdr+))
             (dotimes (w sw)
               (let ((val (logior (mem-read 8 (+ ea half (* w 2)))
                                  (ash (mem-read 8 (+ ea half (* w 2) 1)) 8))))
                 (declare (type u32 val))
                 (rl-wr16 r (+ pa (* w 2)) val))))
            ((= cmd +cmd-write+)
             (dotimes (w sw)
               (let ((val (rl-rd16 r (+ pa (* w 2)))))
                 (declare (type u32 val))
                 (mem-write 8 (+ ea half (* w 2)) (logand val #xFF))
                 (mem-write 8 (+ ea half (* w 2) 1) (ldb (byte 8 8) val))))
             ;; Zero-pad remainder of sector if short write
             (let ((w sw))
               (declare (type u32 w))
               (loop while (< w +rl-sec-words+) do
                 (mem-write 8 (+ ea half (* w 2)) 0)
                 (mem-write 8 (+ ea half (* w 2) 1) 0)
                 (setq w (+ w 1))))
             (rl-write-sec r u cur-cyl cur-hd sec ea half))
            ((= cmd +cmd-wchk+)
             (dotimes (w sw)
               (let ((disk-w (logior (mem-read 8 (+ ea half (* w 2)))
                                     (ash (mem-read 8 (+ ea half (* w 2) 1)) 8)))
                     (mem-w (rl-rd16 r (+ pa (* w 2)))))
                 (declare (type u32 disk-w mem-w))
                 (when (/= disk-w mem-w)
                   (setq err +err-dcr+)
                   (return))))))
          (setq pa (+ pa (* sw 2))
                words (- words sw)
                sec (+ sec 1))
          (when (/= err 0) (return))))
      ;; Update BA, BAE, CS[5:4], DA, MP, and drive sector
      (setf (rl11-ba r) (logand pa #xFFFE)
            (rl11-bae r) (logand (ash pa -16) (if (/= (rl11-rlv12 r) 0) #x3F #x03))
            (rl11-cs r) (dpb (logand (rl11-bae r) 3) (byte 2 4) (rl11-cs r))
            (rl11-mp r) (logand (- #x10000 words) #xFFFF)
            (aref (rl11-sec r) u) (if (>= sec +rl-spt+) 0 sec)
            (rl11-da r) (logior (ash cur-cyl 7) (ash cur-hd 6) (aref (rl11-sec r) u)))
      (rl-finish r err)))
  nil)

(defun rl-exec-cmd (r)
  (declare (type rl11 r))
  (let* ((cs (rl11-cs r))
         (cmd (ldb (byte 3 1) cs))
         (u (ldb (byte 2 8) cs)))
    (declare (type u32 cs cmd u))
    (setf (dev-irq r) 0)
    (when (and (/= cmd +cmd-nop+) (/= cmd +cmd-getstat+) (= (aref (rl11-present r) u) 0))
      (rl-finish r +err-opi+)
      (return-from rl-exec-cmd nil))
    (cond
      ((= cmd +cmd-nop+)
       (rl-finish r 0))
      ((= cmd +cmd-getstat+)
       (let ((da (rl11-da r)))
         (declare (type u32 da))
         (when (logbitp 3 da)             ; RST: clear drive errors & volume check
           (setf (aref (rl11-dstat r) u)
                 (logand (aref (rl11-dstat r) u) (lognot (logior +ds-vc+ +ds-wge+ +ds-spe+ +ds-skto+ +ds-che+ +ds-wde+ +ds-dse+)))))
         (let ((st (logior (aref (rl11-dstat r) u)
                           (if (/= (aref (rl11-hd r) u) 0) +ds-hs+ 0)
                           (if (/= (aref (rl11-wp r) u) 0) +ds-wl+ 0))))
           (declare (type u32 st))
           (setf (rl11-mp r) (logand st #xFFFF)
                 (rl11-mp1 r) (logand st #xFFFF)
                 (rl11-mp2 r) (logand st #xFFFF)))
         (rl-finish r 0)))
      ((= cmd +cmd-seek+)
       (let* ((da (rl11-da r))
              (diff (ldb (byte 9 7) da))
              (nhd (ldb (byte 1 4) da))
              (dir (logbitp 2 da))
              (cur (aref (rl11-cyl r) u))
              (maxc (- (rl-max-cyl r u) 1))
              (ncyl (if dir
                        (min maxc (+ cur diff))
                        (if (>= cur diff) (- cur diff) 0))))
         (declare (type u32 da diff nhd cur maxc ncyl))
         (setf (aref (rl11-cyl r) u) ncyl
               (aref (rl11-hd r) u) nhd
               (aref (rl11-sec r) u) 0)
         (rl-finish r 0)))
      ((= cmd +cmd-rhdr+)
       (let* ((hdr (logior (ash (aref (rl11-cyl r) u) 7)
                           (ash (aref (rl11-hd r) u) 6)
                           (aref (rl11-sec r) u)))
              (crc (rl-crc16 hdr 0)))
         (declare (type u32 hdr crc))
         (setf (rl11-mp r) (logand hdr #xFFFF)
               (rl11-mp1 r) 0
               (rl11-mp2 r) (logand crc #xFFFF)
               (aref (rl11-sec r) u) (if (< (+ (aref (rl11-sec r) u) 1) +rl-spt+)
                                         (+ (aref (rl11-sec r) u) 1) 0))
         (rl-finish r 0)))
      (t
       (rl-exec-rw r u cmd))))
  nil)

;;; ---- Declarative 16-bit Register Map --------------------------------------------------------

(defdevice rl11 :size 16 :width 16 :order :le :lanes t :state (rl11 r :declared t)
  :rest 0)

(defdevreg rl11 rlcs #x00 :place (rl11-cs r) :reset #x0081 :access :ro
  :read (let* ((u (ldb (byte 2 8) (rl11-cs r)))
               (drdy (if (/= (aref (rl11-present r) u) 0) +cs-drdy+ 0)))
          (declare (type u32 u drdy))
          (logand (logior (logand (rl11-cs r) #xFFFE) drdy) #xFFFF))
  :write ((let ((nv (logior (logand (rl11-cs r) (lognot mask)) (logand v mask))))
            (declare (type u32 nv))
            ;; Update writable bits: FUNC(3:1), BAE(5:4), IE(6), CRDY(7), DS(9:8)
            (setf (rl11-cs r) (logior (logand (rl11-cs r) #xFC01) (logand nv #x03FE))
                  (rl11-bae r) (dpb (ldb (byte 2 4) nv) (byte 2 0) (rl11-bae r)))
            (when (not (logbitp 6 (rl11-cs r))) (setf (dev-irq r) 0))
            (when (and (logbitp 7 mask) (not (logbitp 7 nv)))
              (rl-exec-cmd r)))))

(defdevreg rl11 rlba #x02 :place (rl11-ba r) :keep #xFFFE)
(defdevreg rl11 rlda #x04 :place (rl11-da r))

(defdevreg rl11 rlmp #x06 :place (rl11-mp r) :read-acts t
  :read (let ((v0 (rl11-mp r)))
          (declare (type u16 v0))
          (setf (rl11-mp r) (rl11-mp1 r)
                (rl11-mp1 r) (rl11-mp2 r))
          v0)
  :write ((setf (rl11-mp1 r) (rl11-mp r)
                (rl11-mp2 r) (rl11-mp r))))

(defdevreg rl11 rlbae #x08 :place (rl11-bae r) :keep #x003F
  :read (if (/= (rl11-rlv12 r) 0) (logand (rl11-bae r) #x003F) 0)
  :write ((when (/= (rl11-rlv12 r) 0)
            (setf (rl11-cs r) (dpb (logand (rl11-bae r) 3) (byte 2 4) (rl11-cs r))))))

(define-device-access rl11 :read rl11-read :write rl11-write
  :parts (rl11-read-part rl11-write-part))

(defun rl11-tick (r)
  (declare (type rl11 r) (ignore r))
  nil)

(defun rl11-reset (r)
  (declare (type rl11 r))
  (dev-reset r)
  (rl11-registers-reset r)
  (setf (rl11-mp1 r) 0 (rl11-mp2 r) 0)
  (dotimes (u +rl-units+)
    (setf (aref (rl11-cyl r) u) 0
          (aref (rl11-hd r) u) 0
          (aref (rl11-sec r) u) 0))
  nil)
