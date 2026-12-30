;;;; cdblock.lisp - Saturn CD Block (YGR/SH-1 at 05800000h..058FFFFFh): registers, commands, 200-sector buffer and ISO FS.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative model of the Saturn CD Block host interface ([MAME] saturn_cd_hle.cpp,
;;;; [YMIR] cdblock.cpp / ygr.cpp, [LIBYAUL] cd-block-internal.h / cmd.h, [MEDNAFEN-SS] cdb.c):
;;;;   - Registers decoded on (addr & 3Eh) across A-Bus CS2 (05800000h..058FFFFFh):
;;;;     +00h/+02h DTR (16/32-bit host FIFO), +08h HIRQ (w0c, 14 bits), +0Ch HIRQMASK,
;;;;     +18h..+24h CR1..CR4 (write CR4 dispatches command), +28h MPEGRGB.
;;;;   - 200-sector buffer pool in guest flat memory (+cdb-buf+, 200 * 2352 B), 24 filters/partitions
;;;;     (0..23, FFh disconnected), FAD range and subheader routing, TOC/session/subcode/file-system
;;;;     commands (00h..E2h), and SCU A-Bus Ext0 IRQ (IST bit 16, vector 50h, level 7).

(in-package :sys.saturn)

;; HIRQ bitmasks ([MAME] saturn_cd_hle.cpp, [LIBYAUL] cd-block-internal.h)
(defconstant +hirq-cmok+ #x0001)        ; bit 0:  command dispatch ready
(defconstant +hirq-drdy+ #x0002)        ; bit 1:  data transfer ready
(defconstant +hirq-csct+ #x0004)        ; bit 2:  1 sector read into buffer
(defconstant +hirq-bful+ #x0008)        ; bit 3:  CD buffer full (200 blocks)
(defconstant +hirq-pend+ #x0010)        ; bit 4:  CD play ended
(defconstant +hirq-dchg+ #x0020)        ; bit 5:  disc change / tray open
(defconstant +hirq-esel+ #x0040)        ; bit 6:  selector/filter op complete
(defconstant +hirq-ehst+ #x0080)        ; bit 7:  host I/O complete
(defconstant +hirq-ecpy+ #x0100)        ; bit 8:  sector copy/move complete
(defconstant +hirq-efls+ #x0200)        ; bit 9:  file system op complete
(defconstant +hirq-scdq+ #x0400)        ; bit 10: subcode Q updated
(defconstant +hirq-mped+ #x0800)        ; bit 11: MPEG op complete
(defconstant +hirq-mpcm+ #x1000)        ; bit 12: MPEG long op complete
(defconstant +hirq-mpst+ #x2000)        ; bit 13: MPEG status IRQ

;; CD status codes (CR1 bits 15:8)
(defconstant +cdb-stat-busy+    #x00)
(defconstant +cdb-stat-pause+   #x01)
(defconstant +cdb-stat-standby+ #x02)
(defconstant +cdb-stat-play+    #x03)
(defconstant +cdb-stat-seek+    #x04)
(defconstant +cdb-stat-scan+    #x05)
(defconstant +cdb-stat-open+    #x06)
(defconstant +cdb-stat-nodisc+  #x07)
(defconstant +cdb-stat-retry+   #x08)
(defconstant +cdb-stat-error+   #x09)
(defconstant +cdb-stat-fatal+   #x0A)
(defconstant +cdb-stat-peri+    #x20)
(defconstant +cdb-stat-trans+   #x40)
(defconstant +cdb-stat-wait+    #x80)
(defconstant +cdb-stat-reject+  #xFF)

(defconstant +cdb-max-blocks+ 200)
(defconstant +cdb-max-parts+  24)
(defconstant +cdb-max-files+  254)
(defconstant +cdb-fs-slots+   256)      ; slots 0='.', 1='..', 2..255 = up to 254 held entries
(defconstant +cdb-xfer-buf+   (+ +cdb-buf+ (* 200 2352)))  ; staging for TOC / fileinfo / subcode (~8 KiB)
(defconstant +cdb-raw-tmp+    (+ +cdb-xfer-buf+ #x2000))   ; 2352-byte temp raw sector buffer

;; Transfer modes
(defconstant +cdb-xfer-none+       0)
(defconstant +cdb-xfer-staging+    1)
(defconstant +cdb-xfer-get+        2)
(defconstant +cdb-xfer-get-del+    3)
(defconstant +cdb-xfer-put+        4)

(declaim (type u16 *cdb-hirq* *cdb-hirqmask* *cdb-cr1* *cdb-cr2* *cdb-cr3* *cdb-cr4*
               *cdb-cmd-cr1* *cdb-cmd-cr2* *cdb-cmd-cr3* *cdb-cmd-cr4*
               *cdb-get-sec-len* *cdb-put-sec-len* *cdb-auth-cd* *cdb-auth-mpeg*
               *cdb-free-blocks* *cdb-fs-count* *cdb-search-pos*)
         (type u8 *cdb-status* *cdb-repeat* *cdb-cddev-con* *cdb-last-buf*
               *cdb-xfer-mode* *cdb-xfer-part* *cdb-copy-err* *cdb-search-part*
               *cdb-fs-end* *cdb-play-lines*)
         (type u32 *cdb-fad* *cdb-play-start* *cdb-play-end* *cdb-actual-words*
               *cdb-xfer-sec-off* *cdb-xfer-sec-cnt* *cdb-xfer-byte-pos*
               *cdb-xfer-cur-sec* *cdb-xfer-cur-off*
               *cdb-xfer-total-bytes* *cdb-xfer-words-done* *cdb-fs-base-fid*
               *cdb-search-fad* *cdb-cmds-run*)
         (type (simple-array u8 (200)) *cdb-blk-used* *cdb-blk-fn* *cdb-blk-cn* *cdb-blk-sm* *cdb-blk-ci*)
         (type (simple-array u16 (200)) *cdb-blk-size*)
         (type (simple-array u32 (200)) *cdb-blk-fad*)
         (type (simple-array u16 (24)) *cdb-part-cnt*)
         (type (simple-array u8 (4800)) *cdb-part-blks*)
         (type (simple-array u8 (24)) *cdb-flt-mode* *cdb-flt-true* *cdb-flt-false*
               *cdb-flt-fid* *cdb-flt-chan* *cdb-flt-smmask* *cdb-flt-cimask*
               *cdb-flt-smval* *cdb-flt-cival*)
         (type (simple-array u32 (24)) *cdb-flt-fad* *cdb-flt-range*)
         (type (simple-array u32 (256)) *cdb-fs-fad* *cdb-fs-size*)
         (type (simple-array u8 (256)) *cdb-fs-gap* *cdb-fs-unit* *cdb-fs-fid* *cdb-fs-flags*))

(defparameter *cdb-cmd-cr1* 0)
(defparameter *cdb-cmd-cr2* 0)
(defparameter *cdb-cmd-cr3* 0)
(defparameter *cdb-cmd-cr4* 0)
(defparameter *cdb-get-sec-len* 2048)
(defparameter *cdb-put-sec-len* 2048)
(defparameter *cdb-auth-cd* 0)
(defparameter *cdb-auth-mpeg* 0)
(defparameter *cdb-free-blocks* +cdb-max-blocks+)
(defparameter *cdb-status* +cdb-stat-nodisc+)
(defparameter *cdb-repeat* 0)
(defparameter *cdb-cddev-con* #xFF)
(defparameter *cdb-last-buf* #xFF)
(defparameter *cdb-xfer-mode* +cdb-xfer-none+)
(defparameter *cdb-xfer-part* 0)
(defparameter *cdb-copy-err* 0)
(defparameter *cdb-search-part* #xFF)
(defparameter *cdb-search-pos* 0)
(defparameter *cdb-search-fad* 0)
(defparameter *cdb-fad* 150)
(defparameter *cdb-play-start* 150)
(defparameter *cdb-play-end* 150)
(defparameter *cdb-play-lines* 0)
(defparameter *cdb-actual-words* 0)
(defparameter *cdb-xfer-sec-off* 0)
(defparameter *cdb-xfer-sec-cnt* 0)
(defparameter *cdb-xfer-byte-pos* 0)
(defparameter *cdb-xfer-cur-sec* 0)
(defparameter *cdb-xfer-cur-off* 0)
(defparameter *cdb-xfer-total-bytes* 0)
(defparameter *cdb-xfer-words-done* 0)
(defparameter *cdb-fs-count* 0)
(defparameter *cdb-fs-base-fid* 0)
(defparameter *cdb-fs-end* 0)
(defparameter *cdb-cmds-run* 0)

(defparameter *cdb-blk-used* (make-array 200 :element-type 'u8 :initial-element 0))
(defparameter *cdb-blk-fn*   (make-array 200 :element-type 'u8 :initial-element 0))
(defparameter *cdb-blk-cn*   (make-array 200 :element-type 'u8 :initial-element 0))
(defparameter *cdb-blk-sm*   (make-array 200 :element-type 'u8 :initial-element 0))
(defparameter *cdb-blk-ci*   (make-array 200 :element-type 'u8 :initial-element 0))
(defparameter *cdb-blk-size* (make-array 200 :element-type 'u16 :initial-element 2048))
(defparameter *cdb-blk-fad*  (make-array 200 :element-type 'u32 :initial-element 0))

(defparameter *cdb-part-cnt*  (make-array 24 :element-type 'u16 :initial-element 0))
(defparameter *cdb-part-blks* (make-array 4800 :element-type 'u8 :initial-element 0))

(defparameter *cdb-flt-mode*   (make-array 24 :element-type 'u8 :initial-element 0))
(defparameter *cdb-flt-true*   (make-array 24 :element-type 'u8 :initial-element 0))
(defparameter *cdb-flt-false*  (make-array 24 :element-type 'u8 :initial-element #xFF))
(defparameter *cdb-flt-fid*    (make-array 24 :element-type 'u8 :initial-element 0))
(defparameter *cdb-flt-chan*   (make-array 24 :element-type 'u8 :initial-element 0))
(defparameter *cdb-flt-smmask* (make-array 24 :element-type 'u8 :initial-element 0))
(defparameter *cdb-flt-cimask* (make-array 24 :element-type 'u8 :initial-element 0))
(defparameter *cdb-flt-smval*  (make-array 24 :element-type 'u8 :initial-element 0))
(defparameter *cdb-flt-cival*  (make-array 24 :element-type 'u8 :initial-element 0))
(defparameter *cdb-flt-fad*    (make-array 24 :element-type 'u32 :initial-element 0))
(defparameter *cdb-flt-range*  (make-array 24 :element-type 'u32 :initial-element 0))

(defparameter *cdb-fs-fad*   (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *cdb-fs-size*  (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *cdb-fs-gap*   (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *cdb-fs-unit*  (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *cdb-fs-fid*   (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *cdb-fs-flags* (make-array 256 :element-type 'u8 :initial-element 0))

;;; ---- Declarative YGR host registers (05800000h..058FFFFFh, decoded on off & 3Eh) ---------

(declaim (notinline cdb-dtr-read16 cdb-dtr-write16 cdb-update-irq cdb-exec))

(defdevice cdb :size #x40 :width 16)
(defdevreg cdb dtr-hi   #x00 :keep 0 :read (cdb-dtr-read16) :write ((cdb-dtr-write16 v)))
(defdevreg cdb dtr-lo   #x02 :keep 0 :read (cdb-dtr-read16) :write ((cdb-dtr-write16 v)))
(defdevreg cdb hirq     #x08 :var *cdb-hirq* :reset #x0001 :fields ((flags 0 14 :w0c))
  :write ((cdb-update-irq)))
(defdevreg cdb hirqmask #x0C :var *cdb-hirqmask* :keep #x3FFF :reset 0
  :write ((cdb-update-irq)))
(defdevreg cdb cr1      #x18 :var *cdb-cr1* :write ((setq *cdb-cmd-cr1* v)))
(defdevreg cdb cr2      #x1C :var *cdb-cr2* :write ((setq *cdb-cmd-cr2* v)))
(defdevreg cdb cr3      #x20 :var *cdb-cr3* :write ((setq *cdb-cmd-cr3* v)))
(defdevreg cdb cr4      #x24 :var *cdb-cr4* :write ((setq *cdb-cmd-cr4* v) (cdb-exec)))
(defdevreg cdb mpegrgb  #x28 :access :ro :read 0)
(define-device-access cdb :read cdb-reg-read16 :write cdb-reg-write16)

(defun cdb-read16 (off)
  (declare (type u32 off))
  (cdb-reg-read16 (logand off #x3E)))

(defun cdb-write16 (off v)
  (declare (type u32 off) (type u16 v))
  (cdb-reg-write16 (logand off #x3E) v)
  nil)

(defun cdb-update-irq ()
  "Assert SCU A-Bus Ext0 IRQ (IST bit 16, vec 50h, level 7) when (HIRQ & HIRQMASK) /= 0."
  (when (/= (logand *cdb-hirq* *cdb-hirqmask*) 0)
    (scu-raise-irq +scu-irq-abus0+))
  nil)

(defun cdb-set-hirq (bits)
  (declare (type u16 bits))
  (setq *cdb-hirq* (logand (logior *cdb-hirq* bits) #x3FFF))
  (cdb-update-irq)
  nil)

;;; ---- Buffer pool and filter/partition helpers --------------------------------------------

(defun cdb-blk-addr (blk)
  (declare (type u32 blk))
  (+ +cdb-buf+ (* blk 2352)))

(defun cdb-part-idx (part pos)
  (declare (type u32 part pos))
  (+ (* part +cdb-max-blocks+) pos))

(defun cdb-alloc-block ()
  "Allocate a free sector block (0..199), or 255 if the 200-block pool is full."
  (dotimes (i +cdb-max-blocks+)
    (when (= (aref *cdb-blk-used* i) 0)
      (setf (aref *cdb-blk-used* i) 1)
      (when (> *cdb-free-blocks* 0)
        (setq *cdb-free-blocks* (- *cdb-free-blocks* 1)))
      (return-from cdb-alloc-block (wrap 8 i))))
  #xFF)

(defun cdb-free-block (blk)
  (declare (type u8 blk))
  (when (and (< blk +cdb-max-blocks+) (/= (aref *cdb-blk-used* blk) 0))
    (setf (aref *cdb-blk-used* blk) 0)
    (when (< *cdb-free-blocks* +cdb-max-blocks+)
      (setq *cdb-free-blocks* (+ *cdb-free-blocks* 1))))
  nil)

(defun cdb-clear-part (part)
  (declare (type u8 part))
  (when (< part +cdb-max-parts+)
    (let ((cnt (aref *cdb-part-cnt* part)))
      (declare (type u16 cnt))
      (dotimes (i cnt)
        (cdb-free-block (aref *cdb-part-blks* (cdb-part-idx part i))))
      (setf (aref *cdb-part-cnt* part) 0)))
  nil)

(defun cdb-delete-sectors (part off num)
  "Delete NUM sectors starting at OFF in partition PART (FFFFh means last/remaining)."
  (declare (type u8 part) (type u16 off num))
  (when (>= part +cdb-max-parts+) (return-from cdb-delete-sectors nil))
  (let ((cnt (aref *cdb-part-cnt* part)))
    (declare (type u16 cnt))
    (when (= cnt 0) (return-from cdb-delete-sectors nil))
    (let* ((s0 (if (= off #xFFFF) (- cnt 1) off))
           (n (if (= num #xFFFF) (if (< s0 cnt) (- cnt s0) 0) num)))
      (declare (type u32 s0 n))
      (when (>= s0 cnt) (return-from cdb-delete-sectors nil))
      (let* ((take (min n (- cnt s0)))
             (tail (- cnt (+ s0 take))))
        (declare (type u32 take tail))
        (dotimes (i take)
          (cdb-free-block (aref *cdb-part-blks* (cdb-part-idx part (+ s0 i)))))
        (dotimes (i tail)
          (setf (aref *cdb-part-blks* (cdb-part-idx part (+ s0 i)))
                (aref *cdb-part-blks* (cdb-part-idx part (+ s0 take i)))))
        (setf (aref *cdb-part-cnt* part) (wrap 16 (- cnt take))))))
  nil)

(defun cdb-reset-filters (flags)
  "Reset selector/filter state per Reset Selector (48h) flags."
  (declare (type u8 flags))
  (when (logbitp 2 flags) ; all partition buffers
    (dotimes (p +cdb-max-parts+) (cdb-clear-part (wrap 8 p))))
  (when (logbitp 3 flags) ; partition output connectors (none separate here)
    nil)
  (when (logbitp 4 flags) ; filter conditions
    (dotimes (f +cdb-max-parts+)
      (setf (aref *cdb-flt-mode* f) 0
            (aref *cdb-flt-fad* f) 0
            (aref *cdb-flt-range* f) 0
            (aref *cdb-flt-fid* f) 0
            (aref *cdb-flt-chan* f) 0
            (aref *cdb-flt-smmask* f) 0
            (aref *cdb-flt-cimask* f) 0
            (aref *cdb-flt-smval* f) 0
            (aref *cdb-flt-cival* f) 0)))
  (when (logbitp 5 flags) ; filter input connectors
    (setq *cdb-cddev-con* #xFF))
  (when (logbitp 6 flags) ; filter true output connectors
    (dotimes (f +cdb-max-parts+) (setf (aref *cdb-flt-true* f) (wrap 8 f))))
  (when (logbitp 7 flags) ; filter false output connectors
    (dotimes (f +cdb-max-parts+) (setf (aref *cdb-flt-false* f) #xFF)))
  nil)

;; Forward declarations for SCSP CD-DA streaming
(declaim (notinline scsp-cdda-push scsp-cdda-clear))

(defun cdb-reset ()
  "Reset CD Block registers, 200-sector pool, 24 filters and ISO FS state."
  (scsp-cdda-clear)
  (cdb-registers-reset)
  (setq *cdb-cmd-cr1* 0 *cdb-cmd-cr2* 0 *cdb-cmd-cr3* 0 *cdb-cmd-cr4* 0
        *cdb-get-sec-len* 2048 *cdb-put-sec-len* 2048
        *cdb-auth-cd* (if (= *cdisc-open* 1) 4 0)
        *cdb-auth-mpeg* 0
        *cdb-free-blocks* +cdb-max-blocks+
        *cdb-status* (if (= *cdisc-open* 1) +cdb-stat-pause+ +cdb-stat-nodisc+)
        *cdb-repeat* 0
        *cdb-cddev-con* #xFF
        *cdb-last-buf* #xFF
        *cdb-xfer-mode* +cdb-xfer-none+
        *cdb-xfer-part* 0
        *cdb-copy-err* 0
        *cdb-search-part* #xFF *cdb-search-pos* 0 *cdb-search-fad* 0
        *cdb-fad* 150 *cdb-play-start* 150 *cdb-play-end* 150 *cdb-play-lines* 0
        *cdb-actual-words* 0
        *cdb-xfer-sec-off* 0 *cdb-xfer-sec-cnt* 0 *cdb-xfer-byte-pos* 0
        *cdb-xfer-cur-sec* 0 *cdb-xfer-cur-off* 0
        *cdb-xfer-total-bytes* 0 *cdb-xfer-words-done* 0
        *cdb-fs-count* 0 *cdb-fs-base-fid* 0 *cdb-fs-end* 0
        *cdb-cmds-run* 0)
  (dotimes (i +cdb-max-blocks+)
    (setf (aref *cdb-blk-used* i) 0
          (aref *cdb-blk-fn* i) 0 (aref *cdb-blk-cn* i) 0
          (aref *cdb-blk-sm* i) 0 (aref *cdb-blk-ci* i) 0
          (aref *cdb-blk-size* i) 2048 (aref *cdb-blk-fad* i) 0))
  (dotimes (p +cdb-max-parts+)
    (setf (aref *cdb-part-cnt* p) 0
          (aref *cdb-flt-mode* p) 0
          (aref *cdb-flt-true* p) (wrap 8 p)
          (aref *cdb-flt-false* p) #xFF
          (aref *cdb-flt-fid* p) 0 (aref *cdb-flt-chan* p) 0
          (aref *cdb-flt-smmask* p) 0 (aref *cdb-flt-cimask* p) 0
          (aref *cdb-flt-smval* p) 0 (aref *cdb-flt-cival* p) 0
          (aref *cdb-flt-fad* p) 0 (aref *cdb-flt-range* p) 0))
  (setq *cdb-hirq* (logior +hirq-cmok+ +hirq-esel+ +hirq-ehst+ +hirq-ecpy+ +hirq-efls+))
  nil)

(defun cdb-disc-inserted ()
  "Mark Saturn disc present, authenticated, and root ISO 9660 directory scoped (as Boot ROM leaves it)."
  (setq *cdb-auth-cd* 4
        *cdb-status* +cdb-stat-pause+
        *cdb-fad* 150
        *cdb-hirq* (logior +hirq-cmok+ +hirq-esel+ +hirq-ehst+ +hirq-ecpy+ +hirq-efls+))
  (cdb-change-dir #xFFFFFF)
  nil)

;;; ---- Standard CR1..CR4 status response ---------------------------------------------------

(defun cdb-cur-status-byte ()
  (let ((s *cdb-status*))
    (declare (type u8 s))
    (when (/= *cdb-xfer-mode* +cdb-xfer-none+)
      (setq s (logior s +cdb-stat-trans+)))
    s))

(defun cdb-reply-status ()
  "Populate CR1..CR4 with the standard Saturn CD status block."
  (let* ((st (cdb-cur-status-byte))
         (tr (if (= *cdisc-open* 1) (max 1 (cdisc-track-of *cdb-fad*)) #xFF))
         (ctrl (if (= *cdisc-open* 1) (logior (ash (cdisc-track-ctrl tr) 4) 1) #xFF))
         (idx (if (= *cdisc-open* 1) 1 #xFF)))
    (declare (type u8 st) (type u32 tr ctrl idx))
    (setq *cdb-cr1* (wrap 16 (logior (ash st 8) (logand *cdb-repeat* #x0F)))
          *cdb-cr2* (wrap 16 (logior (ash ctrl 8) (logand tr #xFF)))
          *cdb-cr3* (wrap 16 (logior (ash idx 8) (ldb (byte 8 16) *cdb-fad*)))
          *cdb-cr4* (wrap 16 (logand *cdb-fad* #xFFFF))))
  nil)

;;; ---- Filter evaluation and sector ingestion ----------------------------------------------

(defun cdb-filter-match-p (f fad fn cn sm ci)
  (declare (type u8 f fn cn sm ci) (type u32 fad))
  (let ((mode (aref *cdb-flt-mode* f))
        (ok 1))
    (declare (type u8 mode ok))
    (when (logbitp 0 mode) ; file number
      (when (/= fn (aref *cdb-flt-fid* f)) (setq ok 0)))
    (when (logbitp 1 mode) ; channel number
      (when (/= cn (aref *cdb-flt-chan* f)) (setq ok 0)))
    (when (logbitp 2 mode) ; submode
      (when (/= (logand sm (aref *cdb-flt-smmask* f))
                (logand (aref *cdb-flt-smval* f) (aref *cdb-flt-smmask* f)))
        (setq ok 0)))
    (when (logbitp 3 mode) ; coding info
      (when (/= (logand ci (aref *cdb-flt-cimask* f))
                (logand (aref *cdb-flt-cival* f) (aref *cdb-flt-cimask* f)))
        (setq ok 0)))
    (when (logbitp 6 mode) ; FAD range
      (let ((start (aref *cdb-flt-fad* f))
            (rng (aref *cdb-flt-range* f)))
        (declare (type u32 start rng))
        (when (or (< fad start) (>= fad (+ start rng)))
          (setq ok 0))))
    (when (logbitp 4 mode) ; invert result
      (setq ok (if (= ok 1) 0 1)))
    ok))

(defun cdb-route-filter (start-flt fad fn cn sm ci)
  "Walk the CD Block filter chain from START-FLT -> destination partition (0..23) or FFh."
  (declare (type u8 start-flt fn cn sm ci) (type u32 fad))
  (let ((f start-flt))
    (declare (type u8 f))
    (dotimes (step 24)
      (when (>= f +cdb-max-parts+) (return-from cdb-route-filter #xFF))
      (if (= (cdb-filter-match-p f fad fn cn sm ci) 1)
          (return-from cdb-route-filter (aref *cdb-flt-true* f))
          (setq f (aref *cdb-flt-false* f)))))
  #xFF)

(defun cdb-store-sector (start-flt fad)
  "Read sector FAD from disc, route through START-FLT, and store into destination partition -> 1 if stored."
  (declare (type u8 start-flt) (type u32 fad))
  (let ((tr (cdisc-read-raw fad +cdb-raw-tmp+)))
    (declare (type u32 tr))
    (when (= tr 0) (return-from cdb-store-sector 0))
    (let* ((ttype (cdisc-track-type tr))
           (has-sync (and (= (mem-read 8 +cdb-raw-tmp+) #x00)
                          (= (mem-read 8 (+ +cdb-raw-tmp+ 1)) #xFF)
                          (= (mem-read 8 (+ +cdb-raw-tmp+ 10)) #xFF)
                          (= (mem-read 8 (+ +cdb-raw-tmp+ 11)) #x00)))
           (is-m2 (if (or (= ttype +cdisc-tr-mode2+)
                          (and (/= ttype +cdisc-tr-audio+)
                               has-sync
                               (= (mem-read 8 (+ +cdb-raw-tmp+ 15)) 2)))
                      1 0))
           (fn (if (= is-m2 1) (mem-read 8 (+ +cdb-raw-tmp+ 16)) 0))
           (cn (if (= is-m2 1) (mem-read 8 (+ +cdb-raw-tmp+ 17)) 0))
           (sm (if (= is-m2 1) (mem-read 8 (+ +cdb-raw-tmp+ 18)) 0))
           (ci (if (= is-m2 1) (mem-read 8 (+ +cdb-raw-tmp+ 19)) 0))
           (dst (cdb-route-filter start-flt fad fn cn sm ci)))
      (declare (type u8 is-m2 fn cn sm ci dst))
      (setq *cdb-last-buf* dst)
      (when (>= dst +cdb-max-parts+) (return-from cdb-store-sector 0))
      (let ((blk (cdb-alloc-block)))
        (declare (type u8 blk))
        (when (= blk #xFF)
          (cdb-set-hirq +hirq-bful+)
          (return-from cdb-store-sector 0))
        (let* ((want-len *cdb-get-sec-len*)
               (skip (cond ((= want-len 2352) 0)
                           ((= want-len 2340) 12)
                           ((= want-len 2336) 16)
                           ((= is-m2 1) 24)
                           (t 16)))
               (ea (cdb-blk-addr blk))
               (cnt (aref *cdb-part-cnt* dst)))
          (declare (type u16 want-len cnt) (type u32 skip ea))
          (guest-move ea (+ +cdb-raw-tmp+ skip) want-len)
          (setf (aref *cdb-blk-fad* blk) fad
                (aref *cdb-blk-size* blk) want-len
                (aref *cdb-blk-fn* blk) fn
                (aref *cdb-blk-cn* blk) cn
                (aref *cdb-blk-sm* blk) sm
                (aref *cdb-blk-ci* blk) ci
                (aref *cdb-part-blks* (cdb-part-idx dst cnt)) blk
                (aref *cdb-part-cnt* dst) (+ cnt 1))
          (cdb-set-hirq (logior +hirq-csct+ (if (= *cdb-free-blocks* 0) +hirq-bful+ 0)))
          1))))
  0)

;;; ---- DTR 16-bit FIFO read / write --------------------------------------------------------

(defun cdb-dtr-finish-get ()
  (when (= *cdb-xfer-mode* +cdb-xfer-get-del+)
    (cdb-delete-sectors *cdb-xfer-part* (wrap 16 *cdb-xfer-sec-off*) (wrap 16 *cdb-xfer-sec-cnt*)))
  (cdb-set-hirq +hirq-ehst+)
  (setq *cdb-xfer-mode* +cdb-xfer-none+)
  nil)

(defun cdb-dtr-read16 ()
  "Pop next big-endian 16-bit word from the active CD Block DTR transfer."
  (cond
    ((= *cdb-xfer-mode* +cdb-xfer-staging+)
     (if (< *cdb-xfer-byte-pos* *cdb-xfer-total-bytes*)
         (let ((w (mem-read 16 (+ +cdb-xfer-buf+ *cdb-xfer-byte-pos*))))
           (declare (type u16 w))
           (setq *cdb-xfer-byte-pos* (+ *cdb-xfer-byte-pos* 2)
                 *cdb-xfer-words-done* (+ *cdb-xfer-words-done* 1))
           (when (>= *cdb-xfer-byte-pos* *cdb-xfer-total-bytes*)
             (setq *cdb-xfer-mode* +cdb-xfer-none+))
           w)
         0))
    ((or (= *cdb-xfer-mode* +cdb-xfer-get+) (= *cdb-xfer-mode* +cdb-xfer-get-del+))
     (if (< *cdb-xfer-byte-pos* *cdb-xfer-total-bytes*)
         (let* ((part *cdb-xfer-part*)
                (cnt (aref *cdb-part-cnt* part))
                (w 0))
           (declare (type u8 part) (type u16 cnt w))
           (loop while (< *cdb-xfer-cur-sec* cnt) do
             (let* ((blk (aref *cdb-part-blks* (cdb-part-idx part *cdb-xfer-cur-sec*)))
                    (bsz (aref *cdb-blk-size* blk)))
               (declare (type u8 blk) (type u16 bsz))
               (if (< *cdb-xfer-cur-off* bsz)
                   (progn
                     (setq w (mem-read 16 (+ (cdb-blk-addr blk) *cdb-xfer-cur-off*))
                           *cdb-xfer-cur-off* (+ *cdb-xfer-cur-off* 2))
                     (when (>= *cdb-xfer-cur-off* bsz)
                       (setq *cdb-xfer-cur-off* 0
                             *cdb-xfer-cur-sec* (+ *cdb-xfer-cur-sec* 1)))
                     (return))
                   (setq *cdb-xfer-cur-off* 0
                         *cdb-xfer-cur-sec* (+ *cdb-xfer-cur-sec* 1)))))
           (setq *cdb-xfer-byte-pos* (+ *cdb-xfer-byte-pos* 2)
                 *cdb-xfer-words-done* (+ *cdb-xfer-words-done* 1))
           (when (>= *cdb-xfer-byte-pos* *cdb-xfer-total-bytes*)
             (cdb-dtr-finish-get))
           w)
         0))
    (t 0)))

(defun cdb-dtr-write16 (v)
  "Push a 16-bit word into an active Put Sector Data (64h) transfer."
  (declare (type u16 v))
  (when (and (= *cdb-xfer-mode* +cdb-xfer-put+) (< *cdb-xfer-byte-pos* *cdb-xfer-total-bytes*))
    (let* ((part *cdb-xfer-part*)
           (sec-len (max 2048 *cdb-put-sec-len*))
           (s-idx (+ *cdb-xfer-sec-off* (floor *cdb-xfer-byte-pos* sec-len)))
           (s-off (mod *cdb-xfer-byte-pos* sec-len)))
      (declare (type u8 part) (type u32 sec-len s-idx s-off))
      (when (< s-idx (aref *cdb-part-cnt* part))
        (let ((blk (aref *cdb-part-blks* (cdb-part-idx part s-idx))))
          (declare (type u8 blk))
          (mem-write 16 (+ (cdb-blk-addr blk) s-off) v))))
    (setq *cdb-xfer-byte-pos* (+ *cdb-xfer-byte-pos* 2)
          *cdb-xfer-words-done* (+ *cdb-xfer-words-done* 1))
    (when (>= *cdb-xfer-byte-pos* *cdb-xfer-total-bytes*)
      (setq *cdb-xfer-mode* +cdb-xfer-none+)
      (cdb-set-hirq +hirq-ehst+)))
  nil)

;;; ---- TOC and ISO 9660 directory/file helpers ---------------------------------------------

(defun cdb-build-toc ()
  "Write the 408-byte (102 x 4 B, big-endian) Saturn TOC into +cdb-xfer-buf+."
  (dotimes (i 99)
    (mem-write 32 (+ +cdb-xfer-buf+ (* i 4)) #xFFFFFFFF))
  (let ((ntr (if (= *cdisc-open* 1) (min 99 *cdisc-tracks*) 0)))
    (declare (type u32 ntr))
    (loop for tr from 1 to ntr do
      (let* ((fad (cdisc-track-start tr))
             (ctrl (cdisc-track-ctrl tr))
             (entry (logior (ash ctrl 28) (ash 1 24) (logand fad #x00FFFFFF))))
        (declare (type u32 fad ctrl entry))
        (mem-write 32 (+ +cdb-xfer-buf+ (* (- tr 1) 4)) entry)))
    (let* ((first-ctrl (if (> ntr 0) (cdisc-track-ctrl 1) 4))
           (last-ctrl (if (> ntr 0) (cdisc-track-ctrl ntr) 4))
           (leadout (if (= *cdisc-open* 1) *cdisc-end* 150)))
      (declare (type u32 first-ctrl last-ctrl leadout))
      ;; Entry 99: first track, Entry 100: last track, Entry 101: lead-out
      (mem-write 32 (+ +cdb-xfer-buf+ (* 99 4))
                 (logior (ash first-ctrl 28) (ash 1 24) (ash (if (> ntr 0) 1 0) 16)))
      (mem-write 32 (+ +cdb-xfer-buf+ (* 100 4))
                 (logior (ash last-ctrl 28) (ash 1 24) (ash ntr 16)))
      (mem-write 32 (+ +cdb-xfer-buf+ (* 101 4))
                 (logior (ash last-ctrl 28) (ash 1 24) (logand leadout #x00FFFFFF)))))
  nil)

(defun cdb-load-iso-dir (dir-fad dir-size start-fid)
  "Populate *cdb-fs-* with slots 0='.', 1='..', and up to 254 entries from START-FID (>= 2) [MEDNAFEN-SS] cdb.c."
  (declare (type u32 dir-fad dir-size start-fid))
  (let ((sf (if (< start-fid 2) 2 start-fid)))
    (declare (type u32 sf))
    (setq *cdb-fs-count* 0 *cdb-fs-base-fid* sf *cdb-fs-end* 1)
    (when (= *cdisc-open* 0) (return-from cdb-load-iso-dir nil))
    (let ((secs (max 1 (min 32 (floor (+ dir-size 2047) 2048))))
          (idx 0))
      (declare (type u32 secs idx))
      (dotimes (s secs)
        (cdisc-read-user (+ dir-fad s) +cdb-raw-tmp+)
        (let ((off 0))
          (declare (type u32 off))
          (loop while (< off 2048) do
            (let ((rlen (mem-read 8 (+ +cdb-raw-tmp+ off))))
              (declare (type u8 rlen))
              (if (or (< rlen 33) (> (+ off rlen) 2048))
                  (setq off 2048)
                  (let ((lba (mem-read 32 (+ +cdb-raw-tmp+ off 2) :le))
                        (fsz (mem-read 32 (+ +cdb-raw-tmp+ off 10) :le))
                        (flags (mem-read 8 (+ +cdb-raw-tmp+ off 25)))
                        (unit (mem-read 8 (+ +cdb-raw-tmp+ off 26)))
                        (gap (mem-read 8 (+ +cdb-raw-tmp+ off 27))))
                    (declare (type u32 lba fsz) (type u8 flags unit gap))
                    (cond
                      ((< idx 2)
                       ;; Slots 0 ('.') and 1 ('..') always kept separately from the 254-entry window
                       (setf (aref *cdb-fs-fad* idx) (+ lba 150)
                             (aref *cdb-fs-size* idx) fsz
                             (aref *cdb-fs-gap* idx) gap
                             (aref *cdb-fs-unit* idx) unit
                             (aref *cdb-fs-fid* idx) 0
                             (aref *cdb-fs-flags* idx) flags))
                      ((>= idx sf)
                       (if (< *cdb-fs-count* +cdb-max-files+)
                           (let ((slot (+ 2 *cdb-fs-count*)))
                             (declare (type u16 slot))
                             (setf (aref *cdb-fs-fad* slot) (+ lba 150)
                                   (aref *cdb-fs-size* slot) fsz
                                   (aref *cdb-fs-gap* slot) gap
                                   (aref *cdb-fs-unit* slot) unit
                                   (aref *cdb-fs-fid* slot) 0
                                   (aref *cdb-fs-flags* slot) flags)
                             (setq *cdb-fs-count* (+ *cdb-fs-count* 1)))
                           (setq *cdb-fs-end* 0))))
                    (setq idx (+ idx 1) off (+ off rlen))))))))
      (when (= *cdb-fs-count* 0)
        (setq *cdb-fs-base-fid* 0 *cdb-fs-end* 1))))
  nil)

(defun cdb-fs-slot-of (fid)
  "Map Saturn CD Block file ID FID -> internal *cdb-fs-* slot (0..255), or 256 if out of scope."
  (declare (type u32 fid))
  (cond
    ((< fid 2) (if (> (aref *cdb-fs-fad* fid) 0) fid 256))
    ((and (>= fid *cdb-fs-base-fid*) (< (- fid *cdb-fs-base-fid*) *cdb-fs-count*))
     (+ 2 (- fid *cdb-fs-base-fid*)))
    (t 256)))

(defun cdb-change-dir (fid)
  "Load root directory (fid=#xFFFFFF) or subdirectory FID into *cdb-fs-*."
  (declare (type u32 fid))
  (when (= *cdisc-open* 0) (return-from cdb-change-dir nil))
  (if (= fid #xFFFFFF)
      (progn
        (cdisc-read-user (+ 150 16) +cdb-raw-tmp+)
        (when (and (= (mem-read 8 +cdb-raw-tmp+) 1) (bytes= (+ +cdb-raw-tmp+ 1) "CD001"))
          (let ((rlba (mem-read 32 (+ +cdb-raw-tmp+ 158) :le))
                (rsz (mem-read 32 (+ +cdb-raw-tmp+ 166) :le)))
            (declare (type u32 rlba rsz))
            (cdb-load-iso-dir (+ rlba 150) rsz 2))))
      (let ((slot (cdb-fs-slot-of fid)))
        (declare (type u32 slot))
        (when (< slot 256)
          (cdb-load-iso-dir (aref *cdb-fs-fad* slot) (aref *cdb-fs-size* slot) 2))))
  nil)

(defun cdb-write-file-info (dst slot)
  "Write one 12-byte big-endian Saturn CD Block file info entry at DST [MEDNAFEN-SS] cdb.c, [YMIR]."
  (declare (type u32 dst slot))
  (mem-write 32 dst (aref *cdb-fs-fad* slot))
  (mem-write 32 (+ dst 4) (aref *cdb-fs-size* slot))
  (mem-write 8  (+ dst 8) (aref *cdb-fs-unit* slot))
  (mem-write 8  (+ dst 9) (aref *cdb-fs-gap* slot))
  (mem-write 8  (+ dst 10) (aref *cdb-fs-fid* slot))
  (mem-write 8  (+ dst 11) (aref *cdb-fs-flags* slot))
  nil)

;;; ---- Periodic playback tick (called from scanline-event) ---------------------------------

(defun cdb-audio-fad-p (fad)
  "Return 1 if FAD lies in an audio track or in an inter-track POSTGAP after one, else 0."
  (declare (type u32 fad))
  (let ((tr (cdisc-track-of fad)))
    (declare (type u32 tr))
    (when (and (= tr 0) (< fad *cdisc-end*))
      (loop for i from 1 to *cdisc-tracks* do
        (when (and (= (cdisc-track-present-p i) 1)
                   (<= (cdisc-track-end i) fad))
          (setq tr i))))
    (if (and (/= tr 0) (= (cdisc-track-type tr) +cdisc-tr-audio+)) 1 0)))

(defun cdb-tick ()
  "Advance CD Block periodic subcode Q (~75 Hz in PAUSE/PLAY), 1x CD-DA audio, and 2x data playback."
  (when (= *cdisc-open* 1)
    (cond
      ((= *cdb-status* +cdb-stat-play+)
       (setq *cdb-play-lines* (+ *cdb-play-lines* 1))
       (let* ((is-audio (cdb-audio-fad-p *cdb-fad*))
              (period (if (= is-audio 1) 210 100)))
         (declare (type u8 is-audio) (type u16 period))
         (when (>= *cdb-play-lines* period)
           (setq *cdb-play-lines* 0)
           (if (<= *cdb-fad* *cdb-play-end*)
               (if (= is-audio 1)
                   (progn
                     (cdisc-read-raw *cdb-fad* +cdb-raw-tmp+)
                     (scsp-cdda-push +cdb-raw-tmp+)
                     (setq *cdb-fad* (+ *cdb-fad* 1))
                     (cdb-set-hirq +hirq-scdq+)
                     (when (> *cdb-fad* *cdb-play-end*)
                       (setq *cdb-status* +cdb-stat-pause+)
                       (cdb-set-hirq +hirq-pend+)))
                   (if (and (< *cdb-cddev-con* +cdb-max-parts+) (= *cdb-free-blocks* 0))
                       (cdb-set-hirq (logior +hirq-bful+ +hirq-scdq+))
                       (progn
                         (when (< *cdb-cddev-con* +cdb-max-parts+)
                           (cdb-store-sector *cdb-cddev-con* *cdb-fad*))
                         (setq *cdb-fad* (+ *cdb-fad* 1))
                         (cdb-set-hirq +hirq-scdq+)
                         (when (> *cdb-fad* *cdb-play-end*)
                           (setq *cdb-status* +cdb-stat-pause+)
                           (cdb-set-hirq +hirq-pend+)))))
               (progn
                 (setq *cdb-status* +cdb-stat-pause+)
                 (cdb-set-hirq +hirq-pend+))))))
      ((or (= *cdb-status* +cdb-stat-pause+) (= *cdb-status* +cdb-stat-standby+))
       (setq *cdb-play-lines* (+ *cdb-play-lines* 1))
       (when (>= *cdb-play-lines* 210)
         (setq *cdb-play-lines* 0)
         (cdb-set-hirq +hirq-scdq+)))
      (t
       (setq *cdb-play-lines* 0))))
  nil)

;;; ---- Helper to decode Play/Seek position word --------------------------------------------

(defun cdb-decode-pos (hi lo is-end)
  (declare (type u8 hi is-end) (type u16 lo))
  (let ((raw (logior (ash hi 16) lo)))
    (declare (type u32 raw))
    (cond
      ((= raw #xFFFFFF) (if (= is-end 1) *cdb-play-end* *cdb-fad*))
      ((logbitp 23 raw) (logand raw #x7FFFFF))
      (t
       (let ((tr (logand (ash raw -8) #xFF)))
         (declare (type u32 tr))
         (if (or (= tr 0) (> tr *cdisc-tracks*))
             (if (= is-end 1)
                 (if (> *cdisc-end* +cdisc-pregap+) (- *cdisc-end* 1) +cdisc-pregap+)
                 150)
             (if (= is-end 1)
                 (let ((end (cdisc-track-end tr)))
                   (declare (type u32 end))
                   (if (> end 0) (- end 1) 0))
                 (cdisc-track-start tr))))))))

;;; ---- Declarative CD Block command ISA (CR1[15:8]) ----------------------------------------

(defcommands cdb-cmd :width 8
  :unknown ((cdb-reply-status) (cdb-set-hirq +hirq-cmok+))
  :doc "Saturn CD Block host commands, opcode in CR1 bits 15:8 [MAME saturn_cd_hle.cpp]")

(definsn cdb-cmd get-status "00000000" (:doc "00h Get CD Status")
  (cdb-reply-status)
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd get-hw-info "00000001" (:doc "01h Get Hardware Info")
  (setq *cdb-cr1* (wrap 16 (ash (cdb-cur-status-byte) 8))
        *cdb-cr2* #x0001
        *cdb-cr3* #x0000
        *cdb-cr4* #x0400)
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd get-toc "00000010" (:doc "02h Get TOC (102 x 4 B = 204 words via DTR)")
  (cdb-build-toc)
  (setq *cdb-xfer-mode* +cdb-xfer-staging+
        *cdb-xfer-byte-pos* 0
        *cdb-xfer-total-bytes* 408
        *cdb-xfer-words-done* 0
        *cdb-cr1* (wrap 16 (ash (cdb-cur-status-byte) 8))
        *cdb-cr2* 204
        *cdb-cr3* 0
        *cdb-cr4* 0)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-drdy+)))

(definsn cdb-cmd get-session-info "00000011" (:doc "03h Get Session Info")
  (let ((sess (logand *cdb-cmd-cr1* #xFF)))
    (declare (type u8 sess))
    (setq *cdb-cr1* (wrap 16 (ash (cdb-cur-status-byte) 8))
          *cdb-cr2* 0)
    (cond
      ((= *cdisc-open* 0) (setq *cdb-cr3* #xFFFF *cdb-cr4* #xFFFF))
      ((= sess 0)
       (setq *cdb-cr3* (wrap 16 (logior #x0100 (ldb (byte 8 16) *cdisc-end*)))
             *cdb-cr4* (wrap 16 (logand *cdisc-end* #xFFFF))))
      ((= sess 1)
       ;; Session 1 starts at FAD 0 (00:00:00, before the 150-sector Track 1 pregap [MAME], [YMIR], [MEDNAFEN-SS])
       (setq *cdb-cr3* #x0100 *cdb-cr4* 0))
      (t (setq *cdb-cr3* #xFFFF *cdb-cr4* #xFFFF))))
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd init-cd-system "00000100" (:doc "04h Initialize CD System")
  (let ((flags (logand *cdb-cmd-cr1* #xFF)))
    (declare (type u8 flags))
    (when (logbitp 0 flags)
      (cdb-reset-filters #xFC)
      (setq *cdb-get-sec-len* 2048 *cdb-put-sec-len* 2048
            *cdb-xfer-mode* +cdb-xfer-none+)))
  (when (= *cdisc-open* 1)
    (setq *cdb-status* +cdb-stat-pause+))
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-esel+ +hirq-ehst+ +hirq-ecpy+ +hirq-efls+)))

(definsn cdb-cmd open-tray "00000101" (:doc "05h Open Tray")
  (setq *cdb-status* +cdb-stat-open+)
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-dchg+ +hirq-efls+)))

(definsn cdb-cmd end-data-transfer "00000110" (:doc "06h End Data Transfer")
  (let ((done *cdb-xfer-words-done*))
    (declare (type u32 done))
    (when (or (= *cdb-xfer-mode* +cdb-xfer-get+) (= *cdb-xfer-mode* +cdb-xfer-get-del+))
      (cdb-dtr-finish-get))
    (when (= *cdb-xfer-mode* +cdb-xfer-put+)
      (cdb-set-hirq +hirq-ehst+))
    (setq *cdb-xfer-mode* +cdb-xfer-none+
          *cdb-xfer-words-done* 0
          *cdb-cr1* (wrap 16 (logior (ash (cdb-cur-status-byte) 8) (ldb (byte 8 16) done)))
          *cdb-cr2* (wrap 16 (logand done #xFFFF))
          *cdb-cr3* 0
          *cdb-cr4* 0))
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd play-disc "00010000" (:doc "10h Play Disc")
  (let* ((s-hi (logand *cdb-cmd-cr1* #xFF))
         (s-lo *cdb-cmd-cr2*)
         (e-hi (logand *cdb-cmd-cr3* #xFF))
         (e-lo *cdb-cmd-cr4*)
         (start (cdb-decode-pos s-hi s-lo 0))
         (end-raw (logior (ash e-hi 16) e-lo))
         (end (cond ((= end-raw #xFFFFFF) *cdb-play-end*)
                    ((logbitp 23 end-raw)
                     (let ((len (logand end-raw #x7FFFFF)))
                       (declare (type u32 len))
                       (if (> len 0) (+ start len -1) start)))
                    (t (cdb-decode-pos e-hi e-lo 1)))))
    (declare (type u8 s-hi e-hi) (type u16 s-lo e-lo) (type u32 start end-raw end))
    (setq *cdb-play-start* start
          *cdb-fad* start
          *cdb-play-end* (if (< end start) start end)
          *cdb-play-lines* 0
          *cdb-repeat* (logand (ash *cdb-cmd-cr3* -8) #x0F)
          *cdb-status* (if (= *cdisc-open* 1) +cdb-stat-play+ +cdb-stat-nodisc+)))
  (cdb-reply-status)
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd seek-disc "00010001" (:doc "11h Seek Disc")
  (let* ((p-hi (logand *cdb-cmd-cr1* #xFF))
         (p-lo *cdb-cmd-cr2*)
         (raw (logior (ash p-hi 16) p-lo)))
    (declare (type u8 p-hi) (type u16 p-lo) (type u32 raw))
    (cond ((= raw #xFFFFFF) (setq *cdb-status* +cdb-stat-pause+))
          ((= raw 0) (setq *cdb-status* +cdb-stat-standby+))
          (t (setq *cdb-fad* (cdb-decode-pos p-hi p-lo 0)
                   *cdb-status* (if (= *cdisc-open* 1) +cdb-stat-pause+ +cdb-stat-nodisc+)))))
  (cdb-reply-status)
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd scan-disc "00010010" (:doc "12h Scan Disc")
  (setq *cdb-status* (if (= *cdisc-open* 1) +cdb-stat-scan+ +cdb-stat-nodisc+))
  (cdb-reply-status)
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd get-subcode "00100000" (:doc "20h Get Subcode Q/RW")
  (let* ((typ (logand *cdb-cmd-cr1* #xFF))
         (words (if (= typ 0) 5 12))
         (bytes (* words 2)))
    (declare (type u8 typ) (type u16 words bytes))
    (guest-zero +cdb-xfer-buf+ bytes)
    (when (= typ 0)
      (let* ((tr (if (= *cdisc-open* 1) (max 1 (cdisc-track-of *cdb-fad*)) 1))
             (ctrl (logior (ash (cdisc-track-ctrl tr) 4) 1))
             (rel (if (> *cdb-fad* (cdisc-track-start tr)) (- *cdb-fad* (cdisc-track-start tr)) 0)))
        (declare (type u32 tr ctrl rel))
        (mem-write 8 (+ +cdb-xfer-buf+ 0) (wrap 8 ctrl))
        (mem-write 8 (+ +cdb-xfer-buf+ 1) (cdisc-bcd tr))
        (mem-write 8 (+ +cdb-xfer-buf+ 2) 1)
        (mem-write 8 (+ +cdb-xfer-buf+ 3) (cdisc-bcd (cdisc-fad-min rel)))
        (mem-write 8 (+ +cdb-xfer-buf+ 4) (cdisc-bcd (cdisc-fad-sec rel)))
        (mem-write 8 (+ +cdb-xfer-buf+ 5) (cdisc-bcd (cdisc-fad-frame rel)))
        (mem-write 8 (+ +cdb-xfer-buf+ 7) (cdisc-bcd (cdisc-fad-min *cdb-fad*)))
        (mem-write 8 (+ +cdb-xfer-buf+ 8) (cdisc-bcd (cdisc-fad-sec *cdb-fad*)))
        (mem-write 8 (+ +cdb-xfer-buf+ 9) (cdisc-bcd (cdisc-fad-frame *cdb-fad*)))))
    (setq *cdb-xfer-mode* +cdb-xfer-staging+
          *cdb-xfer-byte-pos* 0
          *cdb-xfer-total-bytes* bytes
          *cdb-xfer-words-done* 0
          *cdb-cr1* (wrap 16 (ash (cdb-cur-status-byte) 8))
          *cdb-cr2* words
          *cdb-cr3* 0
          *cdb-cr4* 0))
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-drdy+)))

(definsn cdb-cmd set-cddev-con "00110000" (:doc "30h Set CD Device Connection")
  (setq *cdb-cddev-con* (wrap 8 (ash *cdb-cmd-cr3* -8)))
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-esel+)))

(definsn cdb-cmd get-cddev-con "00110001" (:doc "31h Get CD Device Connection")
  (setq *cdb-cr1* (wrap 16 (ash (cdb-cur-status-byte) 8))
        *cdb-cr2* 0
        *cdb-cr3* (wrap 16 (ash *cdb-cddev-con* 8))
        *cdb-cr4* 0)
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd get-last-buf "00110010" (:doc "32h Get Last Buffer Destination")
  (setq *cdb-cr1* (wrap 16 (ash (cdb-cur-status-byte) 8))
        *cdb-cr2* 0
        *cdb-cr3* (wrap 16 (ash *cdb-last-buf* 8))
        *cdb-cr4* 0)
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd set-flt-range "01000000" (:doc "40h Set Filter Range")
  (let ((f (wrap 8 (ash *cdb-cmd-cr3* -8))))
    (declare (type u8 f))
    (when (< f +cdb-max-parts+)
      (setf (aref *cdb-flt-fad* f) (logior (ash (logand *cdb-cmd-cr1* #xFF) 16) *cdb-cmd-cr2*)
            (aref *cdb-flt-range* f) (logior (ash (logand *cdb-cmd-cr3* #xFF) 16) *cdb-cmd-cr4*))))
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-esel+)))

(definsn cdb-cmd get-flt-range "01000001" (:doc "41h Get Filter Range")
  (let ((f (wrap 8 (ash *cdb-cmd-cr3* -8))))
    (declare (type u8 f))
    (let ((fad (if (< f +cdb-max-parts+) (aref *cdb-flt-fad* f) 0))
          (rng (if (< f +cdb-max-parts+) (aref *cdb-flt-range* f) 0)))
      (declare (type u32 fad rng))
      (setq *cdb-cr1* (wrap 16 (logior (ash (cdb-cur-status-byte) 8) (ldb (byte 8 16) fad)))
            *cdb-cr2* (wrap 16 (logand fad #xFFFF))
            *cdb-cr3* (wrap 16 (logior (ash f 8) (ldb (byte 8 16) rng)))
            *cdb-cr4* (wrap 16 (logand rng #xFFFF)))))
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd set-flt-subhdr "01000010" (:doc "42h Set Filter Subheader Conditions")
  (let ((f (wrap 8 (ash *cdb-cmd-cr3* -8))))
    (declare (type u8 f))
    (when (< f +cdb-max-parts+)
      (setf (aref *cdb-flt-chan* f)   (logand *cdb-cmd-cr1* #xFF)
            (aref *cdb-flt-smmask* f) (wrap 8 (ash *cdb-cmd-cr2* -8))
            (aref *cdb-flt-cimask* f) (logand *cdb-cmd-cr2* #xFF)
            (aref *cdb-flt-fid* f)    (logand *cdb-cmd-cr3* #xFF)
            (aref *cdb-flt-smval* f)  (wrap 8 (ash *cdb-cmd-cr4* -8))
            (aref *cdb-flt-cival* f)  (logand *cdb-cmd-cr4* #xFF))))
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-esel+)))

(definsn cdb-cmd get-flt-subhdr "01000011" (:doc "43h Get Filter Subheader Conditions")
  (let ((f (wrap 8 (ash *cdb-cmd-cr3* -8))))
    (declare (type u8 f))
    (if (< f +cdb-max-parts+)
        (setq *cdb-cr1* (wrap 16 (logior (ash (cdb-cur-status-byte) 8) (aref *cdb-flt-chan* f)))
              *cdb-cr2* (wrap 16 (logior (ash (aref *cdb-flt-smmask* f) 8) (aref *cdb-flt-cimask* f)))
              *cdb-cr3* (wrap 16 (logior (ash f 8) (aref *cdb-flt-fid* f)))
              *cdb-cr4* (wrap 16 (logior (ash (aref *cdb-flt-smval* f) 8) (aref *cdb-flt-cival* f))))
        (cdb-reply-status)))
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd set-flt-mode "01000100" (:doc "44h Set Filter Mode")
  (let ((f (wrap 8 (ash *cdb-cmd-cr3* -8)))
        (m (logand *cdb-cmd-cr1* #xFF)))
    (declare (type u8 f m))
    (when (< f +cdb-max-parts+)
      (if (logbitp 7 m)
          (setf (aref *cdb-flt-mode* f) 0 (aref *cdb-flt-fad* f) 0 (aref *cdb-flt-range* f) 0
                (aref *cdb-flt-fid* f) 0 (aref *cdb-flt-chan* f) 0
                (aref *cdb-flt-smmask* f) 0 (aref *cdb-flt-cimask* f) 0
                (aref *cdb-flt-smval* f) 0 (aref *cdb-flt-cival* f) 0)
          (setf (aref *cdb-flt-mode* f) m))))
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-esel+)))

(definsn cdb-cmd get-flt-mode "01000101" (:doc "45h Get Filter Mode")
  (let ((f (wrap 8 (ash *cdb-cmd-cr3* -8))))
    (declare (type u8 f))
    (setq *cdb-cr1* (wrap 16 (logior (ash (cdb-cur-status-byte) 8) (if (< f +cdb-max-parts+) (aref *cdb-flt-mode* f) 0)))
          *cdb-cr2* 0
          *cdb-cr3* (wrap 16 (ash f 8))
          *cdb-cr4* 0))
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd set-flt-con "01000110" (:doc "46h Set Filter Connection")
  (let ((f (wrap 8 (ash *cdb-cmd-cr3* -8)))
        (flags (logand *cdb-cmd-cr1* #xFF)))
    (declare (type u8 f flags))
    (when (< f +cdb-max-parts+)
      (when (logbitp 0 flags) (setf (aref *cdb-flt-true* f) (wrap 8 (ash *cdb-cmd-cr2* -8))))
      (when (logbitp 1 flags) (setf (aref *cdb-flt-false* f) (logand *cdb-cmd-cr2* #xFF)))))
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-esel+)))

(definsn cdb-cmd get-flt-con "01000111" (:doc "47h Get Filter Connection")
  (let ((f (wrap 8 (ash *cdb-cmd-cr3* -8))))
    (declare (type u8 f))
    (setq *cdb-cr1* (wrap 16 (ash (cdb-cur-status-byte) 8))
          *cdb-cr2* (if (< f +cdb-max-parts+)
                        (wrap 16 (logior (ash (aref *cdb-flt-true* f) 8) (aref *cdb-flt-false* f)))
                        #xFFFF)
          *cdb-cr3* (wrap 16 (ash f 8))
          *cdb-cr4* 0))
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd reset-selector "01001000" (:doc "48h Reset Selector")
  (let ((flags (logand *cdb-cmd-cr1* #xFF))
        (part (wrap 8 (ash *cdb-cmd-cr3* -8))))
    (declare (type u8 flags part))
    (if (= flags 0)
        (cdb-clear-part part)
        (cdb-reset-filters flags)))
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-esel+)))

(definsn cdb-cmd get-buf-size "01010000" (:doc "50h Get Buffer Size")
  (setq *cdb-cr1* (wrap 16 (ash (cdb-cur-status-byte) 8))
        *cdb-cr2* *cdb-free-blocks*
        *cdb-cr3* (ash +cdb-max-parts+ 8)
        *cdb-cr4* +cdb-max-blocks+)
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd get-sec-num "01010001" (:doc "51h Get Sector Number")
  (let ((part (wrap 8 (ash *cdb-cmd-cr3* -8))))
    (declare (type u8 part))
    (setq *cdb-cr1* (wrap 16 (ash (cdb-cur-status-byte) 8))
          *cdb-cr2* 0
          *cdb-cr3* 0
          *cdb-cr4* (if (< part +cdb-max-parts+) (aref *cdb-part-cnt* part) 0)))
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd calc-actual-size "01010010" (:doc "52h Calculate Actual Size")
  (let* ((part (wrap 8 (ash *cdb-cmd-cr3* -8)))
         (off *cdb-cmd-cr2*)
         (num *cdb-cmd-cr4*)
         (bytes 0))
    (declare (type u8 part) (type u16 off num) (type u32 bytes))
    (when (< part +cdb-max-parts+)
      (let* ((cnt (aref *cdb-part-cnt* part))
             (s0 (if (= off #xFFFF) (if (> cnt 0) (- cnt 1) 0) off))
             (n (if (= num #xFFFF) (if (< s0 cnt) (- cnt s0) 0) num))
             (take (if (< s0 cnt) (min n (- cnt s0)) 0)))
        (declare (type u16 cnt) (type u32 s0 n take))
        (dotimes (i take)
          (let ((blk (aref *cdb-part-blks* (cdb-part-idx part (+ s0 i)))))
            (declare (type u8 blk))
            (setq bytes (+ bytes (aref *cdb-blk-size* blk)))))))
    (setq *cdb-actual-words* (ash bytes -1)))
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-esel+)))

(definsn cdb-cmd get-actual-size "01010011" (:doc "53h Get Actual Size")
  (setq *cdb-cr1* (wrap 16 (logior (ash (cdb-cur-status-byte) 8) (ldb (byte 8 16) *cdb-actual-words*)))
        *cdb-cr2* (wrap 16 (logand *cdb-actual-words* #xFFFF))
        *cdb-cr3* 0
        *cdb-cr4* 0)
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd get-sec-info "01010100" (:doc "54h Get Sector Info")
  (let ((part (wrap 8 (ash *cdb-cmd-cr3* -8)))
        (pos (logand *cdb-cmd-cr2* #xFF)))
    (declare (type u8 part pos))
    (if (and (< part +cdb-max-parts+) (< pos (aref *cdb-part-cnt* part)))
        (let* ((blk (aref *cdb-part-blks* (cdb-part-idx part pos)))
               (fad (aref *cdb-blk-fad* blk)))
          (declare (type u8 blk) (type u32 fad))
          (setq *cdb-cr1* (wrap 16 (logior (ash (cdb-cur-status-byte) 8) (ldb (byte 8 16) fad)))
                *cdb-cr2* (wrap 16 (logand fad #xFFFF))
                *cdb-cr3* (wrap 16 (logior (ash (aref *cdb-blk-fn* blk) 8) (aref *cdb-blk-cn* blk)))
                *cdb-cr4* (wrap 16 (logior (ash (aref *cdb-blk-sm* blk) 8) (aref *cdb-blk-ci* blk)))))
        (setq *cdb-cr1* (ash +cdb-stat-reject+ 8) *cdb-cr2* 0 *cdb-cr3* 0 *cdb-cr4* 0)))
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd exec-fad-search "01010101" (:doc "55h Execute FAD Search")
  (let* ((part (wrap 8 (ash *cdb-cmd-cr3* -8)))
         (start-pos *cdb-cmd-cr2*)
         (target (logior (ash (logand *cdb-cmd-cr3* #xFF) 16) *cdb-cmd-cr4*)))
    (declare (type u8 part) (type u16 start-pos) (type u32 target))
    (setq *cdb-search-part* part *cdb-search-pos* #xFFFF *cdb-search-fad* 0)
    (when (< part +cdb-max-parts+)
      (let ((cnt (aref *cdb-part-cnt* part)))
        (declare (type u16 cnt))
        (loop for i from start-pos below cnt do
          (let ((blk (aref *cdb-part-blks* (cdb-part-idx part i))))
            (declare (type u8 blk))
            (when (<= (aref *cdb-blk-fad* blk) target)
              (setq *cdb-search-pos* (wrap 16 i)
                    *cdb-search-fad* (aref *cdb-blk-fad* blk))))))))
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-esel+)))

(definsn cdb-cmd get-fad-search "01010110" (:doc "56h Get FAD Search Results")
  (setq *cdb-cr1* (wrap 16 (ash (cdb-cur-status-byte) 8))
        *cdb-cr2* *cdb-search-pos*
        *cdb-cr3* (wrap 16 (logior (ash *cdb-search-part* 8) (ldb (byte 8 16) *cdb-search-fad*)))
        *cdb-cr4* (wrap 16 (logand *cdb-search-fad* #xFFFF)))
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd set-sec-len "01100000" (:doc "60h Set Sector Length")
  (let ((gl (logand *cdb-cmd-cr1* #xFF))
        (pl (wrap 8 (ash *cdb-cmd-cr2* -8))))
    (declare (type u8 gl pl))
    (case gl (0 (setq *cdb-get-sec-len* 2048)) (1 (setq *cdb-get-sec-len* 2336))
             (2 (setq *cdb-get-sec-len* 2340)) (3 (setq *cdb-get-sec-len* 2352)))
    (case pl (0 (setq *cdb-put-sec-len* 2048)) (1 (setq *cdb-put-sec-len* 2336))
             (2 (setq *cdb-put-sec-len* 2340)) (3 (setq *cdb-put-sec-len* 2352))))
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-esel+)))

(defun cdb-start-get-sectors (del-after)
  (declare (type u8 del-after))
  (let* ((part (wrap 8 (ash *cdb-cmd-cr3* -8)))
         (off *cdb-cmd-cr2*)
         (num *cdb-cmd-cr4*)
         (bytes 0))
    (declare (type u8 part) (type u16 off num) (type u32 bytes))
    (when (< part +cdb-max-parts+)
      (let* ((cnt (aref *cdb-part-cnt* part))
             (s0 (if (= off #xFFFF) (if (> cnt 0) (- cnt 1) 0) off))
             (n (if (= num #xFFFF) (if (< s0 cnt) (- cnt s0) 0) num))
             (take (if (< s0 cnt) (min n (- cnt s0)) 0)))
        (declare (type u16 cnt) (type u32 s0 n take))
        (dotimes (i take)
          (let ((blk (aref *cdb-part-blks* (cdb-part-idx part (+ s0 i)))))
            (declare (type u8 blk))
            (setq bytes (+ bytes (aref *cdb-blk-size* blk)))))
        (setq *cdb-xfer-mode* (if (= del-after 1) +cdb-xfer-get-del+ +cdb-xfer-get+)
              *cdb-xfer-part* part
              *cdb-xfer-sec-off* s0
              *cdb-xfer-sec-cnt* take
              *cdb-xfer-byte-pos* 0
              *cdb-xfer-cur-sec* s0
              *cdb-xfer-cur-off* 0
              *cdb-xfer-total-bytes* bytes
              *cdb-xfer-words-done* 0))))
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-drdy+))
  nil)

(definsn cdb-cmd get-sec-data "01100001" (:doc "61h Get Sector Data")
  (cdb-start-get-sectors 0))

(definsn cdb-cmd del-sec-data "01100010" (:doc "62h Delete Sector Data")
  (cdb-delete-sectors (wrap 8 (ash *cdb-cmd-cr3* -8)) *cdb-cmd-cr2* *cdb-cmd-cr4*)
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-ehst+)))

(definsn cdb-cmd get-del-sec-data "01100011" (:doc "63h Get Then Delete Sector Data")
  (cdb-start-get-sectors 1))

(definsn cdb-cmd put-sec-data "01100100" (:doc "64h Put Sector Data")
  (let* ((part (wrap 8 (ash *cdb-cmd-cr3* -8)))
         (num *cdb-cmd-cr4*)
         (base-cnt (if (< part +cdb-max-parts+) (aref *cdb-part-cnt* part) 0))
         (made 0))
    (declare (type u8 part) (type u16 num base-cnt made))
    (when (< part +cdb-max-parts+)
      (dotimes (i num)
        (let ((blk (cdb-alloc-block)))
          (declare (type u8 blk))
          (when (= blk #xFF) (return))
          (setf (aref *cdb-blk-size* blk) *cdb-put-sec-len*
                (aref *cdb-part-blks* (cdb-part-idx part (+ base-cnt made))) blk
                made (+ made 1))))
      (setf (aref *cdb-part-cnt* part) (+ base-cnt made))
      (setq *cdb-xfer-mode* +cdb-xfer-put+
            *cdb-xfer-part* part
            *cdb-xfer-sec-off* base-cnt
            *cdb-xfer-sec-cnt* made
            *cdb-xfer-byte-pos* 0
            *cdb-xfer-total-bytes* (* made *cdb-put-sec-len*)
            *cdb-xfer-words-done* 0)))
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-drdy+)))

(defun cdb-copy-move-sectors (is-move)
  (declare (type u8 is-move))
  (let* ((dst-flt (logand *cdb-cmd-cr1* #xFF))
         (off *cdb-cmd-cr2*)
         (src-part (wrap 8 (ash *cdb-cmd-cr3* -8)))
         (num *cdb-cmd-cr4*))
    (declare (type u8 dst-flt src-part) (type u16 off num))
    (setq *cdb-copy-err* 0)
    (when (and (< src-part +cdb-max-parts+) (< dst-flt +cdb-max-parts+))
      (let* ((cnt (aref *cdb-part-cnt* src-part))
             (s0 (if (= off #xFFFF) (if (> cnt 0) (- cnt 1) 0) off))
             (n (if (= num #xFFFF) (if (< s0 cnt) (- cnt s0) 0) num))
             (take (if (< s0 cnt) (min n (- cnt s0)) 0)))
        (declare (type u16 cnt) (type u32 s0 n take))
        (if (= is-move 1)
            ;; Move: re-link block handles directly (zero allocation, safe when pool is full)
            (let ((keep s0)
                  (tail (- cnt (+ s0 take))))
              (declare (type u32 keep tail))
              (dotimes (i take)
                (let* ((sblk (aref *cdb-part-blks* (cdb-part-idx src-part (+ s0 i))))
                       (dst (cdb-route-filter dst-flt (aref *cdb-blk-fad* sblk)
                                              (aref *cdb-blk-fn* sblk) (aref *cdb-blk-cn* sblk)
                                              (aref *cdb-blk-sm* sblk) (aref *cdb-blk-ci* sblk))))
                  (declare (type u8 sblk dst))
                  (cond
                    ((= dst src-part)
                     (setf (aref *cdb-part-blks* (cdb-part-idx src-part keep)) sblk)
                     (setq keep (+ keep 1)))
                    ((< dst +cdb-max-parts+)
                     (let ((dcnt (aref *cdb-part-cnt* dst)))
                       (declare (type u16 dcnt))
                       (setf (aref *cdb-part-blks* (cdb-part-idx dst dcnt)) sblk
                             (aref *cdb-part-cnt* dst) (+ dcnt 1))))
                    (t
                     (cdb-free-block sblk)))))
              (dotimes (i tail)
                (setf (aref *cdb-part-blks* (cdb-part-idx src-part (+ keep i)))
                      (aref *cdb-part-blks* (cdb-part-idx src-part (+ s0 take i)))))
              (setf (aref *cdb-part-cnt* src-part) (wrap 16 (+ keep tail))))
            ;; Copy: allocate new blocks and signal *cdb-copy-err* / BFUL if pool exhausts
            (dotimes (i take)
              (let* ((sblk (aref *cdb-part-blks* (cdb-part-idx src-part (+ s0 i))))
                     (dst (cdb-route-filter dst-flt (aref *cdb-blk-fad* sblk)
                                            (aref *cdb-blk-fn* sblk) (aref *cdb-blk-cn* sblk)
                                            (aref *cdb-blk-sm* sblk) (aref *cdb-blk-ci* sblk))))
                (declare (type u8 sblk dst))
                (when (< dst +cdb-max-parts+)
                  (let ((dblk (cdb-alloc-block)))
                    (declare (type u8 dblk))
                    (if (= dblk #xFF)
                        (progn
                          (setq *cdb-copy-err* #xFF)
                          (cdb-set-hirq +hirq-bful+)
                          (return))
                        (let ((dcnt (aref *cdb-part-cnt* dst)))
                          (declare (type u16 dcnt))
                          (guest-move (cdb-blk-addr dblk) (cdb-blk-addr sblk) (aref *cdb-blk-size* sblk))
                          (setf (aref *cdb-blk-fad* dblk) (aref *cdb-blk-fad* sblk)
                                (aref *cdb-blk-size* dblk) (aref *cdb-blk-size* sblk)
                                (aref *cdb-blk-fn* dblk) (aref *cdb-blk-fn* sblk)
                                (aref *cdb-blk-cn* dblk) (aref *cdb-blk-cn* sblk)
                                (aref *cdb-blk-sm* dblk) (aref *cdb-blk-sm* sblk)
                                (aref *cdb-blk-ci* dblk) (aref *cdb-blk-ci* sblk)
                                (aref *cdb-part-blks* (cdb-part-idx dst dcnt)) dblk
                                (aref *cdb-part-cnt* dst) (+ dcnt 1))))))))))))
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-ecpy+))
  nil)

(definsn cdb-cmd copy-sec-data "01100101" (:doc "65h Copy Sector Data")
  (cdb-copy-move-sectors 0))

(definsn cdb-cmd move-sec-data "01100110" (:doc "66h Move Sector Data")
  (cdb-copy-move-sectors 1))

(definsn cdb-cmd get-copy-err "01100111" (:doc "67h Get Copy Error")
  (setq *cdb-cr1* (wrap 16 (logior (ash (cdb-cur-status-byte) 8) *cdb-copy-err*))
        *cdb-cr2* 0 *cdb-cr3* 0 *cdb-cr4* 0)
  (cdb-set-hirq +hirq-cmok+))

(definsn cdb-cmd change-dir "01110000" (:doc "70h Change Directory")
  (let ((fid (logior (ash (logand *cdb-cmd-cr3* #xFF) 16) *cdb-cmd-cr4*)))
    (declare (type u32 fid))
    (cdb-change-dir fid))
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-efls+)))

(definsn cdb-cmd read-dir "01110001" (:doc "71h Read Directory")
  (let ((fid (logior (ash (logand *cdb-cmd-cr3* #xFF) 16) *cdb-cmd-cr4*)))
    (declare (type u32 fid))
    (when (= (aref *cdb-fs-fad* 0) 0) (cdb-change-dir #xFFFFFF))
    (when (> (aref *cdb-fs-fad* 0) 0)
      (cdb-load-iso-dir (aref *cdb-fs-fad* 0) (aref *cdb-fs-size* 0) (if (< fid 2) 2 fid))))
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-efls+)))

(definsn cdb-cmd get-fs-scope "01110010" (:doc "72h Get File System Scope")
  (setq *cdb-cr1* (wrap 16 (ash (cdb-cur-status-byte) 8))
        *cdb-cr2* *cdb-fs-count*
        *cdb-cr3* (wrap 16 (logior (ash *cdb-fs-end* 8) (ldb (byte 8 16) *cdb-fs-base-fid*)))
        *cdb-cr4* (wrap 16 (logand *cdb-fs-base-fid* #xFFFF)))
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-efls+)))

(definsn cdb-cmd get-file-info "01110011" (:doc "73h Get File Info")
  (let ((fid (logior (ash (logand *cdb-cmd-cr3* #xFF) 16) *cdb-cmd-cr4*))
        (words 0))
    (declare (type u32 fid) (type u16 words))
    (if (= fid #xFFFFFF)
        (let ((n (min +cdb-max-files+ *cdb-fs-count*)))
          (declare (type u32 n))
          (dotimes (i n)
            (cdb-write-file-info (+ +cdb-xfer-buf+ (* i 12)) (+ 2 i)))
          (setq words (wrap 16 (* n 6))))
        (let ((slot (cdb-fs-slot-of fid)))
          (declare (type u32 slot))
          (when (< slot 256)
            (cdb-write-file-info +cdb-xfer-buf+ slot)
            (setq words 6))))
    (setq *cdb-xfer-mode* +cdb-xfer-staging+
          *cdb-xfer-byte-pos* 0
          *cdb-xfer-total-bytes* (* words 2)
          *cdb-xfer-words-done* 0
          *cdb-cr1* (wrap 16 (ash (cdb-cur-status-byte) 8))
          *cdb-cr2* words
          *cdb-cr3* 0
          *cdb-cr4* 0))
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-drdy+)))

(definsn cdb-cmd read-file "01110100" (:doc "74h Read File")
  (let* ((sec-off (logior (ash (logand *cdb-cmd-cr1* #xFF) 16) *cdb-cmd-cr2*))
         (flt (wrap 8 (ash *cdb-cmd-cr3* -8)))
         (fid (logior (ash (logand *cdb-cmd-cr3* #xFF) 16) *cdb-cmd-cr4*))
         (slot (cdb-fs-slot-of fid)))
    (declare (type u32 sec-off fid slot) (type u8 flt))
    (when (< slot 256)
      (let* ((base-fad (aref *cdb-fs-fad* slot))
             (fsize (aref *cdb-fs-size* slot))
             (nsecs (max 1 (floor (+ fsize 2047) 2048)))
             (start (+ base-fad sec-off))
             (end (+ base-fad nsecs -1)))
        (declare (type u32 base-fad fsize nsecs start end))
        (setq *cdb-cddev-con* flt
              *cdb-play-start* start
              *cdb-fad* start
              *cdb-play-end* (if (< end start) start end)
              *cdb-play-lines* 0
              *cdb-status* (if (= *cdisc-open* 1) +cdb-stat-play+ +cdb-stat-nodisc+)))))
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-efls+)))

(definsn cdb-cmd abort-file "01110101" (:doc "75h Abort File")
  (when (= *cdb-status* +cdb-stat-play+)
    (setq *cdb-status* +cdb-stat-pause+))
  (cdb-reply-status)
  (cdb-set-hirq (logior +hirq-cmok+ +hirq-efls+)))

(definsn cdb-cmd auth-device "11100000" (:doc "E0h Authenticate Device (0=CD, 1=MPEG)")
  (let ((typ *cdb-cmd-cr2*))
    (declare (type u16 typ))
    (if (= typ 0)
        (progn
          (setq *cdb-auth-cd* (if (= *cdisc-open* 1) 4 0))
          (cdb-reply-status)
          (cdb-set-hirq (logior +hirq-cmok+ +hirq-efls+ +hirq-csct+)))
        (progn
          (setq *cdb-auth-mpeg* 0)
          (cdb-reply-status)
          (cdb-set-hirq (logior +hirq-cmok+ +hirq-mped+))))))

(definsn cdb-cmd get-auth-stat "11100001" (:doc "E1h Get Authentication Status")
  (let ((typ *cdb-cmd-cr2*))
    (declare (type u16 typ))
    (setq *cdb-cr1* (wrap 16 (ash (cdb-cur-status-byte) 8))
          *cdb-cr2* (if (= typ 0) *cdb-auth-cd* *cdb-auth-mpeg*)
          *cdb-cr3* 0
          *cdb-cr4* 0))
  (cdb-set-hirq +hirq-cmok+))

(define-commands cdb-cmd :run cdb-dispatch)

(defun cdb-exec ()
  "Dispatch the CD Block command latched in *CDB-CMD-CR1..4*."
  (setq *cdb-cmds-run* (+ *cdb-cmds-run* 1))
  (cdb-dispatch (wrap 8 (ash *cdb-cmd-cr1* -8)))
  (say 3 "cdb: " (hex *cdb-cmd-cr1* 4) " " (hex *cdb-cmd-cr2* 4) " "
       (hex *cdb-cmd-cr3* 4) " " (hex *cdb-cmd-cr4* 4) " -> "
       (hex *cdb-cr1* 4) " " (hex *cdb-cr2* 4) " "
       (hex *cdb-cr3* 4) " " (hex *cdb-cr4* 4) " hirq " (hex *cdb-hirq* 4))
  nil)
