;;;; io.lisp - Pippin I/O: 4x CD-ROM (SCSI/IDE), AppleJack P-ADB, GeoPort SCC & 128 KiB NVRAM.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Described from [MAME] (src/mame/apple/pippin.cpp), [Z8530], [NCR53C9X] and
;;;; [APPLE-ADB]:
;;;;   - 4x CD-ROM: reusable NCR 53C9x SCSI HBA (:dev.storage.scsi) backed by
;;;;     :dev.storage.blk + IDE/ATAPI status bridge + ISO 9660 / HFS MDB probe
;;;;   - AppleJack gamepad ports (P-ADB): reusable :dev.input.adb plus AppleJack
;;;;     gamepad/trackball HID bridge
;;;;   - GeoPort Serial: reusable Zilog Z8530 SCC (:dev.io.z8530)
;;;;   - 128 KiB Flash/Battery NVRAM (F2000000h..F201FFFFh)

(in-package :sys.pippin)

;; Disc format detected at mount time
(defconstant +disc-none+    0)
(defconstant +disc-iso9660+ 1)
(defconstant +disc-hfs+     2)
(defconstant +disc-raw+     3)

(declaim (type z8530 *pip-scc*)
         (type adb *pip-adb*)
         (type esp53c9x *pip-scsi*)
         (type blk *pip-cd-blk*)
         (type (simple-array u8 (131072)) *pip-nvram*)
         (type u64 *pip-tx-chars*)
         (type u32 *applejack-btns* *ide-status*)
         (type u8 *pip-disc-kind* *pip-cd-attached* *ide-err* *ide-cmd*))

(defparameter *pip-scc* (make-z8530))
(defparameter *pip-adb* (make-adb))
(defparameter *pip-scsi* (make-esp53c9x))
(defparameter *pip-cd-blk* (make-blk))
(defparameter *pip-nvram* (make-array 131072 :element-type 'u8 :initial-element 0))
(defparameter *pip-tx-chars* 0)
(defparameter *applejack-btns* 0)
(defparameter *ide-status* #x50)        ; DRDY | DSC
(defparameter *ide-err* 0)
(defparameter *ide-cmd* 0)
(defparameter *pip-disc-kind* +disc-none+)
(defparameter *pip-cd-attached* 0)

(defun io-reset ()
  (z8530-reset *pip-scc*)
  (adb-reset *pip-adb*)
  (esp53c9x-reset *pip-scsi*)
  (when (= *pip-cd-attached* 1)
    (esp53c9x-attach *pip-scsi* 3 *pip-cd-blk* 2048 5)) ; Mac/Pippin CD-ROM at SCSI ID 3
  (setq *pip-tx-chars* 0 *applejack-btns* 0 *ide-status* #x50 *ide-err* 0 *ide-cmd* 0)
  nil)

(defun io-drain-scc ()
  (loop
    (let ((b (z8530-take-tx *pip-scc* +z8530-ch-a+)))
      (declare (type u32 b))
      (when (= b 0) (return))
      (host-write-char (logand b #xFF))
      (setq *pip-tx-chars* (wrap 64 (+ *pip-tx-chars* 1)))))
  (loop
    (let ((b (z8530-take-tx *pip-scc* +z8530-ch-b+)))
      (declare (type u32 b))
      (when (= b 0) (return))
      (host-write-char (logand b #xFF))
      (setq *pip-tx-chars* (wrap 64 (+ *pip-tx-chars* 1)))))
  nil)

(defun io-probe-cdrom ()
  "Probe attached CD-ROM block medium for Apple HFS MDB (4244h at +1024) or ISO 9660."
  (setq *pip-disc-kind* +disc-raw+)
  (let ((buf (stage-alloc 4096)))
    (declare (type u32 buf))
    (when (/= buf 0)
      ;; Check HFS Master Directory Block signature 'BD' (4244h) at byte 1024 in sector 0
      (when (= (blk-read *pip-cd-blk* 0 buf) 1)
        (when (= (mem-read 16 (+ buf 1024) :be) #x4244)
          (setq *pip-disc-kind* +disc-hfs+)
          (say 1 "pippin: detected Apple HFS CD-ROM volume (MDB 'BD')")))
      ;; Check ISO 9660 Primary Volume Descriptor 'CD001' at sector 16 (byte 32768)
      (when (and (= *pip-disc-kind* +disc-raw+)
                 (= (blk-read *pip-cd-blk* 16 buf) 1))
        (when (and (= (mem-read 8 (+ buf 1)) #x43)
                   (= (mem-read 8 (+ buf 2)) #x44)
                   (= (mem-read 8 (+ buf 3)) #x30)
                   (= (mem-read 8 (+ buf 4)) #x30)
                   (= (mem-read 8 (+ buf 5)) #x31))
          (setq *pip-disc-kind* +disc-iso9660+)
          (say 1 "pippin: detected ISO 9660 CD-ROM volume")))))
  nil)

(defun io-attach-cdrom (arg)
  "Open CD-ROM image at CLI argument ARG as read-only block medium on SCSI ID 3."
  (declare (type u32 arg))
  (let* ((p (stage-alloc 4096))
         (n (host-arg arg p 4096)))
    (declare (type u32 p) (type s64 n))
    (when (<= n 0) (return-from io-attach-cdrom fmt-e-io))
    (let ((r (blk-open *pip-cd-blk* p (wrap 32 n) 2048)))
      (declare (type s32 r))
      (when (= r 0)
        (say 0 "pippin: cannot open CD-ROM image")
        (return-from io-attach-cdrom fmt-e-io))
      (setq *pip-cd-attached* 1)
      (esp53c9x-attach *pip-scsi* 3 *pip-cd-blk* 2048 5)
      (io-probe-cdrom)
      fmt-ok)))

(defun io-tick-frame ()
  "Poll host HID gamepad & keyboard into AppleJack P-ADB controller once per frame."
  (adb-poll-host *pip-adb*)
  (let* ((pad (host-hid-sample 0))
         (btns (logand pad #xFFFFFFFF))
         (dx (ash (host-hid-axis 0 hid-lx) -10))
         (dy (ash (host-hid-axis 0 hid-ly) -10))
         (b0 (if (logbitp 14 btns) 1 0))    ; South -> primary trackball/AppleJack button
         (b1 (if (logbitp 13 btns) 1 0)))   ; East  -> secondary button
    (declare (type u64 pad) (type u32 btns) (type s32 dx dy) (type u8 b0 b1))
    (setq *applejack-btns* btns)
    (when (or (/= dx 0) (/= dy 0))
      (adb-mouse-move *pip-adb* dx dy))
    (adb-mouse-button *pip-adb* 0 b0)
    (adb-mouse-button *pip-adb* 1 b1)
    (when (adb-srq-p *pip-adb* #xFF) ; exclude no 4-bit address
      (taos-irq-raise +irq-adb+)))
  nil)

;;; ---- 128 KiB NVRAM (F2000000h..F201FFFFh) ----------------------------------

(defun io-nvram-read (off size)
  (declare (type u32 off size))
  (let ((i (logand off #x1FFFF)))
    (declare (type u32 i))
    (case size
      (1 (aref *pip-nvram* i))
      (2 (logior (ash (aref *pip-nvram* i) 8) (aref *pip-nvram* (logand (+ i 1) #x1FFFF))))
      (t (logior (ash (aref *pip-nvram* i) 24)
                 (ash (aref *pip-nvram* (logand (+ i 1) #x1FFFF)) 16)
                 (ash (aref *pip-nvram* (logand (+ i 2) #x1FFFF)) 8)
                 (aref *pip-nvram* (logand (+ i 3) #x1FFFF)))))))

(defun io-nvram-write (off size val)
  (declare (type u32 off size val))
  (let ((i (logand off #x1FFFF)))
    (declare (type u32 i))
    (case size
      (1 (setf (aref *pip-nvram* i) (wrap 8 val)))
      (2 (setf (aref *pip-nvram* i) (ldb (byte 8 8) val)
               (aref *pip-nvram* (logand (+ i 1) #x1FFFF)) (ldb (byte 8 0) val)))
      (t (setf (aref *pip-nvram* i) (ldb (byte 8 24) val)
               (aref *pip-nvram* (logand (+ i 1) #x1FFFF)) (ldb (byte 8 16) val)
               (aref *pip-nvram* (logand (+ i 2) #x1FFFF)) (ldb (byte 8 8) val)
               (aref *pip-nvram* (logand (+ i 3) #x1FFFF)) (ldb (byte 8 0) val)))))
  nil)

;;; ---- Pippin Peripheral I/O Window (F3000000h..F303FFFFh) *(unverified)* ----
;;;   +00000h..00FFFh  TAOS / System ASIC alias
;;;   +10000h..10FFFh  NCR 53C9x SCSI CD-ROM controller (16-byte stride)
;;;   +13000h..13FFFh  GeoPort Zilog Z8530 SCC
;;;   +14000h..14FFFh  AWACS / Screamer 16-bit stereo audio
;;;   +16000h..16FFFh  AppleJack P-ADB controller
;;;   +20000h..20FFFh  IDE/ATAPI CD-ROM compatibility registers

(defun io-read (off size)
  (declare (type u32 off size))
  (cond
    ((< off #x01000) (taos-read off size))
    ((and (>= off #x10000) (< off #x11000))
     (esp53c9x-read *pip-scsi* (logand (ash (- off #x10000) -4) #x0F)))
    ((and (>= off #x13000) (< off #x14000))
     (z8530-read *pip-scc* (logand (ash (- off #x13000) -4) #x03)))
    ((and (>= off #x14000) (< off #x15000))
     (awacs-read (- off #x14000) size))
    ((and (>= off #x16000) (< off #x17000))
     (let ((r (logand (- off #x16000) #xFF)))
       (if (= r #x40) *applejack-btns* (adb-read-part *pip-adb* r size))))
    ((and (>= off #x20000) (< off #x21000))
     (case (logand (- off #x20000) #x1F)
       (#x01 *ide-err*)
       (#x07 *ide-status*)
       (t 0)))
    (t 0)))

(defun io-write (off size val)
  (declare (type u32 off size val))
  (cond
    ((< off #x01000) (taos-write off size val))
    ((and (>= off #x10000) (< off #x11000))
     (esp53c9x-write *pip-scsi* (logand (ash (- off #x10000) -4) #x0F) (wrap 8 val))
     (when (/= (dev-irq *pip-scsi*) 0)
       (taos-irq-raise +irq-scsi+)))
    ((and (>= off #x13000) (< off #x14000))
     (z8530-write *pip-scc* (logand (ash (- off #x13000) -4) #x03) (wrap 8 val))
     (io-drain-scc)
     (when (/= (dev-irq *pip-scc*) 0)
       (taos-irq-raise +irq-scc+)))
    ((and (>= off #x14000) (< off #x15000))
     (awacs-write (- off #x14000) size val))
    ((and (>= off #x16000) (< off #x17000))
     (adb-write-part *pip-adb* (logand (- off #x16000) #xFF) size val)
     (when (/= (dev-irq *pip-adb*) 0)
       (taos-irq-raise +irq-adb+)))
    ((and (>= off #x20000) (< off #x21000))
     (when (= (logand (- off #x20000) #x1F) #x07)
       (setq *ide-cmd* (wrap 8 val) *ide-status* #x50)
       (taos-irq-raise +irq-scsi+)))
    (t nil))
  nil)
