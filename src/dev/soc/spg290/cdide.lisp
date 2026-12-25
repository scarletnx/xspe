;;;; cdide.lisp - Sunplus SPG290 integrated CD-ROM / IDE / ATAPI controller over lib:iso.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Mattel HyperScan reads CD-ROM discs (containing `HYPER.EXE` and game assets)
;;;; through the SPG290's integrated CD-servo / IDE / ATAPI controller ([MAME]).
;;;; Models the ATA/ATAPI taskfile, 12-byte SCSI PACKET commands (TEST UNIT READY,
;;;; REQUEST SENSE, INQUIRY, READ CAPACITY, READ(10), READ(12), READ TOC), 2048-byte
;;;; sector streaming via `lib:iso-read-raw`, and CD-to-SDRAM DMA trigger registers.
;;;; Exact SPG290 CD/IDE MMIO base (`0x080D0000`) and offsets *(unverified)*.

(in-package :dev.soc.spg290)

(defconstant +cd-sts-err+  #x01)
(defconstant +cd-sts-drq+  #x08)
(defconstant +cd-sts-dsc+  #x10)
(defconstant +cd-sts-drdy+ #x40)
(defconstant +cd-sts-bsy+  #x80)

(defconstant +cd-phase-idle+   0)
(defconstant +cd-phase-packet+ 1)            ; expecting 12-byte ATAPI command packet
(defconstant +cd-phase-data+   2)            ; transferring response / sector bytes to host

(defstruct (spg-cdide (:include dev) (:conc-name scd-))
  (attached   0 :type u8)                    ; 1 when an ISO9660 disc is attached via lib:iso
  (sectors    0 :type u32)                   ; total 2048-byte disc sectors
  (phase      0 :type u8)
  (status     #x50 :type u8)                 ; DRDY | DSC
  (err        0 :type u8)
  (features   0 :type u8)
  (int-reason 0 :type u8)                    ; bit 0 = C/D, bit 1 = I/O
  (lba-lo     0 :type u8)
  (lba-mid    #x14 :type u8)                 ; ATAPI signature low (0x14)
  (lba-hi     #xEB :type u8)                 ; ATAPI signature high (0xEB)
  (dev-head   0 :type u8)
  (alt-ctrl   0 :type u8)                    ; bit 1 = nIEN
  (sense-key  0 :type u8)
  (sense-asc  0 :type u8)
  (pkt        (make-array 12 :element-type 'u8 :initial-element 0) :type (simple-array u8 (12)))
  (pkt-pos    0 :type u8)
  (data-buf   (make-array 2048 :element-type 'u8 :initial-element 0) :type (simple-array u8 (2048)))
  (data-pos   0 :type u32)
  (data-len   0 :type u32)
  (cur-lba    0 :type u32)
  (rem-blocks 0 :type u32)
  (stage-ea   0 :type u32)                   ; 2 KiB guest staging scratch address for iso-read-raw
  ;; Direct CD-DMA registers (SPG290 servo/IDE DMA)
  (dma-dst    0 :type u32)
  (dma-len    0 :type u32)
  (dma-ctrl   0 :type u32)                   ; bit 0 = pending/start
  (dma-pend   0 :type u8)
  (irq-sts    0 :type u32))

(defun scd-raise-irq (cd)
  (declare (type spg-cdide cd))
  (setf (scd-irq-sts cd) (logior (scd-irq-sts cd) 1))
  (when (= (logand (scd-alt-ctrl cd) 2) 0)
    (setf (dev-irq cd) 1))
  nil)

(defun scd-reset (cd)
  (declare (type spg-cdide cd))
  (dev-reset cd)
  (setf (scd-phase cd)      +cd-phase-idle+
        (scd-status cd)     (logior +cd-sts-drdy+ +cd-sts-dsc+)
        (scd-err cd)        0
        (scd-features cd)   0
        (scd-int-reason cd) 1
        (scd-lba-lo cd)     1
        (scd-lba-mid cd)    #x14
        (scd-lba-hi cd)     #xEB
        (scd-dev-head cd)   0
        (scd-alt-ctrl cd)   0
        (scd-sense-key cd)  0
        (scd-sense-asc cd)  0
        (scd-pkt-pos cd)    0
        (scd-data-pos cd)   0
        (scd-data-len cd)   0
        (scd-cur-lba cd)    0
        (scd-rem-blocks cd) 0
        (scd-dma-dst cd)    0
        (scd-dma-len cd)    0
        (scd-dma-ctrl cd)   0
        (scd-dma-pend cd)   0
        (scd-irq-sts cd)    0)
  (dotimes (i 12) (setf (aref (scd-pkt cd) i) 0))
  (dotimes (i 2048) (setf (aref (scd-data-buf cd) i) 0))
  nil)

(defun scd-attach-iso (cd total-sectors stage-ea)
  "Register an open lib:iso disc image of TOTAL-SECTORS using 2 KiB scratch buffer STAGE-EA."
  (declare (type spg-cdide cd) (type u32 total-sectors stage-ea))
  (setf (scd-attached cd) (if (> total-sectors 0) 1 0)
        (scd-sectors cd)  total-sectors
        (scd-stage-ea cd) stage-ea)
  nil)

(defun scd-attached-p (cd) (declare (type spg-cdide cd)) (scd-attached cd))
(defun scd-sector-buf (cd) (declare (type spg-cdide cd)) (scd-data-buf cd))
(defun scd-sector-lba (cd) (declare (type spg-cdide cd)) (scd-cur-lba cd))
(defun scd-dma-pending-p (cd) (declare (type spg-cdide cd)) (scd-dma-pend cd))

(defun scd-dma-done (cd)
  (declare (type spg-cdide cd))
  (setf (scd-dma-pend cd) 0
        (scd-dma-ctrl cd) (logand (scd-dma-ctrl cd) #xFFFFFFFE)
        (scd-dma-len cd)  0)
  (scd-raise-irq cd)
  nil)

(defun scd-load-sector (cd lba)
  "Read 2048-byte sector LBA from lib:iso into CD's data buffer -> 0 on success."
  (declare (type spg-cdide cd) (type u32 lba))
  (when (or (= (scd-attached cd) 0) (= (scd-stage-ea cd) 0) (>= lba (scd-sectors cd)))
    (dotimes (i 2048) (setf (aref (scd-data-buf cd) i) 0))
    (return-from scd-load-sector 1))
  (let ((r (iso-read-raw lba 2048 (scd-stage-ea cd))))
    (declare (type s32 r))
    (if (= r 0)
        (progn
          (dotimes (i 2048)
            (setf (aref (scd-data-buf cd) i) (mem-read 8 (wrap 32 (+ (scd-stage-ea cd) i)))))
          0)
        1)))

(defun scd-start-data (cd nbytes)
  (declare (type spg-cdide cd) (type u32 nbytes))
  (setf (scd-phase cd)      +cd-phase-data+
        (scd-data-pos cd)   0
        (scd-data-len cd)   nbytes
        (scd-lba-mid cd)    (logand nbytes #xFF)
        (scd-lba-hi cd)     (logand (ash nbytes -8) #xFF)
        (scd-int-reason cd) 2                ; I/O=1 (to host), C/D=0 (data)
        (scd-status cd)     (logior +cd-sts-drdy+ +cd-sts-dsc+ +cd-sts-drq+))
  (scd-raise-irq cd)
  nil)

(defun scd-finish-cmd (cd err-p)
  (declare (type spg-cdide cd) (type u8 err-p))
  (setf (scd-phase cd)      +cd-phase-idle+
        (scd-int-reason cd) 3                ; I/O=1, C/D=1 (status)
        (scd-status cd)     (if (/= err-p 0)
                                (logior +cd-sts-drdy+ +cd-sts-err+)
                                (logior +cd-sts-drdy+ +cd-sts-dsc+)))
  (when (/= err-p 0)
    (setf (scd-err cd) (logior (ash (scd-sense-key cd) 4) 4)))
  (scd-raise-irq cd)
  nil)

(defun scd-exec-packet (cd)
  "Execute the 12-byte ATAPI SCSI command latched in (scd-pkt cd)."
  (declare (type spg-cdide cd))
  (let ((op (aref (scd-pkt cd) 0)))
    (declare (type u8 op))
    (setf (scd-rem-blocks cd) 0)
    (case op
      ;; 0x00 TEST UNIT READY
      (#x00
       (if (/= (scd-attached cd) 0)
           (progn (setf (scd-sense-key cd) 0 (scd-sense-asc cd) 0) (scd-finish-cmd cd 0))
           (progn (setf (scd-sense-key cd) 2 (scd-sense-asc cd) #x3A) (scd-finish-cmd cd 1))))
      ;; 0x03 REQUEST SENSE (18 bytes)
      (#x03
       (dotimes (i 18) (setf (aref (scd-data-buf cd) i) 0))
       (setf (aref (scd-data-buf cd) 0)  #x70
             (aref (scd-data-buf cd) 2)  (scd-sense-key cd)
             (aref (scd-data-buf cd) 7)  10
             (aref (scd-data-buf cd) 12) (scd-sense-asc cd))
       (scd-start-data cd 18))
      ;; 0x12 INQUIRY (36 bytes)
      (#x12
       (dotimes (i 36) (setf (aref (scd-data-buf cd) i) #x20))
       (setf (aref (scd-data-buf cd) 0) #x05 ; CD-ROM peripheral device type
             (aref (scd-data-buf cd) 1) #x80 ; removable medium
             (aref (scd-data-buf cd) 2) #x00
             (aref (scd-data-buf cd) 3) #x21
             (aref (scd-data-buf cd) 4) #x1F
             (aref (scd-data-buf cd) 5) 0 (aref (scd-data-buf cd) 6) 0 (aref (scd-data-buf cd) 7) 0
             ;; Vendor "MATTEL  " + Product "HYPERSCAN CDROM "
             (aref (scd-data-buf cd) 8)  77 (aref (scd-data-buf cd) 9)  65
             (aref (scd-data-buf cd) 10) 84 (aref (scd-data-buf cd) 11) 84
             (aref (scd-data-buf cd) 12) 69 (aref (scd-data-buf cd) 13) 76
             (aref (scd-data-buf cd) 16) 72 (aref (scd-data-buf cd) 17) 89
             (aref (scd-data-buf cd) 18) 80 (aref (scd-data-buf cd) 19) 69
             (aref (scd-data-buf cd) 20) 82 (aref (scd-data-buf cd) 21) 83
             (aref (scd-data-buf cd) 22) 67 (aref (scd-data-buf cd) 23) 65
             (aref (scd-data-buf cd) 24) 78)
       (scd-start-data cd 36))
      ;; 0x25 READ CAPACITY (8 bytes: last LBA BE, block size 2048 BE)
      (#x25
       (let ((last (if (> (scd-sectors cd) 0) (- (scd-sectors cd) 1) 0)))
         (declare (type u32 last))
         (setf (aref (scd-data-buf cd) 0) (ldb (byte 8 24) last)
               (aref (scd-data-buf cd) 1) (ldb (byte 8 16) last)
               (aref (scd-data-buf cd) 2) (ldb (byte 8 8) last)
               (aref (scd-data-buf cd) 3) (ldb (byte 8 0) last)
               (aref (scd-data-buf cd) 4) 0
               (aref (scd-data-buf cd) 5) 0
               (aref (scd-data-buf cd) 6) #x08
               (aref (scd-data-buf cd) 7) #x00))
       (scd-start-data cd 8))
      ;; 0x28 READ(10) / 0xA8 READ(12)
      ((#x28 #xA8)
       (let* ((lba (logior (ash (aref (scd-pkt cd) 2) 24)
                           (ash (aref (scd-pkt cd) 3) 16)
                           (ash (aref (scd-pkt cd) 4) 8)
                           (aref (scd-pkt cd) 5)))
              (cnt (if (= op #x28)
                       (logior (ash (aref (scd-pkt cd) 7) 8) (aref (scd-pkt cd) 8))
                       (logior (ash (aref (scd-pkt cd) 6) 24)
                               (ash (aref (scd-pkt cd) 7) 16)
                               (ash (aref (scd-pkt cd) 8) 8)
                               (aref (scd-pkt cd) 9)))))
         (declare (type u32 lba cnt))
         (if (= cnt 0)
             (scd-finish-cmd cd 0)
             (if (= (scd-load-sector cd lba) 0)
                 (progn
                   (setf (scd-cur-lba cd) lba
                         (scd-rem-blocks cd) (- cnt 1))
                   (scd-start-data cd 2048))
                 (progn
                   (setf (scd-sense-key cd) 5 (scd-sense-asc cd) #x21)
                   (scd-finish-cmd cd 1))))))
      ;; 0x43 READ TOC (minimal single data track TOC: 20 bytes)
      (#x43
       (let ((lead (scd-sectors cd)))
         (declare (type u32 lead))
         (dotimes (i 20) (setf (aref (scd-data-buf cd) i) 0))
         (setf (aref (scd-data-buf cd) 0) 0  (aref (scd-data-buf cd) 1) 18
               (aref (scd-data-buf cd) 2) 1  (aref (scd-data-buf cd) 3) 1
               (aref (scd-data-buf cd) 5) #x14 (aref (scd-data-buf cd) 6) 1
               (aref (scd-data-buf cd) 13) #x14 (aref (scd-data-buf cd) 14) #xAA
               (aref (scd-data-buf cd) 16) (ldb (byte 8 24) lead)
               (aref (scd-data-buf cd) 17) (ldb (byte 8 16) lead)
               (aref (scd-data-buf cd) 18) (ldb (byte 8 8) lead)
               (aref (scd-data-buf cd) 19) (ldb (byte 8 0) lead)))
       (scd-start-data cd 20))
      ;; 0x1E PREVENT/ALLOW MEDIUM REMOVAL, 0x1B START/STOP UNIT
      ((#x1B #x1E)
       (scd-finish-cmd cd 0))
      (t
       (setf (scd-sense-key cd) 5 (scd-sense-asc cd) #x20)
       (scd-finish-cmd cd 1))))
  nil)

(defun scd-data-read16 (cd)
  (declare (type spg-cdide cd))
  (if (/= (scd-phase cd) +cd-phase-data+)
      0
      (let* ((p (scd-data-pos cd))
             (lo (if (< p 2048) (aref (scd-data-buf cd) p) 0))
             (hi (if (< (+ p 1) 2048) (aref (scd-data-buf cd) (+ p 1)) 0))
             (w (logior lo (ash hi 8))))
        (declare (type u32 p w) (type u8 lo hi))
        (setf (scd-data-pos cd) (+ p 2))
        (when (>= (scd-data-pos cd) (scd-data-len cd))
          (if (> (scd-rem-blocks cd) 0)
              (let ((nlba (wrap 32 (+ (scd-cur-lba cd) 1))))
                (declare (type u32 nlba))
                (setf (scd-cur-lba cd) nlba
                      (scd-rem-blocks cd) (- (scd-rem-blocks cd) 1))
                (scd-load-sector cd nlba)
                (scd-start-data cd 2048))
              (scd-finish-cmd cd 0)))
        w)))

(defun scd-data-write16 (cd val)
  (declare (type spg-cdide cd) (type u32 val))
  (when (= (scd-phase cd) +cd-phase-packet+)
    (let ((p (scd-pkt-pos cd)))
      (declare (type u8 p))
      (when (< p 12) (setf (aref (scd-pkt cd) p) (logand val #xFF)))
      (when (< (+ p 1) 12) (setf (aref (scd-pkt cd) (+ p 1)) (ldb (byte 8 8) val)))
      (setf (scd-pkt-pos cd) (+ p 2))
      (when (>= (scd-pkt-pos cd) 12)
        (setf (scd-pkt-pos cd) 0)
        (scd-exec-packet cd))))
  nil)

(defun scd-exec-ata (cd cmd)
  (declare (type spg-cdide cd) (type u8 cmd))
  (setf (scd-err cd) 0)
  (case cmd
    ;; 0x08 ATAPI DEVICE RESET
    (#x08
     (setf (scd-phase cd) +cd-phase-idle+
           (scd-lba-lo cd) 1 (scd-lba-mid cd) #x14 (scd-lba-hi cd) #xEB
           (scd-status cd) (logior +cd-sts-drdy+ +cd-sts-dsc+)))
    ;; 0xA0 ATAPI PACKET
    (#xA0
     (setf (scd-phase cd) +cd-phase-packet+
           (scd-pkt-pos cd) 0
           (scd-int-reason cd) 1             ; C/D=1, I/O=0 (command from host)
           (scd-status cd) (logior +cd-sts-drdy+ +cd-sts-drq+)))
    ;; 0xA1 IDENTIFY PACKET DEVICE (512 bytes)
    (#xA1
     (dotimes (i 512) (setf (aref (scd-data-buf cd) i) 0))
     (setf (aref (scd-data-buf cd) 0) #x80 (aref (scd-data-buf cd) 1) #x85) ; ATAPI CD-ROM, 12-byte packet
     (scd-start-data cd 512))
    ;; 0xEC IDENTIFY DEVICE -> abort with ATAPI signature EB14h
    (#xEC
     (setf (scd-lba-mid cd) #x14 (scd-lba-hi cd) #xEB
           (scd-err cd) 4
           (scd-status cd) (logior +cd-sts-drdy+ +cd-sts-err+))
     (scd-raise-irq cd))
    (t
     (setf (scd-err cd) 4
           (scd-status cd) (logior +cd-sts-drdy+ +cd-sts-err+))
     (scd-raise-irq cd)))
  nil)

(defdevice spg-cdide-regs :size #x10000 :width 32 :lanes t :state (spg-cdide cd :declared t)
  :rest (dev-read cd off)
  :rest-write ((dev-store cd off v mask)))

(defdevreg spg-cdide-regs data #x0000 :keep 0 :read-acts t :moves t
  :read (scd-data-read16 cd)
  :write ((scd-data-write16 cd written)))
(defdevreg spg-cdide-regs feat-err #x0004 :keep 0 :read (scd-err cd)
  :write ((setf (scd-features cd) (logand written #xFF))))
(defdevreg spg-cdide-regs int-rsn  #x0008 :keep 0 :read (scd-int-reason cd)
  :write ((setf (scd-int-reason cd) (logand written #xFF))))
(defdevreg spg-cdide-regs lba-lo   #x000C :keep 0 :read (scd-lba-lo cd)
  :write ((setf (scd-lba-lo cd) (logand written #xFF))))
(defdevreg spg-cdide-regs lba-mid  #x0010 :keep 0 :read (scd-lba-mid cd)
  :write ((setf (scd-lba-mid cd) (logand written #xFF))))
(defdevreg spg-cdide-regs lba-hi   #x0014 :keep 0 :read (scd-lba-hi cd)
  :write ((setf (scd-lba-hi cd) (logand written #xFF))))
(defdevreg spg-cdide-regs dev-head #x0018 :keep 0 :read (scd-dev-head cd)
  :write ((setf (scd-dev-head cd) (logand written #xFF))))
(defdevreg spg-cdide-regs cmd-sts  #x001C :keep 0 :read-acts t :moves t
  :read (progn (setf (dev-irq cd) 0) (scd-status cd))
  :write ((scd-exec-ata cd (logand written #xFF))))
(defdevreg spg-cdide-regs alt-ctrl #x0020 :keep 0 :read (scd-status cd)
  :write ((setf (scd-alt-ctrl cd) (logand written #xFF))
          (when (logbitp 2 written) (scd-reset cd))))
;; SPG290 CD-DMA registers at +0040h *(unverified offsets)*
(defdevreg spg-cdide-regs dma-dst  #x0040 :place (scd-dma-dst cd) :reset 0)
(defdevreg spg-cdide-regs dma-len  #x0044 :place (scd-dma-len cd) :reset 0)
(defdevreg spg-cdide-regs dma-ctrl #x0048 :place (scd-dma-ctrl cd) :reset 0
  :write ((when (logbitp 0 written) (setf (scd-dma-pend cd) 1))))
(defdevreg spg-cdide-regs irq-sts  #x004C :place (scd-irq-sts cd) :reset 0
  :fields ((sts 0 32 :w1c))
  :write ((when (= (scd-irq-sts cd) 0) (setf (dev-irq cd) 0))))

(define-device-access spg-cdide-regs :read scd-read :write scd-write :reset scd-reg-reset)
