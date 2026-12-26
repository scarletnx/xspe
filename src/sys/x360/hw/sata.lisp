;;;; sata.lisp - Xbox 360 SATA-I ODD (0xEA001200) and HDD (0xEA001300) controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Two Southbridge SATA-I controllers ([FREE60]; register offsets & BMDMA layout
;;;; *(unverified: from [XENON-EMU])*):
;;;;   Channel 0: 0xEA001200 (256 B)  Optical Disc Drive (ATAPI DVD-ROM), IRQ +SB-IRQ-ODD+
;;;;   Channel 1: 0xEA001300 (256 B)  Hard Disk Drive (ATA-6 LBA28/LBA48), IRQ +SB-IRQ-HDD+
;;;;
;;;; Register layout (little-endian 32-bit PCI words, byte-swapped at big-endian CPU bus):
;;;;   +0x00  DATA          16-bit PIO data port
;;;;   +0x04  ERR / FEAT    Error (RO) / Features (WO)
;;;;   +0x08  SECCNT        Sector count / ATAPI Interrupt Reason
;;;;   +0x0C  LBA_LO        LBA[7:0]
;;;;   +0x10  LBA_MID       LBA[15:8]  / ATAPI Byte Count Low
;;;;   +0x14  LBA_HI        LBA[23:16] / ATAPI Byte Count High
;;;;   +0x18  DEVICE        Device / Head / LBA[27:24]
;;;;   +0x1C  STATUS / CMD  Status (RO) / Command (WO)
;;;;   +0x20  ALTSTAT / CTL Alternate Status (RO) / Device Control (WO)
;;;;   +0x24  BM_CMD        Bus Master DMA command (bit 0 start, bit 3 write-to-RAM)
;;;;   +0x28  BM_STAT       Bus Master DMA status (bit 0 active, bit 1 err, bit 2 intr W1C)
;;;;   +0x2C  BM_PRDT       Physical Region Descriptor Table address in GDDR3 RAM
;;;;   +0x40  SCR_SSTATUS   SATA SStatus (0x00000113 = Gen1 device + Phy ready when attached)
;;;;   +0x44  SCR_SERROR    SATA SError (W1C)
;;;;   +0x48  SCR_SCONTROL  SATA SControl

(in-package :sys.x360.hw)

;; ATA status bits
(defconstant +ata-sr-err+  #x01)
(defconstant +ata-sr-drq+  #x08)
(defconstant +ata-sr-dsc+  #x10)
(defconstant +ata-sr-drdy+ #x40)
(defconstant +ata-sr-bsy+  #x80)

(defstruct (sata-ch (:conc-name sc-))
  (kind     0 :type u8)    ; 0: ODD (ATAPI), 1: HDD (ATA)
  (irq-line 0 :type u32)
  (bytes    0 :type u64)
  (err      0 :type u8)
  (feat     0 :type u8)
  (seccnt   1 :type u8)
  (lba-lo   1 :type u8)
  (lba-mid  0 :type u8)
  (lba-hi   0 :type u8)
  (dev      0 :type u8)
  (status   #x50 :type u8)
  (devctl   0 :type u8)
  (bm-cmd   0 :type u32)
  (bm-stat  0 :type u32)
  (bm-prdt  0 :type u32)
  (serror   0 :type u32)
  (scontrol 0 :type u32)
  (pio-len  0 :type u32)
  (pio-pos  0 :type u32)
  (atapi-pkt 0 :type u8)   ; 1 while collecting 12-byte ATAPI CDB
  (lba-next 0 :type u64)
  (sec-left 0 :type u32)
  (cmds     0 :type u64)
  (dma-bytes 0 :type u64)
  (buf (make-array 2048 :element-type 'u8 :initial-element 0)
   :type (simple-array u8 (2048))))

(declaim (type sata-ch *sata-odd* *sata-hdd*)
         (type (simple-array s32 (2)) *sata-fds*)
         (type u32 *sata-stage*))
(defvar *sata-odd* (make-sata-ch :kind 0 :irq-line +sb-irq-odd+))
(defvar *sata-hdd* (make-sata-ch :kind 1 :irq-line +sb-irq-hdd+))
(defparameter *sata-fds* (make-array 2 :element-type 's32 :initial-element -1))
(defparameter *sata-stage* 0)

(defun sata-fd (c)
  (declare (type sata-ch c))
  (aref *sata-fds* (sc-kind c)))

(defun sata-ch-reset (c)
  (declare (type sata-ch c))
  (setf (sc-err c) 1
        (sc-feat c) 0
        (sc-seccnt c) 1
        (sc-lba-lo c) 1
        ;; ATAPI signature 0xEB14 for ODD, 0x0000 for ATA HDD
        (sc-lba-mid c) (if (= (sc-kind c) 0) #x14 0)
        (sc-lba-hi c)  (if (= (sc-kind c) 0) #xEB 0)
        (sc-dev c) 0
        (sc-status c) (if (= (sc-kind c) 0) +ata-sr-drdy+ (logior +ata-sr-drdy+ +ata-sr-dsc+))
        (sc-devctl c) 0
        (sc-bm-cmd c) 0
        (sc-bm-stat c) 0
        (sc-bm-prdt c) 0
        (sc-serror c) 0
        (sc-scontrol c) 0
        (sc-pio-len c) 0
        (sc-pio-pos c) 0
        (sc-atapi-pkt c) 0
        (sc-lba-next c) 0
        (sc-sec-left c) 0)
  (dotimes (i 2048) (setf (aref (sc-buf c) i) 0))
  nil)

(defun sata-reset ()
  (setq *sata-stage* 0)
  (sata-ch-reset *sata-odd*)
  (sata-ch-reset *sata-hdd*)
  nil)

(defun sata-raise (c)
  (declare (type sata-ch c))
  (setf (sc-bm-stat c) (logior (sc-bm-stat c) 4))
  (when (= (logand (sc-devctl c) 2) 0) ; nIEN clear
    (pci-raise-irq (sc-irq-line c)))
  nil)

(defun sata-put-id-word (c widx val)
  (declare (type sata-ch c) (type u32 widx) (type u16 val))
  (setf (aref (sc-buf c) (* widx 2))       (wrap 8 val)
        (aref (sc-buf c) (+ (* widx 2) 1)) (wrap 8 (ash val -8)))
  nil)

(defun sata-build-identify (c)
  (declare (type sata-ch c))
  (dotimes (i 512) (setf (aref (sc-buf c) i) 0))
  (if (= (sc-kind c) 0)
      (progn
        ;; ATAPI CD/DVD-ROM (word 0 = 0x85C0: ATAPI, CD-ROM, removable, 12-byte CDB)
        (sata-put-id-word c 0 #x85C0)
        (sata-put-id-word c 49 #x0F00) ; DMA + LBA supported
        (sata-put-id-word c 88 #x003F))
      (let ((sectors (if (> (sc-bytes c) 0) (ash (sc-bytes c) -9) #x02542EAB))) ; default ~20 GB
        (declare (type u64 sectors))
        (sata-put-id-word c 0 #x0040)
        (sata-put-id-word c 49 #x0F00)
        (sata-put-id-word c 60 (wrap 16 sectors))
        (sata-put-id-word c 61 (wrap 16 (ash sectors -16)))
        (sata-put-id-word c 83 #x4400) ; LBA48 supported
        (sata-put-id-word c 88 #x003F)
        (sata-put-id-word c 100 (wrap 16 sectors))
        (sata-put-id-word c 101 (wrap 16 (ash sectors -16)))
        (sata-put-id-word c 102 (wrap 16 (ash sectors -32)))))
  (setf (sc-pio-len c) 512
        (sc-pio-pos c) 0
        (sc-status c) (logior +ata-sr-drdy+ +ata-sr-dsc+ +ata-sr-drq+))
  (sata-raise c)
  nil)

(defun sata-read-media (c foff len)
  "Read LEN bytes (<= 2048) from channel C's backing image at FOFF into (sc-buf c)."
  (declare (type sata-ch c) (type u64 foff) (type u32 len))
  (let ((n (min len 2048)))
    (declare (type u32 n))
    (dotimes (i n) (setf (aref (sc-buf c) i) 0))
    (when (and (>= (sata-fd c) 0) (< foff (sc-bytes c)))
      (when (= *sata-stage* 0) (setq *sata-stage* (stage-alloc 2048)))
      (when (/= *sata-stage* 0)
        (let ((got (host-file-read (wrap 32 (sata-fd c)) foff *sata-stage* n)))
          (declare (type s64 got))
          (when (> got 0)
            (dotimes (i (min (wrap 32 got) n))
              (setf (aref (sc-buf c) i) (mem-read 8 (wrap 32 (+ *sata-stage* i))))))))))
  nil)

(defun sata-dma-xfer (c foff total-bytes)
  "Perform Bus Master DMA read of TOTAL-BYTES from channel C media at FOFF into PRD regions in GDDR3."
  (declare (type sata-ch c) (type u64 foff) (type u32 total-bytes))
  (let ((prdt (logand (sc-bm-prdt c) #x1FFFFFFC))
        (rem total-bytes)
        (cur-off foff)
        (prd-i 0))
    (declare (type u32 prdt rem prd-i) (type u64 cur-off))
    (when (and (/= prdt 0) (> rem 0))
      (loop
        (when (or (= rem 0) (>= prd-i 64)) (return))
        (let ((pa-ent (+ prdt (* prd-i 8))))
          (declare (type u32 pa-ent))
          (when (> (+ pa-ent 8) +ram-size+) (return))
          (let* ((dst (logand (host-wmem-read32 pa-ent) #x1FFFFFFF))
                 (w1  (host-wmem-read32 (+ pa-ent 4)))
                 (cnt0 (logand w1 #xFFFF))
                 (cnt (if (= cnt0 0) 65536 cnt0))
                 (eot (logbitp 31 w1))
                 (take (min rem cnt))
                 (done 0))
            (declare (type u32 dst w1 cnt0 cnt take done))
            (loop while (< done take) do
              (let ((chunk (min 2048 (- take done))))
                (declare (type u32 chunk))
                (sata-read-media c cur-off chunk)
                (when (<= (+ dst done chunk) +ram-size+)
                  (dotimes (i chunk)
                    (host-wmem-write8 (+ dst done i) (aref (sc-buf c) i))))
                (setq cur-off (+ cur-off chunk)
                      done (+ done chunk))))
            (setf (sc-dma-bytes c) (wrap 64 (+ (sc-dma-bytes c) take)))
            (setq rem (- rem take) prd-i (+ prd-i 1))
            (when eot (return))))))
    (setf (sc-bm-stat c) (logand (sc-bm-stat c) (lognot 1))
          (sc-status c) (logior +ata-sr-drdy+ +ata-sr-dsc+))
    (sata-raise c))
  nil)

(defun sata-exec-atapi-cdb (c)
  "Handle 12-byte ATAPI PACKET CDB stored in (sc-buf c)[0..11]."
  (declare (type sata-ch c))
  (let ((op (aref (sc-buf c) 0)))
    (declare (type u8 op))
    (case op
      (#x00 ; TEST UNIT READY
       (setf (sc-status c) +ata-sr-drdy+ (sc-seccnt c) 3)
       (sata-raise c))
      (#x12 ; INQUIRY (36 bytes)
       (dotimes (i 36) (setf (aref (sc-buf c) i) 0))
       (setf (aref (sc-buf c) 0) #x05 ; CD/DVD-ROM
             (aref (sc-buf c) 1) #x80 ; removable
             (aref (sc-buf c) 4) 31)
       (setf (sc-pio-len c) 36 (sc-pio-pos c) 0
             (sc-lba-mid c) 36 (sc-lba-hi c) 0
             (sc-seccnt c) 2 (sc-status c) (logior +ata-sr-drdy+ +ata-sr-drq+))
       (sata-raise c))
      (#x25 ; READ CAPACITY (10)
       (let ((last-lba (if (> (sc-bytes c) 2048) (wrap 32 (- (ash (sc-bytes c) -11) 1)) 0)))
         (declare (type u32 last-lba))
         (setf (aref (sc-buf c) 0) (wrap 8 (ash last-lba -24))
               (aref (sc-buf c) 1) (wrap 8 (ash last-lba -16))
               (aref (sc-buf c) 2) (wrap 8 (ash last-lba -8))
               (aref (sc-buf c) 3) (wrap 8 last-lba)
               (aref (sc-buf c) 4) 0 (aref (sc-buf c) 5) 0
               (aref (sc-buf c) 6) 8 (aref (sc-buf c) 7) 0)) ; 2048-byte blocks
       (setf (sc-pio-len c) 8 (sc-pio-pos c) 0
             (sc-lba-mid c) 8 (sc-lba-hi c) 0
             (sc-seccnt c) 2 (sc-status c) (logior +ata-sr-drdy+ +ata-sr-drq+))
       (sata-raise c))
      ((#x28 #xA8) ; READ (10) / READ (12)
       (let* ((lba (logior (ash (wrap 32 (aref (sc-buf c) 2)) 24)
                           (ash (wrap 32 (aref (sc-buf c) 3)) 16)
                           (ash (wrap 32 (aref (sc-buf c) 4)) 8)
                           (wrap 32 (aref (sc-buf c) 5))))
              (blks (if (= op #x28)
                        (logior (ash (wrap 32 (aref (sc-buf c) 7)) 8) (wrap 32 (aref (sc-buf c) 8)))
                        (logior (ash (wrap 32 (aref (sc-buf c) 6)) 24)
                                (ash (wrap 32 (aref (sc-buf c) 7)) 16)
                                (ash (wrap 32 (aref (sc-buf c) 8)) 8)
                                (wrap 32 (aref (sc-buf c) 9))))))
         (declare (type u32 lba blks))
         (if (/= (logand (sc-feat c) 1) 0) ; DMA requested
             (sata-dma-xfer c (* (wrap 64 lba) 2048) (wrap 32 (* blks 2048)))
             (progn
               (sata-read-media c (* (wrap 64 lba) 2048) 2048)
               (setf (sc-lba-next c) (+ lba 1)
                     (sc-sec-left c) (if (> blks 1) (- blks 1) 0)
                     (sc-pio-len c) 2048 (sc-pio-pos c) 0
                     (sc-lba-mid c) 0 (sc-lba-hi c) 8
                     (sc-seccnt c) 2 (sc-status c) (logior +ata-sr-drdy+ +ata-sr-drq+))
               (sata-raise c)))))
      (t
       (setf (sc-status c) +ata-sr-drdy+ (sc-seccnt c) 3)
       (sata-raise c))))
  nil)

(defun sata-exec-cmd (c cmd)
  (declare (type sata-ch c) (type u8 cmd))
  (setf (sc-cmds c) (wrap 64 (+ (sc-cmds c) 1))
        (sc-err c) 0)
  (let ((lba (logior (wrap 64 (sc-lba-lo c))
                     (ash (wrap 64 (sc-lba-mid c)) 8)
                     (ash (wrap 64 (sc-lba-hi c)) 16)
                     (ash (wrap 64 (logand (sc-dev c) #x0F)) 24)))
        (cnt (if (= (sc-seccnt c) 0) 256 (sc-seccnt c))))
    (declare (type u64 lba) (type u32 cnt))
    (case cmd
      (#xEC (if (= (sc-kind c) 1) (sata-build-identify c)
                (setf (sc-err c) 4 (sc-status c) (logior +ata-sr-drdy+ +ata-sr-err+))))
      (#xA1 (if (= (sc-kind c) 0) (sata-build-identify c)
                (setf (sc-err c) 4 (sc-status c) (logior +ata-sr-drdy+ +ata-sr-err+))))
      (#xA0 ; ATAPI PACKET
       (setf (sc-atapi-pkt c) 1 (sc-pio-pos c) 0 (sc-pio-len c) 12
             (sc-seccnt c) 1 (sc-status c) (logior +ata-sr-drdy+ +ata-sr-drq+)))
      ((#x20 #x24) ; READ SECTORS (PIO)
       (sata-read-media c (* lba 512) 512)
       (setf (sc-lba-next c) (+ lba 1)
             (sc-sec-left c) (if (> cnt 1) (- cnt 1) 0)
             (sc-pio-len c) 512 (sc-pio-pos c) 0
             (sc-status c) (logior +ata-sr-drdy+ +ata-sr-dsc+ +ata-sr-drq+))
       (sata-raise c))
      ((#xC8 #x25) ; READ DMA
       (sata-dma-xfer c (* lba 512) (* cnt 512)))
      ((#xEF #xE7 #xE1 #x08) ; SET FEATURES / FLUSH CACHE / IDLE / DEVICE RESET
       (when (= cmd #x08) (sata-ch-reset c))
       (setf (sc-status c) (logior +ata-sr-drdy+ +ata-sr-dsc+))
       (sata-raise c))
      (t
       (setf (sc-status c) (logior +ata-sr-drdy+ +ata-sr-dsc+))
       (sata-raise c))))
  nil)

(defun sata-ch-read-le32 (c off)
  (declare (type sata-ch c) (type u32 off))
  (case off
    (#x00 ; PIO data (16-bit)
     (if (< (sc-pio-pos c) (sc-pio-len c))
         (let* ((p (sc-pio-pos c))
                (w (logior (wrap 32 (aref (sc-buf c) p))
                           (ash (wrap 32 (aref (sc-buf c) (+ p 1))) 8))))
           (declare (type u32 p w))
           (setf (sc-pio-pos c) (+ p 2))
           (when (>= (sc-pio-pos c) (sc-pio-len c))
             (if (> (sc-sec-left c) 0)
                 (let ((bs (if (= (sc-kind c) 0) 2048 512)))
                   (declare (type u32 bs))
                   (sata-read-media c (* (sc-lba-next c) bs) bs)
                   (setf (sc-lba-next c) (+ (sc-lba-next c) 1)
                         (sc-sec-left c) (- (sc-sec-left c) 1)
                         (sc-pio-pos c) 0 (sc-pio-len c) bs)
                   (sata-raise c))
                 (setf (sc-status c) (logior +ata-sr-drdy+ +ata-sr-dsc+)
                       (sc-seccnt c) 3)))
           w)
         0))
    (#x04 (sc-err c))
    (#x08 (sc-seccnt c))
    (#x0C (sc-lba-lo c))
    (#x10 (sc-lba-mid c))
    (#x14 (sc-lba-hi c))
    (#x18 (sc-dev c))
    (#x1C (pci-lower-irq (sc-irq-line c)) (sc-status c))
    (#x20 (sc-status c))
    (#x24 (sc-bm-cmd c))
    (#x28 (sc-bm-stat c))
    (#x2C (sc-bm-prdt c))
    (#x40 (if (>= (sata-fd c) 0) #x00000113 #x00000000)) ; SStatus: Gen1 link up when image attached
    (#x44 (sc-serror c))
    (#x48 (sc-scontrol c))
    (t 0)))

(defun sata-ch-write-le32 (c off v)
  (declare (type sata-ch c) (type u32 off v))
  (case off
    (#x00 ; PIO data write (ATAPI CDB)
     (when (and (= (sc-atapi-pkt c) 1) (< (sc-pio-pos c) 12))
       (let ((p (sc-pio-pos c)))
         (declare (type u32 p))
         (setf (aref (sc-buf c) p) (wrap 8 v)
               (aref (sc-buf c) (+ p 1)) (wrap 8 (ash v -8))
               (sc-pio-pos c) (+ p 2))
         (when (>= (sc-pio-pos c) 12)
           (setf (sc-atapi-pkt c) 0)
           (sata-exec-atapi-cdb c)))))
    (#x04 (setf (sc-feat c) (wrap 8 v)))
    (#x08 (setf (sc-seccnt c) (wrap 8 v)))
    (#x0C (setf (sc-lba-lo c) (wrap 8 v)))
    (#x10 (setf (sc-lba-mid c) (wrap 8 v)))
    (#x14 (setf (sc-lba-hi c) (wrap 8 v)))
    (#x18 (setf (sc-dev c) (wrap 8 v)))
    (#x1C (sata-exec-cmd c (wrap 8 v)))
    (#x20 (let ((was-rst (logand (sc-devctl c) 4)))
            (declare (type u32 was-rst))
            (setf (sc-devctl c) (wrap 8 v))
            (when (and (/= was-rst 0) (= (logand v 4) 0)) (sata-ch-reset c))))
    (#x24 (setf (sc-bm-cmd c) (logand v #x09)))
    (#x28 (setf (sc-bm-stat c) (logand (sc-bm-stat c) (lognot (logand v #x06)))))
    (#x2C (setf (sc-bm-prdt c) (logand v #xFFFFFFFC)))
    (#x44 (setf (sc-serror c) (logand (sc-serror c) (lognot v))))
    (#x48 (setf (sc-scontrol c) v)
          (when (= (logand v #x0F) 1) (sata-ch-reset c)))
    (t nil))
  nil)

(defun sata-ch-read (c off bytes)
  (declare (type sata-ch c) (type u64 off) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #xFF)))
         (be-w (bswap 32 (sata-ch-read-le32 c (logand o #xFC)))))
    (declare (type u32 o be-w))
    (case bytes
      (4 be-w)
      (2 (wrap 16 (ash be-w (- (* 8 (- 2 (logand o 2)))))))
      (t (wrap 8  (ash be-w (- (* 8 (- 3 (logand o 3))))))))))

(defun sata-ch-write (c off bytes v)
  (declare (type sata-ch c) (type u64 off v) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #xFF)))
         (reg (logand o #xFC))
         (le-v (cond
                 ((or (= reg #x24) (= reg #x2C) (= reg #x48))
                  (mmio-le32-merge (sata-ch-read-le32 c reg) o bytes v))
                 (t
                  (mmio-le32-w1c o bytes v)))))
    (declare (type u32 o reg le-v))
    (sata-ch-write-le32 c reg le-v))
  nil)

(defun sata-odd-read  (off bytes)   (declare (type u64 off) (type u32 bytes)) (sata-ch-read *sata-odd* off bytes))
(defun sata-odd-write (off bytes v) (declare (type u64 off v) (type u32 bytes)) (sata-ch-write *sata-odd* off bytes v))
(defun sata-hdd-read  (off bytes)   (declare (type u64 off) (type u32 bytes)) (sata-ch-read *sata-hdd* off bytes))
(defun sata-hdd-write (off bytes v) (declare (type u64 off v) (type u32 bytes)) (sata-ch-write *sata-hdd* off bytes v))

(defun sata-attach (c path-arg)
  (declare (type sata-ch c) (type u32 path-arg))
  (let* ((name (stage-alloc 4096))
         (len (if (= name 0) -1 (host-arg path-arg name 4000)))
         (fd (if (< len 0) -1 (host-file-open name (wrap 32 len)))))
    (declare (type u32 name) (type s32 len fd))
    (when (< fd 0)
      (if (= (sc-kind c) 1)
          (say 0 "x360: sata: cannot open --hdd")
          (say 0 "x360: sata: cannot open --odd"))
      (return-from sata-attach fmt-e-io))
    (let ((sz (host-file-size (wrap 32 fd))))
      (declare (type s64 sz))
      (setf (aref *sata-fds* (sc-kind c)) fd
            (sc-bytes c) (if (> sz 0) (wrap 64 sz) 0))
      (if (= (sc-kind c) 1)
          (say 1 "x360: sata: attached --hdd (" (udec (sc-bytes c)) " bytes)")
          (say 1 "x360: sata: attached --odd (" (udec (sc-bytes c)) " bytes)"))))
  0)

(defun sata-attach-hdd (path-arg) (declare (type u32 path-arg)) (sata-attach *sata-hdd* path-arg))
(defun sata-attach-odd (path-arg) (declare (type u32 path-arg)) (sata-attach *sata-odd* path-arg))

(defun say-sata ()
  (say 1 "x360: sata: odd-cmds=" (udec (sc-cmds *sata-odd*)) " odd-dma=" (udec (sc-dma-bytes *sata-odd*))
       " hdd-cmds=" (udec (sc-cmds *sata-hdd*)) " hdd-dma=" (udec (sc-dma-bytes *sata-hdd*)))
  nil)
