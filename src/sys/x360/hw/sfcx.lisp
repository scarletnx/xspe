;;;; sfcx.lisp - Xbox 360 Secure Flash Controller (SFCX) and NAND flash (16/64/256/512 MiB).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mapped at PCI BAR0 0xEA00C000 (4 KiB, little-endian 32-bit registers) and BAR1 0xC8000000
;;;; (memory-mapped linear read-only NAND flash window, up to 64 MiB) ([FREE60]; DMA & ECC
;;;; details *(unverified: from [XENON-EMU])*):
;;;;
;;;;   +0x00  SFCX_CONFIG        geometry, write-protect, DMA/INT enable (revision-dependent reset)
;;;;   +0x04  SFCX_STATUS        bit 0 BUSY, bit 2 INT (W1C), bits 11:8 ECC status, bit 12 bad block
;;;;   +0x08  SFCX_COMMAND       0x00 PAGE_BUF_TO_REG, 0x01 REG_TO_PAGE_BUF, 0x02 LOG_PAGE_TO_BUF,
;;;;                             0x03 PHY_PAGE_TO_BUF, 0x04 WRITE_PAGE_TO_PHY, 0x05 BLOCK_ERASE,
;;;;                             0x06 DMA_LOG_TO_RAM, 0x07 DMA_PHY_TO_RAM, 0x08 DMA_RAM_TO_PHY,
;;;;                             0x55 UNLOCK_CMD_0, 0xAA UNLOCK_CMD_1
;;;;   +0x0C  SFCX_ADDRESS       page buffer byte offset (0..0x20F, auto-increments by 4 on DATA)
;;;;   +0x10  SFCX_DATA          32-bit window into 528-byte internal page buffer (512 data + 16 spare)
;;;;   +0x14  SFCX_LOGICAL       logical page/block address
;;;;   +0x18  SFCX_PHYSICAL      physical page address
;;;;   +0x1C  SFCX_DATAPHYSADDR  GDDR3 physical address for DMA page payload (512 B)
;;;;   +0x20  SFCX_SPAREPHYSADDR GDDR3 physical address for DMA spare/ECC (16 B)
;;;;
;;;; Backing storage: host file handle opened via --nand FILE (supports both raw 528-byte-page
;;;; dumps with ECC spare bytes and stripped 512-byte-page images), with on-the-fly 26-bit
;;;; Xbox 360 NAND Hamming ECC calculation when reading stripped images.

(in-package :sys.x360.hw)

;; SFCX command codes ([FREE60])
(defconstant +sfcx-cmd-buf-to-reg+   #x00)
(defconstant +sfcx-cmd-reg-to-buf+   #x01)
(defconstant +sfcx-cmd-log-to-buf+   #x02)
(defconstant +sfcx-cmd-phy-to-buf+   #x03)
(defconstant +sfcx-cmd-buf-to-phy+   #x04)
(defconstant +sfcx-cmd-block-erase+  #x05)
(defconstant +sfcx-cmd-dma-log-ram+  #x06)
(defconstant +sfcx-cmd-dma-phy-ram+  #x07)
(defconstant +sfcx-cmd-dma-ram-phy+  #x08)
(defconstant +sfcx-cmd-unlock-0+     #x55)
(defconstant +sfcx-cmd-unlock-1+     #xAA)

;; SFCX status flags
(defconstant +sfcx-stat-busy+        #x00000001)
(defconstant +sfcx-stat-int+         #x00000004)
(defconstant +sfcx-cfg-wp-en+        #x00000008)
(defconstant +sfcx-cfg-int-en+       #x00000010)
(defconstant +sfcx-cfg-dma-en+       #x00000020)

(defconstant +sfcx-page-data+        512)
(defconstant +sfcx-page-spare+       16)
(defconstant +sfcx-page-raw+         528)

(declaim (type (simple-array u8 (528)) *sfcx-pbuf* *sfcx-lin-buf*)
         (type (signed-byte 32) *nand-fd*)
         (type u32 *sfcx-config* *sfcx-status* *sfcx-addr* *sfcx-logical*
                   *sfcx-physical* *sfcx-dphys* *sfcx-mphys* *sfcx-unlock*
                   *sfcx-lin-pg*
                   *nand-loaded* *nand-has-spare* *nand-cb-off* *nand-cb-ver*
                   *nand-cd-off* *nand-ce-off* *nand-stage-buf*)
         (type u64 *nand-bytes* *sfcx-reads* *sfcx-dmas*))
(defparameter *sfcx-pbuf*      (make-array 528 :element-type 'u8 :initial-element #xFF))
(defparameter *sfcx-lin-buf*   (make-array 528 :element-type 'u8 :initial-element #xFF))
(defparameter *nand-fd*        -1)
(defparameter *sfcx-config*    0)
(defparameter *sfcx-status*    0)
(defparameter *sfcx-addr*      0)
(defparameter *sfcx-logical*   0)
(defparameter *sfcx-physical*  0)
(defparameter *sfcx-dphys*     0)
(defparameter *sfcx-mphys*     0)
(defparameter *sfcx-unlock*    0)
(defparameter *sfcx-lin-pg*    #xFFFFFFFF)
(defparameter *nand-loaded*    0)
(defparameter *nand-has-spare* 1)       ; 1: 528-byte raw pages, 0: 512-byte stripped pages
(defparameter *nand-bytes*     0)
(defparameter *nand-cb-off*    0)
(defparameter *nand-cb-ver*    0)
(defparameter *nand-cd-off*    0)
(defparameter *nand-ce-off*    0)
(defparameter *nand-stage-buf* 0)       ; 528-byte host-file-read staging buffer in flat mem
(defparameter *sfcx-reads*     0)
(defparameter *sfcx-dmas*      0)

(defun sfcx-default-config ()
  "Revision-dependent SFCX_CONFIG reset value ([FREE60]; *(unverified: from [XENON-EMU])*)."
  (cond
    ((= (hw-rev-has-emmc) 1)   #x00004A30) ; Corona 16 MiB / eMMC capable
    ((= (hw-rev-big-block) 1)  #x00020A70) ; Jasper 256/512 MiB big-block (128 KiB erase block)
    (t                         #x01198030))) ; Xenon/Zephyr/Falcon/Trinity 16 MiB small-block

(defun sfcx-reset ()
  (dotimes (i 528) (setf (aref *sfcx-pbuf* i) #xFF (aref *sfcx-lin-buf* i) #xFF))
  (setq *sfcx-config*   (sfcx-default-config)
        *sfcx-status*   0
        *sfcx-addr*     0
        *sfcx-logical*  0
        *sfcx-physical* 0
        *sfcx-dphys*    0
        *sfcx-mphys*    0
        *sfcx-unlock*   0
        *sfcx-lin-pg*   #xFFFFFFFF
        *nand-stage-buf* 0
        *sfcx-reads*    0
        *sfcx-dmas*     0)
  nil)

;;; ---- 26-bit Xbox 360 NAND Hamming ECC calculation -----------------------------------------

(defun sfcx-compute-ecc (buf)
  "Compute 26-bit Xbox 360 NAND ECC (polynomial 0x06954559 over 4198 bits) for BUF."
  (declare (type (simple-array u8 (528)) buf))
  (let ((val 0))
    (declare (type u32 val))
    (dotimes (bit-i 4198) ; 512 data + 12 spare bytes + 6 low bits of spare[12] = 0x1066 bits
      (let* ((bi (ash bit-i -3))
             (b  (logand (ash (aref buf bi) (- (logand bit-i 7))) 1)))
        (declare (type u32 bi b))
        (setq val (logxor val b))
        (when (= (logand val 1) 1)
          (setq val (logxor val #x06954559)))
        (setq val (ash val -1))))
    (logand (lognot val) #x03FFFFFF)))

(defun sfcx-read-page-into (page-idx dst)
  "Load physical NAND page PAGE-IDX into 528-byte buffer DST."
  (declare (type u32 page-idx) (type (simple-array u8 (528)) dst))
  (dotimes (i 528) (setf (aref dst i) #xFF))
  (when (and (= *nand-loaded* 1) (>= *nand-fd* 0))
    (when (= *nand-stage-buf* 0) (setq *nand-stage-buf* (stage-alloc 1024)))
    (when (/= *nand-stage-buf* 0)
      (let* ((stride (if (= *nand-has-spare* 1) +sfcx-page-raw+ +sfcx-page-data+))
             (foff (* (wrap 64 page-idx) stride)))
        (declare (type u32 stride) (type u64 foff))
        (when (< foff *nand-bytes*)
          (let ((n (host-file-read (wrap 32 *nand-fd*) foff *nand-stage-buf* stride)))
            (declare (type s64 n))
            (when (> n 0)
              (dotimes (i (min (wrap 32 n) stride))
                (setf (aref dst i) (mem-read 8 (wrap 32 (+ *nand-stage-buf* i)))))
              (when (= *nand-has-spare* 0)
                ;; Synthesize clean 16-byte spare metadata + 26-bit ECC packed LE as (ecc << 6)
                (dotimes (i 16) (setf (aref dst (+ 512 i)) 0))
                (setf (aref dst (+ 512 5)) #xFF) ; good-block marker
                (let ((ecc (sfcx-compute-ecc dst)))
                  (declare (type u32 ecc))
                  (setf (aref dst (+ 512 12)) (wrap 8 (ash ecc 6))
                        (aref dst (+ 512 13)) (wrap 8 (ash ecc -2))
                        (aref dst (+ 512 14)) (wrap 8 (ash ecc -10))
                        (aref dst (+ 512 15)) (wrap 8 (ash ecc -18)))))))))))
  (setq *sfcx-reads* (wrap 64 (+ *sfcx-reads* 1)))
  nil)

(defun sfcx-read-page-to-pbuf (page-idx)
  "Load physical NAND page PAGE-IDX into 528-byte *sfcx-pbuf*."
  (declare (type u32 page-idx))
  (sfcx-read-page-into page-idx *sfcx-pbuf*))

(defun sfcx-dma-to-ram (data-pa spare-pa)
  "DMA 512-byte data payload and 16-byte spare from *sfcx-pbuf* into GDDR3 RAM."
  (declare (type u32 data-pa spare-pa))
  (let ((dpa (logand data-pa #x1FFFFFFF))
        (spa (logand spare-pa #x1FFFFFFF)))
    (declare (type u32 dpa spa))
    (when (< (+ dpa 512) +ram-size+)
      (dotimes (i 512) (host-wmem-write8 (+ dpa i) (aref *sfcx-pbuf* i))))
    (when (and (/= spa 0) (< (+ spa 16) +ram-size+))
      (dotimes (i 16) (host-wmem-write8 (+ spa i) (aref *sfcx-pbuf* (+ 512 i)))))
    (setq *sfcx-dmas* (wrap 64 (+ *sfcx-dmas* 1))))
  nil)

(defun sfcx-exec-cmd (cmd)
  "Execute SFCX controller command CMD."
  (declare (type u32 cmd))
  (let ((c (logand cmd #xFF)))
    (declare (type u32 c))
    (case c
      (#x00 nil) ; PAGE_BUF_TO_REG (data ready via SFCX_DATA)
      (#x01 nil) ; REG_TO_PAGE_BUF
      (#x02 (sfcx-read-page-to-pbuf *sfcx-logical*))
      (#x03 (sfcx-read-page-to-pbuf *sfcx-physical*))
      (#x04 nil) ; WRITE_PAGE_TO_PHY (host NAND stays read-only)
      (#x05 nil) ; BLOCK_ERASE (host NAND stays read-only)
      (#x06 (sfcx-read-page-to-pbuf *sfcx-logical*)
            (sfcx-dma-to-ram *sfcx-dphys* *sfcx-mphys*))
      (#x07 (sfcx-read-page-to-pbuf *sfcx-physical*)
            (sfcx-dma-to-ram *sfcx-dphys* *sfcx-mphys*))
      (#x08 nil) ; DMA_RAM_TO_PHY
      (#x55 (setq *sfcx-unlock* 1))
      (#xAA (when (= *sfcx-unlock* 1) (setq *sfcx-unlock* 2)))
      (t nil))
    (setq *sfcx-status* (logior (logand *sfcx-status* (lognot +sfcx-stat-busy+)) +sfcx-stat-int+))
    (when (/= (logand *sfcx-config* +sfcx-cfg-int-en+) 0)
      (pci-raise-irq +sb-irq-sfcx+)))
  nil)

;;; ---- SFCX MMIO register definitions (0xEA00C000, 4 KiB) -----------------------------------

(defun sfcx-data-read ()
  (let* ((a (min (logand *sfcx-addr* #x3FC) 524))
         (w (logior (wrap 32 (aref *sfcx-pbuf* a))
                    (ash (wrap 32 (aref *sfcx-pbuf* (+ a 1))) 8)
                    (ash (wrap 32 (aref *sfcx-pbuf* (+ a 2))) 16)
                    (ash (wrap 32 (aref *sfcx-pbuf* (+ a 3))) 24))))
    (declare (type u32 a w))
    (setq *sfcx-addr* (if (< (+ a 4) +sfcx-page-raw+) (+ a 4) 0))
    w))

(defun sfcx-data-write (v)
  (declare (type u32 v))
  (let ((a (min (logand *sfcx-addr* #x3FC) 524)))
    (declare (type u32 a))
    (setf (aref *sfcx-pbuf* a)       (wrap 8 v)
          (aref *sfcx-pbuf* (+ a 1)) (wrap 8 (ash v -8))
          (aref *sfcx-pbuf* (+ a 2)) (wrap 8 (ash v -16))
          (aref *sfcx-pbuf* (+ a 3)) (wrap 8 (ash v -24)))
    (setq *sfcx-addr* (if (< (+ a 4) +sfcx-page-raw+) (+ a 4) 0)))
  nil)

(defdevice x360-sfcx :size #x1000 :width 32 :order :le)
(defdevreg x360-sfcx config   #x00 :place *sfcx-config*)
(defdevreg x360-sfcx status   #x04 :place *sfcx-status*
  :write ((setq *sfcx-status* (logand old (lognot v)))
          (when (= (logand *sfcx-status* +sfcx-stat-int+) 0)
            (pci-lower-irq +sb-irq-sfcx+))))
(defdevreg x360-sfcx command  #x08 :access :wo :write ((sfcx-exec-cmd v)))
(defdevreg x360-sfcx address  #x0C :place *sfcx-addr*)
(defdevreg x360-sfcx data     #x10 :read (sfcx-data-read) :read-acts t :write ((sfcx-data-write v)))
(defdevreg x360-sfcx logical  #x14 :place *sfcx-logical*)
(defdevreg x360-sfcx physical #x18 :place *sfcx-physical*)
(defdevreg x360-sfcx dphys    #x1C :place *sfcx-dphys*)
(defdevreg x360-sfcx mphys    #x20 :place *sfcx-mphys*)

(define-device-access x360-sfcx :read sfcx-r32 :write sfcx-w32 :reset sfcx-regs-reset)

(defun sfcx-mmio-read (off bytes)
  (declare (type u64 off) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #xFFF)))
         (be-w (bswap 32 (sfcx-r32 (logand o #xFFC)))))
    (declare (type u32 o be-w))
    (case bytes
      (4 be-w)
      (2 (wrap 16 (ash be-w (- (* 8 (- 2 (logand o 2)))))))
      (t (wrap 8  (ash be-w (- (* 8 (- 3 (logand o 3))))))))))

(defun sfcx-mmio-write (off bytes v)
  (declare (type u64 off v) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #xFFF)))
         (reg (logand o #xFFC))
         (le-v (if (or (= reg #x04) (= reg #x08) (= reg #x10))
                   (mmio-le32-w1c o bytes v)
                   (mmio-le32-merge (sfcx-r32 reg) o bytes v))))
    (declare (type u32 o reg le-v))
    (sfcx-w32 reg le-v))
  nil)

;;; ---- Memory-mapped linear NAND window (0xC8000000 .. 0xCBFFFFFF) --------------------------

(defun sfcx-flash-byte (off)
  "Read linear logical byte OFF from NAND flash via dedicated linear cache without clobbering *sfcx-pbuf*."
  (declare (type u32 off))
  (let ((pg (ash off -9))
        (in-pg (logand off #x1FF)))
    (declare (type u32 pg in-pg))
    (when (/= pg *sfcx-lin-pg*)
      (sfcx-read-page-into pg *sfcx-lin-buf*)
      (setq *sfcx-lin-pg* pg))
    (aref *sfcx-lin-buf* in-pg)))

(defun sfcx-flash-read (off bytes)
  (declare (type u64 off) (type u32 bytes))
  (let ((o (wrap 32 (logand off #x3FFFFFF)))
        (v 0))
    (declare (type u32 o) (type u64 v))
    (dotimes (k bytes v)
      (setq v (logior (ash v 8) (sfcx-flash-byte (+ o k)))))))

(defun sfcx-flash-write (off bytes v)
  "0xC8000000 flash aperture is read-only; writes are ignored."
  (declare (type u64 off v) (type u32 bytes) (ignore off bytes v))
  nil)

;;; ---- Host NAND image loader & bootloader chain header inspection (1BL/CB/CD/CE) -----------

(defun sfcx-be16 (buf off)
  (declare (type (simple-array u8 (528)) buf) (type u32 off))
  (logior (ash (aref buf off) 8) (aref buf (+ off 1))))

(defun sfcx-be32 (buf off)
  (declare (type (simple-array u8 (528)) buf) (type u32 off))
  (logior (ash (aref buf off) 24) (ash (aref buf (+ off 1)) 16)
          (ash (aref buf (+ off 2)) 8) (aref buf (+ off 3))))

(defun sfcx-load-nand (path-arg)
  "Open host NAND flash image from CLI argument PATH-ARG and parse flash bootloader header."
  (declare (type u32 path-arg))
  (let* ((name (stage-alloc 4096))
         (len (host-arg path-arg name 4000))
         (fd (if (< len 0) -1 (host-file-open name (wrap 32 len)))))
    (declare (type u32 name) (type s32 len fd))
    (when (< fd 0)
      (say 0 "x360: sfcx: cannot open --nand image")
      (return-from sfcx-load-nand fmt-e-io))
    (let ((sz (host-file-size (wrap 32 fd))))
      (declare (type s64 sz))
      (when (<= sz 0)
        (host-file-close (wrap 32 fd))
        (say 0 "x360: sfcx: empty --nand image")
        (return-from sfcx-load-nand fmt-e-format))
      (setq *nand-fd* fd
            *nand-bytes* (wrap 64 sz)
            *nand-loaded* 1
            *sfcx-lin-pg* #xFFFFFFFF
            ;; Raw dumps are multiples of 528 bytes (e.g. 17301504 for 16 MiB); stripped dumps of 512
            *nand-has-spare* (if (= (mod *nand-bytes* +sfcx-page-raw+) 0) 1 0)
            *nand-cb-off* 0 *nand-cb-ver* 0 *nand-cd-off* 0 *nand-ce-off* 0)
      ;; Inspect page 0 Xbox 360 flash header (magic 0xFF4F, CB offset at +0x08, CF at +0x0C)
      (sfcx-read-page-to-pbuf 0)
      (let ((magic (sfcx-be16 *sfcx-pbuf* 0))
            (cb-off (sfcx-be32 *sfcx-pbuf* 8)))
        (declare (type u16 magic) (type u32 cb-off))
        (when (= magic #xFF4F)
          (setq *nand-cb-off* cb-off)
          ;; Read CB header at cb-off (magic "CB" = 0x4342, build at +2, size at +12)
          (when (and (> cb-off 0) (< cb-off #x400000))
            (sfcx-read-page-to-pbuf (ash cb-off -9))
            (let* ((in (logand cb-off #x1FF))
                   (cb-mag (if (<= (+ in 16) 512) (sfcx-be16 *sfcx-pbuf* in) 0)))
              (declare (type u32 in) (type u16 cb-mag))
              (when (= cb-mag #x4342) ; "CB"
                (setq *nand-cb-ver* (sfcx-be16 *sfcx-pbuf* (+ in 2))
                      *nand-cd-off* (+ cb-off (sfcx-be32 *sfcx-pbuf* (+ in 12)))))))))
      (say 1 "x360: sfcx: nand " (udec *nand-bytes*) " bytes (spare=" (udec *nand-has-spare*)
           ", cb-off=" (hex *nand-cb-off* 8) ", cb-ver=" (udec *nand-cb-ver*) ")")))
  0)

(defun say-sfcx ()
  (say 1 "x360: sfcx: cfg=" (hex *sfcx-config* 8) " stat=" (hex *sfcx-status* 8)
       " reads=" (udec *sfcx-reads*) " dmas=" (udec *sfcx-dmas*)
       " nand=" (udec *nand-loaded*) " cb=" (udec *nand-cb-ver*))
  nil)
