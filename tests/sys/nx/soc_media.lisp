;;;; soc_media.lisp - tests of the T210 Falcon media MMIO windows (VIC, NVJPG, NVDEC, NVENC).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Falcons' host interface is src/dev/soc/tegra/falcon.lisp; the engines' windows, and their DMA addresses
;;;; through the MC's SMMU, are the board's (UNVERIFIED live boot). The transfer's registers and order are
;;;; [LINUXFALCON]'s; the expected bytes are those the test puts in memory.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun check-engine (name base tag)
  (w32 (+ base #x1040) (logior #xA0000000 tag))
  (w32 (+ base #x1044) (logior #xB0000000 tag))
  (w32 (+ base #x1048) (logior #xC0000000 tag))
  (check (format nil "~A MAILBOX0/1 and ITFEN RW" name)
         (list (soc-read32 (+ base #x1040))
               (soc-read32 (+ base #x1044))
               (soc-read32 (+ base #x1048)))
         (list (logior #xA0000000 tag)
               (logior #xB0000000 tag)
               (logior #xC0000000 tag)))
  (w32 (+ base #x1000) #x5A)
  (w32 (+ base #x1004) #x0A)
  (w32 (+ base #x1010) #xF0)
  (w32 (+ base #x1014) #x30)
  (check (format nil "~A IRQSTAT/IRQMASK set and clear" name)
         (list (soc-read32 (+ base #x1008))
               (soc-read32 (+ base #x1018)))
         '(#x50 #xC0))
  (w32 (+ base #x1104) (logior #x12340000 tag))
  (w32 (+ base #x110C) #x1)
  (w32 (+ base #x1100) #x2)
  (check (format nil "~A BOOTVEC/DMACTL, CPUCTL start->halted, IDLESTATE, HWCFG" name)
         (list (soc-read32 (+ base #x1104))
               (soc-read32 (+ base #x110C))
               (soc-read32 (+ base #x1100))
               (soc-read32 (+ base #x104C))
               (soc-read32 (+ base #x1108)))
         (list (logior #x12340000 tag) #x1 #x10 0 #x00000404))
  (w32 (+ base #x1200) #xDEADBEEF)
  (check (format nil "~A unmodeled offset reads 0" name)
         (soc-read32 (+ base #x1200))
         0))

(defun test-media-windows ()
  (soc-reset)
  (check-engine "VIC" #x54340000 1)
  (check-engine "NVJPG" #x54380000 2)
  (check-engine "NVDEC" #x54480000 3)
  (check-engine "NVENC" #x544C0000 4)
  (check "media windows are distinct across engines"
         (list (soc-read32 #x54341040)
               (soc-read32 #x54381040)
               (soc-read32 #x54481040)
               (soc-read32 #x544C1040))
         '(#xA0000001 #xA0000002 #xA0000003 #xA0000004))
  (check "media windows produce 0 unmapped accesses" *soc-unmapped* 0)
  (soc-reset)
  (check "soc-reset clears media registers"
         (list (soc-read32 #x54341040)
               (soc-read32 #x54381008)
               (soc-read32 #x54481018)
               (soc-read32 #x544C1100))
         '(0 0 0 0)))

;;; ---- the DMA into IMEM and DMEM -----------------------------------------------------------------------

(defun put-block (pa tag)
  "256 bytes at physical PA: byte I is (I xor TAG)"
  (dotimes (i 256) (dev-dma-write8 (+ pa i) (logxor i tag))))

(defun block-p (mem at tag)
  "true when the 256 bytes of MEM from AT are PUT-BLOCK's"
  (loop for i below 256 always (= (aref mem (+ at i)) (logxor i tag))))

(defun transfer (base ext off to cmd)
  "a driver's copy of 256 bytes: from EXT + OFF to TO, CMD's bit 4 for IMEM -> DMATRFCMD's IDLE"
  (w32 (+ base #x1110) (ash ext -8))
  (w32 (+ base #x1114) to)
  (w32 (+ base #x111C) off)
  (w32 (+ base #x1118) cmd)
  (logand (soc-read32 (+ base #x1118)) 2))

(defun test-media-dma ()
  (soc-reset)
  (put-block #x80040100 #x5A)
  (put-block #x80234000 #xC3)
  (put-block #x80003000 #x99)
  (check "VIC DMATRFCMD: idle before a transfer" (logand (soc-read32 #x54341118) 2) 2)
  (check "VIC 256 bytes into IMEM at 200h, idle after"
         (list (transfer #x54340000 #x80040000 #x100 #x200 #x610) (block-p (tfalcon-imem *vic*) #x200 #x5A)
               (aref (tfalcon-imem *vic*) #x1FF) (aref (tfalcon-imem *vic*) #x300))
         '(2 t 0 0))
  (check "VIC DMEM untouched by IMEM's transfer" (loop for i below #x4000 always (= (aref (tfalcon-dmem *vic*) i) 0)) t)
  (check "VIC 256 bytes into DMEM at 0"
         (list (transfer #x54340000 #x80040000 #x100 0 #x600) (block-p (tfalcon-dmem *vic*) 0 #x5A)
               (aref (tfalcon-imem *vic*) 1))
         '(2 t 0))
  (check "the other engines' IMEM is their own" (aref (tfalcon-imem *nvdec*) #x201) 0)
  ;; the SMMU: ASID 5's directory at 8010_0000h, its entry 200h a table at 8010_1000h whose entry 3 maps
  ;; 8000_3000h to 8023_4000h; VIC_ASID (284h) names ASID 5, NVDEC_ASID (AB4h) is clear
  (dev-dma-write32 (+ #x80100000 (* 4 #x200)) (logior #xF0000000 (ash #x80101000 -12)))
  (dev-dma-write32 (+ #x80101000 (* 4 3)) (logior #xE0000000 (ash #x80234000 -12)))
  (w32 #x7001901C 5)
  (w32 #x70019020 (logior #xE0000000 (ash #x80100000 -12)))
  (w32 #x70019284 (logior #x80000000 5))
  (w32 #x70019010 1)
  (check "VIC through its SMMU client: the bytes of the page it maps"
         (list (transfer #x54340000 #x80003000 0 #x400 #x610) (block-p (tfalcon-imem *vic*) #x400 #xC3))
         '(2 t))
  (check "NVDEC, its ASID register clear: a physical address"
         (list (transfer #x54480000 #x80003000 0 #x400 #x610) (block-p (tfalcon-imem *nvdec*) #x400 #x99))
         '(2 t))
  ;; MC_ERR_STATUS: an SMMU fault (6 << 28) of client 6Ch (vicsrd, [LINUXFALCON]), MC_ERR_ADR the address
  (check "VIC at an address with no page: zeros, the MC's fault"
         (list (transfer #x54340000 #x80005000 0 #x400 #x610)
               (loop for i below 256 always (= (aref (tfalcon-imem *vic*) (+ #x400 i)) 0))
               (soc-read32 #x70019008) (soc-read32 #x7001900C))
         '(2 t #x6000006C #x80005000))
  ;; the same page from DMATRFFBOFFS 100h: the address asked for, not its page's
  (check "VIC at an offset in a page that is not there: the fault names base + offset"
         (list (transfer #x54340000 #x80005000 #x100 #x400 #x610) (soc-read32 #x70019008) (soc-read32 #x7001900C))
         '(2 #x6000006C #x80005100))
  ;; 256 bytes from 8000_3F80h: the second half is in the page 8000_4000h, which is not there
  (put-block #x80234F80 #x3C)
  (check "VIC across a page's end: the bytes before it, then zeros and a fault that names the next page"
         (list (transfer #x54340000 #x80003000 #xF80 #x500 #x600)
               (loop for i below 128 always (= (aref (tfalcon-dmem *vic*) (+ #x500 i)) (logxor i #x3C)))
               (loop for i from 128 below 256 always (= (aref (tfalcon-dmem *vic*) (+ #x500 i)) 0))
               (soc-read32 #x7001900C))
         '(2 t t #x80004000))
  (soc-reset)
  (check "soc-reset clears IMEM and DMEM" (list (aref (tfalcon-imem *vic*) #x201) (aref (tfalcon-dmem *vic*) 1)) '(0 0)))

(test-media-windows)
(test-media-dma)
(format t "nx_soc_media: all passed~%")
