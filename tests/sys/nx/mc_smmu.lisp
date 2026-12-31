;;;; mc_smmu.lisp - tests of T210 MC SMMU translation/faults, GPU/GPUB ASID, EMC MRR, and MC/EMC IRQs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies MC (GIC SPI 77 = IRQ 109, LIC bank 2 bit 13) and EMC (GIC SPI 78 = IRQ 110, LIC bank 2 bit 14)
;;;; routing in src/sys/nx/soc/soc.lisp (UNVERIFIED against live Switch boot).

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +mc+ #x70019000)
(defconstant +emc0+ #x7001E000)
(defconstant +gicd-ispendr3+ #x5004120C)
(defconstant +lic2-isr+ #x60004210)
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun test-gpu-asid ()
  (soc-reset)
  (w32 (+ +mc+ #xAA8) #xFFFFFFFF)
  (w32 (+ +mc+ #xAAC) #x00000001)
  (check "GPU_ASID bit 31 hardwired 0" (soc-read32 (+ +mc+ #xAA8)) #x7FFFFFFF)
  (check "GPUB_ASID bit 31 hardwired 1" (soc-read32 (+ +mc+ #xAAC)) #x80000001))

(defun test-smmu-and-mc-irq ()
  (soc-reset)
  ;; ASID 1 page directory at 8010_0000h, 4 KiB page table at 8011_0000h
  ;; PDE index 201h (VA 8040_0000h..807F_FFFFh): 4 MiB section -> PA 80C0_0000h
  (dev-dma-write32 (+ #x80100000 (* 4 #x201)) (logior #xE0000000 (ash #x80C00000 -12)))
  ;; PDE index 200h (VA 8000_0000h..803F_FFFFh): table at 8011_0000h (bit 28 set)
  (dev-dma-write32 (+ #x80100000 (* 4 #x200)) (logior #xF0000000 (ash #x80110000 -12)))
  ;; PTE index 3 (VA 8000_3000h): 4 KiB page -> PA 8023_4000h
  (dev-dma-write32 (+ #x80110000 (* 4 3)) (logior #xE0000000 (ash #x80234000 -12)))
  ;; Program ASID 1 PTB, enable MC_SMMU_DC_ASID (240h) bit 31 + ASID 1, enable SMMU
  (w32 (+ +mc+ #x1C) 1)
  (w32 (+ +mc+ #x20) (logior #xE0000000 (ash #x80100000 -12)))
  (w32 (+ +mc+ #x240) (logior #x80000000 1))
  (w32 (+ +mc+ #x10) 1)
  (check "SMMU 4 MiB section translation" (tmc-translate *mc* #x240 #x80401234) #x80C01234)
  (check "SMMU 4 KiB page translation" (tmc-translate *mc* #x240 #x80003050) #x80234050)
  ;; Enable MC_INTMASK bit 10 (INVALID_SMMU_PAGE) and trigger unmapped fault
  (w32 (+ +mc+ #x04) #x400)
  (check "SMMU unmapped fault returns VA" (tmc-translate *mc* #x240 #x80801234) #x80801234)
  (check "MC fault latches ERR_ADR, ERR_STATUS, INTSTATUS"
         (list (soc-read32 (+ +mc+ #x0C))
               (soc-read32 (+ +mc+ #x08))
               (soc-read32 (+ +mc+ #x00)))
         '(#x80801234 #x60000001 #x400))
  (soc-irqs)
  (check "MC fault asserts GIC SPI 77 and LIC bank 2 bit 13"
         (list (logbitp 13 (soc-read32 +gicd-ispendr3+))
               (logbitp 13 (aref *lic-isr* 2))
               (logbitp 13 (soc-read32 +lic2-isr+)))
         '(t t t))
  ;; W1C clear MC_INTSTATUS bit 10 and verify deassertion
  (w32 (+ +mc+ #x00) #x400)
  (soc-irqs)
  (check "MC W1C clears GIC SPI 77 and LIC bank 2 bit 13"
         (list (logbitp 13 (soc-read32 +gicd-ispendr3+))
               (logbitp 13 (aref *lic-isr* 2))
               (logbitp 13 (soc-read32 +lic2-isr+)))
         '(nil nil nil)))

;; the TLB: display (240h) of ASID 1, SDMMC1 (A94h) of ASID 2. Directories at 8010_0000h and 8012_0000h, tables at
;; 8011_0000h and 8013_0000h, the page at 8000_3000h
(defconstant +pte1+ (+ #x80110000 (* 4 3)))
(defconstant +pte2+ (+ #x80130000 (* 4 3)))
(defun smmu-entry (pa &optional (rights #xE0000000)) (logior rights (ash pa -12)))
(defun dc-at (&optional (va #x80003050) (dir +tmc-dir-read+)) (tmc-translate-checked *mc* #x240 va dir))
(defun sd-at (&optional (va #x80003050) (dir +tmc-dir-read+)) (tmc-translate-checked *mc* #xA94 va dir))
(defun set-ptb (asid v) (w32 (+ +mc+ #x1C) asid) (w32 (+ +mc+ #x20) v))
(defun tlb-tables ()
  (soc-reset)
  (dolist (pa '(#x80100000 #x80110000 #x80120000 #x80130000)) (dotimes (i 1024) (dev-dma-write32 (+ pa (* 4 i)) 0)))
  (dev-dma-write32 (+ #x80100000 (* 4 #x200)) (smmu-entry #x80110000 #xF0000000))
  (dev-dma-write32 (+ #x80120000 (* 4 #x200)) (smmu-entry #x80130000 #xF0000000))
  (dev-dma-write32 +pte1+ (smmu-entry #x80234000))
  (dev-dma-write32 +pte2+ (smmu-entry #x80334000))
  (set-ptb 1 (smmu-entry #x80100000))
  (set-ptb 2 (smmu-entry #x80120000))
  (w32 (+ +mc+ #x240) #x80000001)
  (w32 (+ +mc+ #xA94) #x80000002)
  (w32 (+ +mc+ #x10) 1))

(defun test-smmu-tlb ()
  (dolist (reg '(#x30 #x34 #x9B8))
    (tlb-tables)
    (dc-at)
    (dev-dma-write32 +pte1+ (smmu-entry #x80235000))
    (check (format nil "SMMU TLB: a page changed in memory is the old one until a write of ~3,'0Xh" reg)
           (list (dc-at) (progn (w32 (+ +mc+ reg) 0) (dc-at)))
           '(#x80234050 #x80235050)))
  ;; what is not kept is walked each time
  (tlb-tables)
  (dev-dma-write32 +pte1+ 0)
  (check "SMMU TLB: a fault is not kept"
         (list (dc-at) (progn (dev-dma-write32 +pte1+ (smmu-entry #x80234000)) (dc-at)))
         (list +tmc-fault+ #x80234050))
  (tlb-tables)
  (check "SMMU TLB: each ASID its own page" (list (dc-at) (sd-at) (dc-at) (sd-at))
         '(#x80234050 #x80334050 #x80234050 #x80334050))
  (check "SMMU TLB: the client's ASID register needs no flush"
         (list (progn (w32 (+ +mc+ #x240) #x80000002) (dc-at)) (progn (w32 (+ +mc+ #x240) #x80000001) (dc-at)))
         '(#x80334050 #x80234050))
  (check "SMMU TLB: SMMU_PTB_DATA needs no flush"
         (list (progn (set-ptb 1 (smmu-entry #x80120000)) (dc-at)) (progn (set-ptb 1 0) (dc-at)))
         (list #x80334050 +tmc-fault+))
  ;; pages with the same place in the TLB: 256 pages apart, and 4 GiB apart (another byte of the ASID register)
  (tlb-tables)
  (dev-dma-write32 (+ +pte1+ (* 4 256)) (smmu-entry #x80236000))
  (dev-dma-write32 #x80100000 (smmu-entry #x80110000 #xF0000000))
  (w32 (+ +mc+ #x240) #x80000101)
  (check "SMMU TLB: pages of one place" (list (dc-at) (dc-at #x80103050) (dc-at) (dc-at #x100103050) (dc-at #x100003050))
         '(#x80234050 #x80236050 #x80234050 #x80236050 #x80234050))
  ;; the rights: those of the directory's entry and of the table's
  (tlb-tables)
  (dev-dma-write32 +pte1+ (smmu-entry #x80234000 #x80000000))
  (check "SMMU TLB: a page kept for reads refuses a write, and is read on"
         (list (dc-at) (dc-at #x80003050 +tmc-dir-write+) (soc-read32 (+ +mc+ #x08)) (dc-at))
         (list #x80234050 +tmc-fault+ #x68010001 #x80234050))
  (tlb-tables)
  (dev-dma-write32 (+ #x80100000 (* 4 #x200)) (smmu-entry #x80110000 #x50000000))
  (check "SMMU TLB: a page kept without a check, its directory's entry for writes only"
         (list (dc-at #x80003050 +tmc-dir-compat+) (dc-at) (dc-at #x80003050 +tmc-dir-write+))
         (list #x80234050 +tmc-fault+ #x80234050))
  ;; a 4 MiB page, 4 KiB at a time
  (tlb-tables)
  (dev-dma-write32 (+ #x80100000 (* 4 #x201)) (smmu-entry #x80C00000))
  (check "SMMU TLB: a 4 MiB page, walked and kept"
         (list (dc-at #x80401234) (dc-at #x807FFFFC) (dc-at #x80401238) (dc-at #x807FF000))
         '(#x80C01234 #x80FFFFFC #x80C01238 #x80FFF000))
  ;; the reset, and a state that is loaded over the run
  (dolist (of (list (list "the reset" #'tlb-tables) (list "a load of a state" #'soc-state-forget)))
    (tlb-tables)
    (dc-at)
    (dev-dma-write32 +pte1+ (smmu-entry #x80235000))
    (funcall (second of))
    (dev-dma-write32 +pte1+ (smmu-entry #x80236000))
    (check (format nil "SMMU TLB: nothing is kept over ~A" (first of)) (dc-at) #x80236050))
  (check "SMMU TLB: in no save state" (and (member 'dev.soc.tegra::*tmc-tlb-tag* core:*ctil-state-run*) t) t)
  ;; the count of the flushes comes round to a number that an entry still has
  (tlb-tables)
  (setf (aref dev.soc.tegra::*tmc-tlb-gens* 0) 1)
  (dc-at)
  (dev-dma-write32 +pte1+ (smmu-entry #x80235000))
  (setf (aref dev.soc.tegra::*tmc-tlb-gens* 0) #xFFFFFFFF)
  (w32 (+ +mc+ #x30) 0)
  (check "SMMU TLB: 2^32 flushes later" (dc-at) #x80235050))

(defun test-emc-mrr-and-irq ()
  (soc-reset)
  (w32 (+ +emc0+ #xEC) (ash 5 16))
  (check "EMC MRR MR5" (logand (soc-read32 (+ +emc0+ #xEC)) #xFFFF) #x01)
  (w32 (+ +emc0+ #xEC) (ash 6 16))
  (check "EMC MRR MR6" (logand (soc-read32 (+ +emc0+ #xEC)) #xFFFF) #x05)
  (w32 (+ +emc0+ #xEC) (ash 8 16))
  (check "EMC MRR MR8" (logand (soc-read32 (+ +emc0+ #xEC)) #xFFFF) #x10)
  ;; Latch EMC0 INTSTATUS bit 4 and enable INTMASK bit 4
  (setf (dev-reg *emc0* #x00) #x10)
  (w32 (+ +emc0+ #x04) #x10)
  (soc-irqs)
  (check "EMC IRQ asserts GIC SPI 78 and LIC bank 2 bit 14"
         (list (logbitp 14 (soc-read32 +gicd-ispendr3+))
               (logbitp 14 (aref *lic-isr* 2))
               (logbitp 14 (soc-read32 +lic2-isr+)))
         '(t t t))
  ;; W1C clear EMC0 INTSTATUS bit 4 and verify deassertion
  (w32 (+ +emc0+ #x00) #x10)
  (soc-irqs)
  (check "EMC W1C clears GIC SPI 78 and LIC bank 2 bit 14"
         (list (logbitp 14 (soc-read32 +gicd-ispendr3+))
               (logbitp 14 (aref *lic-isr* 2))
               (logbitp 14 (soc-read32 +lic2-isr+)))
         '(nil nil nil)))

(test-gpu-asid)
(test-smmu-and-mc-irq)
(test-smmu-tlb)
(test-emc-mrr-and-irq)
(format t "nx_mc_smmu: all passed~%")
