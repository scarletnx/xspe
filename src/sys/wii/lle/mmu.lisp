;;;; mmu.lisp - Starlet's (ARM926EJ-S) MMU: its page table in the Arm format of src/isa/arm/a32/short.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; While SCTLR.M is set (UNVERIFIED live) an address goes through the table at TTBR0, behind a TLB of 64 small pages
;;;; that a write of SCTLR, TTBR0, DACR or c8 empties (ARM-CP15-WRITTEN). A fault records FSR and FAR and raises the
;;;; Data or the Prefetch abort. The descriptors are words of the CPU's own byte order, big-endian here: [MINI]
;;;; memory.c map_section writes them with plain stores, into a table in the SRAM's mirror (mini.ld pagetable,
;;;; FFFE4000h).

(in-package :sys.wii.lle)

(defun starlet-mmu-fault (va access level reason domain)
  "Starlet's MMU fault: FSR (the domain, 0 where the first level has none, and the status), FAR and the abort; -> -1"
  (declare (type u64 va) (type u8 access level reason) (type u32 domain))
  (let ((fsr (logior (ash domain 4) (arm-short-status level reason))))
    (declare (type u32 fsr))
    (setf (aref (arm-cp15 *starlet*) +cp15-far+) (wrap 32 va))
    (if (= access +pt-exec+)
        (setf (aref (arm-cp15 *starlet*) +cp15-ifsr+) fsr
              (arm-exc *starlet*) +exc-breakpoint+)
        (setf (aref (arm-cp15 *starlet*) +cp15-dfsr+) fsr
              (arm-exc *starlet*) +exc-alignment+)))
  (setq *starlet-mmu-faults* (+ *starlet-mmu-faults* 1))
  #xFFFFFFFFFFFFFFFF)

(defpt starlet-mmu :format arm-short-v5 :storage (:bus starlet-phys 32) :form :fine :tlb-bits 6
  :root (logand (aref (arm-cp15 *starlet*) +cp15-ttbr0+) #xFFFFC000)
  :env ((dacr (aref (arm-cp15 *starlet*) +cp15-dacr+)))
  :fault starlet-mmu-fault :fault-fields (dom))

(defun starlet-tlb-flush ()
  (pt-invalidate starlet-mmu)
  nil)

(defun starlet-mmu-translate (va fetch-p)
  "Starlet's address VA -> the physical address, or -1 after a fault"
  (declare (type u32 va) (type u8 fetch-p))
  (if (= (logand (aref (arm-cp15 *starlet*) +cp15-control+) 1) 0)
      va
      (sext 64 (pt-translate starlet-mmu va (if (= fetch-p 1) +pt-exec+ +pt-read+)))))
