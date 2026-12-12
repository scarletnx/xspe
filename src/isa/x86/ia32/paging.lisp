;;;; paging.lisp - IA-32's paging: 32-bit paging with 4 MiB pages, PAE paging, the access rights, #PF, a TLB.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The system level's translation of a linear address to a physical one
;;;; ([SDM3] Vol. 3A, chapter 5), for the machine's memory map to call on
;;;; every access (I386-XLATE):
;;;;
;;;; - CR0.PG clear: the physical address is the linear one.
;;;; - 32-bit paging (5.3, CR4.PAE clear): CR3's page directory, a PDE per
;;;;   4 MiB; a PDE with PS set and CR4.PSE set maps a 4 MiB page (Table
;;;;   5-4; its bits 20:13 are physical bits 39:32, which the machine's 4 GiB
;;;;   below its top does not reach: they must be 0 here *(a named gap: the
;;;;   PSE-36 bits are taken as 0)*), else it gives a page table (Table 5-5),
;;;;   whose PTE maps a 4 KiB page (Table 5-6).
;;;; - PAE paging (5.4, CR4.PAE set): the four PDPTEs, loaded from CR3 when
;;;;   CR3 is written or paging turned on (5.4.1; a PDPTE with reserved bits
;;;;   set is #GP(0) there), a PDE per 2 MiB (2 MiB pages with PS), a PTE per
;;;;   4 KiB; entries of 64 bits. XD (bit 63) is reserved unless IA32_EFER's
;;;;   NXE is set (a model with :lm, sys.lisp), and a set bit past MAXPHYADDR
;;;;   is #PF with RSVD (5.7).
;;;; - 4-level paging (5.5, IA32_EFER.LMA set: IA-32e mode): CR3's PML4, a
;;;;   PML4E per 512 GiB, a PDPTE per 1 GiB (no 1 GiB pages: qemu64 has not
;;;;   Page1GB), a PDE per 2 MiB, a PTE per 4 KiB, of the 48-bit linear
;;;;   address; a non-canonical address is #GP(0). 5-level paging (LA57) is
;;;;   not described: qemu64 has not CPUID.07H:ECX.LA57.
;;;; - No-execute (5.6.2): with NXE, a fetch from a page with XD set at some
;;;;   level is #PF with P and I/D (5.7).
;;;; - Access rights (5.6.1): a user-mode access (CPL 3, not a system access
;;;;   of sys.lisp's SYSACC) needs U/S set at every level, its write R/W set
;;;;   at every level; a supervisor-mode write to a page R/W clear at some
;;;;   level is allowed when CR0.WP is clear.
;;;; - #PF (5.7): CR2 the linear address, the error code P (0), W/R (1),
;;;;   U/S (2), RSVD (3).
;;;; - The accessed and dirty flags (5.8): A set in each entry the walk uses,
;;;;   D in the entry that maps the page on a write.
;;;; - The TLB (5.10): 256 entries by the linear page's low bits, each the
;;;;   translation and its rights; flushed whole by a write of CR3 or CR4, a
;;;;   change of CR0.PG or PE, one entry by INVLPG. A global page (PGE) is
;;;;   flushed too: the SDM allows a processor to flush it ("may"), which
;;;;   keeps this one simple *(this description's choice)*.
;;;;
;;;; The paging structures are read and written in physical memory through
;;;; I386-PHYS-READ32/64 and I386-PHYS-WRITE32, which the machine defines
;;;; again (its memory map); these are the wide space's.

(in-package :isa.i386)

(defconstant +no-phys+ #xFFFFFFFFFFFFFFFF)

;; the access's kind (I386-XLATE's ACC): bit 0 a write, bit 2 an instruction fetch
(defconstant +acc-write+ 1)
(defconstant +acc-fetch+ 4)

(declaim (notinline i386-phys-read32 i386-phys-read64 i386-phys-write32))
(defun i386-phys-read32 (pa) (declare (type u64 pa)) (wmem-read 32 pa :le))
(defun i386-phys-read64 (pa) (declare (type u64 pa)) (wmem-read 64 pa :le))
(defun i386-phys-write32 (pa v) (declare (type u64 pa) (type u32 v)) (wmem-write 32 pa v :le) nil)

;;; ---- the TLB ---------------------------------------------------------------------------------

(defconstant +tlb-size+ 256)
(declaim (type (simple-array u64 (256)) *tlb-tag* *tlb-frame*)
         (type (simple-array u8 (256)) *tlb-rights*)
         (type (simple-array u64 (4)) *pdpte*))
;; the tag: the linear page number + 1 (0: empty); the rights: bit 0 writable at every level, bit 1 user
;; at every level, bit 2 the page dirty already, bit 3 not executable (XD at some level, NXE set)
(defparameter *tlb-tag* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *tlb-frame* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *tlb-rights* (make-array 256 :element-type 'u8 :initial-element 0))
;; PAE's PDPTE registers (5.4.1)
(defparameter *pdpte* (make-array 4 :element-type 'u64 :initial-element 0))

;; the physical address's width, MAXPHYADDR: 36 bits for the IA-32 models *(this description's)*, 40 for
;; one with IA-32e mode (qemu64's CPUID.80000008H:EAX, sys.lisp); an entry's address bits below it, its
;; bits from it to 51 reserved (5.4.1, 5.5.4)
(defmacro pa-bits () (if (lm-model-p) 40 36))
(defmacro frame-mask () (- (ash 1 (pa-bits)) #x1000))
(defmacro rsvd-high () (- (ash 1 52) (ash 1 (pa-bits))))

(defun i386-tlb-flush (cpu)
  "every translation forgotten; with PAE paging on (not IA-32e), the PDPTEs loaded again from CR3"
  (declare (type i386 cpu))
  (dotimes (i +tlb-size+) (setf (aref *tlb-tag* i) 0))
  (when (and (logbitp 31 (i386-cr0 cpu)) (logbitp 5 (i386-cr4 cpu)) (not (lma-p cpu)))
    (let ((base (logand (i386-cr3 cpu) #xFFFFFFE0)))
      (declare (type u64 base))
      (dotimes (i 4)
        (let ((e (i386-phys-read64 (+ base (* 8 i)))))
          (declare (type u64 e))
          ;; a present PDPTE with a reserved bit set (2:1, 8:5, 63 and those past MAXPHYADDR) is #GP(0)
          (when (and (logbitp 0 e) (/= (logand e (logior #x80000000000001E6 (rsvd-high))) 0))
            (i386-raise cpu +v-gp+ 0))
          (setf (aref *pdpte* i) e)))))
  nil)

(defun i386-tlb-flush-page (cpu lin)
  "INVLPG: the translation of LIN's page forgotten"
  (declare (type i386 cpu) (type u64 lin) (ignorable cpu))
  (let ((i (logand (ash lin -12) (- +tlb-size+ 1))))
    (setf (aref *tlb-tag* i) 0))
  nil)

;;; ---- the walk ------------------------------------------------------------------------------

(defun i386-page-fault (cpu lin bits)
  (declare (type i386 cpu) (type u64 lin) (type u32 bits))
  (when (= (i386-fault cpu) 0)
    (setf (i386-cr2 cpu) lin)
    (i386-raise cpu +v-pf+ bits))
  +no-phys+)

;; in I386-WALK: entry E (at EA) checked and its rights joined to those above (the walk's locals RW, US,
;; NX, CODE, RSV): not present -> #PF; a reserved bit (RSV, and bit 63 without NXE) -> #PF with RSVD;
;; else its A flag set
(defmacro walk-entry (e ea)
  `(progn
     (unless (logbitp 0 ,e) (return-from i386-walk (i386-page-fault cpu lin code)))
     (when (/= (logand ,e rsv) 0) (return-from i386-walk (i386-page-fault cpu lin (logior code 9))))
     (setq rw (logand rw (ldb (byte 1 1) ,e)) us (logand us (ldb (byte 1 2) ,e))
           nx (logior nx (if nxe (ldb (byte 1 63) ,e) 0)))
     (unless (logbitp 5 ,e) (i386-phys-write32 ,ea (logior (wrap 32 ,e) #x20)))))

;; in I386-WALK: the leaf entry E at EA mapping the page: its D flag set on a write, the frame FRAME
(defmacro walk-leaf (e ea frame)
  `(progn
     (setq frame ,frame)
     (when (and (= write 1) (not (logbitp 6 ,e))) (i386-phys-write32 ,ea (logior (wrap 32 ,e) #x60)))
     (setq dirty (logior write (ldb (byte 1 6) ,e)))))

(defun i386-walk (cpu lin acc user)
  "the translation of LIN for an access ACC (USER 1 for a user-mode one), with the A and D flags set and the
   TLB filled -> the physical address, or +NO-PHYS+ with #PF raised"
  (declare (type i386 cpu) (type u64 lin) (type u32 acc user))
  (let* ((write (logand acc +acc-write+)) (wp (logbitp 16 (i386-cr0 cpu)))
         (nxe (and (logbitp 11 (i386-efer cpu)) (logbitp 5 (i386-cr4 cpu))))
         (fetch (if (and nxe (/= (logand acc +acc-fetch+) 0)) 1 0))
         ;; the error code's W/R, U/S and I/D (5.7: I/D for a fetch when NXE is on)
         (code (logior write (ash user 2) (ash fetch 4)))
         (rsv (logior (rsvd-high) (if nxe 0 #x8000000000000000)))
         (rw 1) (us 1) (nx 0) (frame 0) (dirty 0))
    (declare (type u32 write fetch code rw us nx dirty) (type u64 rsv frame))
    (cond
      ((lma-p cpu)
       ;; 4-level paging (5.5): PML4E, PDPTE, PDE (2 MiB pages with PS), PTE; the PS bit of a PML4E
       ;; reserved, and of a PDPTE too (no 1 GiB pages: CPUID.80000001H:EDX.Page1GB is 0)
       (let* ((a4 (+ (logand (i386-cr3 cpu) (frame-mask)) (* 8 (ldb (byte 9 39) lin)))) (e4 (i386-phys-read64 a4)))
         (declare (type u64 a4 e4))
         (when (logbitp 7 e4) (setq rsv (logior rsv #x80)))
         (walk-entry e4 a4)
         (let* ((a3 (+ (logand e4 (frame-mask)) (* 8 (ldb (byte 9 30) lin)))) (e3 (i386-phys-read64 a3)))
           (declare (type u64 a3 e3))
           (walk-entry e3 a3)
           (setq rsv (logand rsv (wrap 64 (lognot #x80))))
           (let* ((a2 (+ (logand e3 (frame-mask)) (* 8 (ldb (byte 9 21) lin)))) (e2 (i386-phys-read64 a2)))
             (declare (type u64 a2 e2))
             (when (logbitp 7 e2) (setq rsv (logior rsv #x1FE000)))
             (walk-entry e2 a2)
             (if (logbitp 7 e2)
                 (walk-leaf e2 a2 (+ (logand e2 (logand (frame-mask) (wrap 64 (lognot #x1FFFFF)))) (logand lin #x1FF000)))
                 (let* ((a1 (+ (logand e2 (frame-mask)) (* 8 (ldb (byte 9 12) lin)))) (e1 (i386-phys-read64 a1)))
                   (declare (type u64 a1 e1))
                   (walk-entry e1 a1)
                   (walk-leaf e1 a1 (logand e1 (frame-mask)))))))))
      ((logbitp 5 (i386-cr4 cpu))
       ;; PAE paging: PDPTE (loaded with CR3), PDE, PTE of 64 bits
       (let ((pdpte (aref *pdpte* (ldb (byte 2 30) lin))))
         (declare (type u64 pdpte))
         (unless (logbitp 0 pdpte) (return-from i386-walk (i386-page-fault cpu lin code)))
         (let* ((pdea (+ (logand pdpte (frame-mask)) (* 8 (ldb (byte 9 21) lin)))) (pde (i386-phys-read64 pdea)))
           (declare (type u64 pdea pde))
           (when (logbitp 7 pde) (setq rsv (logior rsv #x1FE000)))
           (walk-entry pde pdea)
           (if (logbitp 7 pde)
               (walk-leaf pde pdea (+ (logand pde (logand (frame-mask) (wrap 64 (lognot #x1FFFFF)))) (logand lin #x1FF000)))
               (let* ((ptea (+ (logand pde (frame-mask)) (* 8 (ldb (byte 9 12) lin)))) (pte (i386-phys-read64 ptea)))
                 (declare (type u64 ptea pte))
                 (walk-entry pte ptea)
                 (walk-leaf pte ptea (logand pte (frame-mask))))))))
      (t
       ;; 32-bit paging: PDE, PTE of 32 bits; no reserved bits but a 4 MiB page's 21 (and its PSE-36 bits
       ;; 20:13, taken as 0: the header)
       (setq rsv 0)
       (let* ((pdea (+ (logand (i386-cr3 cpu) #xFFFFF000) (* 4 (ldb (byte 10 22) lin)))) (pde (i386-phys-read32 pdea)))
         (declare (type u64 pdea pde))
         (let ((big (and (logbitp 7 pde) (logbitp 4 (i386-cr4 cpu)))))
           (when big (setq rsv #x200000))
           (walk-entry pde pdea)
           (if big
               (walk-leaf pde pdea (+ (logand pde #xFFC00000) (logand lin #x3FF000)))
               (let* ((ptea (+ (logand pde #xFFFFF000) (* 4 (ldb (byte 10 12) lin)))) (pte (i386-phys-read32 ptea)))
                 (declare (type u64 ptea pte))
                 (walk-entry pte ptea)
                 (walk-leaf pte ptea (logand pte #xFFFFF000))))))))
    ;; the access rights (5.6): a fault here is a protection one (P set)
    (when (or (and (= user 1) (= us 0))
              (and (= write 1) (= rw 0) (or (= user 1) wp))
              (and (= fetch 1) (= nx 1)))
      (return-from i386-walk (i386-page-fault cpu lin (logior code 1))))
    (let ((i (logand (ash lin -12) (- +tlb-size+ 1))))
      (setf (aref *tlb-tag* i) (+ (ash lin -12) 1) (aref *tlb-frame* i) frame
            (aref *tlb-rights* i) (logior rw (ash us 1) (ash dirty 2) (ash nx 3))))
    (+ frame (logand lin #xFFF))))

(defun i386-xlate (cpu lin acc)
  "linear address LIN for an access ACC (+ACC-WRITE+, +ACC-FETCH+) -> its physical address, or +NO-PHYS+
   with #PF raised (#GP(0) for a non-canonical address in IA-32e mode, Vol. 3A, 3.3.7.1 *(unverified)*)"
  (declare (type i386 cpu) (type u64 lin) (type u32 acc))
  (cond
    ((not (logbitp 31 (i386-cr0 cpu))) lin)
    ((and (lma-p cpu) (not (let ((top (ash lin -47))) (or (= top 0) (= top #x1FFFF)))))
     (i386-raise cpu +v-gp+ 0)
     +no-phys+)
    (t
     (let* ((i (logand (ash lin -12) (- +tlb-size+ 1)))
            (user (if (and (= (i386-sysacc cpu) 0) (= (i386-cpl cpu) 3)) 1 0))
            (r (aref *tlb-rights* i)))
       (declare (type u32 i user r))
       (if (and (= (aref *tlb-tag* i) (+ (ash lin -12) 1))
                (or (= user 0) (logbitp 1 r))
                (or (= (logand acc +acc-fetch+) 0) (not (logbitp 3 r)))
                (or (= (logand acc +acc-write+) 0)
                    (and (logbitp 2 r) (or (logbitp 0 r) (and (= user 0) (not (logbitp 16 (i386-cr0 cpu))))))))
           (+ (aref *tlb-frame* i) (logand lin #xFFF))
           (i386-walk cpu lin acc user))))))
