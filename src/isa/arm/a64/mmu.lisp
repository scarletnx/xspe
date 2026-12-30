;;;; mmu.lisp - the a57 model's stage-1 translation (the 4 KiB granule), its TLB, the virtual accesses of the bodies and the fetch, AT.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [SAILARM] v8_base.sail: AArch64.S1Translate, S1Walk, S1DisabledOutput,
;;;; S1DirectBasePermissions, S1CheckPermissions, S1HasAlignmentFault,
;;;; VAIsOutOfRange, AddrTop, and Mem_read/Mem_set for the alignment and the
;;;; split of an unaligned access; ARMv8.0 as the Cortex-A57 has it
;;;; [A57TRM]: no hardware Access flag or dirty state, no PAN, 44-bit PAs.
;;;;
;;;; The regime of an access at EL n: EL1&0 for EL0 and EL1 (TTBR0_EL1 and
;;;; TTBR1_EL1 by VA bit 55, TCR_EL1, SCTLR_EL1, MAIR_EL1, ASIDs), EL2 and
;;;; EL3 their own (TTBR0_ELx, TCR_ELx: one range, no ASID). The Security
;;;; state of EL0-EL2 is SCR_EL3.NS's, of EL3 Secure. With HCR_EL2.TGE and
;;;; EL2 enabled the EL1&0 stage 1 is off; with HCR_EL2.VM (stage 2) the
;;;; access is refused (+REFUSED-STAGE2+).
;;;;
;;;; MMU off (SCTLR_ELx.M 0): the PA is the VA; a VA with a bit set between
;;;; its top (55 with TBI, else 63) and the PA size (44) is an Address size
;;;; fault at level 0. Data are Device-nGnRnE (Normal with HCR_EL2.DC for
;;;; EL1&0), fetches Normal. The NS attribute is the Security state's.
;;;;
;;;; MMU on: the 4 KiB granule (TG0 00, TG1 10); 16 KiB and 64 KiB are
;;;; refused (+REFUSED-GRANULE+). TxSZ clamped to 16-39; the VA's bits from
;;;; its top to 64 - TxSZ must be all 0 (TTBR0) or all 1 (TTBR1), else a
;;;; Translation fault at level 0, as is a walk with TCR.EPDn set. The walk
;;;; starts at level 4 - ceil((64 - TxSZ - 12) / 9); a descriptor with bit
;;;; 0 clear, a block at level 0, or bits 1-0 01 at level 3 is a
;;;; Translation fault at its level; a table or output address at or above
;;;; the PA size (TCR.IPS or PS, at most 44 bits) is an Address size fault.
;;;; A table descriptor's APTable, UXNTable (XNTable), PXNTable and, in a
;;;; Secure regime, NSTable apply to the levels below it. A leaf with AF 0
;;;; is an Access flag fault (not for DC and IC by VA: the IMPLEMENTATION
;;;; DEFINED choice "no Access flag fault on IC/DC operations"). The
;;;; descriptors are read through the bus, little-endian (SCTLR_ELx.EE 1 is
;;;; refused at its write, sys.lisp), at the walk's NS.
;;;;
;;;; Then, in this order: an Alignment fault for Device memory and an
;;;; unaligned access or DC ZVA; the permissions. EL1&0: AP[2:1] 00 EL1
;;;; RW, 01 EL1 and EL0 RW, 10 EL1 RO, 11 both RO; APTable[0] takes EL0's
;;;; access away, APTable[1] the writes; EL1 may not execute where EL0 may
;;;; write; PXN, UXN. EL2, EL3: AP[2] read only, XN. SCTLR.WXN: writable is
;;;; not executable. SCR_EL3.SIF: Secure state does not execute Non-secure
;;;; memory. A fetch from Device memory is a Permission fault (the
;;;; CONSTRAINED UNPREDICTABLE choice FAULT).
;;;;
;;;; An access of N bytes not aligned to N: an Alignment fault with
;;;; SCTLR_ELx.A (the regime of the current EL), else one access of a byte
;;;; each, each translated (Mem_read's split), so a fault names the byte.
;;;; The exclusives and the acquire and release accesses must be aligned
;;;; (ldst.lisp, ARMv8.0: AArch64.UnalignedAccessFaults).
;;;;
;;;; A fault is a Data Abort (EC #x24) or an Instruction Abort (#x20), +1
;;;; when taken to the EL it came from, FAR the VA, ISS: DFSC/IFSC (address
;;;; size #b0000LL, translation #b0001LL, access flag #b0010LL, permission
;;;; #b0011LL, alignment #b100001), WnR (writes, and cache maintenance), CM
;;;; (cache maintenance), ISV 0 (no instruction syndrome: stage 1 faults).
;;;;
;;;; The TLB: 64 entries, direct mapped by the VA's page (the top byte
;;;; dropped under TBI), each tagged with the regime, the Security state of
;;;; EL1&0, the ASID (TCR_EL1.A1's TTBR, 8 or 16 bits by TCR_EL1.AS) when
;;;; nG; one entry per 4 KiB page, also of a block. An entry holds the PA's
;;;; page and the leaf's attributes after the walk (AP, PXN, XN with the
;;;; table bits, NS, Device, the level, AttrIndx), so the permission is
;;;; checked on every access, and only an access with AF 1 fills it. Every
;;;; TLBI empties it all (more than an entry: allowed), and so does a write
;;;; of SCTLR, TCR, TTBR, MAIR of any EL, HCR_EL2 and SCR_EL3 (sreg.lisp's
;;;; :flush): a program that changes them without TLBI sees the change. Two
;;;; come often (a system's kernel, tens of times a frame) and take less:
;;;; ASIDE1 the ASID's entries with nG, and a write of TTBR0_EL1 the lower
;;;; half's; both take all once the upper half had a page with nG.
;;;; The TLB is the only place a translation is kept, but for what
;;;; recompiled code finds (The data pages): EL0's pages stay their space's
;;;; when TTBR0_EL1 is written, up to a TLBI. A TLBI that reaches the
;;;; Inner Shareable domain (the ...IS forms, and at Non-secure EL1 the
;;;; others too under HCR_EL2.FB, sys.lisp) empties the other cores' TLBs through A64-TLB-FLUSH-OTHERS, the
;;;; machine's, before the instruction ends.
;;;;
;;;; In a body, the core's MEM and SET-MEM become A64-VA-READ8 ..
;;;; A64-VA-WRITE64 (state.lisp's DEFMEM :bus a64-va): the access as above,
;;;; and on a fault the body left at once with the abort raised.

(in-package :isa.a64)

;; a write watch, for a machine's debugging (sys/nx's --watch): a write whose VA, or PA, falls in the
;; 64 bytes from *A64-WATCH-VA* (*A64-WATCH-PA*) (or that covers its first) is counted in *A64-WATCH-N* and its last 16 kept in
;; *A64-WATCH* (pc, VA, PA, value, bytes) for the machine to say; 0 watches nothing
(declaim (type u64 *a64-watch-va* *a64-watch-pa* *a64-watch-n*))
(defparameter *a64-watch-va* 0)
(defparameter *a64-watch-pa* 0)
(defparameter *a64-watch-n* 0)
(declaim (type (simple-array u64 (80)) *a64-watch*))
(defparameter *a64-watch* (make-array 80 :element-type 'u64 :initial-element 0))

(defun a64-watch-note (cpu va pa bytes v)
  "a write to the watched bytes kept (see *A64-WATCH*)"
  (declare (type a64 cpu) (type u64 va pa v) (type (unsigned-byte 8) bytes))
  (let ((i (* 5 (logand *a64-watch-n* 15))))
    (setf (aref *a64-watch* i) (a64-pc cpu) (aref *a64-watch* (+ i 1)) va (aref *a64-watch* (+ i 2)) pa
          (aref *a64-watch* (+ i 3)) v (aref *a64-watch* (+ i 4)) bytes)
    (setq *a64-watch-n* (wrap 64 (+ *a64-watch-n* 1))))
  nil)

(defun a64-watch-hit (cpu va pa bytes v)
  "a write of BYTES at VA (PA) checked against the watch, and kept when it touches it"
  (declare (type a64 cpu) (type u64 va pa v) (type (unsigned-byte 8) bytes))
  (when (or (and (/= *a64-watch-va* 0)
                 (or (< (wrap 64 (- va *a64-watch-va*)) 64) (< (wrap 64 (- *a64-watch-va* va)) bytes)))
            (and (/= *a64-watch-pa* 0)
                 (or (< (wrap 64 (- pa *a64-watch-pa*)) 64) (< (wrap 64 (- *a64-watch-pa* pa)) bytes))))
    (a64-watch-note cpu va pa bytes v))
  nil)

(defmacro a64-watch-check (cpu va pa bytes v)
  `(unless (= (logior *a64-watch-va* *a64-watch-pa*) 0) (a64-watch-hit ,cpu ,va ,pa ,bytes ,v)))

;; the bus of the bodies' MEM in a57: macros on the body's CPU; empty in el0
(defmacro a64-va-read (bytes a)
  (let ((v (gensym "V")))
    `(let ((,v (a64-read cpu ,a ,bytes)))
       (when (/= (a64-exc cpu) 0) (return-from a64-sem 0))
       ,v)))
(defmacro a64-va-write (bytes a v)
  `(progn (a64-write cpu ,a ,bytes ,v)
          (when (/= (a64-exc cpu) 0) (return-from a64-sem 0))
          nil))
(defmacro a64-va-read8 (a) `(wrap 8 (a64-va-read 1 ,a)))
(defmacro a64-va-read16 (a) `(wrap 16 (a64-va-read 2 ,a)))
(defmacro a64-va-read32 (a) `(wrap 32 (a64-va-read 4 ,a)))
(defmacro a64-va-read64 (a) `(a64-va-read 8 ,a))
(defmacro a64-va-write8 (a v) `(a64-va-write 1 ,a ,v))
(defmacro a64-va-write16 (a v) `(a64-va-write 2 ,a ,v))
(defmacro a64-va-write32 (a v) `(a64-va-write 4 ,a ,v))
(defmacro a64-va-write64 (a v) `(a64-va-write 8 ,a ,v))
;; a Q register's 16 bytes: two accesses of 8, the low one first (single-copy
;; atomic in 64-bit parts [SAILARM]); SCTLR_ELx.A checks each against 8
(defmacro a64-va-read128 (a)
  (let ((v (gensym "V")))
    `(let ((,v (a64-read-q cpu ,a)))
       (when (/= (a64-exc cpu) 0) (return-from a64-sem 0))
       ,v)))
(defmacro a64-va-write128 (a v)
  `(progn (a64-write-q cpu ,a ,v)
          (when (/= (a64-exc cpu) 0) (return-from a64-sem 0))
          nil))
;; an access as EL0's (LDTR and STTR at EL1), of BITS up to 64; in el0 the plain one
(defmacro user-mem (bits a)
  (if (a64-has :mmu)
      (let ((v (gensym "V")))
        `(let ((,v (a64-user-read cpu ,a ,(floor bits 8))))
           (when (/= (a64-exc cpu) 0) (return-from a64-sem 0))
           (wrap ,bits ,v)))
      `(mem ,bits ,a)))
(defmacro set-user-mem (bits a v)
  (if (a64-has :mmu)
      `(progn (a64-user-write cpu ,a ,(floor bits 8) ,v)
              (when (/= (a64-exc cpu) 0) (return-from a64-sem 0))
              nil)
      `(set-mem ,bits ,a ,v)))

(when-a64-has (:mmu)

;;; the access's kind, bits of ACC
(defconstant +acc-write+ 1)
(defconstant +acc-fetch+ 2)
(defconstant +acc-maint+ 4)       ; DC or IC by VA: CM, WnR, no Access flag fault
(defconstant +acc-zva+ 8)         ; DC ZVA: Device memory is an Alignment fault
(defconstant +acc-unaligned+ 16)  ; a byte of an unaligned access: the same
(defconstant +acc-noperm+ 32)     ; no permission check (IC IVAU, DC by VA at EL1)

;;; A64-TRANSLATE's result: the PA 47-0, NS 48, Device 49, AttrIndx 52-50,
;;; SH 54-53; or bit 63 and the fault status code (FSC) in 5-0
(defconstant +xl-fault+ #x8000000000000000)
(defconstant +fsc-addr-size+ #x00)
(defconstant +fsc-trans+ #x04)
(defconstant +fsc-access+ #x08)
(defconstant +fsc-perm+ #x0C)
(defconstant +fsc-align+ #x21)

;; Per-core L0 fetch and data page caches (excluded from save states via define-run-variables).
;; Indexed by a 4-bit hash of MPIDR_EL1 (Aff0 ^ Aff1): two CPU objects with the same MPIDR in one
;; program share a slot, so a multi-core machine must give each core a distinct MPIDR.
;; Fetch cache: 1 page per core. Data caches: 64 direct-mapped 4 KiB pages per core, separate tags
;; for reads and writes (matching the 64-entry TLB; measured over 200 Switch LLE frames: 1/4/16/32/64
;; slots give 57.5/76.1/88.9/92.3/94.8% read hits and 86.9/92.9/96.3/97.2/97.4% write hits).
;; Only non-faulting Normal-memory MMU-on stage-1 translations are cached; Device pages are never cached.
(defconstant +a64-core-slots+ 16)
(defconstant +a64-data-slots+ 64)
(defconstant +a64-data-total+ 1024) ; 16 cores * 64 slots
(declaim (type (simple-array (unsigned-byte 64) (16)) *a64-fetch-tag* *a64-fetch-pa*)
         (type (simple-array (unsigned-byte 64) (1024)) *a64-dr-tag* *a64-dr-pa* *a64-dw-tag* *a64-dw-pa*)
         (type u32 *a64-excl-mask*))
(defparameter *a64-fetch-tag* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *a64-fetch-pa* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *a64-dr-tag* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *a64-dr-pa* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *a64-dw-tag* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *a64-dw-pa* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
;;; ---- The data pages ----
;;; The pages of the caches above that are plain memory, once more in the wide space, where recompiled code finds one
;;; with a load of its own (DEFINE-GUEST-PAGE-MAP, below): a table of +A64-PAGE-ENTRIES+ by the page, each of two words,
;;; the page's VA (all ones: no page) and what makes a VA of it its PA when added. A core slot has +A64-PAGE-SPACES+ pairs
;;; of tables, loads and stores: the first is EL1's, each other one EL0's in an address space (TTBR0_EL1 and ASID),
;;; which finds its pages as it left them when it comes back: a TLBI empties them, as the architecture has it, and not the
;;; switch. The code that runs reads its core's and EL's at A64-LOAD-PAGES and A64-STORE-PAGES, and EL0's, for LDTR and
;;; STTR, at A64-USER-LOAD-PAGES and A64-USER-STORE-PAGES (A64-PAGES-SET). A page is in the stores' only while no block is
;;; made of it and no watch is set, so a store found there tells nobody. +A64-NO-PAGES+ is a table without a page: EL2's
;;; and EL3's, all while SCTLR_EL1.A asks for the alignment that a look-up does not test, and the stores' while another
;;; core has its exclusive monitor armed. The place is the end of the wide space, 39 bits or the build's fewer, where no
;;; machine of this model has memory, below its last 256 KiB, which are the machine's other processors'
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +a64-page-entries+ 512)
  (defconstant +a64-page-spaces+ 32))
(defconstant +a64-pages-bytes+ (* 16 +a64-page-entries+) "of a table")
(defconstant +a64-page-tables+ (* 16 +a64-page-spaces+ 2))
(defconstant +a64-no-pages+ (- (ash 1 (build-value :guest-space-bits 39)) #x40000 +a64-pages-bytes+))
(defconstant +a64-pages-at+ (- +a64-no-pages+ (* +a64-page-tables+ +a64-pages-bytes+)))
(declaim (type (simple-array (unsigned-byte 64) (8192)) *a64-pages-kept*)
         (type (simple-array (unsigned-byte 64) (512)) *a64-space-of*)
         (type (simple-array (unsigned-byte 32) (512)) *a64-space-asid*)
         (type (simple-array (unsigned-byte 32) (16)) *a64-space-now* *a64-space-next*))
(defparameter *a64-pages-kept* (make-array 8192 :element-type '(unsigned-byte 64) :initial-element 0)
  "of each table the entries that have a page, a bit each in 8 words")
(defparameter *a64-space-of* (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
  "whose each pair of a slot's tables is: TTBR0_EL1 with the ASID in use (TCR_EL1.A1) and bit 0 set, 2 for EL1's, 0 nobody's, its tables' words any")
(defparameter *a64-space-asid* (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0) "that space's ASID")
(defparameter *a64-space-now* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
  "of each slot the last one asked for")
(defparameter *a64-space-next* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
  "of each slot the last one given away")
(define-run-variables *a64-pages-kept* *a64-space-of* *a64-space-asid* *a64-space-now* *a64-space-next*)

(defmacro a64-pages-table (pair store)
  "the place of the table of PAIR, 32 * the core slot + the space, for its loads (STORE 0) or stores (1)"
  `(the u64 (+ +a64-pages-at+ (* +a64-pages-bytes+ (the u64 (logior (ash (the u64 ,pair) 1) ,store))))))

;; for another CPU of the machine that keeps pages of the same memory: they go with these
(declaim (type u64 *a64-pages-gen*))
(defparameter *a64-pages-gen* 1 "raised when the tables lose every page, or the stores' theirs")
(define-run-variables *a64-pages-gen*)

(defun a64-pages-empty (at)
  "the table at AT has no page, whatever its words were"
  (declare (type u64 at))
  (dotimes (i +a64-page-entries+) (wmem-write 64 (+ at (* 16 i)) #xFFFFFFFFFFFFFFFF :le))
  nil)

(defun a64-pages-forget (table all)
  "TABLE's pages go: ALL 1 every one, 0 those of the lower half"
  (declare (type u32 table all))
  (dotimes (w 8)
    (let ((kept (aref *a64-pages-kept* (+ (* 8 table) w))) (left 0)
          (at (+ +a64-pages-at+ (* +a64-pages-bytes+ (the u64 table)) (* 1024 w))))
      (declare (type u64 kept left at))
      (unless (= kept 0)
        (loop
          (when (= kept 0) (return))
          (let* ((i (ctz 64 kept)) (e (+ at (* 16 i))))
            (declare (type u32 i) (type u64 e))
            (setq kept (logand kept (- kept 1)))
            (if (or (= all 1) (= (bit-at (wmem-read 64 e :le) 55) 0))
                (wmem-write 64 e #xFFFFFFFFFFFFFFFF :le)
                (setq left (logior left (ash (the u64 1) i))))))
        (setf (aref *a64-pages-kept* (+ (* 8 table) w)) left))))
  nil)

(defun a64-store-pages-forget ()
  "no core stores through a kept page: a page got a block's code or a mark"
  (setq *a64-pages-gen* (wrap 64 (+ *a64-pages-gen* 1)))
  (dotimes (p 512) (when (/= (aref *a64-space-of* p) 0) (a64-pages-forget (+ (* 2 p) 1) 1)))
  nil)

(defun a64-pages-clear ()
  "no table has a page: at first, and where memory or the tables in it are others"
  (setq *a64-pages-gen* (wrap 64 (+ *a64-pages-gen* 1)))
  (dotimes (p 512)
    (when (/= (aref *a64-space-of* p) 0)
      (a64-pages-forget (* 2 p) 1)
      (a64-pages-forget (+ (* 2 p) 1) 1)
      (setf (aref *a64-space-of* p) 0)))
  (a64-pages-empty +a64-no-pages+)
  nil)

(defun a64-space-take (pair of asid)
  "PAIR's tables are OF's from now on, with no page"
  (declare (type u32 pair asid) (type u64 of))
  (setf (aref *a64-space-of* pair) of (aref *a64-space-asid* pair) asid)
  (dotimes (i 16) (setf (aref *a64-pages-kept* (+ (* 16 pair) i)) 0))
  (a64-pages-empty (a64-pages-table pair 0))
  (a64-pages-empty (a64-pages-table pair 1))
  nil)

(declaim (notinline a64-space-find))
(defun a64-space-find (cpu slot of)
  "the pair of tables of CPU's EL0 in the space OF: its own, else one that is nobody's, else the next in turn"
  (declare (type a64 cpu) (type u32 slot) (type u64 of))
  (let ((at 0) (first (* slot +a64-page-spaces+)))
    (declare (type u32 at first))
    (loop for i of-type u32 from 1 below +a64-page-spaces+ do
      (let ((there (aref *a64-space-of* (+ first i))))
        (declare (type u64 there))
        (when (= there of) (setq at i) (return))
        (when (and (= there 0) (= at 0)) (setq at i))))
    (when (= at 0)
      (setq at (+ 1 (mod (aref *a64-space-next* slot) (- +a64-page-spaces+ 1))))
      (setf (aref *a64-space-next* slot) at))
    (unless (= (aref *a64-space-of* (+ first at)) of) (a64-space-take (+ first at) of (a64-asid cpu)))
    (setf (aref *a64-space-now* slot) at)
    (+ first at)))

(declaim (inline a64-pages-pair))
(defun a64-pages-pair (cpu slot el)
  "the pair of tables of CPU, whose slot is SLOT, for accesses of EL (0 or 1)"
  (declare (type a64 cpu) (type u32 slot el))
  (if (= el 1)
      (let ((pair (* slot +a64-page-spaces+)))
        (declare (type u32 pair))
        (when (= (aref *a64-space-of* pair) 0) (a64-space-take pair 2 0))
        pair)
      (let ((pair (+ (* slot +a64-page-spaces+) (aref *a64-space-now* slot)))
            (of (logior (logand (sreg ttbr0-el1) #xFFFFFFFFFFFF) (ash (the u64 (a64-asid cpu)) 48) 1)))
        (declare (type u32 pair) (type u64 of))
        (if (= (aref *a64-space-of* pair) of) pair (a64-space-find cpu slot of)))))

(defun a64-pages-set (cpu slot)
  "where the code that CPU, whose slot is SLOT, runs next finds its pages"
  (declare (type a64 cpu) (type u32 slot))
  (let ((el (a64-el cpu)) (own +a64-no-pages+) (user +a64-no-pages+) (more 0))
    (declare (type u32 el) (type u64 own user more))
    (when (and (< el 2) (= (bit-at (sreg sctlr-el1) 1) 0))
      (setq user (a64-pages-table (a64-pages-pair cpu slot 0) 0) more +a64-pages-bytes+
            own (if (= el 0) user (a64-pages-table (a64-pages-pair cpu slot 1) 0))))
    (let ((stores (and (/= more 0) (= (logand *a64-excl-mask* (wrap 32 (lognot (ash 1 slot)))) 0))))
      (setf (a64-load-pages cpu) own (a64-user-load-pages cpu) user
            (a64-store-pages cpu) (if stores (+ own more) +a64-no-pages+)
            (a64-user-store-pages cpu) (if stores (+ user more) +a64-no-pages+))))
  nil)

;; What recompiled code takes them for: a call of A64-READ or A64-WRITE is an access through its table, one that is not
;; aligned too, inside a page. What the table does not have, and an SP that is not aligned, are left to the interpreter,
;; which keeps the page
(defmacro define-a64-page-maps (&rest maps)
  "(function at &rest more) each: FUNCTION's accesses go through the table at the state's slot AT"
  `(progn ,@(loop for (fn at . more) in maps
                  collect `(define-guest-page-map a64 ,fn :entries ,+a64-page-entries+ :unaligned t :at (,at cpu) ,@more))))
(define-a64-page-maps
  (a64-read a64-load-pages) (a64-write a64-store-pages :value 3)
  (a64-user-read a64-user-load-pages) (a64-user-write a64-user-store-pages :value 3)
  (a64-read-q a64-load-pages :size (:bytes 16)) (a64-write-q a64-store-pages :size (:bytes 16) :value 2)
  (a64-load-pa a64-load-pages :size nil) (a64-store-pa a64-store-pages :size nil))
(define-guest-call-value a64 (a64-check-aligned cpu va bytes acc) 0 :when (= (logand va (- bytes 1)) 0))
(define-guest-left-call a64 a64-sp-misaligned)
;; the exclusives: the core's own monitor is its state, and what the others have to know of it (*A64-EXCL-MASK*) they are
;; told when the block is left (A64-EXCL-NOTE). A store-exclusive that fails is the interpreter's
(define-guest-call-value a64 (a64-excl-set cpu) (setf (a64-excl-on cpu) 1))
(define-guest-call-value a64 (a64-excl-clear cpu) (setf (a64-excl-on cpu) 0))
(define-guest-left-call a64 a64-excl-lost)

(declaim (notinline a64-code-page-p a64-page-keep))
(defun a64-code-page-p (pa)
  "is a recompiled block made of the page at PA? Redefined by src/rec/a64.lisp"
  (declare (type u64 pa) (ignore pa))
  nil)

;; Bitmask of core slots (0..15) that currently have an armed local exclusive monitor (a64-excl-on = 1).
;; Allows A64-WRITE's direct RAM fast path to skip bus snooping when no other core holds a monitor.
(defparameter *a64-excl-mask* 0)
;; 1 while A64-RUN-PLAIN runs: an access that the L0 page caches do not have as plain memory is not made. It leaves
;; A64-EXC set (A64-UNLESS-PLAIN) with nothing else changed, and A64-STEP runs its instruction. Each host thread has its own
(declaim (type u32 *a64-plain*) (type u8 *a64-code-watch*))
(defparameter *a64-plain* 0)
(defparameter *a64-code-watch* 0 "1 while the a57 recompiler watches guest stores for writes to cached code pages")
(define-tls *a64-plain*)
(define-run-variables *a64-fetch-tag* *a64-fetch-pa* *a64-dr-tag* *a64-dr-pa* *a64-dw-tag* *a64-dw-pa*
                      *a64-excl-mask* *a64-code-watch*)

(declaim (notinline a64-code-written))
(defun a64-code-written (pa bytes)
  "a57: BYTES (64 at most, in one page) at physical PA are written; redefined by src/rec/a64.lisp to drop the blocks made of them"
  (declare (type u64 pa) (type u32 bytes) (ignorable pa bytes))
  nil)

(defmacro a64-code-note (pa bytes)
  `(when (/= *a64-code-watch* 0) (a64-code-written ,pa ,bytes)))

(declaim (inline a64-core-slot a64-excl-set a64-excl-clear a64-excl-note a64-excl-lost))
(defun a64-core-slot (cpu)
  (declare (type a64 cpu))
  (let ((m (a64-mpidr cpu)))
    (declare (type u64 m))
    (logand (logxor m (ash m -8)) 15)))

(defun a64-excl-set (cpu)
  "arm CPU's local exclusive monitor and record its core slot in *A64-EXCL-MASK*"
  (declare (type a64 cpu))
  (setf (a64-excl-on cpu) 1)
  (setq *a64-excl-mask* (logior *a64-excl-mask* (ash 1 (a64-core-slot cpu))))
  nil)

(defun a64-excl-clear (cpu)
  "clear CPU's local exclusive monitor and its bit in *A64-EXCL-MASK*"
  (declare (type a64 cpu))
  (setf (a64-excl-on cpu) 0)
  (setq *a64-excl-mask* (logand *a64-excl-mask* (wrap 32 (lognot (ash 1 (a64-core-slot cpu))))))
  nil)

(defun a64-excl-note (cpu slot)
  "CPU's bit, SLOT's, in *A64-EXCL-MASK* says what its monitor is"
  (declare (type a64 cpu) (type u32 slot))
  (setq *a64-excl-mask* (logior (logand *a64-excl-mask* (wrap 32 (lognot (ash 1 slot)))) (ash (a64-excl-on cpu) slot)))
  nil)

(defun a64-excl-lost (cpu)
  "CPU's store-exclusive does not store"
  (declare (type a64 cpu) (ignore cpu))
  nil)

(defun a64-fetch-flush-all ()
  "invalidate every core's L0 instruction fetch page cache"
  (dotimes (i +a64-core-slots+) (setf (aref *a64-fetch-tag* i) 0))
  nil)

(defun a64-data-flush-all ()
  "invalidate every core's L0 data read and write page caches"
  (dotimes (i +a64-data-total+)
    (setf (aref *a64-dr-tag* i) 0
          (aref *a64-dw-tag* i) 0))
  (a64-pages-clear)
  nil)

(defun a64-data-write-flush-all ()
  "invalidate every core's L0 data write page cache"
  (dotimes (i +a64-data-total+) (setf (aref *a64-dw-tag* i) 0))
  (a64-store-pages-forget)
  nil)

(defun a64-page-keep (cpu va page el store)
  "the plain page at PA PAGE that an access of VA at EL (a store: STORE 1) found: kept in the core's table"
  (declare (type a64 cpu) (type u64 va page) (type u32 el store))
  (unless (or (> el 1) (and (= store 1) (or (/= (logior *a64-watch-va* *a64-watch-pa*) 0) (a64-code-page-p page))))
    (let* ((pair (a64-pages-pair cpu (a64-core-slot cpu) el)) (i (wrap 32 (logand (ash va -12) (- +a64-page-entries+ 1))))
           (e (+ (a64-pages-table pair store) (* 16 i))) (w (+ (* 16 pair) (* 8 store) (ash i -6)))
           (vp (logand va #xFFFFFFFFFFFFF000)))
      (declare (type u32 pair i w) (type u64 e vp))
      (wmem-write 64 e vp :le)
      (wmem-write 64 (+ e 8) (wrap 64 (- page vp)) :le)
      (setf (aref *a64-pages-kept* w) (logior (aref *a64-pages-kept* w) (ash (the u64 1) (logand i 63))))))
  nil)

;; A generation of what the tables map, for every core: whoever keeps a translation by the values of the translation's
;; registers (the recompiler's links between blocks) keeps it while this stands. A write of TTBR0_EL1 or TTBR1_EL1
;; empties a core's TLB here, which has no ASIDs, and is no change of a table: a table's change asks for a TLBI
(declaim (type u64 *a64-map-gen*))
(defparameter *a64-map-gen* 1)
;; the same for one ASID, by its low 8 bits: a TLBI of one ASID retires what is kept for that one alone. The upper half
;; of EL1&0 is no ASID's while each of its pages is global; the first that is not says so in *A64-UPPER-NG*
(declaim (type (simple-array (unsigned-byte 64) (256)) *a64-asid-gen*) (type u32 *a64-upper-ng*))
(defparameter *a64-asid-gen* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *a64-upper-ng* 0 "1 once a page of the upper half was found with nG")
(define-run-variables *a64-map-gen* *a64-asid-gen* *a64-upper-ng*)

(defun a64-tlb-flush (cpu)
  "the TLB empty (every TLBI; a write of the translation's registers)"
  (declare (type a64 cpu))
  (setq *a64-map-gen* (wrap 64 (+ *a64-map-gen* 1)))
  (a64-tlb-switch cpu))

(defun a64-upper-ng-note (cpu)
  "a TLB that came with a loaded state: *A64-UPPER-NG* as A64-WALK would have left it"
  (declare (type a64 cpu))
  (dotimes (i 64)
    (let ((va (aref (a64-tlb-va cpu) i)))
      (when (and (= (bit-at va 0) 1) (= (bit-at va 44) 1) (= (bit-at (aref (a64-tlb-ctx cpu) i) 3) 1))
        (setq *a64-upper-ng* 1))))
  nil)

(defun a64-pages-drop (cpu all)
  "CPU's kept pages go: ALL 1 every one, 0 those of the lower half, but EL0's tables stay each space's"
  (declare (type a64 cpu) (type u32 all))
  (let* ((slot (a64-core-slot cpu)) (base (ash slot 6)))
    (declare (type u32 slot base))
    (setf (a64-mmu-gen cpu) (wrap 64 (+ (a64-mmu-gen cpu) 1)))
    (when (or (= all 1) (= (bit-at (aref *a64-fetch-tag* slot) 55) 0)) (setf (aref *a64-fetch-tag* slot) 0))
    (dotimes (i 64)
      (let ((d (+ base i)))
        (declare (type u32 d))
        (when (or (= all 1) (= (bit-at (aref *a64-dr-tag* d) 55) 0)) (setf (aref *a64-dr-tag* d) 0))
        (when (or (= all 1) (= (bit-at (aref *a64-dw-tag* d) 55) 0)) (setf (aref *a64-dw-tag* d) 0))))
    (dotimes (i (if (= all 1) +a64-page-spaces+ 1))
      (let ((pair (+ (* slot +a64-page-spaces+) i)))
        (declare (type u32 pair))
        (when (/= (aref *a64-space-of* pair) 0)
          (a64-pages-forget (* 2 pair) all)
          (a64-pages-forget (+ (* 2 pair) 1) all)))))
  nil)

(defun a64-tlb-switch (cpu)
  "the TLB empty, the tables as they were: another address space"
  (declare (type a64 cpu))
  (dotimes (i 64) (setf (aref (a64-tlb-va cpu) i) 0))
  (a64-pages-drop cpu 1))

(defun a64-tlb-switch-lower (cpu)
  "a write of TTBR0_EL1: the lower half is another, the upper half and its global pages stay"
  (declare (type a64 cpu))
  (if (/= *a64-upper-ng* 0)
      (a64-tlb-switch cpu)
      (progn
        (dotimes (i 64) (when (= (bit-at (aref (a64-tlb-va cpu) i) 44) 0) (setf (aref (a64-tlb-va cpu) i) 0)))
        (a64-pages-drop cpu 0)))
  nil)

(defun a64-asid (cpu)
  "the ASID of CPU's EL1&0 regime (TCR_EL1.A1's TTBR, 8 or 16 bits by TCR_EL1.AS)"
  (declare (type a64 cpu))
  (let* ((tcr (sreg tcr-el1)) (t1 (if (= (bit-at tcr 22) 1) (sreg ttbr1-el1) (sreg ttbr0-el1))))
    (declare (type u64 tcr t1))
    (if (= (bit-at tcr 36) 1) (bit-field t1 48 16) (bit-field t1 48 8))))

(defun a64-tlb-flush-asid (cpu asid)
  "TLBI of ASID's pages that are not global, on one core; what is kept for other ASIDs stays"
  (declare (type a64 cpu) (type u32 asid))
  (if (/= *a64-upper-ng* 0)
      (a64-tlb-flush cpu)
      (let ((at (logand asid 255)))
        (setf (aref *a64-asid-gen* at) (wrap 64 (+ (aref *a64-asid-gen* at) 1)))
        (dotimes (i 64)
          (let ((c (aref (a64-tlb-ctx cpu) i)))
            (when (and (= (bit-at c 3) 1) (= (bit-field c 16 8) at)) (setf (aref (a64-tlb-va cpu) i) 0))))
        (loop for i of-type u32 from 1 below +a64-page-spaces+ do
          (let ((pair (+ (* (a64-core-slot cpu) +a64-page-spaces+) i)))
            (declare (type u32 pair))
            (when (and (/= (aref *a64-space-of* pair) 0) (= (logand (aref *a64-space-asid* pair) 255) at))
              (a64-pages-forget (* 2 pair) 1)
              (a64-pages-forget (+ (* 2 pair) 1) 1))))
        (when (= (logand (a64-asid cpu) 255) at) (a64-pages-drop cpu 0))))
  nil)

(declaim (notinline a64-tlb-flush-asid-others))
(defun a64-tlb-flush-asid-others (cpu asid)
  "A64-TLB-FLUSH-OTHERS for a TLBI of one ASID"
  (declare (type a64 cpu) (type u32 asid) (ignore cpu asid))
  nil)

(declaim (notinline a64-tlb-flush-others))
(defun a64-tlb-flush-others (cpu)
  "a TLBI of CPU that reaches the Inner Shareable domain: the TLBs of the system's other cores empty
   (A64-TLB-FLUSH of each). Nothing with one core; a machine with more defines it again"
  (declare (type a64 cpu) (ignore cpu))
  nil)

;; the PA size of TCR's IPS or PS field F, at most the A57's 44 bits
(defmacro pa-bits (f)
  `(case ,f (0 32) (1 36) (2 40) (3 42) (t 44)))

;; the regime's registers: 1 EL1&0, 2 EL2, 3 EL3
(defmacro regime-sctlr (r) `(case ,r (1 (sreg sctlr-el1)) (2 (sreg sctlr-el2)) (t (sreg sctlr-el3))))
(defmacro regime-tcr (r) `(case ,r (1 (sreg tcr-el1)) (2 (sreg tcr-el2)) (t (sreg tcr-el3))))
(defmacro regime-mair (r) `(case ,r (1 (sreg mair-el1)) (2 (sreg mair-el2)) (t (sreg mair-el3))))

;; TBI for VA in regime R
(defmacro regime-tbi (r va tcr)
  `(if (= ,r 1)
       (if (= (bit-at ,va 55) 1) (bit-at ,tcr 38) (bit-at ,tcr 37))
       (bit-at ,tcr 20)))

;; the MAIR attribute of index I is Device (its high nibble 0)
(defmacro mair-device (mair i) `(if (= (bit-field ,mair (+ (* ,i 8) 4) 4) 0) 1 0))

;; the permission check of a translated access (S1DirectBasePermissions,
;; S1CheckPermissions): INFO the TLB entry's low bits (A64-WALK), R the
;; regime, EL the access's EL, SECURE the Security state -> 0 or a fault's FSC
(defun a64-perm (cpu info r el acc secure)
  (declare (type a64 cpu) (type (unsigned-byte 12) info) (type (unsigned-byte 2) r) (type (unsigned-byte 2) el)
           (type (unsigned-byte 8) acc) (type (unsigned-byte 1) secure))
  (let* ((ap2 (bit-at info 0)) (ap1 (bit-at info 1)) (pxn (bit-at info 2)) (xn (bit-at info 3))
         (ns (bit-at info 4)) (dev (bit-at info 5)) (level (bit-field info 6 2))
         (w (if (and (= r 1) (= el 0)) (logand ap1 (- 1 ap2)) (- 1 ap2)))
         (rd (if (and (= r 1) (= el 0)) ap1 1))
         (x (cond ((/= r 1) (- 1 xn))
                  ((= el 0) (- 1 xn))
                  ;; EL1 may not execute what EL0 may write
                  (t (if (or (= pxn 1) (= (logand ap1 (- 1 ap2)) 1)) 0 1)))))
    (when (and (= (bit-at (regime-sctlr r) 19) 1) (= w 1)) (setq x 0))
    (when (and (= secure 1) (= ns 1) (= (bit-at (sreg scr-el3) 9) 1)) (setq x 0))
    (cond ((/= (logand acc +acc-noperm+) 0) 0)
          ((/= (logand acc +acc-fetch+) 0) (if (or (= dev 1) (= x 0)) (+ +fsc-perm+ level) 0))
          ((/= (logand acc +acc-write+) 0) (if (= w 0) (+ +fsc-perm+ level) 0))
          (t (if (= rd 0) (+ +fsc-perm+ level) 0)))))

;; the walk (AArch64.S1Walk) of VA in regime R, Security state SECURE, ASID
;; ASID, for an access ACC: the TLB entry made (and the result's low bits:
;; the TLB's tag, PA page and info, as A64-TRANSLATE reads them back), or
;; +XL-FAULT+ and an FSC
(defun a64-walk (cpu va r secure asid acc tcr page idx)
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 2) r) (type (unsigned-byte 1) secure)
           (type (unsigned-byte 16) asid) (type (unsigned-byte 8) acc) (type (unsigned-byte 64) tcr)
           (type (unsigned-byte 64) page) (type (unsigned-byte 6) idx))
  (block walk
    (let* ((upper (if (= r 1) (bit-at va 55) 0))
           (tg (if (= upper 1) (bit-field tcr 30 2) (bit-field tcr 14 2)))
           (txsz0 (if (= upper 1) (bit-field tcr 16 6) (bit-field tcr 0 6)))
           (txsz (cond ((< txsz0 16) 16) ((> txsz0 39) 39) (t txsz0)))
           (ia (- 64 txsz))
           (top (if (= (regime-tbi r va tcr) 1) 55 63))
           (pab (pa-bits (if (= r 1) (bit-field tcr 32 3) (bit-field tcr 16 3))))
           (ttbr (case r (1 (if (= upper 1) (sreg ttbr1-el1) (sreg ttbr0-el1))) (2 (sreg ttbr0-el2)) (t (sreg ttbr0-el3))))
           (level (cond ((> ia 39) 0) ((> ia 30) 1) ((> ia 21) 2) (t 3)))
           (ns (if (= secure 1) 0 1))
           (aptable 0) (xntable 0) (pxntable 0))
      (declare (type (unsigned-byte 8) level))
      (unless (= tg (if (= upper 1) 2 0))
        (a64-refuse cpu +refused-granule+)
        (return-from walk (logior +xl-fault+ +fsc-trans+)))
      ;; the VA's bits above the input size: all 0 (TTBR0), all 1 (TTBR1); EPDn
      (let ((hi (bit-field va ia (+ (- top ia) 1))))
        (when (or (/= hi (if (= upper 1) (- (ash 1 (+ (- top ia) 1)) 1) 0))
                  (and (= r 1) (= (bit-at tcr (if (= upper 1) 23 7)) 1)))
          (return-from walk (logior +xl-fault+ +fsc-trans+))))
      (let* ((stride (+ 12 (* 9 (- 3 level))))
             (xbits (+ (- ia stride) 3))
             (base (logand ttbr #xFFFFFFFFFFFF (wrap 64 (lognot (- (ash 1 xbits) 1))))))
        (when (/= (ash base (- pab)) 0)
          (return-from walk (logior +xl-fault+ +fsc-addr-size+)))
        (loop
          (let* ((shift (+ 12 (* 9 (- 3 level))))
                 (nbits (if (= shift stride) (- ia shift) 9))
                 (index (bit-field va shift nbits))
                 (desc (a64-bus-read64 (+ base (* index 8)) ns)))
            (cond
              ((or (= (logand desc 1) 0) (and (= level 3) (= (logand desc 2) 0)) (and (= level 0) (= (logand desc 2) 0)))
               (return-from walk (logior +xl-fault+ +fsc-trans+ level)))
              ((and (< level 3) (= (logand desc 2) 2))
               ;; a table: the next level's base, and the table bits for what is below
               (setq base (logand desc #xFFFFFFFFF000))
               (when (/= (ash base (- pab)) 0)
                 (return-from walk (logior +xl-fault+ +fsc-addr-size+ level)))
               (setq aptable (logior aptable (bit-field desc 61 2))
                     xntable (logior xntable (bit-at desc 60))
                     pxntable (logior pxntable (bit-at desc 59)))
               (when (and (= secure 1) (= (bit-at desc 63) 1)) (setq ns 1))
               (setq level (+ level 1)))
              (t
               ;; a block (levels 1, 2) or a page (level 3)
               (let* ((oa (logior (logand desc #xFFFFFFFFF000 (wrap 64 (lognot (- (ash 1 shift) 1))))
                                  (logand va (- (ash 1 shift) 1) #xFFFFFFFFF000)))
                      (attr (bit-field desc 2 3))
                      (ns-out (if (= secure 1) (logior ns (bit-at desc 5)) 1))
                      (unpriv (if (= r 1) 1 0))
                      (ap2 (logior (bit-at desc 7) (bit-at aptable 1)))
                      (ap1 (if (= unpriv 1) (logand (bit-at desc 6) (- 1 (bit-at aptable 0))) 0))
                      (pxn (if (= unpriv 1) (logior (bit-at desc 53) pxntable) 0))
                      (xn (logior (bit-at desc 54) xntable))
                      (dev (mair-device (regime-mair r) attr))
                      (ng (if (= unpriv 1) (bit-at desc 11) 0))
                      (sh (bit-field desc 8 2))
                      (info (logior ap2 (ash ap1 1) (ash pxn 2) (ash xn 3) (ash ns-out 4) (ash dev 5)
                                    (ash level 6) (ash attr 8))))
                 (when (/= (ash oa (- pab)) 0)
                   (return-from walk (logior +xl-fault+ +fsc-addr-size+ level)))
                 (when (and (= (bit-at desc 10) 0) (= (logand acc +acc-maint+) 0))
                   (return-from walk (logior +xl-fault+ +fsc-access+ level)))
                 (when (and (= ng 1) (= upper 1)) (setq *a64-upper-ng* 1))
                 (when (= (bit-at desc 10) 1)
                   (setf (aref (a64-tlb-va cpu) idx) (logior (ash page 1) 1)
                         (aref (a64-tlb-pa cpu) idx) (logior oa info)
                         (aref (a64-tlb-ctx cpu) idx) (logior r (ash (- 1 secure) 2) (ash ng 3) (ash sh 4)
                                                             (ash asid 16))))
                 (return-from walk (logior oa info (ash sh 56))))))))))))

(defun a64-translate (cpu va acc el)
  "AArch64.FullTranslate of VA for an access ACC (+ACC-...+ bits) at exception level EL ->
   the PA with NS 48, Device 49, AttrIndx 52-50, SH 54-53; or +XL-FAULT+ with the FSC.
   No exception is raised here (AT reads it so); a refusal is recorded (A64-REFUSE)"
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 8) acc) (type (unsigned-byte 2) el))
  (block xl
    (let* ((r (if (< el 2) 1 el))
           (secure (cond ((= r 3) 1) ((= r 2) 0) (t (- 1 (scr-ns)))))
           (el2on (- 1 secure))
           (sctlr (regime-sctlr r))
           (tcr (regime-tcr r))
           (tbi (regime-tbi r va tcr))
           (fetch (if (= (logand acc +acc-fetch+) 0) 0 1))
           (unal (if (= (logand acc (logior +acc-unaligned+ +acc-zva+)) 0) 0 1)))
      (when (and (= r 1) (= el2on 1) (= (bit-at (sreg hcr-el2) 0) 1))
        (a64-refuse cpu +refused-stage2+)
        (return-from xl (logior +xl-fault+ +fsc-trans+)))
      (if (or (= (logand sctlr 1) 0) (and (= r 1) (= el2on 1) (= (bit-at (sreg hcr-el2) 27) 1)))
          ;; stage 1 off (AArch64.S1DisabledOutput)
          (let ((dev (if (or (= fetch 1) (and (= r 1) (= el2on 1) (= (bit-at (sreg hcr-el2) 12) 1))) 0 1)))
            (cond ((/= (bit-field va 44 (- (if (= tbi 1) 55 63) 43)) 0)
                   (logior +xl-fault+ +fsc-addr-size+))
                  ((and (= dev 1) (= unal 1)) (logior +xl-fault+ +fsc-align+))
                  (t (logior (logand va #xFFFFFFFFFFF) (ash (- 1 secure) 48) (ash dev 49)
                             (if (= dev 1) (ash 2 53) 0)))))
          (let* ((page (ash (if (= tbi 1) (logand va #x00FFFFFFFFFFFFFF) va) -12))
                 (idx (logand page 63))
                 (asid (if (= r 1)
                           (let ((t1 (if (= (bit-at tcr 22) 1) (sreg ttbr1-el1) (sreg ttbr0-el1))))
                             (if (= (bit-at tcr 36) 1) (bit-field t1 48 16) (bit-field t1 48 8)))
                           0))
                 (ctx (aref (a64-tlb-ctx cpu) idx))
                 (e (if (and (= (aref (a64-tlb-va cpu) idx) (logior (ash page 1) 1))
                             (= (logand ctx 7) (logior r (ash (- 1 secure) 2)))
                             (or (= (bit-at ctx 3) 0) (= (bit-field ctx 16 16) asid)))
                        (logior (aref (a64-tlb-pa cpu) idx) (ash (bit-field ctx 4 2) 56))
                        (a64-walk cpu va r secure asid acc tcr page idx))))
            (if (/= (logand e +xl-fault+) 0)
                e
                (let* ((info (logand e #xFFF))
                       (dev (bit-at info 5))
                       (f (if (and (= dev 1) (= unal 1) (= fetch 0))
                              +fsc-align+
                              (a64-perm cpu info r el acc secure))))
                  (if (/= f 0)
                      (logior +xl-fault+ f)
                      (logior (logand e #xFFFFFFFFF000) (logand va #xFFF) (ash (bit-at info 4) 48)
                              (ash dev 49) (ash (bit-field info 8 3) 50) (ash (bit-field e 56 2) 53))))))))))

;; the EL whose permissions an access has: EL0 for LDTR and STTR at EL1
(defmacro acc-el () `(if (and (= (a64-unpriv cpu) 1) (= (a64-el cpu) 1)) 0 (a64-el cpu)))

;; raise the abort of FSC at VA for an access ACC (a Data Abort; an
;; Instruction Abort for a fetch)
(defun a64-abort (cpu va fsc acc)
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 8) fsc) (type (unsigned-byte 8) acc))
  (unless (= (a64-exc cpu) +exc-refused+)
    (if (/= (logand acc +acc-fetch+) 0)
        (a64-pend-sync cpu +ec-iabort+ fsc 0 va)
        (a64-pend-sync cpu +ec-dabort+
                       (logior fsc (if (/= (logand acc (logior +acc-write+ +acc-maint+ +acc-zva+)) 0) #x40 0)
                               (if (/= (logand acc +acc-maint+) 0) #x100 0))
                       0 va)))
  nil)

(defmacro a64-unless-plain (form)
  "FORM, an access of CPU that is more than plain memory; while *A64-PLAIN* its instruction gives up instead"
  `(if (/= *a64-plain* 0) (progn (setf (a64-exc cpu) +exc-sync+) 0) ,form))

;; the alignment check of SCTLR_ELx.A for the regime of the current EL
(defmacro strict-align ()
  `(bit-at (let ((el (a64-el cpu))) (if (< el 2) (sreg sctlr-el1) (if (= el 2) (sreg sctlr-el2) (sreg sctlr-el3)))) 1))

(declaim (notinline a64-read-miss a64-read-unaligned a64-write-miss a64-write-slow))

(defun a64-unaligned-keep (cpu va p store)
  "the page of an unaligned access at VA, whose first byte A64-TRANSLATE found at P, kept as an aligned access keeps it"
  (declare (type a64 cpu) (type (unsigned-byte 64) va p) (type u32 store))
  (let ((el (acc-el)) (page (logand p #xFFFFFFFFF000)))
    (when (and (/= *a64-code-watch* 0) (= (bit-at p 49) 0) (< el 2) (= (bit-at (sreg sctlr-el1) 0) 1)
               (= (bit-at (sreg hcr-el2) 27) 0) (/= (a64-bus-data-direct-p page (bit-at p 48) store) 0))
      (a64-page-keep cpu va page el store)))
  nil)

(defun a64-read-unaligned (cpu va bytes)
  "slow path of A64-READ for unaligned accesses (strict alignment fault or byte-by-byte)"
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 8) bytes))
  (block rd
    (if (= (strict-align) 1)
        (progn (a64-abort cpu va +fsc-align+ 0) 0)
        (let ((v 0))
          (declare (type (unsigned-byte 64) v))
          (dotimes (i bytes)
            (let* ((a (wrap 64 (+ va i))) (p (a64-translate cpu a +acc-unaligned+ (acc-el))))
              (when (/= (logand p +xl-fault+) 0)
                (a64-abort cpu a (logand p 63) 0)
                (return-from rd 0))
              (setq v (logior v (ash (a64-bus-read8 (logand p #xFFFFFFFFFFFF) (bit-at p 48)) (* 8 i))))
              (when (= i 0) (a64-unaligned-keep cpu va p 0))))
          v))))

(defun a64-read-miss (cpu va bytes idx key)
  "slow path of aligned A64-READ on L0 data read page cache miss"
  (declare (type a64 cpu) (type (unsigned-byte 64) va key) (type (unsigned-byte 8) bytes) (type u32 idx))
  (let* ((el (acc-el))
         (p (a64-translate cpu va 0 el)))
    (if (/= (logand p +xl-fault+) 0)
        (progn (a64-abort cpu va (logand p 63) 0) 0)
        (let* ((pa (logand p #xFFFFFFFFFFFF))
               (ns (bit-at p 48))
               (dev (bit-at p 49))
               (r (if (< el 2) 1 el))
               (sctlr (regime-sctlr r))
               (mmu-on (and (/= (logand sctlr 1) 0)
                            (not (and (= r 1) (= (a64-el2-enabled cpu) 1)
                                      (= (bit-at (sreg hcr-el2) 27) 1))))))
          (if (and mmu-on (= dev 0))
              (let* ((pa-page (logand pa #xFFFFFFFFF000))
                     (direct (a64-bus-data-direct-p pa-page ns 0)))
                (setf (aref *a64-dr-tag* idx) key
                      (aref *a64-dr-pa* idx) (logior pa-page (ash ns 48) (ash direct 49)))
                (when (and (/= direct 0) (/= *a64-code-watch* 0)) (a64-page-keep cpu va pa-page el 0))
                (if (/= direct 0)
                    (case bytes
                      (1 (wmem-read 8 pa :le))
                      (2 (wmem-read 16 pa :le))
                      (4 (wmem-read 32 pa :le))
                      (t (wmem-read 64 pa :le)))
                    (case bytes
                      (1 (a64-bus-read8 pa ns))
                      (2 (a64-bus-read16 pa ns))
                      (4 (a64-bus-read32 pa ns))
                      (t (a64-bus-read64 pa ns)))))
              (case bytes
                (1 (a64-bus-read8 pa ns))
                (2 (a64-bus-read16 pa ns))
                (4 (a64-bus-read32 pa ns))
                (t (a64-bus-read64 pa ns))))))))

(defun a64-read (cpu va bytes)
  "a data read of BYTES (1, 2, 4, 8) at VA, translated -> the value; on a fault the abort is
   pending (A64-EXC) and the value 0"
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 8) bytes))
  (if (= (logand va (- bytes 1)) 0)
      (let* ((idx (logior (ash (a64-core-slot cpu) 6) (logand (ash va -12) 63)))
             (key (logior (logand va #xFFFFFFFFFFFFF000) (ash (acc-el) 2) 1)))
        (declare (type u32 idx) (type u64 key))
        (if (= (aref *a64-dr-tag* idx) key)
            (let* ((e (aref *a64-dr-pa* idx))
                   (pa (logior (logand e #xFFFFFFFFF000) (logand va #xFFF))))
              (declare (type u64 e pa))
              (if (/= (bit-at e 49) 0)
                  (progn
                    (when (/= *a64-code-watch* 0) (a64-page-keep cpu va (logand e #xFFFFFFFFF000) (acc-el) 0))
                    (case bytes
                      (1 (wmem-read 8 pa :le))
                      (2 (wmem-read 16 pa :le))
                      (4 (wmem-read 32 pa :le))
                      (t (wmem-read 64 pa :le))))
                  (let ((ns (bit-at e 48)))
                    (a64-unless-plain
                     (case bytes
                       (1 (a64-bus-read8 pa ns))
                       (2 (a64-bus-read16 pa ns))
                       (4 (a64-bus-read32 pa ns))
                       (t (a64-bus-read64 pa ns)))))))
            (a64-unless-plain (a64-read-miss cpu va bytes idx key))))
      (a64-unless-plain (a64-read-unaligned cpu va bytes))))

(defun a64-write-slow (cpu va bytes v)
  "slow path of A64-WRITE for unaligned accesses or active watchpoints"
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 8) bytes) (type (unsigned-byte 64) v))
  (block wr
    (if (= (logand va (- bytes 1)) 0)
        (let ((p (a64-translate cpu va +acc-write+ (acc-el))))
          (if (/= (logand p +xl-fault+) 0)
              (a64-abort cpu va (logand p 63) +acc-write+)
              (let ((pa (logand p #xFFFFFFFFFFFF)) (ns (bit-at p 48)))
                (a64-watch-check cpu va pa bytes v)
                (case bytes
                  (1 (a64-bus-write8 pa ns (wrap 8 v)))
                  (2 (a64-bus-write16 pa ns (wrap 16 v)))
                  (4 (a64-bus-write32 pa ns (wrap 32 v)))
                  (t (a64-bus-write64 pa ns v)))
                (a64-code-note pa bytes))))
        (if (= (strict-align) 1)
            (a64-abort cpu va +fsc-align+ +acc-write+)
            (dotimes (i bytes)
              (let* ((a (wrap 64 (+ va i))) (p (a64-translate cpu a (logior +acc-write+ +acc-unaligned+) (acc-el))))
                (when (/= (logand p +xl-fault+) 0)
                  (a64-abort cpu a (logand p 63) +acc-write+)
                  (return-from wr nil))
                (let ((bpa (logand p #xFFFFFFFFFFFF)))
                  (a64-watch-check cpu a bpa 1 (wrap 8 (ash v (- (* 8 i)))))
                  (a64-bus-write8 bpa (bit-at p 48) (wrap 8 (ash v (- (* 8 i)))))
                  (when (= i 0) (a64-unaligned-keep cpu va p 1))
                  (a64-code-note bpa 1)))))))
  nil)

(defun a64-write-miss (cpu va bytes v core idx key)
  "slow path of aligned unwatched A64-WRITE on L0 data write page cache miss"
  (declare (type a64 cpu) (type (unsigned-byte 64) va v key) (type (unsigned-byte 8) bytes) (type u32 core idx))
  (let* ((el (acc-el))
         (p (a64-translate cpu va +acc-write+ el)))
    (if (/= (logand p +xl-fault+) 0)
        (a64-abort cpu va (logand p 63) +acc-write+)
        (let* ((pa (logand p #xFFFFFFFFFFFF))
               (ns (bit-at p 48))
               (dev (bit-at p 49))
               (r (if (< el 2) 1 el))
               (sctlr (regime-sctlr r))
               (mmu-on (and (/= (logand sctlr 1) 0)
                            (not (and (= r 1) (= (a64-el2-enabled cpu) 1)
                                      (= (bit-at (sreg hcr-el2) 27) 1))))))
          (if (and mmu-on (= dev 0))
              (let* ((pa-page (logand pa #xFFFFFFFFF000))
                     (direct (a64-bus-data-direct-p pa-page ns 1)))
                (setf (aref *a64-dw-tag* idx) key
                      (aref *a64-dw-pa* idx) (logior pa-page (ash ns 48) (ash direct 49)))
                (when (and (/= direct 0) (/= *a64-code-watch* 0)) (a64-page-keep cpu va pa-page el 1))
                (if (and (/= direct 0)
                         (= (logand *a64-excl-mask* (wrap 32 (lognot (ash 1 core)))) 0))
                    (case bytes
                      (1 (wmem-write 8 pa (wrap 8 v) :le))
                      (2 (wmem-write 16 pa (wrap 16 v) :le))
                      (4 (wmem-write 32 pa (wrap 32 v) :le))
                      (t (wmem-write 64 pa v :le)))
                    (case bytes
                      (1 (a64-bus-write8 pa ns (wrap 8 v)))
                      (2 (a64-bus-write16 pa ns (wrap 16 v)))
                      (4 (a64-bus-write32 pa ns (wrap 32 v)))
                      (t (a64-bus-write64 pa ns v))))
                (a64-code-note pa bytes))
              (progn
                (case bytes
                  (1 (a64-bus-write8 pa ns (wrap 8 v)))
                  (2 (a64-bus-write16 pa ns (wrap 16 v)))
                  (4 (a64-bus-write32 pa ns (wrap 32 v)))
                  (t (a64-bus-write64 pa ns v)))
                (a64-code-note pa bytes))))))
  nil)

(defun a64-write (cpu va bytes v)
  "a data write of the BYTES (1, 2, 4, 8) low bytes of V at VA, translated; on a fault the
   abort is pending (A64-EXC) and nothing more written"
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 8) bytes) (type (unsigned-byte 64) v))
  (if (and (= (logand va (- bytes 1)) 0)
           (= (logior *a64-watch-va* *a64-watch-pa*) 0))
      (let* ((core (a64-core-slot cpu))
             (idx (logior (ash core 6) (logand (ash va -12) 63)))
             (key (logior (logand va #xFFFFFFFFFFFFF000) (ash (acc-el) 2) 1)))
        (declare (type u32 core idx) (type u64 key))
        (if (= (aref *a64-dw-tag* idx) key)
            (let* ((e (aref *a64-dw-pa* idx))
                   (pa (logior (logand e #xFFFFFFFFF000) (logand va #xFFF))))
              (declare (type u64 e pa))
              (if (and (/= (bit-at e 49) 0)
                       (= (logand *a64-excl-mask* (wrap 32 (lognot (ash 1 core)))) 0))
                  (progn
                    (case bytes
                      (1 (wmem-write 8 pa (wrap 8 v) :le))
                      (2 (wmem-write 16 pa (wrap 16 v) :le))
                      (4 (wmem-write 32 pa (wrap 32 v) :le))
                      (t (wmem-write 64 pa v :le)))
                    (when (/= *a64-code-watch* 0)
                      (a64-page-keep cpu va (logand e #xFFFFFFFFF000) (acc-el) 1)
                      (a64-code-written pa bytes)))
                  (let ((ns (bit-at e 48)))
                    (a64-unless-plain
                     (progn
                       (case bytes
                         (1 (a64-bus-write8 pa ns (wrap 8 v)))
                         (2 (a64-bus-write16 pa ns (wrap 16 v)))
                         (4 (a64-bus-write32 pa ns (wrap 32 v)))
                         (t (a64-bus-write64 pa ns v)))
                       (a64-code-note pa bytes))))))
            (a64-unless-plain (a64-write-miss cpu va bytes v core idx key))))
      (a64-unless-plain (a64-write-slow cpu va bytes v)))
  nil)

;; the accesses of 16 bytes: two of 8, the low one first
(defun a64-read-q (cpu va)
  "a data read of 16 bytes at VA, as A64-READ's"
  (declare (type a64 cpu) (type (unsigned-byte 64) va))
  (let ((lo (a64-read cpu va 8)))
    (declare (type (unsigned-byte 64) lo))
    (the (unsigned-byte 128)
         (if (/= (a64-exc cpu) 0) 0 (logior lo (ash (the (unsigned-byte 128) (a64-read cpu (wrap 64 (+ va 8)) 8)) 64))))))

(defun a64-write-q (cpu va v)
  "a data write of the 16 bytes V at VA, as A64-WRITE's"
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 128) v))
  (a64-write cpu va 8 (wrap 64 v))
  (when (= (a64-exc cpu) 0) (a64-write cpu (wrap 64 (+ va 8)) 8 (wrap 64 (ash v -64))))
  nil)

;; LDTR's and STTR's: at EL1 with EL0's permissions, elsewhere the plain ones
(defun a64-user-read (cpu va bytes)
  "A64-READ as EL0's"
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 8) bytes))
  (setf (a64-unpriv cpu) 1)
  (let ((v (a64-read cpu va bytes)))
    (declare (type (unsigned-byte 64) v))
    (setf (a64-unpriv cpu) 0)
    v))

(defun a64-user-write (cpu va bytes v)
  "A64-WRITE as EL0's"
  (declare (type a64 cpu) (type (unsigned-byte 64) va v) (type (unsigned-byte 8) bytes))
  (setf (a64-unpriv cpu) 1)
  (a64-write cpu va bytes v)
  (setf (a64-unpriv cpu) 0)
  nil)

(defun a64-check-aligned (cpu va bytes acc)
  "an access that must be aligned (an exclusive, an acquire or a release): unaligned, the
   Alignment fault is pending -> 1; else 0"
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 8) bytes) (type (unsigned-byte 8) acc))
  (if (= (logand va (- bytes 1)) 0) 0 (progn (a64-abort cpu va +fsc-align+ acc) 1)))

(defun a64-pa-of (cpu va acc)
  "VA translated for ACC at the access's EL -> the PA with NS at 48; a fault pending (0)"
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 8) acc))
  (let ((p (a64-translate cpu va acc (acc-el))))
    (if (/= (logand p +xl-fault+) 0)
        (progn (a64-abort cpu va (logand p 63) acc) 0)
        (logand p #x1FFFFFFFFFFFF))))

(defun a64-load-pa (cpu va)
  "the PA of a load at VA; a fault pending (0)"
  (declare (type a64 cpu) (type (unsigned-byte 64) va))
  (logand (a64-pa-of cpu va 0) #xFFFFFFFFFFFF))

(defun a64-store-pa (cpu va)
  "the PA of a store at VA; a fault pending (0)"
  (declare (type a64 cpu) (type (unsigned-byte 64) va))
  (logand (a64-pa-of cpu va +acc-write+) #xFFFFFFFFFFFF))

(declaim (notinline a64-fetch-miss))
(defun a64-fetch-miss (cpu pc slot key)
  "slow path of A64-FETCH on L0 fetch page cache miss or unaligned PC"
  (declare (type a64 cpu) (type (unsigned-byte 64) pc key) (type u32 slot))
  (if (/= (logand pc 3) 0)
      (progn (a64-pend-sync cpu +ec-pc-align+ 0 0 pc) 0)
      (let* ((el (a64-el cpu))
             (p (a64-translate cpu pc +acc-fetch+ el)))
        (if (/= (logand p +xl-fault+) 0)
            (progn (a64-abort cpu pc (logand p 63) +acc-fetch+) 0)
            (let* ((pa (logand p #xFFFFFFFFFFFF))
                   (ns (bit-at p 48))
                   (r (if (< el 2) 1 el))
                   (sctlr (regime-sctlr r))
                   (mmu-on (and (/= (logand sctlr 1) 0)
                                (not (and (= r 1) (= (a64-el2-enabled cpu) 1)
                                          (= (bit-at (sreg hcr-el2) 27) 1))))))
              (if mmu-on
                  (let* ((pa-page (logand pa #xFFFFFFFFF000))
                         (direct (a64-bus-fetch-direct-p pa-page ns)))
                    (setf (aref *a64-fetch-tag* slot) key
                          (aref *a64-fetch-pa* slot) (logior pa-page (ash ns 48) (ash direct 49)))
                    (if (/= direct 0)
                        (wmem-read 32 pa :le)
                        (a64-bus-read32 pa ns)))
                  (a64-bus-read32 pa ns)))))))

(defun a64-fetch-pa (cpu pc)
  "translate PC for instruction fetch without raising an exception -> PA page | (NS << 48) | (direct << 49),
   or +XL-FAULT+ on unaligned PC, translation/permission fault, or refusal"
  (declare (type a64 cpu) (type (unsigned-byte 64) pc))
  (when (/= (logand pc 3) 0)
    (return-from a64-fetch-pa +xl-fault+))
  (let* ((slot (a64-core-slot cpu))
         (el (a64-el cpu))
         (key (logior (logand pc #xFFFFFFFFFFFFF000) (ash el 2) 1)))
    (declare (type u32 slot) (type (unsigned-byte 2) el) (type u64 key))
    (when (= (aref *a64-fetch-tag* slot) key)
      (return-from a64-fetch-pa (aref *a64-fetch-pa* slot)))
    (let* ((exc0 (a64-exc cpu)) (ref0 (a64-refused cpu))
           (p (a64-translate cpu pc +acc-fetch+ el)))
      (declare (type (unsigned-byte 8) exc0 ref0) (type u64 p))
      (if (or (/= (logand p +xl-fault+) 0) (/= (a64-exc cpu) exc0))
          (progn (setf (a64-exc cpu) exc0 (a64-refused cpu) ref0)
                 +xl-fault+)
          (let* ((pa-page (logand p #xFFFFFFFFF000))
                 (ns (bit-at p 48))
                 (r (if (< el 2) 1 el))
                 (sctlr (regime-sctlr r))
                 (mmu-on (and (/= (logand sctlr 1) 0)
                              (not (and (= r 1) (= (a64-el2-enabled cpu) 1)
                                        (= (bit-at (sreg hcr-el2) 27) 1)))))
                 (direct (if mmu-on (a64-bus-fetch-direct-p pa-page ns) 0))
                 (entry (logior pa-page (ash ns 48) (ash (if (/= direct 0) 1 0) 49))))
            (declare (type u64 pa-page entry) (type (unsigned-byte 1) ns))
            (when mmu-on
              (setf (aref *a64-fetch-tag* slot) key
                    (aref *a64-fetch-pa* slot) entry))
            entry)))))

(defun a64-fetch (cpu pc)
  "the instruction at PC: a PC alignment fault, or the translated fetch -> the word; on a
   fault the exception is pending (A64-EXC) and the word 0"
  (declare (type a64 cpu) (type (unsigned-byte 64) pc))
  (let* ((slot (a64-core-slot cpu))
         (key (logior (logand pc #xFFFFFFFFFFFFF000)
                      (ash (logand pc 3) 4)
                      (ash (a64-el cpu) 2)
                      1)))
    (declare (type u32 slot) (type u64 key))
    (if (= (aref *a64-fetch-tag* slot) key)
        (let* ((e (aref *a64-fetch-pa* slot))
               (pa (logior (logand e #xFFFFFFFFF000) (logand pc #xFFC))))
          (declare (type u64 e pa))
          (if (/= (bit-at e 49) 0)
              (wmem-read 32 pa :le)
              (a64-unless-plain (a64-bus-read32 pa (bit-at e 48)))))
        (a64-unless-plain (a64-fetch-miss cpu pc slot key)))))

(defun a64-dc-zva (cpu va)
  "DC ZVA: the 64-byte block holding VA zeroed (DCZID_EL0's 2^4 words), as one write
   (Device memory: an Alignment fault); a fault pending"
  (declare (type a64 cpu) (type (unsigned-byte 64) va))
  (let* ((base (logand va (wrap 64 (lognot 63))))
         (p (a64-translate cpu base (logior +acc-write+ +acc-zva+) (a64-el cpu))))
    (if (/= (logand p +xl-fault+) 0)
        (a64-abort cpu va (logand p 63) (logior +acc-write+ +acc-zva+))
        (let ((pa (logand p #xFFFFFFFFFFFF)))
          (a64-watch-check cpu base pa 64 0)
          (dotimes (i 8) (a64-bus-write64 (+ pa (* 8 i)) (bit-at p 48) 0))
          (a64-code-note pa 64))))
  nil)

(defun a64-at (cpu va el write)
  "AT S1E<EL>R (W when WRITE): PAR_EL1 := the translation of VA at EL: PA[47:12], NS 9, SH 8-7,
   the MAIR attribute 63-56 (F 0); or F 1 and the FST 6-1; bit 11 RES1 in both. No exception"
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 2) el) (type (unsigned-byte 1) write))
  (let ((p (a64-translate cpu va (if (= write 1) +acc-write+ 0) el)))
    (unless (= (a64-exc cpu) +exc-refused+)
      (setf (sreg par-el1)
            (if (/= (logand p +xl-fault+) 0)
                (logior #x801 (ash (logand p 63) 1))
                ;; the attribute: MAIR's of the leaf; with the MMU off Device-nGnRnE (0),
                ;; or Normal Write-Back (#xFF) under HCR_EL2.DC
                (let* ((r (if (< el 2) 1 el))
                       (attr (if (= (logand (regime-sctlr r) 1) 0)
                                 (if (= (bit-at p 49) 1) 0 #xFF)
                                 (bit-field (regime-mair r) (* 8 (bit-field p 50 3)) 8))))
                  (logior (logand p #xFFFFFFFFF000) #x800 (ash (bit-at p 48) 9) (ash (bit-field p 53 2) 7)
                          (ash attr 56)))))))
  nil)

) ; when-a64-has
