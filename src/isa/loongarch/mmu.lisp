;;;; mmu.lisp - address translation of a system build: direct mode, DMW windows, STLB and MTLB, page faults, the TLB instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [LAREF] Vol. 1 ch. 5 (memory management) and 4.2.4-5 (the TLB and page walk
;;;; instructions). The TLB's sizes, its index and the choices that the manual leaves
;;;; free are [QEMU] target/loongarch cpu_helper.c and tcg/tlb_helper.c, whose la464
;;;; this follows:
;;;;
;;;;   - an address outside the 48-bit sign-extended range, in no window, is ADEF
;;;;     or ADEM;
;;;;   - the order of a page's checks: V, NX, NR, the privilege, D;
;;;;   - TLBRD does not load ASID from the entry, and clears it for an empty one;
;;;;   - TLBFILL takes an empty way, else the last one of another ASID, else one
;;;;     that a counter picks (QEMU: a random one).
;;;;
;;;; A fault sets LOONGARCH-EXC and the bad address registers and the caller leaves
;;;; the instruction (bus.lisp), so nothing after the access is done.
;;;;
;;;; LA-TRANSLATE keeps the pages it has translated: 512 places keyed by the page,
;;;; the access, the level and the mode, all dropped by LA-FLUSH-TRANSLATIONS
;;;; (csr.lisp) when the TLB or a register that they came from is written.

(in-package :isa.loongarch)

(defconstant +la-fetch+ 0)
(defconstant +la-read+ 1)
(defconstant +la-store+ 2)

(defconstant +la-stlb+ 2048)                          ; the STLB's entries, the MTLB's after them
(defconstant +la-tlb+ 2112)
(defconstant +la-va-mask+ #xFFFFFFFFFFFF)             ; VALEN 48

;;; ---- the physical memory: the machine's map redefines these (src/core/bus.lisp) ----------

(defbus la-phys loongarch :order :le :addr-width 64 :addr-mask #xFFFFFFFF :defmem nil)

(defmacro la-phys-read (n a) `(,(intern (format nil "LA-PHYS-READ~D" n) :isa.loongarch) (wrap 64 ,a)))
(defmacro la-phys-write (n a v)
  `(,(intern (format nil "LA-PHYS-WRITE~D" n) :isa.loongarch) (wrap 64 ,a) (wrap ,n ,v)))

;;; ---- faults ([LAREF] 5.4.3, 6.2) ----------------------------------------------------------

(defun la-page-fault (cpu va exc)
  "exception EXC of a page that the TLB has, or of a bad address"
  (declare (type loongarch cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 8) exc))
  (setf (loongarch-exc cpu) exc)
  (when (= (la-csr-bits dbg 0 1) 0) (setf (la-csr badv) va))
  (setf (la-csr tlbehi) (logand va #xFFFFFFFFFFFFE000))
  0)

(defun la-refill-fault (cpu va access)
  "no entry for VA: the TLB refill exception, which takes TLBR* and TLBRENTRY"
  (declare (type loongarch cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 32) access))
  (setf (loongarch-exc cpu) (la-invalid-exc access)
        (la-csr tlbrera) (logior (la-csr tlbrera) 1)
        (la-csr tlbrbadv) va
        (la-csr tlbrehi) (logior (logand (la-csr tlbrehi) #xFFFF000000001FFF)
                                 (logand va #x0000FFFFFFFFE000)))
  0)

(defun la-invalid-exc (access)
  "PIF, PIL or PIS: the page fault of ACCESS"
  (declare (type (unsigned-byte 32) access))
  (cond ((= access +la-fetch+) +exc-pif+) ((= access +la-read+) +exc-pil+) (t +exc-pis+)))

;;; ---- the TLB ------------------------------------------------------------------------------

(defmacro la-tlb-asid (misc) `(ldb (byte 10 1) ,misc))
(defmacro la-tlb-ps (misc) `(ldb (byte 6 48) ,misc))
(defmacro la-tlb-global (cpu i) `(logbitp 6 (aref (loongarch-tlb-lo0 ,cpu) ,i)))

(defun la-tlb-hit-p (cpu i va asid)
  "true when entry I is the page of VA in the address space ASID"
  (declare (type loongarch cpu) (type (unsigned-byte 32) i asid) (type (unsigned-byte 64) va))
  (let ((misc (aref (loongarch-tlb-misc cpu) i)))
    (declare (type (unsigned-byte 64) misc))
    (and (logbitp 0 misc)
         (or (la-tlb-global cpu i) (= (la-tlb-asid misc) asid))
         ;; an entry is a pair of pages: 2^(PS+1) bytes
         (= (ash (logxor (logand misc #x0000FFFFFFFFE000) (logand va #x0000FFFFFFFFE000))
                 (- (+ (logand (la-tlb-ps misc) 63) 1)))
            0))))

(defun la-stlb-set (cpu va)
  "the STLB set of VA, by STLBPS's page size"
  (declare (type loongarch cpu) (type (unsigned-byte 64) va))
  (wrap 32 (logand (ash (logand va +la-va-mask+) (- (+ (la-csr-bits stlbps 0 6) 1))) 255)))

(defun la-tlb-find (cpu va)
  "the index of the entry for VA under the current ASID, or -1"
  (declare (type loongarch cpu) (type (unsigned-byte 64) va))
  (let ((asid (wrap 32 (la-csr-bits asid 0 10))) (set (la-stlb-set cpu va)))
    (declare (type (unsigned-byte 32) asid set))
    (dotimes (way 8)
      (let ((i (+ (* way 256) set)))
        (when (la-tlb-hit-p cpu i va asid) (return-from la-tlb-find i))))
    (dotimes (k 64)
      (let ((i (+ +la-stlb+ k)))
        (when (la-tlb-hit-p cpu i va asid) (return-from la-tlb-find i))))
    -1))

(defun la-map (cpu va access plv)
  "the physical address of VA through the TLB, or a fault"
  (declare (type loongarch cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 32) access plv))
  (let ((i (la-tlb-find cpu va)))
    (declare (type (signed-byte 32) i))
    (when (< i 0) (return-from la-map (la-refill-fault cpu va access)))
    (let* ((ps (la-tlb-ps (aref (loongarch-tlb-misc cpu) i)))
           (pte (if (logbitp ps va) (aref (loongarch-tlb-lo1 cpu) i) (aref (loongarch-tlb-lo0 cpu) i)))
           (offset-mask (- (ash 1 ps) 1))
           (page-plv (ldb (byte 2 2) pte)))
      (declare (type (unsigned-byte 32) ps page-plv) (type (unsigned-byte 64) pte offset-mask))
      (cond ((not (logbitp 0 pte)) (la-page-fault cpu va (la-invalid-exc access)))
            ((and (= access +la-fetch+) (logbitp 62 pte)) (la-page-fault cpu va +exc-pnx+))
            ((and (= access +la-read+) (logbitp 61 pte)) (la-page-fault cpu va +exc-pnr+))
            ;; RPLV (bit 63): the page is its own level's alone
            ((if (logbitp 63 pte) (/= plv page-plv) (> plv page-plv)) (la-page-fault cpu va +exc-ppi+))
            ((and (= access +la-store+) (not (logbitp 1 pte))) (la-page-fault cpu va +exc-pme+))
            (t (logior (logand pte #x0000FFFFFFFFF000 (logxor offset-mask #xFFFFFFFFFFFFFFFF))
                       (logand va offset-mask)))))))

(defun la-walk (cpu va access plv)
  "the physical address of VA in mapped mode: a window, else the TLB"
  (declare (type loongarch cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 32) access plv))
  (dotimes (k 4)
    (let ((dmw (aref (loongarch-csr cpu) (+ +csr-dmw+ k))))
      (declare (type (unsigned-byte 64) dmw))
      (when (and (logbitp plv dmw) (= (ldb (byte 4 60) dmw) (ldb (byte 4 60) va)))
        (return-from la-walk (logand va +la-palen-mask+)))))
  (let ((high (ldb (byte 17 47) va)))
    (if (or (= high 0) (= high #x1FFFF))
        (la-map cpu va access plv)
        (la-page-fault cpu va (if (= access +la-fetch+) +exc-adef+ +exc-adem+)))))

(defun la-translate (cpu va access)
  "the physical address of VA for ACCESS at the current level. A fault sets LOONGARCH-EXC and gives 0"
  (declare (type loongarch cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 32) access))
  (let ((crmd (la-csr crmd)))
    (declare (type (unsigned-byte 64) crmd))
    (if (= (logand crmd #x10) 0)                      ; PG = 0: direct address mode
        (logand va +la-palen-mask+)
        (let* ((plv (wrap 32 (logand crmd 3)))
               (page (ash va -12))
               (tag (logior (ash page 6) (ash access 4) (ash plv 2) 1))
               (slot (wrap 32 (logior (logand page 127) (ash access 7)))))
          (declare (type (unsigned-byte 32) plv slot) (type (unsigned-byte 64) page tag))
          (if (and (= (aref (loongarch-tc-tag cpu) slot) tag)
                   (= (aref (loongarch-tc-was cpu) slot) (loongarch-tc-gen cpu)))
              (logior (aref (loongarch-tc-pa cpu) slot) (logand va 4095))
              (let ((pa (la-walk cpu va access plv)))
                (declare (type (unsigned-byte 64) pa))
                (when (= (loongarch-exc cpu) +exc-none+)
                  (setf (aref (loongarch-tc-tag cpu) slot) tag
                        (aref (loongarch-tc-was cpu) slot) (loongarch-tc-gen cpu)
                        (aref (loongarch-tc-pa cpu) slot) (logand pa #xFFFFFFFFFFFFF000)))
                pa))))))

(defun la-probe-store (cpu va)
  "the faults of a store at VA, with no store"
  (declare (type loongarch cpu) (type (unsigned-byte 64) va))
  (la-translate cpu va +la-store+)
  nil)

;;; ---- the accesses that bus.lisp makes of MEM and SET-MEM ----------------------------------
;;; An unaligned access is allowed (CPUCFG word 1 UAL). One that crosses a page translates
;;; both pages before it touches either.

;; a physical address that nothing answers: the machine's map calls LA-PHYS-ERROR, and the access that asked becomes ADEM,
;; or ADEF for a fetch, with its virtual address in BADV ([QEMU]'s loongarch_cpu_do_transaction_failed)
(defun la-phys-error (cpu)
  "nothing answers the physical address of the access under way: the machine's map calls this from LA-PHYS-READ and -WRITE"
  (declare (type loongarch cpu))
  (setf (loongarch-exc cpu) +exc-adem+)
  nil)

(defun la-bus-check (cpu va exc)
  "after the access of VA: a physical address that failed is exception EXC"
  (declare (type loongarch cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 8) exc))
  (when (/= (loongarch-exc cpu) +exc-none+)
    (setf (loongarch-exc cpu) exc)
    (when (= (la-csr-bits dbg 0 1) 0) (setf (la-csr badv) va)))
  nil)

(defun la-vread (cpu va n)
  "N bits (8-64) at the virtual address VA; a fault sets LOONGARCH-EXC and gives 0"
  (declare (type loongarch cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 32) n))
  (let ((bytes (ash n -3)) (pa (la-translate cpu va +la-read+)))
    (declare (type (unsigned-byte 32) bytes) (type (unsigned-byte 64) pa))
    (cond ((/= (loongarch-exc cpu) +exc-none+) 0)
          ((<= (+ (logand va 4095) bytes) 4096)
           (let ((v (case n (8 (la-phys-read 8 pa)) (16 (la-phys-read 16 pa)) (32 (la-phys-read 32 pa))
                      (t (la-phys-read 64 pa)))))
             (declare (type (unsigned-byte 64) v))
             (la-bus-check cpu va +exc-adem+)
             v))
          (t (let* ((next (wrap 64 (+ (logior va 4095) 1))) (first (- 4096 (wrap 32 (logand va 4095))))
                    (pb (la-translate cpu next +la-read+)) (v 0))
               (declare (type (unsigned-byte 64) next pb v) (type (unsigned-byte 32) first))
               (when (/= (loongarch-exc cpu) +exc-none+) (return-from la-vread 0))
               (dotimes (i bytes)
                 (let ((b (la-phys-read 8 (if (< i first) (+ pa i) (+ pb (- i first))))))
                   (declare (type (unsigned-byte 64) b))
                   (setq v (logior v (wrap 64 (ash b (* 8 i)))))))
               (la-bus-check cpu va +exc-adem+)
               v)))))

(defun la-vwrite (cpu va n v)
  "the low N bits (8-64) of V to the virtual address VA; a fault sets LOONGARCH-EXC and stores nothing"
  (declare (type loongarch cpu) (type (unsigned-byte 64) va v) (type (unsigned-byte 32) n))
  (let ((bytes (ash n -3)) (pa (la-translate cpu va +la-store+)))
    (declare (type (unsigned-byte 32) bytes) (type (unsigned-byte 64) pa))
    (cond ((/= (loongarch-exc cpu) +exc-none+) nil)
          ((<= (+ (logand va 4095) bytes) 4096)
           (case n (8 (la-phys-write 8 pa v)) (16 (la-phys-write 16 pa v)) (32 (la-phys-write 32 pa v))
             (t (la-phys-write 64 pa v)))
           (la-bus-check cpu va +exc-adem+))
          (t (let* ((next (wrap 64 (+ (logior va 4095) 1))) (first (- 4096 (wrap 32 (logand va 4095))))
                    (pb (la-translate cpu next +la-store+)))
               (declare (type (unsigned-byte 64) next pb) (type (unsigned-byte 32) first))
               (when (= (loongarch-exc cpu) +exc-none+)
                 (dotimes (i bytes)
                   (la-phys-write 8 (if (< i first) (+ pa i) (+ pb (- i first)))
                                  (logand (ash v (- (* 8 i))) 255)))
                 (la-bus-check cpu va +exc-adem+))))))
  nil)

(defun la-fetch (cpu pc)
  "the instruction word at PC; a fault, or ADEF for a PC that is no multiple of 4, sets LOONGARCH-EXC"
  (declare (type loongarch cpu) (type (unsigned-byte 64) pc))
  (if (/= (logand pc 3) 0)
      (progn (la-page-fault cpu pc +exc-adef+) 0)
      (let ((pa (la-translate cpu pc +la-fetch+)))
        (if (= (loongarch-exc cpu) +exc-none+)
            (let ((word (la-phys-read 32 pa)))
              (declare (type (unsigned-byte 32) word))
              (la-bus-check cpu pc +exc-adef+)
              word)
            0))))

;;; ---- the TLB instructions ([LAREF] 4.2.4) -------------------------------------------------

(defun la-tlbsrch (cpu)
  "TLBIDX.Index and NE from the entry for TLBEHI, or in a refill for TLBREHI"
  (declare (type loongarch cpu))
  (let ((i (la-tlb-find cpu (if (la-in-refill) (la-csr tlbrehi) (la-csr tlbehi)))))
    (declare (type (signed-byte 32) i))
    (cond ((< i 0) (set-la-csr-bits tlbidx 31 1 1))
          (t (set-la-csr-bits tlbidx 0 12 i)
             (set-la-csr-bits tlbidx 31 1 0))))
  nil)

(defun la-tlb-index (cpu)
  "TLBIDX.Index as an entry that the TLB has: beyond the last it is undefined, and wraps in the MTLB here"
  (declare (type loongarch cpu))
  (let ((i (wrap 32 (la-csr-bits tlbidx 0 12))))
    (declare (type (unsigned-byte 32) i))
    (if (< i +la-tlb+) i (+ +la-stlb+ (logand i 63)))))

(defun la-tlbrd (cpu)
  "the entry TLBIDX.Index to TLBIDX, TLBEHI, TLBELO0 and TLBELO1"
  (declare (type loongarch cpu))
  (let* ((i (la-tlb-index cpu)) (misc (aref (loongarch-tlb-misc cpu) i)))
    (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) misc))
    (cond ((logbitp 0 misc)
           (set-la-csr-bits tlbidx 31 1 0)
           (set-la-csr-bits tlbidx 24 6 (la-tlb-ps misc))
           (setf (la-csr tlbehi) (logand misc #x0000FFFFFFFFE000)
                 (la-csr tlbelo0) (aref (loongarch-tlb-lo0 cpu) i)
                 (la-csr tlbelo1) (aref (loongarch-tlb-lo1 cpu) i)))
          (t (set-la-csr-bits tlbidx 31 1 1)
             (set-la-csr-bits tlbidx 24 6 0)
             (set-la-csr-bits asid 0 10 0)
             (setf (la-csr tlbehi) 0 (la-csr tlbelo0) 0 (la-csr tlbelo1) 0)
             (la-flush-translations cpu))))
  nil)

(defun la-tlb-store (cpu i)
  "entry I from TLBREHI and TLBRELO* in a refill, else from TLBEHI, TLBELO* and TLBIDX.PS; ASID's space"
  (declare (type loongarch cpu) (type (unsigned-byte 32) i))
  (let* ((refill (la-in-refill))
         (hi (if refill (la-csr tlbrehi) (la-csr tlbehi)))
         (ps (if refill (la-csr-bits tlbrehi 0 6) (la-csr-bits tlbidx 24 6))))
    (declare (type (unsigned-byte 64) hi ps))
    (setf (aref (loongarch-tlb-misc cpu) i)
          (logior (ash ps 48) (logand hi #x0000FFFFFFFFE000) (ash (la-csr-bits asid 0 10) 1) 1)
          (aref (loongarch-tlb-lo0 cpu) i) (if refill (la-csr tlbrelo0) (la-csr tlbelo0))
          (aref (loongarch-tlb-lo1 cpu) i) (if refill (la-csr tlbrelo1) (la-csr tlbelo1)))
    (la-flush-translations cpu))
  nil)

(defun la-tlb-drop (cpu i)
  (declare (type loongarch cpu) (type (unsigned-byte 32) i))
  (setf (aref (loongarch-tlb-misc cpu) i) (logand (aref (loongarch-tlb-misc cpu) i) #xFFFFFFFFFFFFFFFE))
  nil)

(defun la-tlbwr (cpu)
  "the entry TLBIDX.Index written, or with TLBIDX.NE emptied"
  (declare (type loongarch cpu))
  (let ((i (la-tlb-index cpu)))
    (if (/= (la-csr-bits tlbidx 31 1) 0)
        (progn (la-tlb-drop cpu i) (la-flush-translations cpu))
        (la-tlb-store cpu i)))
  nil)

(defun la-tlb-victim (cpu first step count)
  "of the COUNT entries FIRST, FIRST + STEP ...: an empty one, else the last of another ASID, else the counter's"
  (declare (type loongarch cpu) (type (unsigned-byte 32) first step count))
  (let ((found -1) (asid (la-csr-bits asid 0 10)))
    (declare (type (signed-byte 32) found) (type (unsigned-byte 64) asid))
    (dotimes (k count)
      (let* ((i (+ first (* k step))) (misc (aref (loongarch-tlb-misc cpu) i)))
        (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) misc))
        (when (not (logbitp 0 misc)) (return-from la-tlb-victim i))
        (when (and (not (la-tlb-global cpu i)) (/= (la-tlb-asid misc) asid)) (setq found i))))
    (when (< found 0)
      (setf (loongarch-tlb-pick cpu) (wrap 32 (+ (loongarch-tlb-pick cpu) 1)))
      (setq found (+ first (* step (mod (loongarch-tlb-pick cpu) count)))))
    (wrap 32 found)))

(defun la-tlbfill (cpu)
  "a new entry where the hardware chooses: in the STLB when the page size is STLBPS's, else in the MTLB"
  (declare (type loongarch cpu))
  (let* ((refill (la-in-refill))
         (hi (if refill (la-csr tlbrehi) (la-csr tlbehi)))
         (ps (if refill (la-csr-bits tlbrehi 0 6) (la-csr-bits tlbidx 24 6))))
    (declare (type (unsigned-byte 64) hi ps))
    (la-tlb-store cpu (if (= ps (la-csr-bits stlbps 0 6))
                          (la-tlb-victim cpu (la-stlb-set cpu hi) 256 8)
                          (la-tlb-victim cpu +la-stlb+ 1 64))))
  nil)

(defun la-tlbclr (cpu all)
  "TLBFLUSH (ALL = 1) or TLBCLR (0: only this ASID's, not global): the STLB set, or the MTLB, that TLBIDX.Index is in"
  (declare (type loongarch cpu) (type (unsigned-byte 32) all))
  (let* ((i (la-tlb-index cpu)) (stlb (< i +la-stlb+)) (asid (la-csr-bits asid 0 10))
         (first (if stlb (logand i 255) +la-stlb+)) (step (if stlb 256 1)) (count (if stlb 8 64)))
    (declare (type (unsigned-byte 32) i first step count) (type (unsigned-byte 64) asid))
    (dotimes (k count)
      (let ((e (+ first (* k step))))
        (declare (type (unsigned-byte 32) e))
        (when (or (= all 1)
                  (and (not (la-tlb-global cpu e)) (= (la-tlb-asid (aref (loongarch-tlb-misc cpu) e)) asid)))
          (la-tlb-drop cpu e))))
    (la-flush-translations cpu))
  nil)

(defun la-invtlb (cpu op asid va)
  "INVTLB OP 0-6 ([LAREF] 4.2.4.7): the entries that OP names dropped"
  (declare (type loongarch cpu) (type (unsigned-byte 32) op asid) (type (unsigned-byte 64) va))
  (dotimes (i +la-tlb+)
    (let ((misc (aref (loongarch-tlb-misc cpu) i)) (global (la-tlb-global cpu i)))
      (declare (type (unsigned-byte 64) misc))
      (when (and (logbitp 0 misc)
                 (case op
                   ((0 1) t)
                   (2 global)
                   (3 (not global))
                   (4 (and (not global) (= (la-tlb-asid misc) asid)))
                   (5 (and (not global) (la-tlb-hit-p cpu i va asid)))
                   (t (la-tlb-hit-p cpu i va asid))))
        (la-tlb-drop cpu i))))
  (la-flush-translations cpu)
  nil)

;;; ---- the software page walk ([LAREF] 4.2.5, 5.4.5) ----------------------------------------

;; what a page table entry keeps in TLBRELO: V D PLV MAT G P W, PPN within PALEN, NR NX RPLV
(defconstant +la-pte-mask+ #xE000FFFFFFFFF1FF)

(defun la-dir-field (cpu level width)
  "PWCL's or PWCH's base (WIDTH = 0) or width (1) of the table of LEVEL; 0 is the last, the page table"
  (declare (type loongarch cpu) (type (unsigned-byte 32) level width))
  (let ((w (* 5 width)))
    (declare (type (unsigned-byte 32) w))
    (wrap 32 (case level
               (1 (logand (ash (la-csr pwcl) (- (+ 10 w))) 31))
               (2 (logand (ash (la-csr pwcl) (- (+ 20 w))) 31))
               (3 (logand (ash (la-csr pwch) (- (* 6 width))) 63))
               (4 (logand (ash (la-csr pwch) (- (+ 12 (* 6 width)))) 63))
               (t (logand (ash (la-csr pwcl) (- w)) 31))))))

(defun la-dir-index (cpu level)
  "the index of TLBRBADV in the table of LEVEL"
  (declare (type loongarch cpu) (type (unsigned-byte 32) level))
  (logand (ash (la-csr tlbrbadv) (- (la-dir-field cpu level 0)))
          (- (ash 1 (la-dir-field cpu level 1)) 1)))

(defun la-lddir (cpu base level)
  "LDDIR: the next table's address from the table of LEVEL at BASE; a huge page entry passes with its level
   in bits 13-14. A load that faults sets LOONGARCH-EXC"
  (declare (type loongarch cpu) (type (unsigned-byte 64) base) (type (unsigned-byte 32) level))
  (cond ((or (= level 0) (> level 4)) base)
        ((logbitp 6 base)
         (if (or (= level 4) (/= (ldb (byte 2 13) base) 0))
             base
             (logior base (ash level 13))))
        (t (logand (la-vread cpu (logior (logand base +la-palen-mask+) (ash (la-dir-index cpu level) 3)) 64)
                   +la-palen-mask+))))

(defun la-ldpte (cpu base odd)
  "LDPTE: the even or odd page's entry to TLBRELO0 or TLBRELO1, and the page size to TLBREHI.PS"
  (declare (type loongarch cpu) (type (unsigned-byte 64) base) (type (unsigned-byte 32) odd))
  (let ((pte 0) (ps 0))
    (declare (type (unsigned-byte 64) pte) (type (unsigned-byte 32) ps))
    (cond ((logbitp 6 base)
           ;; a huge page: one entry for the pair, each half of 2^PS bytes; HGLOBAL (12) becomes G (6)
           (let ((level (wrap 32 (ldb (byte 2 13) base))))
             (declare (type (unsigned-byte 32) level))
             (setq ps (wrap 32 (- (+ (la-dir-field cpu level 0) (la-dir-field cpu level 1)) 1))
                   pte (logand base #xFFFFFFFFFFFF8FBF +la-pte-mask+))
             (when (logbitp 12 base) (setq pte (logior pte #x40)))
             (unless (la-page-size-p ps) (return-from la-ldpte nil))
             (when (= odd 1) (setq pte (wrap 64 (+ pte (ash 1 ps)))))))
          (t (let ((index (logior (logand (la-dir-index cpu 0) #xFFFFFFFFFFFFFFFE) odd)))
               (declare (type (unsigned-byte 64) index))
               (setq ps (la-dir-field cpu 0 0)
                     pte (logand (la-vread cpu (logior (logand base +la-palen-mask+) (ash index 3)) 64)
                                 +la-pte-mask+))
               (when (/= (loongarch-exc cpu) +exc-none+) (return-from la-ldpte nil)))))
    (if (= odd 1) (setf (la-csr tlbrelo1) pte) (setf (la-csr tlbrelo0) pte))
    (set-la-csr-bits tlbrehi 0 6 ps))
  nil)
