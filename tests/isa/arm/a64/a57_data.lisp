;;;; a57_data.lisp - the a57 model's per-core L0 data read/write page caches, permissions, unaligned, device, watchpoints and exclusive snooping.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies that A64-READ and A64-WRITE's per-core 64-slot L0 data page caches
;;;; stay architecturally identical to full translation and bus accesses across:
;;;; direct wide-space reads/writes (1/2/4/8 B), separate read/write permission
;;;; tags (RO page fault on write), EL0/EL1 and LDTR/STTR unprivileged checks,
;;;; Device memory bypass, unaligned accesses (same-page, cross-page, SCTLR.A=1),
;;;; watchpoint bypass, cross-core exclusive monitor snooping (*A64-EXCL-MASK*),
;;;; TLBI / MSR / A64-DATA-FLUSH-ALL invalidation, and multi-core non-IS vs IS TLBI.
(in-package :isa.a64)

(defvar *fails* 0)
(defvar *cpu* (make-a64))
(defvar *bus-reads* 0)
(defvar *bus-writes* 0)
(defvar *direct-on* 0)
(defvar *snoop-target* nil)

(defun want (what got expected)
  (format t "~50A ~16,'0X~:[  WRONG, want ~16,'0X~;~]~%" what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))

(defun snoop-check (pa)
  (declare (type u64 pa))
  (when (and *snoop-target*
             (= (a64-excl-on *snoop-target*) 1)
             (= (logand (a64-excl-addr *snoop-target*) #xFFFFFFFFFFC0)
                (logand pa #xFFFFFFFFFFC0)))
    (a64-excl-clear *snoop-target*)
    (setf (a64-event *snoop-target*) 1))
  nil)

(defun a64-bus-read8 (pa ns)
  (declare (type u64 pa) (type u1 ns) (ignore ns))
  (incf *bus-reads*)
  (wmem-read 8 (logand pa #x7FFFFFFFFF) :le))
(defun a64-bus-read16 (pa ns)
  (declare (type u64 pa) (type u1 ns) (ignore ns))
  (incf *bus-reads*)
  (wmem-read 16 (logand pa #x7FFFFFFFFF) :le))
(defun a64-bus-read32 (pa ns)
  (declare (type u64 pa) (type u1 ns) (ignore ns))
  (incf *bus-reads*)
  (wmem-read 32 (logand pa #x7FFFFFFFFF) :le))
(defun a64-bus-read64 (pa ns)
  (declare (type u64 pa) (type u1 ns) (ignore ns))
  (incf *bus-reads*)
  (wmem-read 64 (logand pa #x7FFFFFFFFF) :le))

(defun a64-bus-write8 (pa ns v)
  (declare (type u64 pa) (type u1 ns) (type u8 v) (ignore ns))
  (incf *bus-writes*)
  (snoop-check pa)
  (wmem-write 8 (logand pa #x7FFFFFFFFF) v :le)
  nil)
(defun a64-bus-write16 (pa ns v)
  (declare (type u64 pa) (type u1 ns) (type u16 v) (ignore ns))
  (incf *bus-writes*)
  (snoop-check pa)
  (wmem-write 16 (logand pa #x7FFFFFFFFF) v :le)
  nil)
(defun a64-bus-write32 (pa ns v)
  (declare (type u64 pa) (type u1 ns) (type u32 v) (ignore ns))
  (incf *bus-writes*)
  (snoop-check pa)
  (wmem-write 32 (logand pa #x7FFFFFFFFF) v :le)
  nil)
(defun a64-bus-write64 (pa ns v)
  (declare (type u64 pa) (type u1 ns) (type u64 v) (ignore ns))
  (incf *bus-writes*)
  (snoop-check pa)
  (wmem-write 64 (logand pa #x7FFFFFFFFF) v :le)
  nil)

(defun a64-bus-fetch-direct-p (pa-page ns)
  (declare (type u64 pa-page) (type u1 ns) (ignore pa-page ns))
  *direct-on*)

(defun a64-bus-data-direct-p (pa-page ns write-p)
  (declare (type u64 pa-page) (type u1 ns write-p) (ignore pa-page ns write-p))
  *direct-on*)

(defun x (n) (aref (a64-x *cpu*) n))
(defun setx (n v) (setf (aref (a64-x *cpu*) n) v))
(defun sr (i) (aref (a64-sr *cpu*) i))
(defun setsr (i v) (setf (aref (a64-sr *cpu*) i) v))
(defun setpc (v) (setf (a64-pc *cpu*) v (a64-npc *cpu*) v))
(defun ec (i) (ash (sr i) -26))

;; MAIR_EL1 = #x00FF04: AttrIndx 0 = Device-nGnRnE (#x04), AttrIndx 1 = Normal WB (#xFF).
;; 4 KiB L3 pages (T0SZ=25, L1=#x80000, L2=#x81000, L3=#x82000):
;;   VA #x10000 -> PA #x10000 (code, Normal AttrIndx=1, EL1 RWX, AP=00)
;;   VA #x20000 -> PA #x30000 (Normal, EL1 RW, EL0 none: AP=00 -> #x30707)
;;   VA #x21000 -> PA #x31000 (Normal, EL1 RO, EL0 none: AP=10 -> #x31787)
;;   VA #x22000 -> PA #x32000 (Normal, EL1+EL0 RW:       AP=01 -> #x32747)
;;   VA #x23000 -> PA #x33000 (Device AttrIndx=0, EL1 RW: AP=00 -> #x33703)
;;   VA #x24000 -> unmapped (for cross-page fault test)
(defun setup-tables ()
  (wmem-write 64 #x80000 #x81003 :le)
  (wmem-write 64 #x81000 #x82003 :le)
  (wmem-write 64 (+ #x82000 (* 8 #x10)) #x10707 :le)
  (wmem-write 64 (+ #x82000 (* 8 #x20)) #x30707 :le)
  (wmem-write 64 (+ #x82000 (* 8 #x21)) #x31787 :le)
  (wmem-write 64 (+ #x82000 (* 8 #x22)) #x32747 :le)
  (wmem-write 64 (+ #x82000 (* 8 #x23)) #x33703 :le)
  (wmem-write 64 (+ #x82000 (* 8 #x24)) 0 :le))

(defun enable-mmu (cpu va-pc)
  (setf (aref (a64-sr cpu) +sr-scr-el3+) #x401
        (aref (a64-sr cpu) +sr-hcr-el2+) (ash 1 31)
        (aref (a64-sr cpu) +sr-vbar-el1+) #x10800
        (aref (a64-sr cpu) +sr-mair-el1+) #xFF04
        (aref (a64-sr cpu) +sr-tcr-el1+) (logior 25 (ash 1 23))
        (aref (a64-sr cpu) +sr-ttbr0-el1+) #x80000)
  (a64-set-pstate cpu #x3C5)
  (setf (a64-pc cpu) va-pc (a64-npc cpu) va-pc)
  (setf (aref (a64-x cpu) 1) #x00C50839)
  (wmem-write 32 va-pc #xD5181001 :le) ; msr sctlr_el1, x1
  (a64-step cpu))

(setup-tables)
(setf (a64-mpidr *cpu*) #x80000000 (a64-rvbar *cpu*) #x10000)
(a64-reset *cpu*)
(enable-mmu *cpu* #x10000)

;;; ---- 1. Direct read/write hits (1, 2, 4, 8 bytes) bypass bus -------------------------
(setq *direct-on* 1 *bus-reads* 0 *bus-writes* 0)
;; str x0, [x1] (#xF9000020); ldr x2, [x1] (#xF9400022)
;; str w3, [x1, #8] (#xB9000823); ldr w4, [x1, #8] (#xB9400824)
;; strh w5, [x1, #12] (#x79001825); ldrh w6, [x1, #12] (#x79401826)
;; strb w7, [x1, #14] (#x39003827); ldrb w8, [x1, #14] (#x39403828)
(setx 1 #x20000)
(setx 0 #x1122334455667788)
(setx 3 #xAABBCCDD)
(setx 5 #xBEEF)
(setx 7 #x5A)
(wmem-write 32 #x10004 #xF9000020 :le)
(wmem-write 32 #x10008 #xF9400022 :le)
(wmem-write 32 #x1000C #xB9000823 :le)
(wmem-write 32 #x10010 #xB9400824 :le)
(wmem-write 32 #x10014 #x79001825 :le)
(wmem-write 32 #x10018 #x79401826 :le)
(wmem-write 32 #x1001C #x39003827 :le)
(wmem-write 32 #x10020 #x39403828 :le)
(dotimes (i 8) (a64-step *cpu*))
(want "direct 64-bit write/read roundtrip" (x 2) #x1122334455667788)
(want "direct 32-bit write/read roundtrip" (x 4) #xAABBCCDD)
(want "direct 16-bit write/read roundtrip" (x 6) #xBEEF)
(want "direct 8-bit write/read roundtrip" (x 8) #x5A)
(want "  direct data hits bypassed bus-write" *bus-writes* 0)
;; First walk of L1/L2/L3 for #x10000 and #x20000 did 6 bus reads; hits did 0 more
(let ((br0 *bus-reads*))
  (setpc #x10008)
  (a64-step *cpu*)
  (want "  cached direct data read: 0 new bus reads" (- *bus-reads* br0) 0))

;;; ---- 2. Separate read vs write tags: RO page faults on write -------------------------
(wmem-write 64 #x31000 #xCAFEBABE12345678 :le)
(setx 1 #x21000)
(setpc #x10008) ; ldr x2, [x1]
(a64-step *cpu*)
(want "RO page read succeeds" (x 2) #xCAFEBABE12345678)
(setpc #x10004) ; str x0, [x1] -> must fault!
(a64-step *cpu*)
(want "RO page write faults: DAbort EC #x25" (ec +sr-esr-el1+) #x25)
(want "  WnR=1 and level-3 perm DFSC (#x4F)" (logand (sr +sr-esr-el1+) #x7F) #x4F)
(want "  RO page memory unchanged" (wmem-read 64 #x31000 :le) #xCAFEBABE12345678)

;;; ---- 3. EL0 vs EL1 & LDTR/STTR unprivileged checks -----------------------------------
;; Page #x20000 is already cached at EL1 for both read and write.
;; LDTR x2, [x1] (#xF8400822) and STTR x0, [x1] (#xF8000820) at EL1 use EL0 perms -> must fault!
(setx 1 #x20000)
(setpc #x10030)
(wmem-write 32 #x10030 #xF8400822 :le) ; ldtr x2, [x1]
(a64-step *cpu*)
(want "ldtr on EL1-only cached page: EC #x25" (ec +sr-esr-el1+) #x25)
(want "  ldtr DFSC perm fault (#x0F)" (logand (sr +sr-esr-el1+) #x7F) #x0F)
(setpc #x10034)
(wmem-write 32 #x10034 #xF8000820 :le) ; sttr x0, [x1]
(a64-step *cpu*)
(want "sttr on EL1-only cached page: EC #x25" (ec +sr-esr-el1+) #x25)
(want "  sttr WnR=1 perm fault (#x4F)" (logand (sr +sr-esr-el1+) #x7F) #x4F)
;; On EL0+EL1 RW page #x22000, STTR and LDTR succeed
(setx 1 #x22000)
(setx 0 #x0102030405060708)
(setpc #x10034) (a64-step *cpu*) ; sttr
(setpc #x10030) (a64-step *cpu*) ; ldtr
(want "sttr/ldtr on EL0+EL1 RW page succeeds" (x 2) #x0102030405060708)

;;; ---- 4. Device memory pages never cached, always use bus -----------------------------
(setx 1 #x23000)
(setx 0 #xDEADBEEF)
(setpc #x10004) ; str x0, [x1]
(let ((bw0 *bus-writes*))
  (a64-step *cpu*)
  (setpc #x10004)
  (a64-step *cpu*)
  (want "Device page writes always hit bus (2 writes)" (- *bus-writes* bw0) 2))
(setpc #x10008) ; ldr x2, [x1]
(let ((br0 *bus-reads*))
  (a64-step *cpu*)
  (setpc #x10008)
  (a64-step *cpu*)
  (want "Device page reads always hit bus (2 reads)" (- *bus-reads* br0) 2))

;;; ---- 5. Unaligned accesses: same-page, cross-page fault, SCTLR.A=1 -------------------
;; Same-page unaligned write/read on cached page #x20000 (#x20003, 4 bytes)
(setx 1 #x20003)
(setx 3 #x13579BDF)
(setpc #x10040)
(wmem-write 32 #x10040 #xB9000023 :le) ; str w3, [x1]
(wmem-write 32 #x10044 #xB9400024 :le) ; ldr w4, [x1]
(let ((bw0 *bus-writes*))
  (a64-step *cpu*)
  (a64-step *cpu*)
  (want "same-page unaligned roundtrip" (x 4) #x13579BDF)
  (want "  unaligned write took byte bus path (4 B)" (- *bus-writes* bw0) 4))
;; Cross-page unaligned read at #x23FFC into unmapped #x24000? Use #x20FFC into #x21000 (mapped)
(wmem-write 32 #x30FFC #x44332211 :le)
(wmem-write 32 #x31000 #x88776655 :le)
(setx 1 #x20FFC)
(setpc #x10008) ; ldr x2, [x1] across #x20FFC..#x21003
(a64-step *cpu*)
(want "cross-page unaligned read spans two pages" (x 2) #x8877665544332211)
;; Cross-page unaligned read from #x22FFC into unmapped #x24000? Map #x23FFC -> use #x22FFC into #x23000 (Device -> align fault!)
(setx 1 #x22FFC)
(setpc #x10008) ; ldr x2, [x1] crosses into Device #x23000 -> Alignment fault!
(a64-step *cpu*)
(want "cross-page unaligned into Device: EC #x25" (ec +sr-esr-el1+) #x25)
(want "  FAR_EL1 is first byte of Device page #x23000" (sr +sr-far-el1+) #x23000)
(want "  DFSC alignment fault (#x21)" (logand (sr +sr-esr-el1+) #x3F) #x21)
;; SCTLR_EL1.A = 1 raises alignment fault on unaligned read inside cached page
(setpc #x10050)
(setx 1 (logior #x00C50839 2)) ; M=1, A=1
(wmem-write 32 #x10050 #xD5181001 :le) ; msr sctlr_el1, x1
(a64-step *cpu*)
(setx 1 #x20002)
(setpc #x10044) ; ldr w4, [x1]
(a64-step *cpu*)
(want "SCTLR_EL1.A=1 unaligned read: DFSC #x21" (logand (sr +sr-esr-el1+) #x3F) #x21)
;; Restore A=0
(setpc #x10050)
(setx 1 #x00C50839)
(a64-step *cpu*)

;;; ---- 6. Watchpoints bypass direct write fast path ------------------------------------
(setx 1 #x20000)
(setx 0 #x1111222233334444)
(setpc #x10004) ; populate write cache for #x20000
(a64-step *cpu*)
(setq *a64-watch-va* #x20000 *a64-watch-n* 0)
(setx 0 #x5555666677778888)
(setpc #x10004) ; str x0, [x1] -> must trigger watchpoint even though page was cached!
(a64-step *cpu*)
(want "VA watchpoint hit on cached direct page" *a64-watch-n* 1)
(setq *a64-watch-va* 0 *a64-watch-pa* #x30000 *a64-watch-n* 0)
(setpc #x10004)
(a64-step *cpu*)
(want "PA watchpoint hit on cached direct page" *a64-watch-n* 1)
(setq *a64-watch-pa* 0)

;;; ---- 7. Cross-core exclusive monitor snooping & WFE wake-up --------------------------
(let ((c0 (make-a64)) (c1 (make-a64)))
  (setf (a64-mpidr c0) #x80000000 (a64-rvbar c0) #x10000
        (a64-mpidr c1) #x80000001 (a64-rvbar c1) #x10000)
  (a64-reset c0)
  (a64-reset c1)
  (enable-mmu c0 #x10000)
  (enable-mmu c1 #x10000)
  (setq *direct-on* 1 *snoop-target* c1)
  ;; c0 populates its direct write cache for VA #x20000 -> PA #x30000
  (setf (aref (a64-x c0) 1) #x20000 (aref (a64-x c0) 0) #x10
        (a64-pc c0) #x10004 (a64-npc c0) #x10004)
  (setq *bus-writes* 0)
  (a64-step c0)
  (want "c0 direct write with no other excl: 0 bus wr" *bus-writes* 0)
  ;; c1 executes ldxr x0, [x1] (#xC85F7C20) on VA #x20000 (PA #x30000)
  (wmem-write 32 #x10060 #xC85F7C20 :le)
  (setf (aref (a64-x c1) 1) #x20000 (a64-event c1) 0
        (a64-pc c1) #x10060 (a64-npc c1) #x10060)
  (a64-step c1)
  (want "c1 ldxr sets excl-on and *a64-excl-mask*" (logand *a64-excl-mask* 2) 2)
  ;; Now c0 stores to already-cached VA #x20000 -> must snoop c1, clear excl-on, set event!
  (setf (aref (a64-x c0) 0) #x20 (a64-pc c0) #x10004 (a64-npc c0) #x10004)
  (a64-step c0)
  (want "c0 write snooped via bus (1 bus wr)" *bus-writes* 1)
  (want "  c1 excl-on cleared by snoop" (a64-excl-on c1) 0)
  (want "  c1 event set by snoop" (a64-event c1) 1)
  (want "  *a64-excl-mask* bit 1 cleared" (logand *a64-excl-mask* 2) 0)
  ;; c1's ldxr x0, [x1] and ldxp x0, x2, [x1] of a page that is not there: a Data Abort, with nothing else done
  (loop for (name word) in '(("ldxr" #xC85F7C20) ("ldxp" #xC87F0820)) do
    (wmem-write 32 #x10060 word :le)
    (setf (aref (a64-x c1) 0) #x5A (aref (a64-x c1) 1) #x24000 (aref (a64-x c1) 2) #x5B
          (a64-pc c1) #x10060 (a64-npc c1) #x10060)
    (a64-step c1)
    (want (format nil "c1 ~A of an unmapped page: a Data Abort" name)
          (ash (aref (a64-sr c1) (if (= (a64-el c1) 3) +sr-esr-el3+ +sr-esr-el1+)) -26) #x25)
    (want "  excl-on and *a64-excl-mask* stay clear" (logior (a64-excl-on c1) (logand *a64-excl-mask* 2)) 0)
    (want "  the first register is kept" (aref (a64-x c1) 0) #x5A)
    (want "  X2 is kept" (aref (a64-x c1) 2) #x5B))
  ;; Subsequent c0 write resumes direct fast path (0 new bus writes)
  (setf (aref (a64-x c0) 0) #x30 (a64-pc c0) #x10004 (a64-npc c0) #x10004)
  (a64-step c0)
  (want "c0 write resumes direct path after snoop" *bus-writes* 1)
  (want "  stored value visible in memory" (wmem-read 64 #x30000 :le) #x30)
  (setq *snoop-target* nil)

  ;;; ---- 8. Multi-core TLBI non-IS vs IS flushes data caches properly ------------------
  (defun a64-tlb-flush-others (cpu)
    (if (eq cpu c0) (a64-tlb-flush c1) (a64-tlb-flush c0))
    nil)
  (wmem-write 64 #x30000 #xAAAA :le)
  (wmem-write 64 #x34000 #xBBBB :le)
  ;; Both cores cache VA #x20000 -> PA #x30000 in data read cache
  (setf (aref (a64-x c0) 1) #x20000 (a64-pc c0) #x10008 (a64-npc c0) #x10008)
  (setf (aref (a64-x c1) 1) #x20000 (a64-pc c1) #x10008 (a64-npc c1) #x10008)
  (a64-step c0)
  (a64-step c1)
  ;; Remap VA #x20000 -> PA #x34000; c0 executes non-IS tlbi vmalle1
  (wmem-write 64 (+ #x82000 (* 8 #x20)) #x34707 :le)
  (wmem-write 32 #x10070 #xD508871F :le) ; tlbi vmalle1
  (wmem-write 32 #x10074 #xD508831F :le) ; tlbi vmalle1is
  (setf (a64-pc c0) #x10070 (a64-npc c0) #x10070)
  (a64-step c0)
  (setf (a64-pc c0) #x10008 (a64-npc c0) #x10008)
  (setf (a64-pc c1) #x10008 (a64-npc c1) #x10008)
  (a64-step c0)
  (a64-step c1)
  (want "non-IS tlbi: c0 reads remapped PA (#xBBBB)" (aref (a64-x c0) 2) #xBBBB)
  (want "non-IS tlbi: c1 keeps cached PA (#xAAAA)" (aref (a64-x c1) 2) #xAAAA)
  ;; c0 executes IS tlbi vmalle1is -> c1's data cache is flushed too
  (setf (a64-pc c0) #x10074 (a64-npc c0) #x10074)
  (a64-step c0)
  (setf (a64-pc c1) #x10008 (a64-npc c1) #x10008)
  (a64-step c1)
  (want "IS tlbi: c1 flushed and reads #xBBBB" (aref (a64-x c1) 2) #xBBBB)
  ;; A64-DATA-FLUSH-ALL re-queries A64-BUS-DATA-DIRECT-P without dropping fetch cache or TLB
  (setf (a64-pc c0) #x10008 (a64-npc c0) #x10008)
  (a64-step c0) ; ensure c0's fetch cache (direct=1) and TLB hold #x10000 and #x20000
  (setq *direct-on* 0)
  (a64-data-flush-all)
  (let ((br0 *bus-reads*))
    (setf (a64-pc c0) #x10008 (a64-npc c0) #x10008)
    (a64-step c0)
    (want "after data-flush-all direct=0: 1 bus read" (- *bus-reads* br0) 1)
    (setf (a64-pc c0) #x10008 (a64-npc c0) #x10008)
    (a64-step c0)
    (want "cached non-direct hit still uses bus (2)" (- *bus-reads* br0) 2)))

;;; ---- A64-RUN-PLAIN: the state of single steps ------------------------------------------------------
;; A loop of: ADD, STR, LDR, LDRB, STRH, STP, an LDP that walks into the next page, a load and a store of Device
;; memory, unaligned ones, LDXR, STXR, LDAR, a store that comes to the read-only page (a fault), MRS, MSR, DMB, NOP,
;; SVC, the vector registers, BL, RET and CBNZ. The handler at VBAR_EL1 + 200h: ELR_EL1 4 on, X17 one more, ERET
(defparameter *plain-prog*
  (coerce
    '(#x91001C00 #xF9000020 #xF9400022 #x39400C23 #x79002020 #xA9020820 #xA94020A7 #x910020A5 #xB94000CA
      #xB90004C0 #xF840102B #xF8029020 #xC85F7C2C #x9100058C #xC80D7C2C #xC8DFFC2E #xF90000A0 #xD53BD04F
      #x8B0001EF #xD51BD04F #xD5033BBF #xD503201F #xD4000061 #x91000694 #x910006B5 #x3DC00020 #x4EE08421
      #x3D800C21 #x9E620002 #x1E622863 #xFD002023 #x94000004 #xD1000529 #xB5FFFBE9 #x14000000 #xCA0002D6
      #xD65F03C0)
    'vector))
(defparameter *plain-handler* (coerce '(#xD5384030 #x91001210 #xD5184030 #x91000631 #xD69F03E0) 'vector))
(defparameter *plain-ran* 0)

(defun plain-state (most)
  "400 steps of the program, by A64-RUN-PLAIN for up to MOST at a time and A64-STEP between (0: by A64-STEP alone)"
  (loop for a from #x30000 below #x34000 by 8 do (wmem-write 64 a (* a 3) :le))
  (dotimes (i (length *plain-prog*)) (wmem-write 32 (+ #x10100 (* 4 i)) (aref *plain-prog* i) :le))
  (dotimes (i (length *plain-handler*)) (wmem-write 32 (+ #x10A00 (* 4 i)) (aref *plain-handler* i) :le))
  (setup-tables)
  (a64-data-flush-all)
  (a64-fetch-flush-all)
  (setq *a64-excl-mask* 0 *direct-on* 1)
  (let ((c (make-a64)) (n 0))
    (setf (a64-mpidr c) #x80000000)
    (a64-reset c)
    (dotimes (i 31) (setf (aref (a64-x c) i) i))
    (enable-mmu c #x10000)
    (setf (aref (a64-sr c) +sr-cpacr-el1+) #x300000
          (aref (a64-x c) 1) #x20000 (aref (a64-x c) 5) #x20FE0 (aref (a64-x c) 6) #x23000 (aref (a64-x c) 9) 20
          (a64-pc c) #x10100 (a64-npc c) #x10100)
    (setq *plain-ran* 0)
    (loop while (< n 400) do
      (when (> most 0)
        (let ((ran (a64-run-plain c (min most (- 399 n)))))
          (setq n (+ n ran) *plain-ran* (+ *plain-ran* ran))))
      (a64-step c)
      (setq n (+ n 1)))
    (list n (a64-pc c) (a64-pstate c) (a64-exc c) (a64-fpsr c) (coerce (a64-x c) 'list) (coerce (a64-v c) 'list)
          (coerce (a64-sr c) 'list)
          (loop for a from #x30000 below #x34000 by 8 collect (wmem-read 64 a :le)))))

(let ((steps (plain-state 0)))
  (want "the program took its faults and SVCs (more than 10)" (if (> (nth 17 (nth 5 steps)) 10) 1 0) 1)
  (dolist (most '(1 2 7 64 400))
    (want (format nil "plain runs of up to ~D: the state of single steps" most)
          (if (equal (plain-state most) steps) 1 0) 1))
  (want "most of the steps were plain" (if (> *plain-ran* 200) 1 0) 1))

(if (= *fails* 0) (format t "PASS~%") (format t "~D FAILED~%" *fails*))
