;;;; a57_fetch.lisp - the a57 model's L0 instruction fetch page cache, invalidation, direct RAM hook and interrupt fast path.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies that A64-FETCH's per-core L0 fetch page cache stays architecturally
;;;; identical to full translation across: same-page hits (including live stores to
;;;; the fetched page), cross-page misses, unaligned PC faults inside a cached page,
;;;; EL transitions (EL1-only code faulting at EL0), TLBI and MSR SCTLR/TTBR flushes,
;;;; multi-core isolation (non-IS vs IS TLBI), direct wide-RAM hook toggling via
;;;; A64-BUS-FETCH-DIRECT-P and A64-FETCH-FLUSH-ALL, and A64-TAKE-INTERRUPT fast check.
(in-package :isa.a64)

(defvar *fails* 0)
(defvar *cpu* (make-a64))
(defvar *bus-reads* 0)
(defvar *direct-on* 0)

(defun want (what got expected)
  (format t "~48A ~16,'0X~:[  WRONG, want ~16,'0X~;~]~%" what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))

;; Count bus reads to verify direct wide-space fetches bypass A64-BUS-READ32
(defun a64-bus-read32 (pa ns)
  (declare (type u64 pa) (type u1 ns) (ignore ns))
  (incf *bus-reads*)
  (wmem-read 32 (logand pa #x7FFFFFFFFF) :le))

(defun a64-bus-fetch-direct-p (pa-page ns)
  (declare (type u64 pa-page) (type u1 ns) (ignore pa-page ns))
  *direct-on*)

(defun x (n) (aref (a64-x *cpu*) n))
(defun setx (n v) (setf (aref (a64-x *cpu*) n) v))
(defun sr (i) (aref (a64-sr *cpu*) i))
(defun setsr (i v) (setf (aref (a64-sr *cpu*) i) v))
(defun pc () (a64-pc *cpu*))
(defun setpc (v) (setf (a64-pc *cpu*) v (a64-npc *cpu*) v))
(defun ec (i) (ash (sr i) -26))

;; Set up 4 KiB translation tables (T0SZ=25, L1=#x80000, L2=#x81000, L3=#x82000):
;;   VA #x10000 -> PA #x10000 (EL1 RWX, UXN=1 so EL0 cannot execute: AP=00, AF=1, Normal)
;;   VA #x11000 -> PA #x11000 (EL1 RWX, UXN=1)
;;   VA #x12000 -> PA #x12000 (EL1 RWX, EL0 RX: AP=11, UXN=0, AF=1, Normal)
(defun setup-tables ()
  (a64-bus-write64 #x80000 0 #x81003)
  (a64-bus-write64 #x81000 0 #x82003)
  (a64-bus-write64 (+ #x82000 (* 8 #x10)) 0 (logior #x10707 (ash 1 54)))
  (a64-bus-write64 (+ #x82000 (* 8 #x11)) 0 (logior #x11707 (ash 1 54)))
  (a64-bus-write64 (+ #x82000 (* 8 #x12)) 0 #x127C7))

(defun enable-mmu (cpu va-pc)
  (setf (aref (a64-sr cpu) +sr-scr-el3+) #x401
        (aref (a64-sr cpu) +sr-hcr-el2+) (ash 1 31)
        (aref (a64-sr cpu) +sr-vbar-el1+) #x11000
        (aref (a64-sr cpu) +sr-mair-el1+) #xFF04
        (aref (a64-sr cpu) +sr-tcr-el1+) (logior 25 (ash 1 23))
        (aref (a64-sr cpu) +sr-ttbr0-el1+) #x80000)
  (a64-set-pstate cpu #x3C5)
  (setf (a64-pc cpu) va-pc (a64-npc cpu) va-pc)
  ;; msr sctlr_el1, x1 with M=1
  (setf (aref (a64-x cpu) 1) #x00C50839)
  (a64-bus-write32 va-pc 0 #xD5181001)
  (a64-step cpu))

(setup-tables)
(setf (a64-mpidr *cpu*) #x80000000 (a64-rvbar *cpu*) #x10000)
(a64-reset *cpu*)
(enable-mmu *cpu* #x10000)

;;; ---- 1. Direct RAM fetch fast path hit & live self-modifying code ----------------------
(setq *direct-on* 1 *bus-reads* 0)
;; 10004: add x0, x0, #1 (#x91000400) -> cache miss (direct=1, reads wmem directly)
;; 10008: add x0, x0, #2 (#x91000800) -> cache hit (reads wmem directly, 0 bus reads)
(setx 0 10)
(a64-bus-write32 #x10004 0 #x91000400)
(a64-bus-write32 #x10008 0 #x91000800)
(a64-step *cpu*)
(want "direct fetch miss: add x0, x0, #1" (x 0) 11)
(a64-step *cpu*)
(want "direct fetch hit: add x0, x0, #2" (x 0) 13)
(want "  direct fetch bypassed bus-read32" *bus-reads* 0)
;; Live overwrite at #x1000C in the same cached page must be observed immediately
(a64-bus-write32 #x1000C 0 #x91000C00) ; add x0, x0, #3
(a64-step *cpu*)
(want "same-page live store: add x0, x0, #3" (x 0) 16)
(a64-bus-write32 #x1000C 0 #x91001C00) ; overwrite with add x0, x0, #7
(setpc #x1000C)
(a64-step *cpu*)
(want "same-page overwrite seen: add x0, x0, #7" (x 0) 23)

;;; ---- 2. Unaligned PC inside a cached page still raises PC alignment fault --------------
(setpc #x10002)
(a64-step *cpu*)
(want "unaligned PC in cached page: EC #x22" (ec +sr-esr-el1+) #x22)
(want "  ELR_EL1 is unaligned PC" (sr +sr-elr-el1+) #x10002)

;;; ---- 3. EL transition: EL1-only cached page must fault at EL0 --------------------------
(setpc #x10010)
(a64-bus-write32 #x10010 0 #xD503201F) ; nop at EL1 to populate cache for page #x10000, EL1
(a64-step *cpu*)
(want "EL1 fetch populates page #x10000" (pc) #x10014)
;; Drop to EL0 at #x10010 (AP=00: EL0 has no execute permission)
(a64-set-pstate *cpu* #x3C0)
(setpc #x10010)
(a64-step *cpu*)
(want "EL0 fetch on EL1-only page: IAbort EC #x20" (ec +sr-esr-el1+) #x20)
(want "  FAR_EL1 is #x10010" (sr +sr-far-el1+) #x10010)
(want "  IFSC is level-3 permission fault (#x0F)" (logand (sr +sr-esr-el1+) #x3F) #x0F)

;;; ---- 4. Cross-page jump & EL0 executable page ------------------------------------------
(a64-set-pstate *cpu* #x3C0)
(setpc #x12000)
(a64-bus-write32 #x12000 0 #x91002800) ; add x0, x0, #10
(a64-step *cpu*)
(want "EL0 fetch on RX page #x12000: add #10" (x 0) 33)

;;; ---- 5. TLBI invalidates fetch cache after page-table remap ----------------------------
(a64-set-pstate *cpu* #x3C5)
(setpc #x10020)
(a64-bus-write32 #x10020 0 #x91000400) ; add x0, x0, #1 in PA #x10000
(a64-bus-write32 #x13020 0 #x91006400) ; add x0, x0, #25 in PA #x13000
(a64-step *cpu*)
(want "before remap: PA #x10000 add #1" (x 0) 34)
;; Remap VA #x10000 -> PA #x13000, then run TLBI VMALLE1 from #x11000
(a64-bus-write64 (+ #x82000 (* 8 #x10)) 0 #x13707)
(setpc #x11000)
(a64-bus-write32 #x11000 0 #xD508871F) ; tlbi vmalle1
(a64-step *cpu*)
(setpc #x10020)
(a64-step *cpu*)
(want "after tlbi vmalle1: PA #x13000 add #25" (x 0) 59)
;; Restore VA #x10000 -> PA #x10000
(a64-bus-write64 (+ #x82000 (* 8 #x10)) 0 #x10707)
(setpc #x11000)
(a64-step *cpu*)

;;; ---- 6. MSR SCTLR_EL1 WXN=1 flushes fetch cache and faults writable code page ----------
(setpc #x10024)
(a64-bus-write32 #x10024 0 #xD5181001) ; msr sctlr_el1, x1
(a64-bus-write32 #x10028 0 #xD503201F) ; nop (should fault with WXN=1)
(setx 1 (logior #x00C50839 (ash 1 19))) ; M=1, WXN=1
(a64-step *cpu*)
(a64-step *cpu*)
(want "SCTLR_EL1.WXN=1 flushes fetch cache: EC #x21" (ec +sr-esr-el1+) #x21)
(want "  FAR_EL1 is #x10028" (sr +sr-far-el1+) #x10028)
;; Restore WXN=0
(setsr +sr-sctlr-el1+ #x00C50839)
(a64-tlb-flush *cpu*)

;;; ---- 7. A64-FETCH-FLUSH-ALL re-queries A64-BUS-FETCH-DIRECT-P --------------------------
(setq *direct-on* 1 *bus-reads* 0)
(setpc #x10030)
(a64-bus-write32 #x10030 0 #xD503201F)
(a64-bus-write32 #x10034 0 #xD503201F)
(a64-step *cpu*)
(want "direct=1 fetch: 0 bus reads" *bus-reads* 0)
(setq *direct-on* 0)
(a64-fetch-flush-all)
(a64-step *cpu*)
(want "after fetch-flush-all with direct=0: bus read" *bus-reads* 1)
(setpc #x10034)
(a64-step *cpu*)
(want "cached non-direct hit still uses bus-read32" *bus-reads* 2)

;;; ---- 8. Multi-core isolation & Inner Shareable TLBI ------------------------------------
(let ((c0 (make-a64)) (c1 (make-a64)))
  (setf (a64-mpidr c0) #x80000000 (a64-rvbar c0) #x10000
        (a64-mpidr c1) #x80000001 (a64-rvbar c1) #x10000)
  (a64-reset c0)
  (a64-reset c1)
  (defun a64-tlb-flush-others (cpu)
    (if (eq cpu c0) (a64-tlb-flush c1) (a64-tlb-flush c0))
    nil)
  (setq *direct-on* 1)
  (enable-mmu c0 #x10000)
  (enable-mmu c1 #x10000)
  ;; Both cores cache VA #x10000 -> PA #x10000
  (a64-bus-write32 #x10040 0 #x91000400) ; add x0, x0, #1
  (a64-bus-write32 #x13040 0 #x91001400) ; add x0, x0, #5
  (setf (a64-pc c0) #x10040 (a64-npc c0) #x10040 (aref (a64-x c0) 0) 0)
  (setf (a64-pc c1) #x10040 (a64-npc c1) #x10040 (aref (a64-x c1) 0) 0)
  (a64-step c0)
  (a64-step c1)
  ;; Remap VA #x10000 -> PA #x13000; c0 executes non-IS tlbi vmalle1 -> c0 sees new PA, c1 keeps old
  (a64-bus-write64 (+ #x82000 (* 8 #x10)) 0 #x13707)
  (setf (a64-pc c0) #x11000 (a64-npc c0) #x11000)
  (a64-bus-write32 #x11000 0 #xD508871F) ; tlbi vmalle1
  (a64-step c0)
  (setf (a64-pc c0) #x10040 (a64-npc c0) #x10040)
  (setf (a64-pc c1) #x10040 (a64-npc c1) #x10040)
  (a64-step c0)
  (a64-step c1)
  (want "non-IS tlbi: c0 fetches remapped PA (+5)" (aref (a64-x c0) 0) 6)
  (want "non-IS tlbi: c1 keeps its fetch cache (+1)" (aref (a64-x c1) 0) 2)
  ;; c0 executes IS tlbi vmalle1is -> c1's fetch cache is flushed too
  (setf (a64-pc c0) #x11004 (a64-npc c0) #x11004)
  (a64-bus-write32 #x11004 0 #xD508831F) ; tlbi vmalle1is
  (a64-step c0)
  (setf (a64-pc c1) #x10040 (a64-npc c1) #x10040)
  (a64-step c1)
  (want "IS tlbi: c1 flushed and sees new PA (+5)" (aref (a64-x c1) 0) 7))

;;; ---- 9. Interrupt fast path: physical IRQ and virtual IRQ ------------------------------
(setup-tables)
(a64-reset *cpu*)
(enable-mmu *cpu* #x10000)
(a64-set-pstate *cpu* #x5) ; EL1h, IRQ unmasked
(setf (a64-irq *cpu*) 1)
(a64-step *cpu*)
(want "physical IRQ taken via fast check: VBAR+#x280" (pc) #x11280)
(setf (a64-irq *cpu*) 0)
(a64-set-pstate *cpu* #x5)
(setpc #x10004)
(setsr +sr-hcr-el2+ (logior (ash 1 31) (ash 1 4) (ash 1 7))) ; IMO=1, VI=1
(a64-step *cpu*)
(want "virtual IRQ taken via fast check: VBAR+#x280" (pc) #x11280)

(if (= *fails* 0) (format t "PASS~%") (format t "~D FAILED~%" *fails*))
