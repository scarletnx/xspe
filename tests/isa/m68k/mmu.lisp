;;;; mmu.lisp - the 68040's and 68060's MMU: transparent translation, the table search, faults, PTEST, PLPA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Opcodes from m68k-elf-as (binutils 2.44, -m68040 / -m68060). The
;;;; tables and the expected values follow [MC68040UM] 3 (descriptor
;;;; formats, the three-level search, U and M) and the fault bits Linux
;;;; reads ([LINUX-M68K-TRAPS]: the 68040's SSW ATC_040 #x400, RW #x100;
;;;; the 68060's FSLW PF #x200, SP #x100, WP #x80, RW 24-23, TM 18-16).
;;;; Every handler of vector V is at #x2000 + 4V.

(in-package :isa.m68k)

(defconstant +h+ #x2000)
(defun handler (v) (+ +h+ (* 4 v)))
(loop for v from 2 below 64 do (mem-write 32 (* 4 v) (handler v)))

;; the tables: root at #x10000 (entry #x40 -> the pointer table at #x10200),
;; pointer entry 16 (logical #x80400000) -> the page table at #x10400; its
;; pages: 0 -> #x50000, 1 invalid, 2 -> #x51000 write protected, 3 ->
;; #x52000 supervisor only
(defun mmu-tables ()
  (loop for a from #x10000 below #x10500 by 4 do (mem-write 32 a 0))
  (mem-write 32 #x10100 (logior #x10200 3))
  (mem-write 32 (+ #x10200 (* 4 16)) (logior #x10400 3))
  (mem-write 32 #x10400 (logior #x50000 1))
  (mem-write 32 #x10404 0)
  (mem-write 32 #x10408 (logior #x51000 5))
  (mem-write 32 #x1040C (logior #x52000 #x81))
  (mem-write 32 #x50010 #xCAFEBABE))

(defun tm (m words what &key (tc #x8000) (dtt0 0) d a (sr nil) (dfc 5) check)
  "WORDS once in model M with the tables, TC, ITT0 transparent for every
   program access, DTT1 for #x00xxxxxx, DTT0; D, A ((n . v) ...), SR; CHECK a function of the CPU"
  (mmu-tables)
  (let ((cpu (setup m words)))
    (setf (m68k-tc cpu) tc (m68k-urp cpu) #x10000 (m68k-srp cpu) #x10000
          (m68k-itt0 cpu) #x00FFE000 (m68k-dtt0 cpu) dtt0 (m68k-dfc cpu) dfc
          ;; the vectors, the stacks, the tables: #x00xxxxxx untranslated
          (m68k-dtt1 cpu) #x0000E000)
    (dolist (y d) (set-d cpu (car y) (cdr y)))
    (dolist (y a) (set-a cpu (car y) (cdr y)))
    (when sr (setf (m68k-sr cpu) sr))
    (steps m cpu)
    (funcall check cpu)
    (when (and what (/= (m68k-stop cpu) 0))
      (want m (format nil "~A: stop" what) (m68k-stop cpu) 0))
    cpu))

;; the access error's frame: vector 2, the faulting address, the status word
(defun access-error (m c what fa status)
  (let ((sp (areg c 7)))
    (want m (format nil "~A: vector 2" what) (m68k-pc c) (handler 2))
    (want m (format nil "~A: fault address" what) (mem-read 32 (+ sp 8)) fa)
    (if (eq m :m68040)
        (want m (format nil "~A: SSW" what) (mem-read 16 (+ sp 12)) status)
        (want m (format nil "~A: FSLW" what) (mem-read 32 (+ sp 12)) status))))

(dolist (m '(:m68040 :m68060))
  ;; move.l (a0),d0: #x80400010 -> #x50010; U set in each descriptor
  (tm m '(#x2010) "read" :a '((0 . #x80400010))
      :check (lambda (c) (want m "read: d0" (dreg c 0) #xCAFEBABE)
               (want m "read: root U" (mem-read 32 #x10100) #x1020B)
               (want m "read: pointer U" (mem-read 32 (+ #x10200 64)) #x1040B)
               (want m "read: page U" (mem-read 32 #x10400) #x50009)))
  ;; move.l d0,(a0): the physical address written, M set
  (tm m '(#x2080) "write" :a '((0 . #x80400020)) :d '((0 . #x12345678))
      :check (lambda (c) (want m "write: memory" (mem-read 32 #x50020) #x12345678)
               (want m "write: page U M" (mem-read 32 #x10400) #x50019)))
  ;; 8K pages (TC P): #x80401010 is in page 0 (#x50000 + #x1010)
  (mem-write 32 #x51010 #x0BADF00D)
  (tm m '(#x2010) "8K" :tc #xC000 :a '((0 . #x80401010))
      :check (lambda (c) (want m "8K: d0" (dreg c 0) #x0BADF00D)))
  ;; DTT0 base #x80 mask 0, both modes: #x80400010 untranslated
  (mem-write 32 #x80400010 #x600DCAFE)
  (tm m '(#x2010) "dtt" :dtt0 #x8000E000 :a '((0 . #x80400010))
      :check (lambda (c) (want m "dtt: d0" (dreg c 0) #x600DCAFE)))
  ;; translation disabled: untranslated
  (tm m '(#x2010) "off" :tc 0 :a '((0 . #x80400010))
      :check (lambda (c) (want m "off: d0" (dreg c 0) #x600DCAFE)))
  ;; an invalid page: read (supervisor data, FC 5)
  (access-error m (tm m '(#x2010) nil :a '((0 . #x80401000)) :check #'identity) "invalid" #x80401000
                (if (eq m :m68040) #x0505 #x01050200))
  ;; a write-protected page: write
  (access-error m (tm m '(#x2080) nil :a '((0 . #x80402000)) :check #'identity) "write protect" #x80402000
                (if (eq m :m68040) #x0405 #x00850080))
  ;; a supervisor-only page from user mode (FC 1)
  (access-error m (tm m '(#x2010) nil :sr 0 :a '((0 . #x80403000) (7 . #x7000)) :check #'identity) "supervisor" #x80403000
                (if (eq m :m68040) #x0501 #x01010100))
  ;; the same page from supervisor mode
  (tm m '(#x2010) "supervisor page" :a '((0 . #x80403000))
      :check (lambda (c) (declare (ignore c)) nil))
  ;; pflusha: privileged
  (tm m '(#xF518) nil :sr 0 :a '((7 . #x7000))
      :check (lambda (c) (want m "pflusha user: vector 8" (m68k-pc c) (handler 8))))
  (tm m '(#xF518) "pflusha" :check (lambda (c) (want m "pflusha" (m68k-pc c) #x1002))))

;; PTESTR (a0) (68040): MMUSR the page frame, W, R; 0 when invalid
(tm :m68040 '(#xF568) "ptestr" :a '((0 . #x80402000))
    :check (lambda (c) (want :m68040 "ptestr: mmusr" (m68k-mmusr c) #x51005)))
(tm :m68040 '(#xF568) "ptestr" :a '((0 . #x80401000))
    :check (lambda (c) (want :m68040 "ptestr invalid: mmusr" (m68k-mmusr c) 0)))
(tm :m68040 '(#xF568) "ptestr" :dtt0 #x8000E000 :a '((0 . #x80401000))
    :check (lambda (c) (want :m68040 "ptestr tt: mmusr T R" (m68k-mmusr c) #x80401003)))
;; PLPAR (a0) (68060): a0 its physical address
(tm :m68060 '(#xF5C8) "plpar" :a '((0 . #x80400010))
    :check (lambda (c) (want :m68060 "plpar: a0" (areg c 0) #x50010)))
(access-error :m68060 (tm :m68060 '(#xF5C8) nil :a '((0 . #x80401000)) :check #'identity) "plpar invalid" #x80401000
              #x01050200)

;;; ---- the 68851's (m68020) and 68030's PMMU ----------------------------------------
;;;
;;; 2-level table setup: TC = #x80C0AA00 (E=1, PS=12 (4KB), IS=0, TIA=10, TIB=10).
;;; CRP = #x7FFF0002_00018000 (upper limit #x7FFF, short 4-byte table at #x18000).
;;; Logical #x00000000..#x0000FFFF identity-mapped via root[0] -> leaf table #x19000
;;; so code (#x1000), handlers (#x2000), vectors (#x0000), stack (#x8000) stay mapped.
;;; Logical #x80000000 (root idx #x200) -> leaf table #x1A000 (long 8-byte descriptors):
;;;   page 0 (#x80000000): valid RW -> #x60000
;;;   page 1 (#x80001000): invalid (DT=0)
;;;   page 2 (#x80002000): write-protected (WP=1) -> #x61000
;;;   page 3 (#x80003000): supervisor-only (S=1) -> #x62000
;;;   page 4 (#x80004000): short indirect (DT=2) -> #x1B000 -> #x63000
;;; Logical #xC0000000 (root idx #x300): early termination page -> #x70000

(defun mmu030-tables ()
  (loop for a from #x18000 below #x1B100 by 4 do (mem-write 32 a 0))
  ;; root[0] -> short leaf table at #x19000 for identity low 64KB
  (mem-write 32 #x18000 (logior #x19000 2))
  (dotimes (p 16)
    (mem-write 32 (+ #x19000 (* 4 p)) (logior (ash p 12) 1)))
  ;; root[#x200] -> long leaf table at #x1A000 (DT=3)
  (mem-write 32 (+ #x18000 (* 4 #x200)) (logior #x1A000 3))
  ;; page 0: valid RW -> #x60000 (long: hi=DT 1, lo=#x60000)
  (mem-write 32 #x1A000 #x00000001)
  (mem-write 32 #x1A004 #x00060000)
  ;; page 1: invalid
  (mem-write 32 #x1A008 0)
  (mem-write 32 #x1A00C 0)
  ;; page 2: write-protected (WP=bit 2 -> 5), Gate (bit 7 -> #x80) -> #x61000
  (mem-write 32 #x1A010 #x00000085)
  (mem-write 32 #x1A014 #x00061000)
  ;; page 3: supervisor-only (S=bit 8 -> #x101) -> #x62000
  (mem-write 32 #x1A018 #x00000101)
  (mem-write 32 #x1A01C #x00062000)
  ;; page 4: short indirect (DT=2) pointing to short page descriptor at #x1B000
  (mem-write 32 #x1A020 #x00000002)
  (mem-write 32 #x1A024 #x0001B000)
  (mem-write 32 #x1B000 (logior #x63000 1))
  ;; root[#x300]: early-termination short page descriptor -> #x70000
  (mem-write 32 (+ #x18000 (* 4 #x300)) (logior #x70000 1))
  ;; test data
  (mem-write 32 #x60010 #x11223344)
  (mem-write 32 #x63020 #x55667788)
  (mem-write 32 #x70030 #x99AABBCC))

(defun tm30 (m words what &key (tc #x80C0AA00) (crp #x7FFF000200018000) (tt0 0) d a (sr nil) check)
  (mmu030-tables)
  (let ((cpu (setup m words)))
    (setf (m68k-tc cpu) tc (m68k-crp cpu) crp (m68k-srp cpu) crp (m68k-tt0 cpu) tt0)
    (dolist (y d) (set-d cpu (car y) (cdr y)))
    (dolist (y a) (set-a cpu (car y) (cdr y)))
    (when sr (setf (m68k-sr cpu) sr))
    (steps m cpu)
    (funcall check cpu)
    (when (and what (/= (m68k-stop cpu) 0))
      (want m (format nil "~A: stop" what) (m68k-stop cpu) 0))
    cpu))

(dolist (m '(:m68020 :m68030))
  ;; Read through 2-level table: #x80000010 -> #x60010, U set in root and page
  (tm30 m '(#x2010) "read" :a '((0 . #x80000010))
        :check (lambda (c)
                 (want m "read: d0" (dreg c 0) #x11223344)
                 (want m "read: root U" (logand (mem-read 32 (+ #x18000 (* 4 #x200))) 8) 8)
                 (want m "read: page U" (mem-read 32 #x1A000) #x00000009)))
  ;; Write through 2-level table: #x80000020 -> #x60020, U and M set
  (tm30 m '(#x2080) "write" :a '((0 . #x80000020)) :d '((0 . #xA5A55A5A))
        :check (lambda (c)
                 (want m "write: mem" (mem-read 32 #x60020) #xA5A55A5A)
                 (want m "write: page U M" (mem-read 32 #x1A000) #x00000019)))
  ;; Indirect descriptor: #x80004020 -> #x63020
  (tm30 m '(#x2010) "indirect" :a '((0 . #x80004020))
        :check (lambda (c) (want m "indirect: d0" (dreg c 0) #x55667788)))
  ;; Early termination: #xC0000030 -> #x70030
  (tm30 m '(#x2010) "early" :a '((0 . #xC0000030))
        :check (lambda (c) (want m "early: d0" (dreg c 0) #x99AABBCC)))
  ;; Faults: invalid, write-protect, supervisor-only (user mode), limit violation -> vector 2
  (tm30 m '(#x2010) nil :a '((0 . #x80001000))
        :check (lambda (c) (want m "invalid: vector 2" (m68k-pc c) (handler 2))))
  (tm30 m '(#x2080) nil :a '((0 . #x80002000))
        :check (lambda (c) (want m "wp: vector 2" (m68k-pc c) (handler 2))))
  (tm30 m '(#x2010) nil :sr 0 :a '((0 . #x80003000) (7 . #x7000))
        :check (lambda (c) (want m "sup: vector 2" (m68k-pc c) (handler 2))))
  (tm30 m '(#x2010) nil :crp #x0100000200018000 :a '((0 . #x80000010))
        :check (lambda (c) (want m "limit: vector 2" (m68k-pc c) (handler 2))))
  ;; PTESTR #5,(A0),#7,A1 on write-protected page 2: W (11) set, N=2, A1=#x1A010
  ;; (on 68851 G bit 8 is also set -> #x0902; on 68030 -> #x0802)
  (tm30 m '(#xF010 #x9F35) "ptestr wp" :a '((0 . #x80002000))
        :check (lambda (c)
                 (want m "ptestr wp: mmusr" (m68k-mmusr c) (if (eq m :m68020) #x0902 #x0802))
                 (want m "ptestr wp: a1" (areg c 1) #x1A010)))
  ;; PTESTW #1,(A0),#7 on supervisor-only page 3 from user FC 1: S (13) set, N=2
  (tm30 m '(#xF010 #x9C11) "ptestw sup" :a '((0 . #x80003000))
        :check (lambda (c) (want m "ptestw sup: mmusr" (m68k-mmusr c) #x2002)))
  ;; PLOADR #5,(A0) sets U (bit 3) without M (bit 4); PLOADW #5,(A0) sets U and M
  (mem-write 32 #x1A000 #x00000001)
  (tm30 m '(#xF010 #x2215) "ploadr" :a '((0 . #x80000000))
        :check (lambda (c) (want m "ploadr: page U only" (mem-read 32 #x1A000) #x00000009)))
  (tm30 m '(#xF010 #x2015) "ploadw" :a '((0 . #x80000000))
        :check (lambda (c) (want m "ploadw: page U M" (mem-read 32 #x1A000) #x00000019)))
  ;; PFLUSH #5,#7,(A0) (#xF010 #x38F5): evaluates EA and completes cleanly
  (tm30 m '(#xF010 #x38F5) "pflush ea" :tc 0 :a '((0 . #x4000))
        :check (lambda (c) (want m "pflush ea: pc" (m68k-pc c) #x1004)))
  ;; PMOVE (A0),TC and PMOVE TC,(A0)
  (mem-write 32 #x4000 #x80C0AA00)
  (tm30 m '(#xF010 #x4000) "pmove ->tc" :tc 0 :a '((0 . #x4000))
        :check (lambda (c) (want m "pmove ->tc" (m68k-tc c) #x80C0AA00)))
  ;; PMOVE invalid TC (PS=4 < 8) -> MMU config exception (vector 56)
  (mem-write 32 #x4000 #x8040AA00)
  (tm30 m '(#xF010 #x4000) nil :tc 0 :a '((0 . #x4000))
        :check (lambda (c) (want m "pmove bad tc: vec 56" (m68k-pc c) (handler 56))))
  ;; PMOVE invalid CRP (DT=0) -> MMU config exception (vector 56)
  (mem-write 32 #x4000 #x7FFF0000)
  (mem-write 32 #x4004 #x00018000)
  (tm30 m '(#xF010 #x4C00) nil :tc 0 :a '((0 . #x4000))
        :check (lambda (c) (want m "pmove bad crp: vec 56" (m68k-pc c) (handler 56))))
  ;; PMOVE user mode -> privilege violation (vector 8)
  (tm30 m '(#xF000 #x6200) nil :tc 0 :sr 0 :a '((7 . #x7000))
        :check (lambda (c) (want m "pmove user: vec 8" (m68k-pc c) (handler 8))))
  ;; PFLUSHA (#xF000 #x2400): supervisor succeeds, user traps vector 8
  (tm30 m '(#xF000 #x2400) "pflusha" :tc 0
        :check (lambda (c) (want m "pflusha: pc" (m68k-pc c) #x1004)))
  (tm30 m '(#xF000 #x2400) nil :tc 0 :sr 0 :a '((7 . #x7000))
        :check (lambda (c) (want m "pflusha user: vec 8" (m68k-pc c) (handler 8)))))

;; 68030 TT0 transparent translation + PMOVE/PMOVEFD TT0
(mem-write 32 #x80001000 #x0F0E0D0C)
(tm30 :m68030 '(#x2010) "tt0 match" :tt0 #x80008107 :a '((0 . #x80001000))
      :check (lambda (c) (want :m68030 "tt0 match: d0" (dreg c 0) #x0F0E0D0C)))
(tm30 :m68030 '(#xF010 #x9F35) "ptestr tt0" :tt0 #x80008107 :a '((0 . #x80001000))
      :check (lambda (c) (want :m68030 "ptestr tt0: T" (m68k-mmusr c) #x0040)))
(mem-write 32 #x4000 #x80008107)
(tm30 :m68030 '(#xF010 #x0800) "pmove ->tt0" :tc 0 :a '((0 . #x4000))
      :check (lambda (c) (want :m68030 "pmove ->tt0" (m68k-tt0 c) #x80008107)))
(mem-write 32 #x4000 #x80C0AA00)
(tm30 :m68030 '(#xF010 #x4100) "pmovefd ->tc" :tc 0 :a '((0 . #x4000))
      :check (lambda (c) (want :m68030 "pmovefd ->tc" (m68k-tc c) #x80C0AA00)))

;; 68851-only instructions (m68020): CAL/VAL/AC/BAD, PBcc/PDBcc/PScc/PTRAPcc, PSAVE/PRESTORE, PVALID, PFLUSHR/PFLUSHS
;; PMOVE D0,BAD3 then PMOVE BAD3,D1
(let ((c (tm30 :m68020 '(#xF000 #x700C #xF001 #x720C) "pmove bad3" :tc 0 :d '((0 . #xCAFE))
               :check (lambda (c) (want :m68020 "pmove d0,bad3" (aref (m68k-bad c) 3) #xCAFE)))))
  (steps :m68020 c)
  (want :m68020 "pmove bad3,d1" (dreg c 1) #xCAFE))
;; PBIS.W taken (PSR I bit 10 set), not taken, and PBIS.L taken
(let ((c (setup :m68020 '(#xF08A #x0020))))
  (setf (m68k-mmusr c) #x0400)
  (steps :m68020 c)
  (want :m68020 "pbis.w taken" (m68k-pc c) #x1022))
(let ((c (setup :m68020 '(#xF08A #x0020))))
  (setf (m68k-mmusr c) 0)
  (steps :m68020 c)
  (want :m68020 "pbis.w not taken" (m68k-pc c) #x1004))
(let ((c (setup :m68020 '(#xF0CA #x0000 #x0100))))
  (setf (m68k-mmusr c) #x0400)
  (steps :m68020 c)
  (want :m68020 "pbis.l taken" (m68k-pc c) #x1102))
;; PDBWS D0: W clear -> decrements D0 and branches
(let ((c (setup :m68020 '(#xF048 #x0008 #xFFFC))))
  (setf (m68k-mmusr c) 0)
  (set-d c 0 3)
  (steps :m68020 c)
  (want :m68020 "pdbws d0" (dreg c 0) 2)
  (want :m68020 "pdbws branch" (m68k-pc c) #x1000))
;; PSGS D0: G bit 8 set -> #xFF; clear -> 0
(let ((c (setup :m68020 '(#xF040 #x000C))))
  (setf (m68k-mmusr c) #x0100)
  (steps :m68020 c)
  (want :m68020 "psgs true" (dreg c 0) #xFF))
(let ((c (setup :m68020 '(#xF040 #x000C))))
  (setf (m68k-mmusr c) 0)
  (set-d c 0 #x123456FF)
  (steps :m68020 c)
  (want :m68020 "psgs false" (dreg c 0) #x12345600))
;; PTRAPCS (0 words), PTRAPCS.W (1 word), and PTRAPCS.L (2 words)
(let ((c (setup :m68020 '(#xF07C #x000E))))
  (setf (m68k-mmusr c) #x0080)
  (steps :m68020 c)
  (want :m68020 "ptrapcs: vec 7" (m68k-pc c) (handler 7)))
(let ((c (setup :m68020 '(#xF07A #x000E #x1234))))
  (setf (m68k-mmusr c) #x0080)
  (steps :m68020 c)
  (want :m68020 "ptrapcs.w: vec 7" (m68k-pc c) (handler 7)))
(let ((c (setup :m68020 '(#xF07B #x000E #x1122 #x3344))))
  (setf (m68k-mmusr c) 0)
  (steps :m68020 c)
  (want :m68020 "ptrapcs.l false: pc" (m68k-pc c) #x1008))
;; PSAVE / PRESTORE (null 4-byte frame, idle 28-byte frame, bad frame -> format error)
(let ((c (setup :m68020 '(#xF127 #xF000 #x2400 #xF127 #xF15F #xF15F))))
  (steps :m68020 c)
  (want :m68020 "psave null: sp" (areg c 7) (- #x8000 4))
  (want :m68020 "psave null: head" (mem-read 32 (areg c 7)) 0)
  (steps :m68020 c) ; pflusha touches PMMU -> idle state
  (steps :m68020 c) ; psave idle -> 28 bytes
  (want :m68020 "psave idle: sp" (areg c 7) (- #x8000 32))
  (want :m68020 "psave idle: head" (mem-read 32 (areg c 7)) #x18180000)
  (setf (m68k-ac c) #x00B0)
  (steps :m68020 c) ; prestore idle -> stays idle, AC kept
  (want :m68020 "prestore idle: sp" (areg c 7) (- #x8000 4))
  (want :m68020 "prestore idle: ac kept" (m68k-ac c) #x00B0)
  (steps :m68020 c) ; prestore null -> resets PMMU
  (want :m68020 "prestore null: sp" (areg c 7) #x8000)
  (want :m68020 "prestore null: ac reset" (m68k-ac c) 0))
(let ((c (setup :m68020 '(#xF15F))))
  (mem-write 32 #x8000 #x99180000)
  (steps :m68020 c)
  (want :m68020 "prestore bad: vec 14" (m68k-pc c) (handler 14)))
;; PVALID VAL,(A0) & PVALID A1,(A0) (unprivileged)
(let ((c (setup :m68020 '(#xF010 #x2800))))
  (setf (m68k-sr c) 0 (m68k-ac c) #x00B0 (m68k-val c) #x40)
  (set-a c 0 #x60000000) ; level 3 >= VAL level 2 -> ok
  (set-a c 7 #x7000)
  (steps :m68020 c)
  (want :m68020 "pvalid val ok" (m68k-pc c) #x1004))
(let ((c (setup :m68020 '(#xF010 #x2800))))
  (setf (m68k-sr c) 0 (m68k-ac c) #x00B0 (m68k-val c) #x40)
  (set-a c 0 #x20000000) ; level 1 < VAL level 2 -> vector 58
  (set-a c 7 #x7000)
  (steps :m68020 c)
  (want :m68020 "pvalid val fault: vec 58" (m68k-pc c) (handler 58)))
(let ((c (setup :m68020 '(#xF010 #x2C01))))
  (setf (m68k-sr c) 0 (m68k-ac c) #x00B0)
  (set-a c 0 #x20000000) ; level 1 < A1 level 2 -> vector 58
  (set-a c 1 #x40000000)
  (set-a c 7 #x7000)
  (steps :m68020 c)
  (want :m68020 "pvalid a1 fault: vec 58" (m68k-pc c) (handler 58)))
;; PFLUSHR (A0) and PFLUSHS #5,#7
(tm30 :m68020 '(#xF010 #xA000) "pflushr" :tc 0 :a '((0 . #x4000))
      :check (lambda (c) (want :m68020 "pflushr: pc" (m68k-pc c) #x1004)))
(tm30 :m68020 '(#xF000 #x34F5) "pflushs" :tc 0
      :check (lambda (c) (want :m68020 "pflushs: pc" (m68k-pc c) #x1004)))

(summary)
