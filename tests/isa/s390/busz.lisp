;;;; busz.lisp - S/370-XA, ESA/390 and z/Architecture ordinary loads, stores and fetches through address translation (bus.lisp, zdat.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Runs with XSPE_S390_BUS ON across s370xa, esa390 and zarch: flat-mode passthrough (DAT off), prefixing,
;;;; primary/secondary/home/access-register DAT, cross-page 4 KiB loads and stores without partial writes on fault,
;;;; storage-key and low-address protection, instruction-fetch translation, and program-interruption re-execution.

(in-package :isa.s390)

(defun bz-w32 (a &rest v) (dolist (x v) (s390-store 32 a x) (incf a 4)))
(defun bz-w64 (a &rest v) (dolist (x v) (s390-store 64 a x) (incf a 8)))

;;; z/Architecture tables:
;;;   Primary CR1=#x8000 -> seg0 page table #xC000:
;;;     page 0 invalid, page 1 -> #x1000 (identity for code), page 2 -> #x20000, page 3 -> #x21000,
;;;     page 4 -> #x22000 (DAT protected), page 5 invalid, page 6 -> #x23000, page 7 invalid; seg 2 invalid.
;;;   Secondary CR7=#xB000 -> seg0 page table #xD000:
;;;     page 2 -> #x30000, page 3 -> #x31000.
;;;   Home CR13=#x9000 -> seg0 page table #xD800:
;;;     page 1 -> #x1000, page 2 -> #x32000.
;;;   ART: CR2=#x9800 -> DUAL #xE000 -> ALET 2 -> ASTE #xE400 -> seg #x10000 -> page #xF000 (p2=#x34000, p3=#x35000);
;;;        ALET 3 -> ASTE #xE400 (fetch-only).
(defun bz-tables ()
  (bz-w64 #x8000 #xC000 #xC800 #x20)
  (bz-w64 #xC000 #x400 #x1000 #x20000 #x21000 #x22200 #x400 #x23000 #x400)
  (bz-w64 #xC800 #x24000 #x400)
  (bz-w64 #xB000 #xD000)
  (bz-w64 #xD000 #x400 #x400 #x30000 #x31000)
  (bz-w64 #x9000 #xD800)
  (bz-w64 #xD800 #x400 #x1000 #x32000)
  (bz-w32 #x9810 #xE000)
  (bz-w32 #xE020 0 0 #xE400 7)
  (bz-w32 #xE030 #x02000000 0 #xE400 7)
  (bz-w32 #xE400 0 0) (s390-store 64 #xE408 #x10000) (s390-store 32 #xE414 7)
  (bz-w64 #x10000 #xF000)
  (bz-w64 #xF000 #x400 #x400 #x34000 #x35000)
  ;; 31-bit tables at #xA000 / #xA400 (ESA/390 and S/370-XA)
  (bz-w32 #xA000 #xA400)
  (bz-w32 #xA400 #x400 #x1000 #x26000 #x27200))

(bz-tables)

(defmacro bz1 (name form state want &rest more)
  `(t1 ',name ',form (append '((:cr 1 #x8000) (:cr 2 #x9800) (:cr 7 #xB000) (:cr 13 #x9000)) ,state) ,want ,@more))

;;; ---- 1. Flat-mode passthrough (DAT off, px=0, key=0) -------------------------

(t1 'flat-zarch '((stg :r1 1 :x2 0 :b1 2 :dl 0 :dh 0) (lg :r1 3 :x2 0 :b1 2 :dl 0 :dh 0))
    '((:g 1 #x1122334455667788) (:g 2 #x2000))
    '((:m 64 #x2000 #x1122334455667788) (:g 3 #x1122334455667788)) :steps 2)
(t1 'flat-esa '((st :r1 1 :x2 0 :b1 2 :d1 0) (l :r1 3 :x2 0 :b1 2 :d1 0))
    '((:g 1 #xCAFEBABE) (:g 2 #x2000))
    '((:m 32 #x2000 #xCAFEBABE) (:g 3 #xCAFEBABE)) :model :esa390 :steps 2)
(t1 'flat-xa '((st :r1 1 :x2 0 :b1 2 :d1 0) (l :r1 3 :x2 0 :b1 2 :d1 0))
    '((:g 1 #xDEADBEEF) (:g 2 #x2000))
    '((:m 32 #x2000 #xDEADBEEF) (:g 3 #xDEADBEEF)) :model :s370xa :steps 2)

;;; ---- 2. Prefixing (DAT off) --------------------------------------------------

;; z/Architecture exchanges 8K blocks (0..#x1FFF <-> px..px+#x1FFF); copy code at #x1000 to #x41000 for ifetch
(t1 'px8k-st '(st :r1 1 :x2 0 :b1 2 :d1 0)
    `((:px #x40000) (:g 1 #x12345678) (:g 2 #x1800) (:m 32 #x1800 0) (:m 32 #x41800 0)
      (:m 32 #x41000 ,(nth-value 0 (s390-encode 'st :r1 1 :x2 0 :b1 2 :d1 0))))
    '((:m 32 #x41800 #x12345678) (:m 32 #x1800 0)))
(t1 'px8k-l '(l :r1 1 :x2 0 :b1 2 :d1 0)
    `((:px #x40000) (:g 2 #x41800) (:m 32 #x1800 #x9ABCDEF0) (:m 32 #x41800 0)
      (:m 32 #x41000 ,(nth-value 0 (s390-encode 'l :r1 1 :x2 0 :b1 2 :d1 0))))
    '((:g 1 #x9ABCDEF0)))
;; ESA/390 exchanges 4K blocks (0..#xFFF <-> px..px+#xFFF); #x1800 is not prefixed
(t1 'px4k-st '((st :r1 1 :x2 0 :b1 2 :d1 0) (st :r1 1 :x2 0 :b1 3 :d1 0))
    '((:px #x40000) (:g 1 #x55667788) (:g 2 #x800) (:g 3 #x1800) (:m 32 #x800 0) (:m 32 #x40800 0) (:m 32 #x1800 0))
    '((:m 32 #x40800 #x55667788) (:m 32 #x800 0) (:m 32 #x1800 #x55667788)) :model :esa390 :steps 2)

;;; ---- 3. Primary-space DAT on zarch -------------------------------------------

(bz1 dat-lg (lg :r1 1 :x2 0 :b1 2 :dl 8 :dh 0)
     '((:psw #x0400000000000000) (:g 2 #x2000) (:m 64 #x20008 #x0102030405060708) (:m 64 #x2008 0))
     '((:g 1 #x0102030405060708)))
(bz1 dat-stg (stg :r1 1 :x2 0 :b1 2 :dl #x10 :dh 0)
     '((:psw #x0400000000000000) (:g 1 #xAABBCCDDEEFF0011) (:g 2 #x2000) (:m 64 #x2010 0))
     '((:m 64 #x20010 #xAABBCCDDEEFF0011) (:m 64 #x2010 0)))
(bz1 dat-la (la :r1 1 :x2 0 :b1 2 :d1 8)
     '((:psw #x0400000000000000) (:g 2 #x2000))
     '((:g 1 #x2008)))
(bz1 dat-lrvg (lrvg :r1 1 :x2 0 :b1 2 :dl 0 :dh 0)
     '((:psw #x0400000000000000) (:g 2 #x2000) (:m 64 #x20000 #x0102030405060708))
     '((:g 1 #x0807060504030201)))
(bz1 dat-ld-std ((ld :r1 0 :x2 0 :b1 2 :d1 0) (std :r1 0 :x2 0 :b1 3 :d1 0))
     '((:psw #x0400000000000000) (:g 2 #x2000) (:g 3 #x3000) (:m 64 #x20000 #x3FF0000000000000) (:m 64 #x3000 0))
     '((:m 64 #x21000 #x3FF0000000000000) (:m 64 #x3000 0)) :steps 2)
(bz1 dat-vl-vst ((vl :r1 1 :x2 0 :b1 2 :d1 0 :m7 0 :rxb 0) (vst :r1 1 :x2 0 :b1 3 :d1 0 :m7 0 :rxb 0))
     '((:psw #x0400000000000000) (:cr 0 #x60000) (:g 2 #x2000) (:g 3 #x3000)
       (:m 128 #x20000 #x112233445566778899AABBCCDDEEFF00))
     '((:m 128 #x21000 #x112233445566778899AABBCCDDEEFF00)) :steps 2)
(bz1 dat-strl-lrl ((lghi :r1 1 :i2 99) (strl :r1 1 :ri #x800) (lrl :r1 2 :ri #x7FD))
     '((:psw #x0400000000000000) (:m 32 #x2004 0))
     '((:m 32 #x20004 99) (:g 2 99) (:m 32 #x2004 0)) :steps 3)
(bz1 dat-mvc (mvc :l 7 :b1 3 :d1 #x20 :b2 2 :d2 #x20)
     '((:psw #x0400000000000000) (:g 2 #x2000) (:g 3 #x3000)
       (:m 64 #x20020 #x0123456789ABCDEF) (:m 64 #x3020 0))
     '((:m 64 #x21020 #x0123456789ABCDEF) (:m 64 #x3020 0)))
(bz1 dat-ap (ap :l1 3 :l2 3 :b1 2 :d1 #x40 :b2 3 :d2 #x40)
     '((:psw #x0400000000000000) (:g 2 #x2000) (:g 3 #x3000)
       (:m 32 #x20040 #x0000015C) (:m 32 #x21040 #x0000027C))
     '((:m 32 #x20040 #x0000042C) (:cc 2)))
(bz1 dat-stfle (stfle :b1 2 :d1 #x50)
     '((:psw #x0400000000000000) (:g 0 0) (:g 2 #x2000) (:m 64 #x2050 0))
     '((:cc 3) (:m 32 #x20050 #xFFF6FFFB) (:m 64 #x2050 0)))
(bz1 dat-cksm (cksm :r1 1 :r2 2)
     '((:psw #x0400000000000000) (:g 1 0) (:g 2 #x2000) (:g 3 4) (:m 32 #x20000 #x12345678))
     '((:g 1 #x12345678) (:g 2 #x2004) (:g 3 0) (:cc 0)))

;;; ---- 4. Secondary and Home spaces --------------------------------------------

;; Secondary space: instructions still fetch from primary (#x1000->#x1000); data uses CR7
(bz1 sec-ld-st ((lg :r1 1 :x2 0 :b1 2 :dl 0 :dh 0) (stg :r1 1 :x2 0 :b1 3 :dl 0 :dh 0))
     '((:psw #x0400800000000000) (:g 2 #x2000) (:g 3 #x3000) (:m 64 #x30000 #x5555666677778888))
     '((:g 1 #x5555666677778888) (:m 64 #x31000 #x5555666677778888)) :steps 2)
;; Home space: both instructions (#x1000->#x1000 in CR13) and data use CR13
(bz1 home-ld (lg :r1 1 :x2 0 :b1 2 :dl 0 :dh 0)
     '((:psw #x0400C00000000000) (:g 2 #x2000) (:m 64 #x32000 #x9999AAAABBBBCCCC))
     '((:g 1 #x9999AAAABBBBCCCC)))

;;; ---- 5. Access-Register (AR) mode --------------------------------------------

(bz1 ar-primary (lg :r1 1 :x2 0 :b1 4 :dl 0 :dh 0)
     '((:psw #x0400400000000000) (:g 4 #x2000) (:ar 4 0) (:m 64 #x20000 #x1111111111111111))
     '((:g 1 #x1111111111111111)))
(bz1 ar-secondary (lg :r1 1 :x2 0 :b1 4 :dl 0 :dh 0)
     '((:psw #x0400400000000000) (:g 4 #x2000) (:ar 4 1) (:m 64 #x30000 #x2222222222222222))
     '((:g 1 #x2222222222222222)))
(bz1 ar-art ((lg :r1 1 :x2 0 :b1 4 :dl 0 :dh 0) (stg :r1 1 :x2 0 :b1 4 :dl 8 :dh 0))
     '((:psw #x0400400000000000) (:g 4 #x2000) (:ar 4 2) (:m 64 #x34000 #x3333444455556666))
     '((:g 1 #x3333444455556666) (:m 64 #x34008 #x3333444455556666)) :steps 2)
;; B=0 in AR mode ALWAYS uses primary (never AR0)
(bz1 ar-b0-primary (lg :r1 1 :x2 2 :b1 0 :dl 0 :dh 0)
     '((:psw #x0400400000000000) (:g 2 #x2000) (:ar 0 2)
       (:m 64 #x20000 #x4444444444444444) (:m 64 #x34000 #x9999999999999999))
     '((:g 1 #x4444444444444444)))
;; Fetch-only ALE (ALET 3): fetch works, store raises protection (+exc-protection+ = 4) without writing
(bz1 ar-fetch-only-load (lg :r1 1 :x2 0 :b1 4 :dl 0 :dh 0)
     '((:psw #x0400400000000000) (:g 4 #x2000) (:ar 4 3) (:m 64 #x34000 #x777788889999AAAA))
     '((:g 1 #x777788889999AAAA)))
(bz1 ar-fetch-only-store (stg :r1 1 :x2 0 :b1 4 :dl 0 :dh 0)
     '((:psw #x0400400000000000) (:g 1 #xDEAD) (:g 4 #x2000) (:ar 4 3) (:m 64 #x34000 #x777788889999AAAA))
     '((:exc 4) (:teid #x240D) (:m 64 #x34000 #x777788889999AAAA)))
;; Two-operand instructions (MVC, MVCL) with different ARs per operand
(bz1 ar-mvc (mvc :l 7 :b1 4 :d1 #x10 :b2 5 :d2 0)
     '((:psw #x0400400000000000) (:g 4 #x2000) (:ar 4 2) (:g 5 #x2000) (:ar 5 1)
       (:m 64 #x30000 #xABCDEF0123456789) (:m 64 #x34010 0))
     '((:m 64 #x34010 #xABCDEF0123456789)))
(bz1 ar-mvcl (mvcl :r1 4 :r2 6)
     '((:psw #x0400400000000000) (:g 4 #x2020) (:g 5 8) (:ar 4 2) (:g 6 #x2000) (:g 7 8) (:ar 6 0)
       (:m 64 #x20000 #x0F1E2D3C4B5A6978) (:m 64 #x34020 0))
     '((:cc 0) (:m 64 #x34020 #x0F1E2D3C4B5A6978)))
;; EXECUTE in AR mode fetches target from primary space, target uses its own B1 AR
(bz1 ar-ex ((ex :r1 0 :x2 0 :b1 4 :d1 0) (bcr :m1 0 :r2 0) (lg :r1 1 :x2 0 :b1 5 :dl 0 :dh 0))
     '((:psw #x0400400000000000) (:g 4 #x1006) (:ar 4 3) (:g 5 #x2000) (:ar 5 2)
       (:m 64 #x34000 #xCAFEBABEDEADBEEF))
     '((:g 1 #xCAFEBABEDEADBEEF)))

;;; ---- 6. Cross-page 4 KiB loads and stores -----------------------------------

(bz1 cross-lg (lg :r1 1 :x2 0 :b1 2 :dl #xFFC :dh 0)
     '((:psw #x0400000000000000) (:g 2 #x2000)
       (:m 64 #x20FF8 #x1111111122222222) (:m 64 #x21000 #x3333333344444444))
     '((:g 1 #x2222222233333333)))
(bz1 cross-stg (stg :r1 1 :x2 0 :b1 2 :dl #xFFC :dh 0)
     '((:psw #x0400000000000000) (:g 1 #xAABBCCDDEEFF0011) (:g 2 #x2000)
       (:m 64 #x20FF8 0) (:m 64 #x21000 0))
     '((:m 64 #x20FF8 #x00000000AABBCCDD) (:m 64 #x21000 #xEEFF001100000000)))
(bz1 cross-vst-vl ((vst :r1 1 :x2 0 :b1 2 :d1 #xFF8 :m7 0 :rxb 0) (vl :r1 2 :x2 0 :b1 2 :d1 #xFF8 :m7 0 :rxb 0)
                    (vsteg :r1 2 :x2 0 :b1 3 :d1 0 :m7 0 :rxb 0) (vsteg :r1 2 :x2 0 :b1 3 :d1 8 :m7 1 :rxb 0))
     '((:psw #x0400000000000000) (:cr 0 #x60000) (:g 2 #x2000) (:g 3 #x6000)
       (:f 1 #x0123456789ABCDEF) (:m 64 #x20FF8 0) (:m 64 #x21000 0))
     '((:m 64 #x20FF8 #x0123456789ABCDEF) (:m 64 #x21000 0) (:m 64 #x23000 #x0123456789ABCDEF)) :steps 4)

;;; ---- 7. Fault atomicity (no partial writes, no register corruption) ----------

;; Store crossing from writable page 3 (#x3000) into DAT-protected page 4 (#x4000) -> fault, nothing written
(bz1 fault-cross-prot (stg :r1 1 :x2 0 :b1 2 :dl #xFFC :dh 0)
     '((:psw #x0400000000000000) (:g 1 #xDEADBEEFCAFEBABE) (:g 2 #x3000)
       (:m 64 #x21FF8 #x1234567890ABCDEF) (:m 64 #x22000 #xFEDCBA0987654321))
     '((:exc 4) (:teid #x4404) (:m 64 #x21FF8 #x1234567890ABCDEF) (:m 64 #x22000 #xFEDCBA0987654321)))
;; Store crossing from writable page 6 (#x6000) into invalid page 7 (#x7000) -> page fault, nothing written
(bz1 fault-cross-page-st (stg :r1 1 :x2 0 :b1 2 :dl #xFFC :dh 0)
     '((:psw #x0400000000000000) (:g 1 #xAAAAAAAAAAAAAAAA) (:g 2 #x6000) (:m 64 #x23FF8 #x1122334455667788))
     '((:exc #x11) (:teid #x7400) (:m 64 #x23FF8 #x1122334455667788)))
;; Load crossing into invalid page 7 -> page fault, R1 unchanged
(bz1 fault-cross-page-lg (lg :r1 1 :x2 0 :b1 2 :dl #xFFC :dh 0)
     '((:psw #x0400000000000000) (:g 1 #x5555555555555555) (:g 2 #x6000) (:m 64 #x23FF8 #x1122334455667788))
     '((:exc #x11) (:teid #x7800) (:g 1 #x5555555555555555)))
;; 128-bit VST crossing into invalid page 7 -> page fault, nothing written
(bz1 fault-cross-vst (vst :r1 1 :x2 0 :b1 2 :d1 #xFF8 :m7 0 :rxb 0)
     '((:psw #x0400000000000000) (:cr 0 #x60000) (:g 2 #x6000) (:f 1 #xBEEF) (:m 64 #x23FF8 #x9988776655443322))
     '((:exc #x11) (:teid #x7400) (:m 64 #x23FF8 #x9988776655443322)))
;; LMG / STMG crossing into invalid page 7 -> page fault, no register/storage changed
(bz1 fault-cross-lmg (lmg :r1 4 :r2 7 :b1 2 :dl #xFF0 :dh 0)
     '((:psw #x0400000000000000) (:g 2 #x6000) (:g 4 #x44) (:g 5 #x55) (:g 6 #x66) (:g 7 #x77)
       (:m 64 #x23FF0 #x100) (:m 64 #x23FF8 #x200))
     '((:exc #x11) (:teid #x7800) (:g 4 #x44) (:g 5 #x55) (:g 6 #x66) (:g 7 #x77)))
(bz1 fault-cross-stmg (stmg :r1 4 :r2 7 :b1 2 :dl #xFF0 :dh 0)
     '((:psw #x0400000000000000) (:g 2 #x6000) (:g 4 #x44) (:g 5 #x55) (:g 6 #x66) (:g 7 #x77)
       (:m 64 #x23FF0 #x100) (:m 64 #x23FF8 #x200))
     '((:exc #x11) (:teid #x7400) (:m 64 #x23FF0 #x100) (:m 64 #x23FF8 #x200)))
;; MVC crossing into invalid page 7 -> page fault, nothing written
(bz1 fault-cross-mvc (mvc :l 15 :b1 2 :d1 #xFF8 :b2 3 :d2 0)
     '((:psw #x0400000000000000) (:g 2 #x6000) (:g 3 #x2000)
       (:m 64 #x20000 #xAABBCCDD11223344) (:m 64 #x23FF8 #x7777777777777777))
     '((:exc #x11) (:teid #x7400) (:m 64 #x23FF8 #x7777777777777777)))
;; Segment fault
(bz1 fault-segment (lg :r1 1 :x2 0 :b1 2 :dl 0 :dh 0)
     '((:psw #x0400000000000000) (:g 1 #x42) (:g 2 #x200000))
     '((:exc #x10) (:teid #x200800) (:g 1 #x42)))

;;; ---- 8. Storage-key protection, low-address protection, R/C bits -------------

;; Key 5 on frame #x20000, PSW key 2: fetch allowed when F=0, store refused; fetch refused when F=1
(bz1 key-store-prot (stg :r1 1 :x2 0 :b1 2 :dl 0 :dh 0)
     '((:psw #x0420000000000000) (:g 1 #x99) (:g 2 #x2000) (:key #x20000 #x50) (:m 64 #x20000 #x1234))
     '((:exc 4) (:teid #x2408) (:m 64 #x20000 #x1234) (:key #x20000 #x50)))
(bz1 key-fetch-ok (lg :r1 1 :x2 0 :b1 2 :dl 0 :dh 0)
     '((:psw #x0420000000000000) (:g 2 #x2000) (:key #x20000 #x50) (:m 64 #x20000 #x1234))
     '((:g 1 #x1234) (:key #x20000 #x54)))
(bz1 key-fetch-prot (lg :r1 1 :x2 0 :b1 2 :dl 0 :dh 0)
     '((:psw #x0420000000000000) (:g 1 #x77) (:g 2 #x2000) (:key #x20000 #x58) (:m 64 #x20000 #x1234))
     '((:exc 4) (:teid #x2808) (:g 1 #x77)))
;; Restore key of #x20000 to 0 and check R/C bits from ordinary lg/stg
(bz1 rc-bits ((lg :r1 1 :x2 0 :b1 2 :dl 0 :dh 0) (stg :r1 1 :x2 0 :b1 3 :dl 0 :dh 0))
     '((:psw #x0400000000000000) (:g 2 #x2000) (:g 3 #x3000) (:key #x20000 0) (:key #x21000 0))
     '((:key #x20000 4) (:key #x21000 6)) :steps 2)
;; Low-address protection (CR0 bit 3 = #x10000000, DAT off): store to #x100 refused
(t1 'low-addr-prot '(stg :r1 1 :x2 0 :b1 2 :dl #x100 :dh 0)
    '((:cr 0 #x10040000) (:g 1 #x99) (:g 2 0) (:m 64 #x100 #xABCD))
    '((:exc 4) (:teid #x480) (:m 64 #x100 #xABCD)))

;;; ---- 9. Instruction fetch fault & program-interrupt re-execution -------------

;; Branch into invalid page #x5000 -> next step faults on instruction fetch at #x5000
(bz1 ifetch-fault ((bcr :m1 15 :r2 2))
     '((:psw #x0400000000000000) (:g 2 #x5000))
     '((:exc #x11) (:teid #x5800) (:pc #x5000)) :steps 2)

;; Nullification + re-execution after page fault on ordinary STG:
;; Step 1: STG at #x1000 targeting VA #x7000 (invalid page 7) faults (+exc-page+).
;; z-program-interrupt saves #x1000 in program old PSW (#x150..#x15F) and jumps to #x1400.
;; Handler maps page 7 to #x25000, returns via LPSWE to #x1000, STG re-runs and writes #x25000!
(let ((cpu (make-s390)))
  (bz-tables)
  (s390-store 64 #x1D0 #x0000000180000000)     ; program new PSW: DAT off, 64-bit, handler at #x1400
  (s390-store 64 #x1D8 #x1400)
  (s390-write-code #x1000 (s390-assemble '((stg :r1 1 :x2 0 :b1 2 :dl 0 :dh 0) (svc :i2 1)) #x1000))
  (s390-write-code #x1400 (s390-assemble '((lpswe :b1 0 :d1 #x150)) #x1400))
  (s390-store 64 #x25000 0)
  (zarch-start cpu #x1000)
  (setf (s390-psw-hi cpu) #x0400000000000000
        (aref (s390-cr cpu) 1) #x8000
        (aref (s390-g cpu) 1) #xCAFEBABE12345678
        (aref (s390-g cpu) 2) #x7000)
  (zarch-step cpu)
  (unless (= (s390-exc cpu) +exc-page+) (error "FAIL reexec fault: exc ~X" (s390-exc cpu)))
  (unless (= (s390-teid cpu) #x7400) (error "FAIL reexec teid: ~X" (s390-teid cpu)))
  (z-program-interrupt cpu 1)
  (unless (= (s390-pc cpu) #x1400) (error "FAIL reexec handler pc: ~X" (s390-pc cpu)))
  (unless (= (s390-load 64 #x158) #x1000) (error "FAIL reexec old pc: ~X" (s390-load 64 #x158)))
  ;; OS maps page 7 -> #x25000 and returns via LPSWE at #x1400
  (s390-store 64 #xC038 #x25000)
  (zarch-run cpu 3)
  (unless (and (= (s390-exc cpu) +exc-svc+) (= (s390-svc-code cpu) 1))
    (error "FAIL reexec svc: exc ~X code ~X" (s390-exc cpu) (s390-svc-code cpu)))
  (unless (= (s390-load 64 #x25000) #xCAFEBABE12345678)
    (error "FAIL reexec mem: ~X" (s390-load 64 #x25000)))
  (bz-tables))

;;; ---- 10. 31-bit models (ESA/390 and S/370-XA) through 31-bit DAT -------------

(t1 'esa-dat-ld-st '((l :r1 1 :x2 0 :b1 2 :d1 8) (st :r1 1 :x2 0 :b1 2 :d1 #x10))
    '((:psw #x0408000000000000) (:cr 0 #xB40000) (:cr 1 #xA000) (:g 2 #x2000)
      (:m 32 #x26008 #x13579BDF) (:m 32 #x2010 0))
    '((:g 1 #x13579BDF) (:m 32 #x26010 #x13579BDF) (:m 32 #x2010 0)) :model :esa390 :steps 2)
(t1 'esa-dat-prot '(st :r1 1 :x2 0 :b1 2 :d1 0)
    '((:psw #x0408000000000000) (:cr 0 #xB40000) (:cr 1 #xA000) (:g 1 #x77) (:g 2 #x3000) (:m 32 #x27000 #x11))
    '((:exc 4) (:m 32 #x27000 #x11)) :model :esa390)
(t1 'esa-ar-sec '((l :r1 1 :x2 0 :b1 4 :d1 0) (st :r1 1 :x2 0 :b1 4 :d1 4))
    '((:psw #x0408400000000000) (:cr 0 #xB40000) (:cr 1 #xA000) (:cr 7 #xA000) (:ar 4 1) (:g 4 #x2000)
      (:m 32 #x26000 #x2468ACE0))
    '((:g 1 #x2468ACE0) (:m 32 #x26004 #x2468ACE0)) :model :esa390 :steps 2)
(t1 'xa-dat-ld-st '((l :r1 1 :x2 0 :b1 2 :d1 0) (st :r1 1 :x2 0 :b1 2 :d1 4))
    '((:psw #x0408000000000000) (:cr 0 #xB00000) (:cr 1 #xA000) (:g 2 #x2000)
      (:m 32 #x26000 #x31415926))
    '((:g 1 #x31415926) (:m 32 #x26004 #x31415926)) :model :s370xa :steps 2)
(t1 'xa-dat-page-fault '(l :r1 1 :x2 0 :b1 2 :d1 0)
    '((:psw #x0408000000000000) (:cr 0 #xB00000) (:cr 1 #xA000) (:g 1 #x99) (:g 2 0))
    '((:exc #x11) (:g 1 #x99)) :model :s370xa)

;;; ---- 11. Real-address control instructions with DAT on -----------------------

;; CSP / CSPG access operand 2 as a real address (ignores low 2/3 bits), bypassing DAT
(bz1 csp-real-dat (csp :r1 4 :r2 2)
     '((:psw #x0400000000000000) (:g 2 #x2003) (:g 4 5) (:g 5 6)
       (:m 32 #x2000 5) (:m 32 #x20000 99))
     '((:cc 0) (:m 32 #x2000 6) (:m 32 #x20000 99)))
(bz1 cspg-real-dat (cspg :r1 4 :r2 2)
     '((:psw #x0400000000000000) (:g 2 #x2007) (:g 4 #x11) (:g 5 #x22)
       (:m 64 #x2000 #x11) (:m 64 #x20000 #x99))
     '((:cc 0) (:m 64 #x2000 #x22) (:m 64 #x20000 #x99)))
(bz1 cspg-key-prot (cspg :r1 4 :r2 2)
     '((:psw #x0420000000000000) (:g 2 #x2000) (:g 4 #x11) (:g 5 #x22)
       (:key #x2000 #x50) (:m 64 #x2000 #x11))
     '((:exc 4) (:m 64 #x2000 #x11)))
(z-set-key #x2000 0)

;; STRAG stores operand 1 as a real address, bypassing DAT and AR[b1]
(bz1 strag-real-ar-dat (strag :b1 3 :d1 0 :b2 2 :d2 0)
     '((:psw #x0400400000000000) (:ar 3 2) (:g 3 #x2000) (:g 2 #x3456)
       (:m 64 #x2000 0) (:m 64 #x20000 0) (:m 64 #x34000 0))
     '((:m 64 #x2000 #x21456) (:m 64 #x20000 0) (:m 64 #x34000 0)))

;; LASP loads operand 1 as a real address even though DAT is on
(bz1 lasp-real-dat (lasp :b1 2 :d1 0 :b2 0 :d2 2)
     '((:psw #x0400000000000000) (:g 2 #x2000) (:cr 3 #x00050007) (:cr 4 #x00010007) (:cr 14 #x80000)
       (:m 64 #x2000 #x1234000700090007) (:m 64 #x20000 #xFFFFFFFFFFFFFFFF))
     '((:cc 0) (:cr 3 #x12340007) (:cr 4 #x00090007)))
(bz1 lasp-real-reuse-dat (lasp :b1 2 :d1 0 :b2 0 :d2 2)
     '((:psw #x0400000000000000) (:g 2 #x2000) (:cr 0 #x80000) (:cr 3 #x00050007) (:cr 4 #x00010007) (:cr 14 #x80000)
       (:m 64 #x2000 #x0000000056780007) (:m 64 #x2008 #x0000000000090007) (:m 128 #x20000 0))
     '((:cc 0) (:cr 3 #x56780007) (:cr 4 #x00090007)))

;;; ---- 12. Addressing-mode masking and address wrap ----------------------------

;; zdat entry points mask unmasked 24/31-bit addresses on entry
(let ((cpu (make-s390)))
  (bz-tables)
  (esa390-start cpu #x1000)
  (setf (aref (s390-cr cpu) 0) #x10B40000)
  (s390-store 32 #x100 #xAABBCCDD)
  (z-write cpu 0 #x80000100 32 #x11223344 0)
  (unless (and (= (s390-exc cpu) +exc-protection+) (= (s390-teid cpu) #x480) (= (s390-load 32 #x100) #xAABBCCDD))
    (error "FAIL z-write 31-bit low-addr mask: exc ~X teid ~X mem ~X" (s390-exc cpu) (s390-teid cpu) (s390-load 32 #x100)))
  (setf (s390-exc cpu) 0 (s390-teid cpu) 0
        (aref (s390-cr cpu) 0) #x02B40000
        (s390-psw-hi cpu) #x0020000000000000)
  (z-set-key 0 #x58)
  (let ((v (z-read cpu 0 #x80000100 32 0)))
    (unless (and (= (s390-exc cpu) 0) (= v #xAABBCCDD))
      (error "FAIL z-read 31-bit fetch-override mask: exc ~X v ~X" (s390-exc cpu) v)))
  (z-set-key 0 0)
  (setf (aref (s390-cr cpu) 0) #x10B40000 (s390-psw-hi cpu) 0)
  (unless (and (= (z-probe-byte cpu 0 #x80000100 +acc-store+ 0) 1)
               (= (s390-exc cpu) +exc-protection+) (= (s390-teid cpu) #x480))
    (error "FAIL z-probe-byte 31-bit mask: exc ~X teid ~X" (s390-exc cpu) (s390-teid cpu)))
  (setf (s390-exc cpu) 0 (s390-teid cpu) 0
        (s390-psw-hi cpu) #x0408000000000000
        (aref (s390-cr cpu) 0) #xB40000
        (aref (s390-cr cpu) 1) #xA000)
  (unless (and (= (z-probe cpu 0 #x80003000 4 +acc-store+ 0) 1)
               (= (s390-exc cpu) +exc-protection+) (= (s390-teid cpu) #x3404))
    (error "FAIL z-probe 31-bit mask: exc ~X teid ~X" (s390-exc cpu) (s390-teid cpu)))
  (s370xa-start cpu #x1000)
  (setf (s390-amode cpu) 24)
  (s390-store 32 #x1800 #x12345678)
  (let ((iv (z-ifetch cpu #xFF001800 32 0)))
    (unless (and (= (s390-exc cpu) 0) (= iv #x12345678))
      (error "FAIL z-ifetch 24-bit mask: exc ~X iv ~X" (s390-exc cpu) iv))))

;; EXECUTE target halfword wrap in 24-bit, 31-bit and 64-bit addressing modes
(let ((l-bytes (nth-value 0 (s390-encode 'l :r1 1 :x2 0 :b1 2 :d1 0))))
  (t1 'ex-wrap-24 '(ex :r1 0 :x2 0 :b1 4 :d1 0)
      `((:am 24) (:g 2 #x2000) (:g 4 #x00FFFFFE) (:m 32 #x2000 #xCAFEBABE)
        (:m 16 #x00FFFFFE ,(ash l-bytes -16)) (:m 16 #x00000000 ,(logand l-bytes #xFFFF)))
      '((:g 1 #xCAFEBABE)) :model :s370xa)
  (t1 'ex-wrap-31 '(ex :r1 0 :x2 0 :b1 4 :d1 0)
      `((:am 31) (:g 2 #x2000) (:g 4 #x7FFFFFFE) (:m 32 #x2000 #x13579BDF)
        (:m 16 #x7FFFFFFE ,(ash l-bytes -16)) (:m 16 #x00000000 ,(logand l-bytes #xFFFF)))
      '((:g 1 #x13579BDF)) :model :esa390)
  (s390-store 32 #x0 0))

;; 64-bit EX wrap across #xFFFFFFFFFFFFFFFE -> #x0 -> #x2 through 4-level DAT tables
(let ((lg-insn (nth-value 0 (s390-encode 'lg :r1 1 :x2 0 :b1 2 :dl 0 :dh 0))))
  ;; RFT #x10000 -> RST #x14000 -> RTT #x18000 -> ST #x1C000
  ;; index 2047: VA #xFFFFFFFFFFFFF000 -> #x24000; index 0: VA #x0 -> #x25000, VA #x1000 -> #x1000
  (bz-w64 #x13FF8 #x1400F) (bz-w64 #x17FF8 #x1800B) (bz-w64 #x1BFF8 #x1C007) (bz-w64 #x1FFF8 #x28000)
  (bz-w64 #x287F8 #x24000)
  (bz-w64 #x10000 #x1400F) (bz-w64 #x14000 #x1800B) (bz-w64 #x18000 #x1C007) (bz-w64 #x1C000 #x29000)
  (bz-w64 #x29000 #x25000 #x1000)
  (t1 'ex-wrap-64 '(ex :r1 0 :x2 0 :b1 4 :d1 0)
      `((:psw #x0400000000000000) (:cr 1 #x1000F) (:g 2 #x8) (:g 4 #xFFFFFFFFFFFFFFFE)
        (:m 64 #x25008 #x0102030405060708)
        (:m 16 #x24FFE ,(logand (ash lg-insn -32) #xFFFF))
        (:m 16 #x25000 ,(logand (ash lg-insn -16) #xFFFF))
        (:m 16 #x25002 ,(logand lg-insn #xFFFF)))
      '((:g 1 #x0102030405060708)))
  (bz-tables))

;; ICM / STCM / CLM sequential byte wrap in 24-bit and 31-bit modes
(t1 'stcm-icm-wrap-24 '((stcm :r1 1 :m2 #xF :b1 2 :d1 0) (icm :r1 3 :m2 #xF :b1 2 :d1 0))
    '((:am 24) (:g 1 #x11223344) (:g 2 #x00FFFFFE) (:g 3 0)
      (:m 16 #x00FFFFFE 0) (:m 16 #x00000000 0))
    '((:m 16 #x00FFFFFE #x1122) (:m 16 #x00000000 #x3344) (:g 3 #x11223344) (:cc 2))
    :model :s370xa :steps 2)
(t1 'clm-wrap-31 '(clm :r1 1 :m2 #xF :b1 2 :d1 0)
    '((:am 31) (:g 1 #x55667788) (:g 2 #x7FFFFFFE)
      (:m 16 #x7FFFFFFE #x5566) (:m 16 #x00000000 #x7789))
    '((:cc 1)) :model :esa390)
(s390-store 32 #x0 0)

;;; ---- 13. Multi-operand AR mode and cross-page fault atomicity --------------

;; PLO in AR mode with AR[b1] /= AR[b2] (fc=5: compare-and-swap 8 bytes in parameter list)
(bz1 plo-ar-match (plo :r1 2 :r2 6 :b1 4 :d1 0 :b2 5 :d2 0)
     '((:psw #x0400400000000000) (:g 0 5) (:g 4 #x2000) (:ar 4 1) (:g 5 #x2000) (:ar 5 2)
       (:m 64 #x30000 #x1111222233334444) (:m 64 #x34000 #x9999999999999999)
       (:m 64 #x34008 #x1111222233334444) (:m 64 #x34018 #x5555666677778888))
     '((:cc 0) (:m 64 #x30000 #x5555666677778888) (:m 64 #x34000 #x9999999999999999)))
(bz1 plo-ar-mismatch (plo :r1 2 :r2 6 :b1 4 :d1 0 :b2 5 :d2 0)
     '((:psw #x0400400000000000) (:g 0 5) (:g 4 #x2000) (:ar 4 1) (:g 5 #x2000) (:ar 5 2)
       (:m 64 #x30000 #xAAAABBBBCCCCDDDD) (:m 64 #x34000 #x9999999999999999)
       (:m 64 #x34008 #x1111222233334444) (:m 64 #x34018 #x5555666677778888))
     '((:cc 1) (:m 64 #x34008 #xAAAABBBBCCCCDDDD) (:m 64 #x30000 #xAAAABBBBCCCCDDDD)))

;; CSST where operand 2 (a2) faults leaves operand 1 (a1) untouched
(bz1 csst-a2-fault (csst :r1 4 :b1 2 :d1 0 :b2 3 :d2 0)
     '((:psw #x0400000000000000) (:g 0 #x0201) (:g 1 #x2000) (:g 2 #x3000) (:g 3 #x4000) (:g 4 #x77)
       (:m 64 #x21000 #x77) (:m 64 #x20000 #x1111) (:m 64 #x20010 #x2222) (:m 32 #x22000 #x9999))
     '((:exc 4) (:teid #x4404) (:m 64 #x21000 #x77) (:m 32 #x22000 #x9999)))

;; Guarded-load (LGG) with GSEPLA crossing into invalid page 7 leaves page 6 untouched
(bz1 lgg-gsepla-cross-fault ((lgsc :r1 0 :x2 0 :b1 2 :dl 0 :dh 0) (lgg :r1 1 :x2 0 :b1 3 :dl 0 :dh 0))
     '((:psw #x0400000000000000) (:cr 2 16) (:g 1 #x55) (:g 2 #x2000) (:g 3 #x3000)
       (:m 64 #x20008 25) (:m 64 #x20010 #x4000000000000000) (:m 64 #x20018 #x6FF0)
       (:m 64 #x21000 #x80010)
       (:m 64 #x23FF0 #xAAAAAAAAAAAAAAAA) (:m 64 #x23FF8 #xBBBBBBBBBBBBBBBB))
     '((:exc #x11) (:teid #x7400) (:g 1 #x55)
       (:m 64 #x23FF0 #xAAAAAAAAAAAAAAAA) (:m 64 #x23FF8 #xBBBBBBBBBBBBBBBB))
     :steps 2)

;; PCC CMAC and XTS parameter block cross-page store faults leave page 3 untouched
(bz1 pcc-cmac-cross-fault (pcc)
     '((:psw #x0400000000000000) (:g 0 #x12) (:g 1 #x3FE0)
       (:m 64 #x21FE0 0) (:m 64 #x21FE8 0) (:m 64 #x21FF0 0)
       (:m 64 #x21FF8 #x123456789ABCDEF0) (:m 64 #x22000 #x0FEDCBA987654321)
       (:m 64 #x22008 #x2B7E151628AED2A6) (:m 64 #x22010 #xABF7158809CF4F3C))
     '((:exc 4) (:teid #x4404) (:m 64 #x21FF8 #x123456789ABCDEF0)))
(bz1 pcc-xts-cross-fault (pcc)
     '((:psw #x0400000000000000) (:g 0 #x32) (:g 1 #x3FB8)
       (:m 64 #x21FB8 #xE4624C055C6A2AEF) (:m 64 #x21FC0 #x254310544DD19A96)
       (:m 64 #x21FC8 #xF13FA60DE6281C5F) (:m 64 #x21FD0 #x78DE3F618B1A923F)
       (:m 64 #x21FD8 0) (:m 64 #x21FE0 3) (:m 64 #x21FE8 0) (:m 64 #x21FF0 0)
       (:m 64 #x21FF8 #xCAFEBABEDEADBEEF) (:m 64 #x22000 #x1122334455667788))
     '((:exc 4) (:teid #x4404) (:m 64 #x21FF0 0) (:m 64 #x21FF8 #xCAFEBABEDEADBEEF)))

(t1-end 's390_busz)
