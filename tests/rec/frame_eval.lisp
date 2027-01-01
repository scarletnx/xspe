;;;; frame_eval.lisp - guest-neutral DEFINE-REC-LIVENESS (PPC, A64) and shared frame-planner tests (#6700).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

;; Mock emitter globals for standalone frame-planner unit tests (no emit.lisp needed)
(defconstant +no-reg+ 255)
(defconstant +rec-nscratch+ 6)
(defparameter *rec-nalias* 3)
(defparameter *rec-scratch* (make-array 6 :element-type '(unsigned-byte 8) :initial-contents '(10 11 12 13 14 15)))
(defparameter *rec-aot-plan* (make-array 16 :element-type '(unsigned-byte 16) :initial-element 65535))
(defparameter *rec-aot-extra-n* 0)
(defparameter *rec-aot-extra-gpr* (make-array 8 :element-type '(unsigned-byte 16) :initial-element 65535))
(defparameter *rec-aot-extra-reg* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 255))
(defparameter *rec-aot-extra-idx* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 255))

;; Flat guest code ROM (10 full 4 KiB pages, #x1000..#xAFFC) for interprocedural callee-summary tests
(defconstant +rom-base+ #x1000)
(defconstant +rom-words+ 10240)
(defparameter *rom* (make-array +rom-words+ :element-type '(unsigned-byte 32) :initial-element 0))

(defun rom-clear ()
  (dotimes (i +rom-words+) (setf (aref *rom* i) 0))
  nil)

(defun rom-put (pc word)
  (declare (type u64 pc) (type u32 word))
  (setf (aref *rom* (ash (- pc +rom-base+) -2)) word)
  nil)

(defun rom-ok-p (pc)
  (declare (type u64 pc))
  (and (>= pc +rom-base+) (< pc (+ +rom-base+ (* 4 +rom-words+))) (= (logand pc 3) 0)))

(defun rom-fetch (pc)
  (declare (type u64 pc))
  (if (rom-ok-p pc) (aref *rom* (ash (- pc +rom-base+) -2)) 0))

;; Instantiate DEFINE-REC-LIVENESS on two real non-CBC ISAs (default :trust-abi nil + callee summary)
(define-rec-liveness ppc-lv 'isa.ppc::ppu 'core::ppc64-elf
  :word-type u32 :reg-words 1 :fetch rom-fetch :code-ok rom-ok-p)
(define-rec-liveness a64-lv 'isa.a64::a64 'core::aapcs64
  :word-type u32 :reg-words 1 :fetch rom-fetch :code-ok rom-ok-p)

(defun test-ppc-liveness ()
  (flet ((enc-d (op rt ra si) (logior (ash op 26) (ash rt 21) (ash ra 16) (logand si #xFFFF)))
         (enc-x (op a b c xo rc) (logior (ash op 26) (ash a 21) (ash b 16) (ash c 11) (ash xo 1) rc))
         (enc-b (li aa lk) (logior (ash 18 26) (logand li #x3FFFFFC) (ash aa 1) lk))
         (enc-bc (bo bi bd aa lk) (logior (ash 16 26) (ash bo 21) (ash bi 16) (logand bd #xFFFC) (ash aa 1) lk))
         (enc-bclr (bo bi lk) (logior (ash 19 26) (ash bo 21) (ash bi 16) (ash 16 1) lk)))
    ;; Basic ALU: addi r3, r4, 16 -> next, reads r4, writes r3
    (let* ((w (enc-d 14 3 4 16)) (k (ppc-lv-insn w)))
      (assert (and (> k 0) (= (ppc-lv-flow-w k w) 0)))
      (ppc-lv-uses k w) (assert (= (aref *ppc-lv-bits* 0) (ash 1 4)))
      (ppc-lv-defs k w) (assert (= (aref *ppc-lv-bits* 0) (ash 1 3))))
    ;; Compare writing CR (cmpw cr0, r3, r4): MUST stay :next (not :exit!) and read r3, r4
    (let* ((w (enc-x 31 0 3 4 0 0)) (k (ppc-lv-insn w)))
      (assert (and (> k 0) (= (ppc-lv-flow k) 0) (= (ppc-lv-flow-w k w) 0)))
      (ppc-lv-uses k w) (assert (= (aref *ppc-lv-bits* 0) (logior (ash 1 3) (ash 1 4))))
      (ppc-lv-defs k w) (assert (= (aref *ppc-lv-bits* 0) 0)))
    ;; Immediate compare (cmpwi cr0, r5, 0): :next, reads r5, writes no GPR
    (let* ((w (enc-d 11 0 5 0)) (k (ppc-lv-insn w)))
      (assert (and (> k 0) (= (ppc-lv-flow-w k w) 0)))
      (ppc-lv-uses k w) (assert (= (aref *ppc-lv-bits* 0) (ash 1 5)))
      (ppc-lv-defs k w) (assert (= (aref *ppc-lv-bits* 0) 0)))
    ;; Record form & carry (add. r7, r8, r9; addic. r7, r8, 1): MUST stay :next!
    (let* ((w-addrc (enc-x 31 7 8 9 266 1)) (k-addrc (ppc-lv-insn w-addrc))
           (w-addic (enc-d 13 7 8 1)) (k-addic (ppc-lv-insn w-addic)))
      (assert (and (> k-addrc 0) (= (ppc-lv-flow-w k-addrc w-addrc) 0)))
      (assert (and (> k-addic 0) (= (ppc-lv-flow-w k-addic w-addic) 0)))
      (ppc-lv-uses k-addic w-addic) (assert (= (aref *ppc-lv-bits* 0) (ash 1 8)))
      (ppc-lv-defs k-addic w-addic) (assert (= (aref *ppc-lv-bits* 0) (ash 1 7))))
    ;; B (LK=0) vs BL (LK=1) and BC (LK=0) vs BCL (LK=1)
    (let* ((w-b (enc-b 16 0 0)) (w-bl (enc-b 16 0 1)) (k-b (ppc-lv-insn w-b))
           (w-bc (enc-bc 12 2 16 0 0)) (w-bcl (enc-bc 12 2 16 0 1)) (k-bc (ppc-lv-insn w-bc)))
      (assert (= (ppc-lv-flow k-b) 3))          ; 1-arg flow is conservative
      (assert (and (= (ppc-lv-flow-w k-b w-b) 1) (= (ppc-lv-exit k-b w-b) 0)
                   (= (ppc-lv-target k-b #x1000 w-b) #x1010)))
      (assert (and (= (ppc-lv-flow-w k-b w-bl) 3) (= (ppc-lv-exit k-b w-bl) 1)
                   (= (ppc-lv-target k-b #x1000 w-bl) #x1010)))
      (assert (and (= (ppc-lv-flow-w k-bc w-bc) 2) (= (ppc-lv-exit k-bc w-bc) 0)
                   (= (ppc-lv-target k-bc #x1000 w-bc) #x1010)))
      (assert (and (= (ppc-lv-flow-w k-bc w-bcl) 3) (= (ppc-lv-exit k-bc w-bcl) 1))))
    ;; BCLR: blr (bo=20, lk=0) -> unconditional return (2); beqlr (bo=12, lk=0) -> cond return (5); bclrl -> call (1)
    (let* ((w-blr (enc-bclr 20 0 0)) (w-beqlr (enc-bclr 12 2 0)) (w-bclrl (enc-bclr 20 0 1))
           (k (ppc-lv-insn w-blr)))
      (assert (and (> k 0) (= (ppc-lv-exit k w-blr) 2) (= (ppc-lv-exit k w-beqlr) 5) (= (ppc-lv-exit k w-bclrl) 1))))
    ;; Non-ABI call safety (:trust-abi nil): ABI-BITS MUST stay conservatively all-1s!
    (ppc-lv-abi-bits 1) (assert (= (aref *ppc-lv-bits* 0) #xFFFFFFFFFFFFFFFF))
    (ppc-lv-abi-bits 2) (assert (= (aref *ppc-lv-bits* 0) #xFFFFFFFFFFFFFFFF))
    ;; Interprocedural callee summary on PPC guest words
    (let ((after (make-array 1 :element-type '(unsigned-byte 64) :initial-element (ash 1 5)))
          (out (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)))
      ;; 1. Leaf callee leaving r5 untouched (addi r3, r4, 1; blr): r5 stays LIVE across call!
      (rom-clear)
      (rom-put #x1000 (enc-d 14 3 4 1))
      (rom-put #x1004 (enc-bclr 20 0 0))
      (assert (= (ppc-lv-callee-summary #x1000) 1))
      (assert (and (logbitp 4 (aref *ppc-lv-callee-mr* 0))
                   (not (logbitp 5 (aref *ppc-lv-callee-mr* 0)))
                   (logbitp 3 (aref *ppc-lv-callee-mk* 0))
                   (not (logbitp 5 (aref *ppc-lv-callee-mk* 0)))))
      (ppc-lv-call-live-in after out)
      (assert (and (logbitp 5 (aref out 0)) (logbitp 4 (aref out 0))))
      ;; 2. Leaf callee writing r5 before reading (addi r5, r0, 7; blr): r5 is DEAD before call!
      (rom-clear)
      (rom-put #x1000 (enc-d 14 5 0 7))
      (rom-put #x1004 (enc-bclr 20 0 0))
      (assert (= (ppc-lv-callee-summary #x1000) 1))
      (assert (and (not (logbitp 5 (aref *ppc-lv-callee-mr* 0)))
                   (logbitp 5 (aref *ppc-lv-callee-mk* 0))))
      (ppc-lv-call-live-in after out)
      (assert (not (logbitp 5 (aref out 0))))
      ;; 3. Leaf callee reading then writing r5 (addi r5, r5, 1; blr): r5 is LIVE!
      (rom-clear)
      (rom-put #x1000 (enc-d 14 5 5 1))
      (rom-put #x1004 (enc-bclr 20 0 0))
      (assert (= (ppc-lv-callee-summary #x1000) 1))
      (assert (and (logbitp 5 (aref *ppc-lv-callee-mr* 0))
                   (not (logbitp 5 (aref *ppc-lv-callee-mk* 0)))))
      ;; 4. Diamond: only one arm writes r5 -> r5 NOT killed
      (rom-clear)
      (rom-put #x1000 (enc-d 11 0 3 0))       ; cmpwi r3, 0
      (rom-put #x1004 (enc-bc 12 2 8 0 0))    ; beq +8 (#x100C)
      (rom-put #x1008 (enc-d 14 5 0 1))       ; li r5, 1
      (rom-put #x100C (enc-bclr 20 0 0))      ; blr
      (assert (= (ppc-lv-callee-summary #x1000) 1))
      (assert (and (logbitp 3 (aref *ppc-lv-callee-mr* 0))
                   (not (logbitp 5 (aref *ppc-lv-callee-mk* 0)))))
      ;; 5. Diamond: BOTH arms write r5 without reading -> r5 KILLED
      (rom-clear)
      (rom-put #x1000 (enc-d 11 0 3 0))       ; cmpwi r3, 0
      (rom-put #x1004 (enc-bc 12 2 12 0 0))   ; beq +12 (#x1010)
      (rom-put #x1008 (enc-d 14 5 0 1))       ; li r5, 1
      (rom-put #x100C (enc-bclr 20 0 0))      ; blr
      (rom-put #x1010 (enc-d 14 5 0 2))       ; li r5, 2
      (rom-put #x1014 (enc-bclr 20 0 0))      ; blr
      (assert (= (ppc-lv-callee-summary #x1000) 1))
      (assert (and (logbitp 3 (aref *ppc-lv-callee-mr* 0))
                   (logbitp 5 (aref *ppc-lv-callee-mk* 0))))
      ;; 6. Conditional return (beqlr) before li r5, 1 -> r5 NOT killed
      (rom-clear)
      (rom-put #x1000 (enc-d 11 0 3 0))       ; cmpwi r3, 0
      (rom-put #x1004 (enc-bclr 12 2 0))      ; beqlr
      (rom-put #x1008 (enc-d 14 5 0 1))       ; li r5, 1
      (rom-put #x100C (enc-bclr 20 0 0))      ; blr
      (assert (= (ppc-lv-callee-summary #x1000) 1))
      (assert (not (logbitp 5 (aref *ppc-lv-callee-mk* 0))))
      ;; 7. Link-register writes invalidate return-to-caller assumptions (conservative MR=all-1s, MK=0):
      ;; 7a. Nested bl (bl +0x100; blr)
      (rom-clear)
      (rom-put #x1000 (enc-b #x100 0 1))      ; bl +0x100
      (rom-put #x1004 (enc-bclr 20 0 0))      ; blr
      (assert (= (ppc-lv-callee-summary #x1000) 0))
      (assert (and (= (aref *ppc-lv-callee-mr* 0) #xFFFFFFFFFFFFFFFF)
                   (= (aref *ppc-lv-callee-mk* 0) 0)))
      ;; 7b. PIC idiom after bl .+4: mflr r30; li r5, 1; mtlr r0; blr (starts at #x1004; mflr is conservative :exit)
      (rom-clear)
      (rom-put #x1000 (enc-b 4 0 1))          ; bl .+4
      (rom-put #x1004 #x7FC802A6)             ; mflr r30
      (rom-put #x1008 (enc-d 14 5 0 1))       ; li r5, 1
      (rom-put #x100C #x7C0803A6)             ; mtlr r0
      (rom-put #x1010 (enc-bclr 20 0 0))      ; blr
      (ppc-lv-callee-summary #x1004)
      (assert (and (= (aref *ppc-lv-callee-mr* 0) #xFFFFFFFFFFFFFFFF)
                   (= (aref *ppc-lv-callee-mk* 0) 0)))
      ;; 7c. mtlr r12; blr indirect jump (even after writing r5 first) -> writes-link-p aborts with dep-n=0
      (rom-clear)
      (rom-put #x1000 (enc-d 14 5 0 1))       ; li r5, 1
      (rom-put #x1004 #x7D8803A6)             ; mtlr r12
      (rom-put #x1008 (enc-bclr 20 0 0))      ; blr
      (assert (= (ppc-lv-callee-summary #x1000) 0))
      (assert (and (= (aref *ppc-lv-callee-mr* 0) #xFFFFFFFFFFFFFFFF)
                   (= (aref *ppc-lv-callee-mk* 0) 0)
                   (= *ppc-lv-callee-dep-n* 0)))
      ;; 7d. mtlr r0 on a branch arm (cmpwi r3, 0; beq +8; mtlr r0; li r5, 1; blr) -> aborts with dep-n=0
      (rom-clear)
      (rom-put #x1000 (enc-d 11 0 3 0))       ; cmpwi r3, 0
      (rom-put #x1004 (enc-bc 12 2 8 0 0))    ; beq #x100C
      (rom-put #x1008 #x7C0803A6)             ; mtlr r0
      (rom-put #x100C (enc-d 14 5 0 1))       ; li r5, 1
      (rom-put #x1010 (enc-bclr 20 0 0))      ; blr
      (assert (= (ppc-lv-callee-summary #x1000) 0))
      (assert (and (= (aref *ppc-lv-callee-mr* 0) #xFFFFFFFFFFFFFFFF)
                   (= (aref *ppc-lv-callee-mk* 0) 0)
                   (= *ppc-lv-callee-dep-n* 0)))
      ;; 8. Unreadable target -> conservative MR=all-1s, MK=0, DEP-N=0
      (assert (= (ppc-lv-callee-summary #xF000) 0))
      (assert (and (= (aref *ppc-lv-callee-mr* 0) #xFFFFFFFFFFFFFFFF)
                   (= (aref *ppc-lv-callee-mk* 0) 0)
                   (= *ppc-lv-callee-dep-n* 0)))
      ;; 9. Callee-summary 4 KiB page dependencies:
      ;; 9a. Single-page callee (#x1000): dep-n=1, dep-pg[0]=1
      (rom-clear)
      (rom-put #x1000 (enc-d 14 5 0 1))       ; li r5, 1
      (rom-put #x1004 (enc-bclr 20 0 0))      ; blr
      (assert (= (ppc-lv-callee-summary #x1000) 1))
      (assert (and (= *ppc-lv-callee-dep-n* 1) (= (aref *ppc-lv-callee-dep-pg* 0) 1)))
      ;; 9b. Multi-page callee (#x1000 -> #x2000 -> #x5000, with fallthrough #x1FFC -> #x2000): exact {1, 2, 5}
      (rom-clear)
      (rom-put #x1000 (enc-d 14 5 0 1))       ; li r5, 1 (page 1)
      (rom-put #x1004 (enc-b #xFF8 0 0))      ; b #x1FFC (page 1)
      (rom-put #x1FFC (enc-d 14 6 0 2))       ; li r6, 2 (page 1 -> fallthrough into page 2)
      (rom-put #x2000 (enc-d 14 7 0 3))       ; li r7, 3 (page 2)
      (rom-put #x2004 (enc-b #x2FFC 0 0))     ; b #x5000 (page 5)
      (rom-put #x5000 (enc-bclr 20 0 0))      ; blr (page 5)
      (assert (= (ppc-lv-callee-summary #x1000) 1))
      (assert (and (= *ppc-lv-callee-dep-n* 3)
                   (= (aref *ppc-lv-callee-dep-pg* 0) 1)
                   (= (aref *ppc-lv-callee-dep-pg* 1) 2)
                   (= (aref *ppc-lv-callee-dep-pg* 2) 5)))
      ;; 9c. Exact 8-page callee (#x1000 -> #x2000 -> ... -> #x8000) succeeds with dep-n=8
      (rom-clear)
      (loop for pg from 1 to 7 do
        (rom-put (ash pg 12) (enc-b #x1000 0 0)))
      (rom-put #x8000 (enc-d 14 5 0 1))       ; li r5, 1
      (rom-put #x8004 (enc-bclr 20 0 0))      ; blr
      (assert (= (ppc-lv-callee-summary #x1000) 1))
      (assert (= *ppc-lv-callee-dep-n* 8))
      (dotimes (k 8) (assert (= (aref *ppc-lv-callee-dep-pg* k) (+ k 1))))
      ;; 9d. 9-page callee (#x1000 -> ... -> #x9000) exceeds block.lisp's 8-page cap -> conservative abort + dep-n=0
      (rom-clear)
      (loop for pg from 1 to 8 do
        (rom-put (ash pg 12) (enc-b #x1000 0 0)))
      (rom-put #x9000 (enc-d 14 5 0 1))       ; li r5, 1
      (rom-put #x9004 (enc-bclr 20 0 0))      ; blr
      (assert (= (ppc-lv-callee-summary #x1000) 0))
      (assert (and (= (aref *ppc-lv-callee-mr* 0) #xFFFFFFFFFFFFFFFF)
                   (= (aref *ppc-lv-callee-mk* 0) 0)
                   (= *ppc-lv-callee-dep-n* 0)))
      ;; 9e. rec-dep-pages-merge & ppc-lv-callee-dep-merge: dedup, cap-8 pass, and non-destructive overflow (255)
      (rom-clear)
      (rom-put #x1000 (enc-b #x2000 0 0))     ; page 1 -> page 3
      (rom-put #x3000 (enc-b #x2000 0 0))     ; page 3 -> page 5
      (rom-put #x5000 (enc-bclr 20 0 0))      ; blr (page 5)
      (assert (= (ppc-lv-callee-summary #x1000) 1))
      (let ((dst (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)))
        (setf (aref dst 0) 3 (aref dst 1) 9)
        (let ((n (ppc-lv-callee-dep-merge 2 dst)))
          (assert (and (= n 4)
                       (= (aref dst 0) 3) (= (aref dst 1) 9)
                       (= (aref dst 2) 1) (= (aref dst 3) 5))))
        ;; Fill dst to 6 pages {3,9,1,5,10,11} and merge {1,3,5} -> still 6 (deduped)
        (setf (aref dst 4) 10 (aref dst 5) 11)
        (assert (= (ppc-lv-callee-dep-merge 6 dst) 6))
        ;; Fill dst to 7 pages {10..16} (disjoint from {1,3,5}) -> 7 + 3 = 10 > 8 -> returns 255, dst untouched!
        (dotimes (k 7) (setf (aref dst k) (+ 10 k)))
        (setf (aref dst 7) 99)
        (assert (= (ppc-lv-callee-dep-merge 7 dst) 255))
        (dotimes (k 7) (assert (= (aref dst k) (+ 10 k))))
        (assert (= (aref dst 7) 99)))))
  (format t "ppc-liveness: OK~%"))

(defun test-a64-liveness ()
  ;; orr x2, x3, x4: 0xAA040062 -> next, reads x3 & x4, writes x2
  (let* ((w #xAA040062) (k (a64-lv-insn w)))
    (assert (and (> k 0) (= (a64-lv-flow-w k w) 0)))
    (a64-lv-uses k w) (assert (= (aref *a64-lv-bits* 0) (logior (ash 1 3) (ash 1 4))))
    (a64-lv-defs k w) (assert (= (aref *a64-lv-bits* 0) (ash 1 2))))
  ;; subs x1, x2, #4 (0xF1001041): writes NZCV + x1 -> MUST stay :next, reads ONLY x2 (NOT x1!), writes x1
  (let* ((w #xF1001041) (k (a64-lv-insn w)))
    (assert (and (> k 0) (= (a64-lv-flow-w k w) 0)))
    (a64-lv-uses k w) (assert (= (aref *a64-lv-bits* 0) (ash 1 2)))
    (a64-lv-defs k w) (assert (= (aref *a64-lv-bits* 0) (ash 1 1))))
  ;; cmp x2, #4 = subs xzr, x2, #4 (0xF100105F): RD=31 (XZR) -> MUST NOT mark 31 (SP) as written!
  (let* ((w #xF100105F) (k (a64-lv-insn w)))
    (assert (and (> k 0) (= (a64-lv-flow-w k w) 0)))
    (a64-lv-uses k w) (assert (= (aref *a64-lv-bits* 0) (ash 1 2)))
    (a64-lv-defs k w) (assert (= (aref *a64-lv-bits* 0) 0)))
  ;; subs x1, x2, x3 (shift=0: 0xEB030041 -> :next; shift=3 reserved: 0xEBC30041 -> :exit)
  (let* ((w-ok #xEB030041) (w-bad #xEBC30041) (k (a64-lv-insn w-ok)))
    (assert (and (> k 0) (= (a64-lv-flow-w k w-ok) 0) (= (a64-lv-flow-w k w-bad) 3)))
    (a64-lv-uses k w-ok) (assert (= (aref *a64-lv-bits* 0) (logior (ash 1 2) (ash 1 3))))
    (a64-lv-defs k w-ok) (assert (= (aref *a64-lv-bits* 0) (ash 1 1))))
  ;; b +16, b.eq +16, bl +16, ret x30
  (let* ((w-b #x14000004) (k-b (a64-lv-insn w-b))
         (w-beq #x54000080) (k-beq (a64-lv-insn w-beq))
         (w-bl #x94000004) (k-bl (a64-lv-insn w-bl))
         (w-ret #xD65F03C0) (k-ret (a64-lv-insn w-ret)))
    (assert (and (= (a64-lv-flow-w k-b w-b) 1) (= (a64-lv-target k-b #x1000 w-b) #x1010)))
    (assert (and (= (a64-lv-flow-w k-beq w-beq) 2) (= (a64-lv-target k-beq #x1000 w-beq) #x1010)))
    (assert (and (= (a64-lv-flow-w k-bl w-bl) 3) (= (a64-lv-exit k-bl w-bl) 1)
                 (= (a64-lv-target k-bl #x1000 w-bl) #x1010)))
    (assert (and (= (a64-lv-flow-w k-ret w-ret) 3) (= (a64-lv-exit k-ret w-ret) 2))))
  ;; Non-ABI call safety (:trust-abi nil): ABI-BITS MUST stay conservatively all-1s!
  (a64-lv-abi-bits 1) (assert (= (aref *a64-lv-bits* 0) #xFFFFFFFFFFFFFFFF))
  (a64-lv-abi-bits 2) (assert (= (aref *a64-lv-bits* 0) #xFFFFFFFFFFFFFFFF))
  ;; Interprocedural callee summary on A64 guest words
  (let ((after (make-array 1 :element-type '(unsigned-byte 64) :initial-element (ash 1 9)))
        (out (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0)))
    ;; Leaf callee: cmp x0, #0; b.eq +12; movz x9, #1; ret; movz x9, #2; ret -> x9 killed, x0 read!
    (rom-clear)
    (rom-put #x1000 #xF100001F)   ; cmp x0, #0
    (rom-put #x1004 #x54000060)   ; b.eq +12 (#x1010)
    (rom-put #x1008 #xD2800029)   ; movz x9, #1
    (rom-put #x100C #xD65F03C0)   ; ret
    (rom-put #x1010 #xD2800049)   ; movz x9, #2
    (rom-put #x1014 #xD65F03C0)   ; ret
    (assert (= (a64-lv-callee-summary #x1000) 1))
    (assert (and (logbitp 0 (aref *a64-lv-callee-mr* 0))
                 (logbitp 30 (aref *a64-lv-callee-mr* 0))
                 (not (logbitp 9 (aref *a64-lv-callee-mr* 0)))
                 (logbitp 9 (aref *a64-lv-callee-mk* 0))
                 (not (logbitp 31 (aref *a64-lv-callee-mk* 0)))))
    (a64-lv-call-live-in after out)
    (assert (not (logbitp 9 (aref out 0))))
    ;; Leaf callee not touching caller-saved x9 -> x9 STAYS LIVE across call!
    (rom-clear)
    (rom-put #x1000 #x91000400)   ; add x0, x0, #1
    (rom-put #x1004 #xD65F03C0)   ; ret
    (assert (= (a64-lv-callee-summary #x1000) 1))
    (assert (not (logbitp 9 (aref *a64-lv-callee-mk* 0))))
    (a64-lv-call-live-in after out)
    (assert (logbitp 9 (aref out 0)))
    ;; Link write (mov x30, x12; movz x9, #1; ret) -> ret jumps elsewhere, MUST be conservative all-live!
    (rom-clear)
    (rom-put #x1000 #xAA0C03FE)   ; mov x30, x12 (orr x30, xzr, x12)
    (rom-put #x1004 #xD2800029)   ; movz x9, #1
    (rom-put #x1008 #xD65F03C0)   ; ret
    (assert (= (a64-lv-callee-summary #x1000) 0))
    (assert (and (= (aref *a64-lv-callee-mr* 0) #xFFFFFFFFFFFFFFFF)
                 (= (aref *a64-lv-callee-mk* 0) 0)))
    ;; Link write on a branch arm (cmp x0, #0; b.eq +8; mov x30, x12; movz x9, #1; ret) -> conservative all-live!
    (rom-clear)
    (rom-put #x1000 #xF100001F)   ; cmp x0, #0
    (rom-put #x1004 #x54000040)   ; b.eq +8 (#x100C)
    (rom-put #x1008 #xAA0C03FE)   ; mov x30, x12
    (rom-put #x100C #xD2800029)   ; movz x9, #1
    (rom-put #x1010 #xD65F03C0)   ; ret
    (assert (= (a64-lv-callee-summary #x1000) 0))
    (assert (and (= (aref *a64-lv-callee-mr* 0) #xFFFFFFFFFFFFFFFF)
                 (= (aref *a64-lv-callee-mk* 0) 0)
                 (= *a64-lv-callee-dep-n* 0)))
    ;; A64 multi-page callee (#x1000 -> #x3000 -> #x6000) records {1, 3, 6} and merges cleanly
    (rom-clear)
    (rom-put #x1000 #x14000800)   ; b +#x2000 (#x3000)
    (rom-put #x3000 #xD2800029)   ; movz x9, #1
    (rom-put #x3004 #x14000BFF)   ; b +#x2FFC (#x6000)
    (rom-put #x6000 #xD65F03C0)   ; ret
    (assert (= (a64-lv-callee-summary #x1000) 1))
    (assert (and (= *a64-lv-callee-dep-n* 3)
                 (= (aref *a64-lv-callee-dep-pg* 0) 1)
                 (= (aref *a64-lv-callee-dep-pg* 1) 3)
                 (= (aref *a64-lv-callee-dep-pg* 2) 6)
                 (logbitp 9 (aref *a64-lv-callee-mk* 0))))
    (let ((dst (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)))
      (setf (aref dst 0) 6)
      (assert (= (a64-lv-callee-dep-merge 1 dst) 3)))
    ;; A64 9-page callee aborts conservatively with dep-n=0
    (rom-clear)
    (loop for pg from 1 to 8 do
      (rom-put (ash pg 12) #x14000400)) ; b +#x1000
    (rom-put #x9000 #xD65F03C0)   ; ret
    (assert (= (a64-lv-callee-summary #x1000) 0))
    (assert (and (= (aref *a64-lv-callee-mr* 0) #xFFFFFFFFFFFFFFFF)
                 (= (aref *a64-lv-callee-mk* 0) 0)
                 (= *a64-lv-callee-dep-n* 0)))
    ;; Non-trap runtime-conditioned write wrapping a zero-reg check must NOT be unwrapped
    (multiple-value-bind (inner z)
        (rec-lv-unwrap-zero-write 'rd '(if (= (:reg rs) 0) (:reg rd) (if (= rd 31) (:reg rd) (:reg rn))))
      (assert (and (null z) (equal inner '(if (= (:reg rs) 0) (:reg rd) (if (= rd 31) (:reg rd) (:reg rn)))))))
    (multiple-value-bind (inner z)
        (rec-lv-unwrap-zero-write 'rd '(if (= rd 31) (:reg rd) (:reg rn)))
      (assert (and (= z 31) (equal inner '(:reg rn))))))
  (format t "a64-liveness: OK~%"))

(defun test-frame-planner ()
  (let ((plan (make-array 16 :element-type '(unsigned-byte 16) :initial-element 65535))
        (wts (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
        (cwts (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)))
    ;; Plain assignment: 5 planned GPRs across 3 host aliases + 2 borrowed scratch regs
    (dotimes (i 5) (setf (aref plan i) (+ 10 i)))
    (rec-frame-plan-clear)
    (rec-frame-assign-plain plan 5 2)
    (assert (and (= (aref *rec-aot-plan* 0) 10)
                 (= (aref *rec-aot-plan* 1) 11)
                 (= (aref *rec-aot-plan* 2) 12)
                 (= *rec-aot-extra-n* 2)
                 (= (aref *rec-aot-extra-gpr* 0) 13)
                 (= (aref *rec-aot-extra-idx* 0) 5)
                 (= (aref *rec-aot-extra-reg* 0) 15)
                 (= (aref *rec-aot-extra-gpr* 1) 14)
                 (= (aref *rec-aot-extra-idx* 1) 4)
                 (= (aref *rec-aot-extra-reg* 1) 14)))
    ;; Partitioned assignment: sp-slot=1 (slot 0 pinned to 31), callee-saved [19..29):
    (setf (aref plan 0) 5 (aref plan 1) 20 (aref plan 2) 21
          (aref plan 3) 22 (aref plan 4) 23 (aref plan 5) 6)
    (setf (aref wts 22) 10 (aref cwts 22) 20
          (aref wts 23) 30 (aref cwts 23) 10)
    (rec-frame-plan-clear)
    (setf (aref *rec-aot-plan* 0) 31)
    (rec-frame-assign-partitioned plan 6 2 1 19 29 wts cwts)
    (assert (and (= (aref *rec-aot-plan* 0) 31)
                 (= (aref *rec-aot-plan* 1) 20)
                 (= (aref *rec-aot-plan* 2) 21)
                 (= *rec-aot-extra-n* 2)
                 (= (aref *rec-aot-extra-gpr* 0) 23)
                 (= (aref *rec-aot-extra-gpr* 1) 5)))
    (format t "frame-planner: OK~%")))

(test-ppc-liveness)
(test-a64-liveness)
(test-frame-planner)
