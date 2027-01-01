;;;; a32cond.lisp - AArch32 blocks that end in a conditional branch, recompiled, against the interpreter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A32 and IT put an instruction's condition around its plan (REC-PREDICATE-EMITTERS, src/rec/guest.lisp), so the plan of
;;;; a direct branch knows one target and the branch has two. Each program is run block by block with its branch
;;;; taken and not taken: the pc, the CPSR, the registers and the count after each run must be the interpreter's.
;;;; Then the flags a condition reads (CHECK-PREDICATE-FIELDS) and the barriers' host code (CHECK-BARRIERS).

(in-package :rec)

(defconstant +org+ #x10000 "the program's address")
(defvar *a* (make-arm))
(defvar *b* (make-arm))

(defun init (cpu thumb r0)
  (declare (type arm cpu) (type u32 thumb r0))
  (dotimes (i 16) (setf (aref (arm-r cpu) i) 0))
  (setf (aref (arm-r cpu) 0) r0
        (arm-cpsr cpu) (logior #x10 (ash thumb 5))
        (arm-pc cpu) +org+)
  nil)

(defun same-p (&optional (cpsr-mask #xFFFFFFFF))
  (declare (type u32 cpsr-mask))
  (let ((same (and (= (arm-pc *a*) (arm-pc *b*))
                   (= (logand (arm-cpsr *a*) cpsr-mask) (logand (arm-cpsr *b*) cpsr-mask)))))
    (dotimes (i 15) (unless (= (aref (arm-r *a*) i) (aref (arm-r *b*) i)) (setq same nil)))
    same))

(defun run-one (thumb r0 &optional (cpsr-mask #xFFFFFFFF))
  "three runs from the start with R0: each block run, then as many steps of the interpreter"
  (declare (type u32 thumb r0 cpsr-mask))
  (init *a* thumb r0)
  (init *b* thumb r0)
  (host-write-string "  r0 ") (host-write-udec r0) (host-write-string ":")
  (dotimes (k 3)
    (let ((n (rec-run-one *b* 100)))
      (declare (type u32 n))
      (dotimes (i n) (arm-step *a*))
      (host-write-string " ") (host-write-udec n) (host-write-string " to +")
      (host-write-udec (wrap 32 (- (arm-pc *a*) +org+)))
      (unless (same-p (if (and (= r0 0) (> k 0)) #xFFFFFFFF cpsr-mask))
        (host-write-string " DIFFER: rec to +") (host-write-udec (wrap 32 (- (arm-pc *b*) +org+))))))
  (host-newline)
  nil)

(defun run-both (thumb &optional (cpsr-mask #xFFFFFFFF))
  (declare (type u32 thumb cpsr-mask))
  (rec-reset)
  (run-one thumb 1 cpsr-mask)
  (run-one thumb 0 cpsr-mask)
  nil)

(defun check-predicate-fields ()
  "CMP r0,#1; ADD<cond> r1,r1,#1; CMP r0,#0; B . . Only the predicate's
   inputs from the first compare survive until the second compare."
  (mem-write 32 +org+ #xE3500001 :le)
  (mem-write 32 (+ +org+ 8) #xE3500000 :le)
  (mem-write 32 (+ +org+ 12) #xEAFFFFFE :le)
  (dotimes (c 14)
    (rec-reset)
    (mem-write 32 (+ +org+ 4) (logior (ash c 28) #x02811001) :le)
    (dotimes (j 4)
      (let ((r0 (case j (0 0) (1 1) (2 2) (t #x80000000))))
        (declare (type u32 r0))
        (init *a* 0 r0)
        (init *b* 0 r0)
        (let ((n (rec-run-one *b* 100)))
          (declare (type u32 n))
          (dotimes (i n) (arm-step *a*))
          (unless (and (= n 4) (same-p))
            (host-write-string "predicate differs ") (host-write-udec c) (host-newline)))))
    (let ((keep (case (ash c -1) (0 4) (1 2) (2 8) (3 1) (4 6) (5 9) (t 13))))
      (declare (type u32 keep))
      (unless (= (ash (aref *rec-dead-fields-at* 0) -28) (logxor keep 15))
        (host-write-string "wrong live fields ") (host-write-udec c) (host-newline))))
  nil)

(defun check-1hop-dead-flags ()
  "1-hop same-page direct-exit liveness for A32 B and B.NE: dead flags elided when every
   successor overwrites CPSR before reading, and preserved when a successor reads CPSR."
  ;; 1. Unconditional direct branch to same-page successor that overwrites NZCV:
  ;;    +0: CMP r0, #1; +4: B +0x20 (imm24=5); +0x20: CMP r0, #2; +0x24: B .
  (rec-reset)
  (setq *rec-field-dead* 0 *rec-contract-natives* 0)
  (mem-write 32 +org+ #xE3500001 :le)
  (mem-write 32 (+ +org+ 4) #xEA000005 :le)
  (mem-write 32 (+ +org+ #x20) #xE3500002 :le)
  (mem-write 32 (+ +org+ #x24) #xEAFFFFFE :le)
  (dotimes (j 4)
    (let ((r0 (case j (0 0) (1 1) (2 2) (t #x80000000))))
      (declare (type u32 r0))
      (init *a* 0 r0)
      (init *b* 0 r0)
      (dotimes (step 2)
        (let ((n (rec-run-one *b* 100)))
          (declare (type u32 n))
          (dotimes (i n) (arm-step *a*))))
      (unless (same-p)
        (host-write-string "1hop-uncond differs ") (host-write-udec j) (host-newline))))
  (when (= (+ *rec-field-dead* *rec-contract-natives*) 0)
    (host-write-string "1hop-uncond did not elide dead flags") (host-newline))
  ;; 2. Conditional branch where BOTH taken (+0x20) and fallthrough (+8) overwrite NZCV:
  ;;    +0: CMP r0, #1; +4: BNE +0x20 (imm24=5); +8: CMP r0, #3; +12: B .; +0x20: CMP r0, #2; +0x24: B .
  ;;    Only Z (bit 30) is live after +0; N, C, V (bits 31, 29, 28) are dead!
  (rec-reset)
  (mem-write 32 +org+ #xE3500001 :le)
  (mem-write 32 (+ +org+ 4) #x1A000005 :le)
  (mem-write 32 (+ +org+ 8) #xE3500003 :le)
  (mem-write 32 (+ +org+ 12) #xEAFFFFFE :le)
  (mem-write 32 (+ +org+ #x20) #xE3500002 :le)
  (mem-write 32 (+ +org+ #x24) #xEAFFFFFE :le)
  (dotimes (j 4)
    (let ((r0 (case j (0 0) (1 1) (2 2) (t #x80000000))))
      (declare (type u32 r0))
      (init *a* 0 r0)
      (init *b* 0 r0)
      (dotimes (step 2)
        (let ((n (rec-run-one *b* 100)))
          (declare (type u32 n))
          (dotimes (i n) (arm-step *a*))))
      (unless (same-p)
        (host-write-string "1hop-cond differs ") (host-write-udec j) (host-newline))))
  ;; 3. Live-out reader in successor: +0: CMP r0, #1; +4: B +0x20; +0x20: ADDEQ r1,r1,#1; +0x24: CMP r0,#2; +0x28: B .
  (rec-reset)
  (mem-write 32 +org+ #xE3500001 :le)
  (mem-write 32 (+ +org+ 4) #xEA000005 :le)
  (mem-write 32 (+ +org+ #x20) #x02811001 :le)
  (mem-write 32 (+ +org+ #x24) #xE3500002 :le)
  (mem-write 32 (+ +org+ #x28) #xEAFFFFFE :le)
  (dotimes (j 4)
    (let ((r0 (case j (0 0) (1 1) (2 2) (t #x80000000))))
      (declare (type u32 r0))
      (init *a* 0 r0)
      (init *b* 0 r0)
      (dotimes (step 2)
        (let ((n (rec-run-one *b* 100)))
          (declare (type u32 n))
          (dotimes (i n) (arm-step *a*))))
      (unless (same-p)
        (host-write-string "1hop-liveout differs ") (host-write-udec j) (host-newline))))
  ;; 4. A32 -> Thumb mode switch via BLX #imm (#xFA000005 -> +0x20 in Thumb mode):
  ;;    Place #xE3500002 at +0x20 (which as A32 would be CMP r0,#2 overwriting all 4 flags).
  ;;    REC-MODE-CHANGE-P must catch BLX (writes CPSR.THUMB=1) so 1-hop never decodes +0x20
  ;;    in A32 mode and all 4 flags stay live at +0.
  (rec-reset)
  (mem-write 32 +org+ #xE3500001 :le)
  (mem-write 32 (+ +org+ 4) #xFA000005 :le)
  (mem-write 32 (+ +org+ #x20) #xE3500002 :le)
  (mem-write 32 (+ +org+ #x24) #xEAFFFFFE :le)
  (rec-translate-key +org+ +org+)
  (unless (= (aref *rec-dead-fields-at* 0) 0)
    (host-write-string "1hop-blx wrongly elided flags across A32->Thumb ")
    (host-write-hex (aref *rec-dead-fields-at* 0) 8) (host-newline))
  nil)

(defun block-bytes (word at-once)
  "the host bytes of the block WORD; B ., in a run whose guest threads run at once (AT-ONCE 1) or take turns (0)"
  (declare (type u32 word at-once))
  (setq *guests-at-once* at-once)
  (rec-reset)
  (mem-write 32 +org+ word :le)
  (mem-write 32 (+ +org+ 4) #xEAFFFFFE :le)
  (init *b* 0 0)
  (rec-run-one *b* 100)
  *rec-pos*)                            ; the block written last starts at 0

(defmacro check-barriers ()
  "DMB and DSB (option SY) order a store before a load behind it: the host's barrier, which x86-64 needs for that pair
   alone (DMB ST writes none), and only where guest threads run at once"
  (when (build-has :threads-host)
    '(progn
       (dotimes (i 2)
         (let ((word (if (= i 0) #xF57FF05F #xF57FF04F)))
           (declare (type u32 word))
           (unless (> (block-bytes word 1) (block-bytes word 0))
             (host-write-string "no barrier for ") (host-write-hex word 8) (host-newline))))
       (unless (= (block-bytes #xF57FF05E 1) (block-bytes #xF57FF05E 0))
         (host-write-string "a barrier for stores alone") (host-newline)))))

(defun check-store (thumb word address)
  "A multiple structure store followed by B . . Compare the written bytes
   including both margins, writeback and exceptions. A valid store must run
   natively, so a fallback to the interpreter cannot pass the comparison."
  (declare (type u32 thumb word address))
  (rec-reset)
  (init *a* thumb 0)
  (init *b* thumb 0)
  (setf (arm-exc *a*) 0 (arm-exc *b*) 0
        (aref (arm-r *a*) 1) address (aref (arm-r *b*) 1) address
        (aref (arm-r *a*) 2) 37 (aref (arm-r *b*) 2) 37)
  (dotimes (i 32)
    (let ((d (+ #x0706050403020100 (* i #x0808080808080808))))
      (declare (type u64 d))
      (setf (aref (arm-d *a*) i) d (aref (arm-d *b*) i) d)))
  (if (= thumb 0)
      (progn (mem-write 32 +org+ word :le)
             (mem-write 32 (+ +org+ 4) #xEAFFFFFE :le))
      (progn (mem-write 16 +org+ (ash word -16) :le)
             (mem-write 16 (+ +org+ 2) (wrap 16 word) :le)
             (mem-write 16 (+ +org+ 4) #xE7FE :le)))
  (dotimes (i 40) (mem-write 8 (+ #x5FFC i) #xA5 :le))
  (arm-step *a*)
  (dotimes (i 40)
    (mem-write 8 (+ #x7000 i) (mem-read 8 (+ #x5FFC i) :le) :le)
    (mem-write 8 (+ #x5FFC i) #xA5 :le))
  (let* ((before (rec-ran-native)) (n (rec-run-one *b* 2))
         (native (- (rec-ran-native) before))
         (ok (and (same-p) (= (arm-exc *a*) (arm-exc *b*))
                  (or (/= (arm-exc *a*) 0) (and (> n 0) (= native n))))))
    (dotimes (i 40)
      (unless (= (mem-read 8 (+ #x5FFC i) :le) (mem-read 8 (+ #x7000 i) :le)) (setq ok nil)))
    (unless ok
      (host-write-string "store differs ") (host-write-hex word 8)
      (host-write-string " at ") (host-write-hex address 8)
      (host-write-string " native ") (host-write-udec native) (host-newline)))
  nil)

(defun check-structures ()
  ;; VST2 (including two registers per member), VST3 and VST4. Both
  ;; spacings, all size/align fields, a misaligned base and each Rm mode.
  (dotimes (thumb 2)
    (dotimes (kind 7)
      (dotimes (fields 16)
        (dotimes (j 6)
          (dotimes (wb 3)
            (let* ((d (case j (0 0) (1 15) (t (+ j 26))))
                   (word (logior (if (= thumb 0) #xF4010000 #xF9010000)
                                 (ash (logand d 16) 18) (ash (logand d 15) 12)
                                 (ash (case kind (0 8) (1 9) (2 3) (3 4) (4 5) (5 0) (t 1)) 8)
                                 (ash fields 4) (case wb (0 15) (1 13) (t 2)))))
              (check-store thumb word #x6000)
              (check-store thumb word #x6001)))))))
  nil)

(define-entry main "main" ()
  ;; the instructions: loop: CMP r0, #0; B<c> loop; ADD r1, r1, #1; B .
  (host-write-string "A32 bne") (host-newline)
  (mem-write 32 +org+ #xE3500000 :le)
  (mem-write 32 (+ +org+ 4) #x1AFFFFFD :le)
  (mem-write 32 (+ +org+ 8) #xE2811001 :le)
  (mem-write 32 (+ +org+ 12) #xEAFFFFFE :le)
  (run-both 0)
  ;; In T16 bne, both targets (+0 CMP r0,#0 and +4 ADDS r1,#1) overwrite N,Z,C,V, so 1-hop elides
  ;; N,C,V (#xB0000000) while keeping Z (#x40000000) live for BNE; full 32-bit CPSR matches once +4 runs.
  (host-write-string "T16 bne") (host-newline)
  (mem-write 16 +org+ #x2800 :le)
  (mem-write 16 (+ +org+ 2) #xD1FD :le)
  (mem-write 16 (+ +org+ 4) #x3101 :le)
  (mem-write 16 (+ +org+ 6) #xE7FE :le)
  (run-both 1 #x4FFFFFFF)
  (host-write-string "T16 b in IT NE") (host-newline)
  (mem-write 16 (+ +org+ 2) #xBF18 :le)
  (mem-write 16 (+ +org+ 4) #xE7FC :le)
  (mem-write 16 (+ +org+ 6) #x3101 :le)
  (mem-write 16 (+ +org+ 8) #xE7FE :le)
  (run-both 1)
  (host-write-string "translated native ") (host-write-udec *rec-native*)
  (host-write-string ", interpreted ") (host-write-udec *rec-fallback*)
  (host-newline)
  (check-predicate-fields)
  (check-1hop-dead-flags)
  (check-barriers)
  (check-structures)
  ;; the word a float flag tile's status goes through (genx86.lisp) is the last slot of the state's spill area
  (host-write-string "spill slots ") (host-write-udec (macrolet ((n () (rec-spill-slots 'isa.a32::arm))) (n)))
  (host-write-string ", the scratch word past them at ")
  (host-write-udec (macrolet ((off () `(- ,(rec-scratch-off-form 'isa.a32::arm)
                                          (slot-offset isa.a32::arm isa.a32::rec-spill))))
                     (off)))
  (host-newline)
  0)

#-ctil (main)
