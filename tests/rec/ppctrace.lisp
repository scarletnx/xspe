;;;; ppctrace.lisp - PPU blocks that go on past an unconditional branch in their page (guest.lisp, the trace pass).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; b with LK = 0 is a jump and nothing else: the block goes on at its target, and an if whose arm ends in one takes both
;;;; arms into the block. bl sets LR and ends its block as before. A write to the piece past the branch drops the block
;;;; that ran through it, and that one alone. A run stops at its address in the middle of such a block. The registers are
;;;; the interpreter's.
(in-package :rec)

;; the HLE hooks, stubbed (src/sys/ps3/lv2 defines the real ones)
(defun lv2-syscall (cpu) (declare (type ppu cpu) (ignore cpu)) nil)
(defun hle-trap (cpu index) (declare (type ppu cpu) (ignore cpu index)) nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +jumps+ #x10000)         ; a loop in three pieces, the second below the first
  (defconstant +piece+ #x10200)
  (defconstant +ifelse+ #x12000)        ; a loop of an if, an else and what follows both
  (defconstant +calls+ #x13000)         ; a loop with a call
  (defconstant +sblk+ #x14000)          ; 3-exit forward conditional superblock self-loop
  (defconstant +sblk-fault+ #x15000)    ; mid-superblock exception behind a tk=4 branch
  (defconstant +dmwf+ #x16000)          ; forward-skip diamond writing FPR/VR only in skipped arm
  (defconstant +stop+ #x3FFF0))

(defparameter *a* (make-ppu))
(defparameter *b* (make-ppu))

(defmacro write-guest ()
  (flet ((words (at insns)
           (loop for w across (coerce (ppu-assemble insns at) 'vector) for k from 0
                 collect `(mem-write 32 ,(+ at (* 4 k)) ,w))))
    `(progn
       ;; (a number is a distance to the assembler)
       ,@(words +jumps+ `(low
                          (xor 6 6 4) (b last)
                          (add 9 9 9) (add 9 9 9)
                          again
                          (addi 4 4 1) (b ,(- +piece+ (+ +jumps+ #x14)))
                          (add 9 9 9)
                          last
                          (cmpw 4 5) (blt again)
                          (blr)))
       ,@(words +piece+ `((addi 6 6 7) (b ,(- +jumps+ (+ +piece+ 4)))))
       ,@(words +ifelse+ '(again
                           (rlwinm 7 4 0 31 31) (cmpwi 7 0) (beq even)
                           (addi 6 6 3) (b both)
                           even
                           (mulli 6 6 5)
                           both
                           (add 8 8 6) (addi 4 4 1) (cmpw 4 5) (blt again)
                           (blr)))
       ,@(words +calls+ '((mflr 26)
                          again
                          (bl one) (addi 4 4 1) (cmpw 4 5) (blt again)
                          (mtlr 26) (blr)
                          one
                          (addi 6 6 9) (blr)))
       ;; 3-exit PPU forward conditional superblock inside a self-loop:
       ;; - CR0 written by add. before exit0/exit1 and overwritten on hot path, read by mfcr at exit0/exit1
       ;; - XER.CA written by addic before exit1 and overwritten on hot path, read by adde at exit1
       ;; - write-first f4 (FPR) and v4 (VMX) after all 3 side-exits (uses >= 2)
       ,@(words +sblk+ '(loop
                         (add. 14 11 12)
                         (cmpwi 1 3 0)
                         (beq 1 exit0)
                         (addic 15 11 -5)
                         (add. 16 11 13)
                         (cmpwi 2 4 0)
                         (beq 2 exit1)
                         (addic 17 11 1)
                         (add. 18 12 13)
                         (cmpwi 3 5 0)
                         (beq 3 exit2)
                         (fadd 4 1 2)
                         (fadd 4 4 1)
                         (vaddfp 4 1 2)
                         (vaddfp 4 4 1)
                         (addi 4 4 -1)
                         (addi 10 10 -1)
                         (cmpwi 7 10 0)
                         (bne 7 loop)
                         (blr)
                         exit0
                         (mfcr 6)
                         (blr)
                         exit1
                         (mfcr 6)
                         (adde 7 14 15)
                         (blr)
                         exit2
                         (cmpwi 0 6 0)
                         (blr)))
       ;; Mid-superblock illegal word (0) strictly behind a tk=4 forward branch (sk > 8 -> not diamond)
       ,@(words +sblk-fault+ '((addi 6 6 11)
                               (cmpwi 1 3 0)
                               (beq 1 ok)
                               (addi 6 6 22)
                               (addi 6 6 0)
                               (addi 6 6 44)
                               (blr)
                               (addi 6 6 0) (addi 6 6 0) (addi 6 6 0) (addi 6 6 0) (addi 6 6 0)
                               ok
                               (addi 6 6 77)
                               (blr)))
       ;; Forward-skip diamond writing FPR f4 and VMX v4 only in the skipped arm
       ,@(words +dmwf+ '((cmpwi 3 0)
                         (beq join)
                         (fadd 4 1 2)
                         (fadd 4 4 1)
                         (vaddfp 4 1 2)
                         (vaddfp 4 4 1)
                         join
                         (addi 6 6 1)
                         (blr))))))

(defmacro guest-word (insn) (aref (coerce (ppu-assemble (list insn) 0) 'vector) 0))

(defun start (cpu pc laps)
  (declare (type ppu cpu) (type u32 pc laps))
  (dotimes (i 32) (setf (aref (ppu-gpr cpu) i) 0))
  (setf (aref (ppu-gpr cpu) 5) laps (ppu-vscr cpu) #x10000 (ppu-lr cpu) +stop+ (ppu-pc cpu) pc (ppu-npc cpu) pc)
  nil)

;; A run that has a place to stop at takes no links (REC-CHAIN-ROOM), so these run on to the word 0 at +stop+, which is no
;; instruction: its exception ends the run there.
(defun run-blocks (turn)
  "*b*, TURN instructions a run, until it stands at +stop+"
  (declare (type u32 turn))
  (loop
    (when (/= (ppu-exc *b*) 0) (return))
    (rec-run *b* #xFFFFFFFFFFFFFFFF turn))
  (unless (= (ppu-pc *b*) +stop+) (host-write-string "an exception before the end; "))
  (setf (ppu-exc *b*) 0)
  nil)

(defun run-case (label pc laps turn)
  "LAPS laps of the program at PC by the interpreter and by blocks, TURN instructions a run; what they leave, and the
   blocks that it took"
  (declare (type u32 pc laps turn))
  (start *a* pc laps)
  (start *b* pc laps)
  (loop (when (or (= (ppu-pc *a*) +stop+) (/= (ppu-exc *a*) 0)) (return)) (ppu-step *a*))
  (let ((e0 (host-rec-count +rec-count-entered+)) (t0 *rec-traces*) (r0 *rec-regions*) (g0 *rec-gen*) (same t))
    (declare (type u64 e0 t0 r0) (type u32 g0))
    (unless (= *rec-stale* 0) (rec-drop-stale))
    (run-blocks turn)
    (dotimes (i 32) (unless (= (aref (ppu-gpr *a*) i) (aref (ppu-gpr *b*) i)) (setq same nil)))
    (unless (= (ppu-lr *a*) (ppu-lr *b*)) (setq same nil))
    (host-write-string label)
    (host-write-string ": r6 ") (host-write-hex (aref (ppu-gpr *b*) 6) 16)
    (host-write-string (if same " same" " DIFF"))
    (host-write-string ", entered ") (host-write-udec (- (host-rec-count +rec-count-entered+) e0))
    (host-write-string ", new traces ") (host-write-udec (- *rec-traces* t0))
    (host-write-string ", new regions ") (host-write-udec (- *rec-regions* r0))
    (host-write-string ", whole drops ") (host-write-udec (- *rec-gen* g0))
    (host-newline))
  nil)

(defun run-to (label pc stop turns)
  "TURNS runs, the first from PC, to STOP by the interpreter and by blocks: where they stand, and what they ran"
  (declare (type u32 pc stop turns))
  (start *a* pc 50)
  (start *b* pc 50)
  (let ((na 0) (nb 0))
    (declare (type u32 na nb))
    (dotimes (i turns)
      (loop (ppu-step *a*) (setq na (+ na 1)) (when (or (= (ppu-pc *a*) stop) (>= na 1000)) (return)))
      (setq nb (+ nb (rec-run-one *b* stop 1000)))
      (setq nb (+ nb (rec-run *b* stop (- 1000 (min nb 1000))))))
    (host-write-string label)
    (host-write-string ": pc ") (host-write-hex (ppu-pc *b*) 8)
    (host-write-string ", ran ") (host-write-udec nb)
    (host-write-string (if (and (= na nb) (= (ppu-pc *a*) (ppu-pc *b*)) (= (aref (ppu-gpr *a*) 6) (aref (ppu-gpr *b*) 6)))
                           " same" " DIFF"))
    (host-newline))
  nil)

(defun other-piece (word)
  "WORD in the place of the instruction past the jumps' branch, and the OS's word that it went"
  (declare (type u32 word))
  (mem-write 32 +piece+ word)
  (sys.ps3.lv2::os-code-gone +piece+ 4)
  nil)

(defun sblk-init-cpu (cpu pc r3 r4 r5 r10 r11 r12 r13)
  (declare (type ppu cpu) (type u32 pc) (type u64 r3 r4 r5 r10 r11 r12 r13))
  (dotimes (i 32)
    (setf (aref (ppu-gpr cpu) i) 0
          (aref (ppu-fpr cpu) i) 0
          (aref (ppu-vr cpu) i) 0))
  (setf (aref (ppu-gpr cpu) 3) r3
        (aref (ppu-gpr cpu) 4) r4
        (aref (ppu-gpr cpu) 5) r5
        (aref (ppu-gpr cpu) 6) 100
        (aref (ppu-gpr cpu) 7) 200
        (aref (ppu-gpr cpu) 10) r10
        (aref (ppu-gpr cpu) 11) r11
        (aref (ppu-gpr cpu) 12) r12
        (aref (ppu-gpr cpu) 13) r13
        (aref (ppu-fpr cpu) 1) #x3FF0000000000000
        (aref (ppu-fpr cpu) 2) #x4000000000000000
        (aref (ppu-fpr cpu) 4) #xCAFEBABE12345678
        (aref (ppu-vr cpu) 1) #x3F8000003F8000003F8000003F800000
        (aref (ppu-vr cpu) 2) #x40000000400000004000000040000000
        (aref (ppu-vr cpu) 4) #x99AABBCCDDEEFF051122334455667788
        (ppu-cr cpu) 0
        (ppu-xer cpu) 0
        (ppu-fpscr cpu) 0
        (ppu-vscr cpu) #x10000
        (ppu-exc cpu) 0
        (ppu-lr cpu) +stop+
        (ppu-pc cpu) pc
        (ppu-npc cpu) pc)
  nil)

(defun sblk-same-p (a b)
  (declare (type ppu a b))
  (let ((ok t))
    (dotimes (i 32)
      (unless (= (aref (ppu-gpr a) i) (aref (ppu-gpr b) i)) (setq ok nil))
      (unless (= (aref (ppu-fpr a) i) (aref (ppu-fpr b) i)) (setq ok nil))
      (unless (= (aref (ppu-vr a) i) (aref (ppu-vr b) i)) (setq ok nil)))
    (and ok
         (= (ppu-cr a) (ppu-cr b))
         (= (ppu-xer a) (ppu-xer b))
         (= (ppu-lr a) (ppu-lr b))
         (= (ppu-pc a) (ppu-pc b))
         (= (ppu-exc a) (ppu-exc b)))))

(defun sblk-run-case (pc r3 r4 r5 r10 r11 r12 r13 turn stop)
  (declare (type u32 pc turn stop) (type u64 r3 r4 r5 r10 r11 r12 r13))
  (sblk-init-cpu *a* pc r3 r4 r5 r10 r11 r12 r13)
  (sblk-init-cpu *b* pc r3 r4 r5 r10 r11 r12 r13)
  (let ((na 0) (nb 0))
    (declare (type u32 na nb))
    (loop
      (when (or (= (ppu-pc *a*) stop) (/= (ppu-exc *a*) 0) (>= na 5000)) (return))
      (ppu-step *a*)
      (setq na (+ na 1)))
    (unless (= *rec-stale* 0) (rec-drop-stale))
    (loop
      (when (or (= (ppu-pc *b*) stop) (/= (ppu-exc *b*) 0) (>= nb 5000)) (return))
      (setq nb (+ nb (rec-run *b* stop turn))))
    (unless (and (= na nb) (sblk-same-p *a* *b*))
      (host-write-string "FAIL ppc-sblk pc=") (host-write-hex pc 8)
      (host-write-string " r3=") (host-write-udec r3)
      (host-write-string " r4=") (host-write-udec r4)
      (host-write-string " r5=") (host-write-udec r5)
      (host-write-string " turn=") (host-write-udec turn)
      (host-write-string " stop=") (host-write-hex stop 8)
      (host-write-string " na=") (host-write-udec na)
      (host-write-string " nb=") (host-write-udec nb)
      (host-write-string " pca=") (host-write-hex (ppu-pc *a*) 8)
      (host-write-string " pcb=") (host-write-hex (ppu-pc *b*) 8)
      (host-newline)
      (return-from sblk-run-case nil)))
  t)

(defun run-sblk-tests ()
  "Multi-exit PPU superblock + diamond FP/VMX write-first differential suite."
  (rec-reset)
  (let ((sb0 *rec-sblks*))
    (declare (type u64 sb0))
    ;; (a) 3-exit self-loop hot path + iter-1 & iter-N side-exits (CR0/XER.CA + canary f4/v4!)
    (unless (sblk-run-case +sblk+ 1 10 1 6 7 3 2 10000 +stop+) (return-from run-sblk-tests nil))
    (when (= (- *rec-sblks* sb0) 0)
      (host-write-string "FAIL ppc-sblk not formed") (host-newline)
      (return-from run-sblk-tests nil))
    ;; exit0 on iter 1 (positive and zero/negative CR0)
    (unless (sblk-run-case +sblk+ 0 5 1 5 7 3 2 10000 +stop+) (return-from run-sblk-tests nil))
    (unless (sblk-run-case +sblk+ 0 5 1 5 0 0 2 10000 +stop+) (return-from run-sblk-tests nil))
    ;; exit1 on iter 1 (both CA=1 and CA=0 from addic r11,-5!)
    (unless (sblk-run-case +sblk+ 1 0 1 5 7 3 2 10000 +stop+) (return-from run-sblk-tests nil))
    (unless (sblk-run-case +sblk+ 1 0 1 5 2 3 2 10000 +stop+) (return-from run-sblk-tests nil))
    ;; exit1 on iter 4 (r4=3 decrements to 0 -> takes exit1 on iter 4!)
    (unless (sblk-run-case +sblk+ 1 3 1 8 7 3 2 10000 +stop+) (return-from run-sblk-tests nil))
    ;; exit2 on iter 1
    (unless (sblk-run-case +sblk+ 1 5 0 5 7 3 2 10000 +stop+) (return-from run-sblk-tests nil))
    ;; (b) Every budget 1..20 + stop address inside every piece
    (dotimes (b 20)
      (let ((turn (+ b 1)))
        (declare (type u32 turn))
        (unless (sblk-run-case +sblk+ 1 8 1 4 7 3 2 turn +stop+) (return-from run-sblk-tests nil))
        (unless (sblk-run-case +sblk+ 1 2 1 6 7 3 2 turn +stop+) (return-from run-sblk-tests nil))))
    (unless (sblk-run-case +sblk+ 1 8 1 4 7 3 2 10000 (+ +sblk+ 12)) (return-from run-sblk-tests nil))
    (unless (sblk-run-case +sblk+ 1 8 1 4 7 3 2 10000 (+ +sblk+ 28)) (return-from run-sblk-tests nil))
    (unless (sblk-run-case +sblk+ 1 8 1 4 7 3 2 10000 (+ +sblk+ 44)) (return-from run-sblk-tests nil))
    ;; (c) SMC invalidation in piece 0, piece 2, and side-exit 2 target (0 full resets)
    (let ((g0 *rec-gen*))
      (declare (type u32 g0))
      (mem-write 32 (+ +sblk+ 0) (guest-word (add. 14 11 13)))
      (sys.ps3.lv2::os-code-gone (+ +sblk+ 0) 4)
      (unless (sblk-run-case +sblk+ 0 5 1 5 7 3 0 10000 +stop+) (return-from run-sblk-tests nil))
      (mem-write 32 (+ +sblk+ 28) (guest-word (addic 17 11 9)))
      (sys.ps3.lv2::os-code-gone (+ +sblk+ 28) 4)
      (unless (sblk-run-case +sblk+ 1 8 1 4 7 3 2 10000 +stop+) (return-from run-sblk-tests nil))
      ;; Patch exit2 (word 25, +100) from cmpwi cr0 (killed CR0) to mfcr 6 (reads CR0 from word 8!)
      (mem-write 32 (+ +sblk+ 100) (guest-word (mfcr 6)))
      (sys.ps3.lv2::os-code-gone (+ +sblk+ 100) 4)
      (unless (sblk-run-case +sblk+ 1 5 0 5 7 3 2 10000 +stop+) (return-from run-sblk-tests nil))
      (when (/= *rec-gen* g0)
        (host-write-string "FAIL ppc-sblk SMC full reset") (host-newline)
        (return-from run-sblk-tests nil))))
  ;; (d) Mid-superblock illegal instruction (word 0 at +16) behind tk=4 branch
  (mem-write 32 (+ +sblk-fault+ 16) 0)
  (sys.ps3.lv2::os-code-gone (+ +sblk-fault+ 16) 4)
  (unless (sblk-run-case +sblk-fault+ 1 0 0 0 0 0 0 10000 +stop+) (return-from run-sblk-tests nil))
  (unless (sblk-run-case +sblk-fault+ 0 0 0 0 0 0 0 10000 +stop+) (return-from run-sblk-tests nil))
  ;; (e) Diamond forward-skip write-first FPR f4 + VMX v4 regression (arm skipped when r3 == 0)
  (rec-reset)
  (let ((rg0 *rec-regions*))
    (declare (type u64 rg0))
    (unless (sblk-run-case +dmwf+ 0 0 0 0 0 0 0 10000 +stop+) (return-from run-sblk-tests nil))
    (unless (sblk-run-case +dmwf+ 1 0 0 0 0 0 0 10000 +stop+) (return-from run-sblk-tests nil))
    (when (= (- *rec-regions* rg0) 0)
      (host-write-string "FAIL ppc-diamond-wf not formed") (host-newline)
      (return-from run-sblk-tests nil)))
  (host-write-string "superblock: all ok") (host-newline)
  t)

(define-entry main "main" ()
  (rec-reset)
  (write-guest)
  (mem-write 32 +stop+ 0)
  (run-case "jumps" (+ +jumps+ 16) 50 100000)
  (run-case "jumps, warm" (+ +jumps+ 16) 50 100000)
  (run-case "jumps, 3 instructions a run" (+ +jumps+ 16) 50 3)
  (run-to "jumps, to the piece above" (+ +jumps+ 16) +piece+ 3)
  (run-to "jumps, to the piece below" (+ +jumps+ 16) +jumps+ 3)
  (run-case "if and else" +ifelse+ 20 100000)
  (run-case "if and else, warm" +ifelse+ 20 100000)
  (run-case "calls" +calls+ 20 100000)
  (other-piece (guest-word (addi 6 6 11)))
  (run-case "another piece" (+ +jumps+ 16) 50 100000)
  (run-case "if and else, still there" +ifelse+ 20 100000)
  (unless (run-sblk-tests) (return-from main 1))
  0)

#-ctil (main)
