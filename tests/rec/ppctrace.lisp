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
                          (addi 6 6 9) (blr))))))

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
  0)

#-ctil (main)
