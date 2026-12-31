;;;; link.lisp - direct block-to-block linking, static-target classification, pre-linking, and unlinking tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. Static-target classification and link-cell economy:
;;;;      - direct jump (b) / direct call (bl) / fall-through: *rec-blk-known* = 1, 1 cell, no probe
;;;;      - conditional branch (beq, bdnz): *rec-blk-exit-n* = 2, 2 cells, no dead probe
;;;;      - indirect branch (blr): *rec-blk-exit-n* = 0, 2 cells, probe active
;;;;   2. Alternating 2-way conditional branch diamond + 4-site direct call/return loop:
;;;;      bit-exact parity against ppu-run whole and across small budgets 1..24, warm entered = 1.
;;;;   3. Cold back-edge pre-linking: a self-looping block runs all iterations on its very first
;;;;      entry (cold entered = 1, zero dispatcher round-trips).
;;;;   4. Pre-link reverse-edge attachment + rec-drop + rec-unlink-dropped + rec-reset + code rewrite.
;;;;   5. A program run in the start's float mode and then in another: each mode's blocks link to their own alone. Each
;;;;      block compares its key's mode with the thread's (*REC-MODE-CHECK*). With the word "mode" on the command line
;;;;      the second mode's entry is then given the first's code: the run ends, with both modes named. Then a program that
;;;;      changes its mode, with a block of the start's mode at each address before it runs: no exit behind an
;;;;      instruction that changes the mode may be linked to one. An address past 32 bits, where a key has no room
;;;;      for a mode, is linked to no mode's block. And no block with the check in it goes into the file of blocks, which
;;;;      another process reads.

(in-package :rec)

(defun lv2-syscall (cpu)
  (declare (type ppu cpu))
  (setf (aref (ppu-gpr cpu) 3) (wrap 64 (+ (aref (ppu-gpr cpu) 3) 1000))))
(defun hle-trap (cpu index)
  (declare (type ppu cpu) (ignore index))
  (setf (ppu-npc cpu) (ppu-lr cpu)))

(defconstant +org+ #x10000)
(defconstant +none+ #xFFFFFFFFFFFFFFFF)

(defmacro def-ppu-prog (name program)
  (let ((words (ppu-assemble program +org+)))
    `(progn
       (declaim (type (simple-array u32 (,(length words))) ,name))
       (defparameter ,name (make-array ,(length words) :element-type '(unsigned-byte 32)
                                                       :initial-contents ',words)))))

;; 1. Alternating 2-way conditional branch diamond (200 rounds)
(def-ppu-prog *lk-diamond*
  ((li 6 200) (mtctr 6) (li 3 0) (li 4 0)
   hdr  (andi. 7 4 1) (beq els)
   thn  (addi 3 3 3) (xor 8 3 4) (b jn)
   els  (addi 3 3 5) (xor 8 3 4) (b jn)
   jn   (add 3 3 8) (addi 4 4 1) (bdnz hdr)
   done (nop)))

;; 2. Direct call (bl) + indirect return (blr) with 4 call sites (100 rounds)
(def-ppu-prog *lk-calls*
  ((li 6 100) (mtctr 6) (li 3 0) (li 4 1)
   loop (bl leaf) (addi 4 4 1) (bl leaf) (addi 4 4 2) (bl leaf) (addi 4 4 3) (bl leaf) (addi 4 4 4) (bdnz loop)
   done (nop)
   leaf (add 3 3 4) (xor 3 3 4) (addi 3 3 7) (blr)))

;; 3. Tight self-loop (500 rounds): back-edge pre-links at commit time so cold run enters once
(def-ppu-prog *lk-self*
  ((li 6 500) (mtctr 6) (li 3 0) (li 4 1) (b top)
   top  (add 3 3 4) (addi 4 4 1) (bdnz top)
   done (nop)))

;; 4. Rewritten self-loop at the same address (post rec-reset)
(def-ppu-prog *lk-self-v2*
  ((li 6 500) (mtctr 6) (li 3 0) (li 4 2) (b top)
   top  (add 3 3 4) (addi 4 4 3) (bdnz top)
   done (nop)))

;; 5. A loop that changes its float mode three times a turn: VSCR's NJ to 0 in one turn and to 1 in the next, by the same
;;    instruction (v0's last word has bit 16, v2's not, and they change places), and FPSCR's RN to 1 and back
(def-ppu-prog *lk-modes*
  ((li 6 10) (mtctr 6) (li 3 0) (vspltish 0 1) (vxor 2 2 2)
   loop (mtvscr 2) (addi 3 3 1) (vor 4 2 2) (vor 2 0 0) (vor 0 4 4) (mtfsfi 7 1) (addi 3 3 2) (mtfsfi 7 0) (addi 3 3 4)
        (bdnz loop)
   done (nop)))

(declaim (type ppu *lk-a* *lk-b*))
(defvar *lk-a* (make-ppu))
(defvar *lk-b* (make-ppu))

(defun lk-init (cpu)
  (declare (type ppu cpu))
  (dotimes (r 32) (setf (aref (ppu-gpr cpu) r) 0))
  (setf (ppu-cr cpu) 0 (ppu-xer cpu) 0 (ppu-lr cpu) 0 (ppu-ctr cpu) 0
        (ppu-pc cpu) +org+ (ppu-npc cpu) (+ +org+ 4) (ppu-exc cpu) 0)
  nil)

(defun lk-same-p (a b)
  (declare (type ppu a b))
  (let ((ok t))
    (dotimes (r 32)
      (unless (= (aref (ppu-gpr a) r) (aref (ppu-gpr b) r)) (setq ok nil)))
    (and ok (= (ppu-cr a) (ppu-cr b)) (= (ppu-xer a) (ppu-xer b))
         (= (ppu-lr a) (ppu-lr b)) (= (ppu-ctr a) (ppu-ctr b))
         (= (ppu-pc a) (ppu-pc b)) (= (ppu-exc a) (ppu-exc b)))))

(defmacro lk-load (prog done-idx)
  `(progn
     (dotimes (i (length ,prog)) (mem-write 32 (+ +org+ (* 4 i)) (aref ,prog i)))
     (mem-write 32 (+ +org+ (* 4 ,done-idx)) 0)
     nil))

(defun lk-run-budgeted (cpu budget)
  (declare (type ppu cpu) (type u32 budget))
  (let ((tot 0))
    (declare (type u32 tot))
    (loop
      (when (or (/= (ppu-exc cpu) 0) (>= tot 200000)) (return tot))
      (setq tot (+ tot (rec-run cpu +none+ budget))))))

(defun lk-check-loaded (name)
  (declare (type string name))
  ;; Reference interpreter run
  (lk-init *lk-a*)
  (let ((na (ppu-run *lk-a* +none+ 200000)) (bad 0))
    (declare (type u32 na bad))
    ;; Cold recompiled run
    (lk-init *lk-b*)
    (let* ((e0 (rec-entered))
           (nb (rec-run *lk-b* +none+ 200000))
           (ec (- (rec-entered) e0)))
      (declare (type u64 e0 ec) (type u32 nb))
      (unless (and (= na nb) (lk-same-p *lk-a* *lk-b*)) (setq bad (+ bad 1)))
      ;; Warm recompiled run: must stay in native chain (entered = 1)
      (lk-init *lk-b*)
      (let* ((ew0 (rec-entered))
             (nw (rec-run *lk-b* +none+ 200000))
             (ew (- (rec-entered) ew0)))
        (declare (type u64 ew0 ew) (type u32 nw))
        (unless (and (= na nw) (lk-same-p *lk-a* *lk-b*) (= ew 1)) (setq bad (+ bad 1)))
        ;; Small-budget stress (budgets 1..24)
        (loop for b of-type u32 from 1 to 24 do
          (lk-init *lk-b*)
          (let ((ns (lk-run-budgeted *lk-b* b)))
            (declare (type u32 ns))
            (unless (and (= na ns) (lk-same-p *lk-a* *lk-b*)) (setq bad (+ bad 1)))))
        (host-write-string name)
        (host-write-string ": insns ") (host-write-udec na)
        (host-write-string ", cold-entered ") (host-write-udec ec)
        (host-write-string ", warm-entered ") (host-write-udec ew)
        (host-write-string ", cells ") (host-write-udec *rec-cells*)
        (host-write-string ", ") (host-write-string (if (= bad 0) "ok" "FAIL"))
        (host-newline)
        bad))))

(defmacro lk-check-prog (name prog done-idx)
  `(progn
     (rec-reset)
     (lk-load ,prog ,done-idx)
     (lk-check-loaded ,name)))

(define-entry main "main" ()
  (let ((bad 0))
    (declare (type u32 bad))
    ;; 1. Verify static-target classification & cell economy directly on compiled blocks
    (rec-reset)
    (lk-load *lk-calls* 13)
    ;; Block at +org+ ends with (bl leaf) -> 1 static target, known-PC, 1 cell, no probe
    (let ((c0 *rec-cells*))
      (declare (type u32 c0))
      (rec-lookup +org+)
      (let ((c1 *rec-cells*) (k1 *rec-blk-known*) (n1 *rec-blk-exit-n*) (p1 *rec-exit-probes*))
        (declare (type u32 c1) (type u8 k1 n1 p1))
        ;; Block at leaf (+org+ + 56) ends with (blr) -> dynamic, 2 cells, probe active
        (rec-lookup (+ +org+ 56))
        (let ((c2 *rec-cells*) (k2 *rec-blk-known*) (n2 *rec-blk-exit-n*) (p2 *rec-exit-probes*))
          (declare (type u32 c2) (type u8 k2 n2 p2))
          ;; Block at bdnz (+org+ + 48) ends with conditional branch -> 2 static targets, 2 cells, NO probe
          (rec-lookup (+ +org+ 48))
          (let ((c3 *rec-cells*) (k3 *rec-blk-known*) (n3 *rec-blk-exit-n*) (p3 *rec-exit-probes*))
            (declare (type u32 c3) (type u8 k3 n3 p3))
            (unless (and (= (- c1 c0) 1) (= k1 1) (= n1 1) (= p1 0)
                         (= (- c2 c1) 2) (= k2 0) (= n2 0) (= p2 1)
                         (= (- c3 c2) 2) (= k3 0) (= n3 2) (= p3 0)
                         (= *rec-cells-once* 1))
              (setq bad (+ bad 1)))
            (host-write-string "classify: bl(cells=") (host-write-udec (- c1 c0))
            (host-write-string ",known=") (host-write-udec k1)
            (host-write-string ",probe=") (host-write-udec p1)
            (host-write-string ") blr(cells=") (host-write-udec (- c2 c1))
            (host-write-string ",n=") (host-write-udec n2)
            (host-write-string ",probe=") (host-write-udec p2)
            (host-write-string ") bdnz(cells=") (host-write-udec (- c3 c2))
            (host-write-string ",n=") (host-write-udec n3)
            (host-write-string ",probe=") (host-write-udec p3)
            (host-write-string ") once=") (host-write-udec *rec-cells-once*)
            (host-newline)))))

    ;; 2. Full differential + budget sweep on diamond, calls, and self-loop
    (setq bad (+ bad (lk-check-prog "diamond" *lk-diamond* 15)))
    (setq bad (+ bad (lk-check-prog "calls" *lk-calls* 13)))
    (setq bad (+ bad (lk-check-prog "selfloop" *lk-self* 8)))

    ;; 3. Cold self-loop pre-link check: enter directly at top (+org+ + 20) on cold cache
    (rec-reset)
    (lk-load *lk-self* 8)
    (lk-init *lk-b*)
    (setf (ppu-ctr *lk-b*) 500 (aref (ppu-gpr *lk-b*) 4) 1
          (ppu-pc *lk-b*) (+ +org+ 20) (ppu-npc *lk-b*) (+ +org+ 24))
    (let* ((e0 (rec-entered))
           (n (rec-run *lk-b* +none+ 200000))
           (ec (- (rec-entered) e0)))
      (declare (type u64 e0 ec) (type u32 n))
      ;; First entry compiles top, pre-links self-loop Way 0 -> top, runs all 500 iterations in 1 chain,
      ;; then exits once to compile done (illegal word) -> cold entered = 2 (never 3!)
      (unless (and (= ec 2) (= n 1501) (= (aref (ppu-gpr *lk-b*) 3) 125250))
        (setq bad (+ bad 1)))
      (host-write-string "cold-selfloop: insns ") (host-write-udec n)
      (host-write-string ", r3 ") (host-write-udec (aref (ppu-gpr *lk-b*) 3))
      (host-write-string ", cold-entered ") (host-write-udec ec)
      (host-newline))

    ;; 4. Pre-link reverse-edge attachment + rec-drop + rec-unlink-dropped
    (rec-reset)
    (setq *rec-unlinked* 0)
    (lk-load *lk-diamond* 15)
    (let* ((k0 +org+) (k1 (+ +org+ 24)) (k2 (+ +org+ 36))
           (s0 (rec-lookup k0)) (s1 (rec-lookup k1)) (s2 (rec-lookup k2))
           (ck (rec-new-cell))
           (cp (rec-new-cell-pair)))
      (declare (type u64 k0 k1 k2) (type u32 s0 s1 s2 ck cp) (ignorable s0))
      (rec-prelink-static ck 1 k1 0 1 1)
      (rec-prelink-static cp 2 k1 k2 2 1)
      (rec-drop k1)
      (rec-unlink-dropped)
      (let ((ok (and (= (aref *rec-cell-to* ck) 0)
                     (= (aref *rec-cell-to* cp) 0)
                     (= (aref *rec-cell-to* (+ cp 1)) (+ s2 1))
                     (= *rec-unlinked* 2))))
        (unless ok (setq bad (+ bad 1)))
        (host-write-string "prelink-unlink: unlinked ") (host-write-udec *rec-unlinked*)
        (host-write-string ", ck ") (host-write-udec (aref *rec-cell-to* ck))
        (host-write-string ", cp0 ") (host-write-udec (aref *rec-cell-to* cp))
        (host-write-string ", cp1-live ") (host-write-udec (if (= (aref *rec-cell-to* (+ cp 1)) (+ s2 1)) 1 0))
        (host-newline)
        (when (= s1 0) nil)))

    ;; 5. One program in two float modes (FPSCR's RN 0 and 1): the second has blocks of its own, made and linked as the
    ;; first's were. An exit that took the first mode's block for its target would enter fewer
    (rec-reset)
    (setq *rec-mode-check* 1)
    (lk-load *lk-calls* 13)
    (let ((cold0 0))
      (declare (type u64 cold0))
      (host-write-string "two modes: entered")
      (dotimes (k 4)
        (lk-init *lk-b*)
        (setf (ppu-fpscr *lk-b*) (logand k 1))
        (let* ((e0 (rec-entered))
               (n (rec-run *lk-b* +none+ 200000))
               (e (- (rec-entered) e0)))
          (declare (type u64 e0 e) (type u32 n))
          (when (= k 0) (setq cold0 e))
          (unless (and (= n 2505) (= e (if (< k 2) cold0 1))) (setq bad (+ bad 1)))
          (host-write-string " ") (host-write-udec e)))
      (host-newline))
    (when (= (host-arg-byte 0 0) 109)   ; "mode"
      (lk-init *lk-b*)
      (setf (ppu-fpscr *lk-b*) 0)
      (let ((start (rec-slot (rec-mode-key *lk-b*))))
        (declare (type u32 start))
        (setf (ppu-fpscr *lk-b*) 1)
        (setf (aref *rec-entry* (rec-slot (rec-mode-key *lk-b*))) (aref *rec-entry* start))
        (rec-run *lk-b* +none+ (aref *rec-len* start)))) ; one entry: a block longer than the limit is interpreted
    ;; the blocks of the start's mode first, as the code segment's are made ahead of the run: an exit linked by its
    ;; address alone finds them
    (rec-reset)
    (lk-load *lk-modes* 15)
    (dotimes (k 15) (rec-lookup (+ +org+ (* 4 k))))
    (rec-prelink-resolve-all)
    (host-write-string "changing mode: entered")
    (dotimes (k 2)
      (lk-init *lk-a*)
      (lk-init *lk-b*)
      (setf (ppu-fpscr *lk-a*) 0 (ppu-vscr *lk-a*) #x10000 (ppu-fpscr *lk-b*) 0 (ppu-vscr *lk-b*) #x10000)
      (let* ((na (ppu-run *lk-a* +none+ 200000))
             (e0 (rec-entered))
             (nb (rec-run *lk-b* +none+ 200000))
             (e (- (rec-entered) e0)))
        (declare (type u32 na nb) (type u64 e0 e))
        (unless (and (= na nb) (lk-same-p *lk-a* *lk-b*) (= (ppu-fpscr *lk-a*) (ppu-fpscr *lk-b*))
                     (= (ppu-vscr *lk-a*) (ppu-vscr *lk-b*)))
          (setq bad (+ bad 1)))
        (host-write-string " ") (host-write-udec e)))
    (host-write-string ", r3 ") (host-write-udec (aref (ppu-gpr *lk-b*) 3))
    (host-newline)
    ;; an address past 32 bits that would be the block's below them in mode 1, were the mode's bits put beside it
    (rec-reset)
    (lk-load *lk-self* 8)
    (rec-lookup (rec-key-in-mode +org+ 1))
    (let ((low (rec-new-cell)) (high (rec-new-cell)) (hi #x100000001))
      (declare (type u32 low high) (type u64 hi))
      (rec-prelink-static low 1 +org+ 0 1 1 hi)
      (rec-prelink-static high 1 (+ +org+ #x100000000) 0 1 1 hi)
      (rec-prelink-resolve-all)
      (let ((a (aref *rec-cell-to* low)) (b (aref *rec-cell-to* high)))
        (declare (type u32 a b))
        (unless (and (/= a 0) (= b 0)) (setq bad (+ bad 1)))
        (host-write-string "past 32 bits: ") (host-write-string (if (= a 0) "low not linked" "low linked"))
        (host-write-string (if (= b 0) ", high not linked" ", high linked")) (host-newline)))
    (host-write-string "blocks for the file:")
    (dotimes (k 2)
      (rec-reset)
      (lk-load *lk-self* 8)
      (setq *rec-mode-check* k)
      (rec-aot-cache-begin-record 1 2 3)
      (rec-lookup (+ +org+ 20))
      (setq *rec-aot-cache-rec* 0)
      (unless (= *rec-aot-nrec* (- 1 k)) (setq bad (+ bad 1)))
      (host-write-string " ") (host-write-udec *rec-aot-nrec*))
    (host-newline)
    (setq *rec-mode-check* 0)

    ;; 6. Code rewrite + rec-reset + re-run
    (rec-reset)
    (lk-load *lk-self-v2* 8)
    (lk-init *lk-a*)
    (lk-init *lk-b*)
    (let ((na (ppu-run *lk-a* +none+ 200000))
          (nb (rec-run *lk-b* +none+ 200000)))
      (declare (type u32 na nb))
      (unless (and (= na nb) (lk-same-p *lk-a* *lk-b*) (= *rec-cells-once* 1))
        (setq bad (+ bad 1)))
      (host-write-string "rewrite: r3 ") (host-write-udec (aref (ppu-gpr *lk-b*) 3))
      (host-write-string ", ") (host-write-string (if (and (= na nb) (lk-same-p *lk-a* *lk-b*)) "ok" "FAIL"))
      (host-newline))

    ;; 7. PPU pre-translation, derived budget, in-memory AOT cache round-trip, and quiesced stale-drop safety
    (let ((bud (rec-pretrans-budget))
          (tlo +org+)
          (thi (+ +org+ 72)))
      (declare (type u32 bud) (type u64 tlo thi))
      (unless (and (> bud 0) (<= bud (ash +rec-held-max+ -1)))
        (setq bad (+ bad 1)))
      (lk-load *lk-calls* 13)
      (lk-init *lk-a*)
      (let ((na (ppu-run *lk-a* +none+ 200000)))
        (declare (type u32 na))
        ;; Pre-translate PPU CFG (disk cache disabled so test never dirties kit-fs/) and verify bit-exact parity
        (setq *rec-aot-cache-enabled* 0)
        (rec-reset)
        (rec-ppu-disc-begin)
        (rec-ppu-disc-seed tlo tlo thi)
        (let ((nc (rec-ppu-disc-pretranslate tlo thi bud)))
          (declare (type u32 nc))
          (when (= nc 0) (setq bad (+ bad 1)))
          (lk-init *lk-b*)
          (let ((nb (rec-run *lk-b* +none+ 200000)))
            (declare (type u32 nb))
            (unless (and (= na nb) (lk-same-p *lk-a* *lk-b*)) (setq bad (+ bad 1)))))
        ;; In-memory AOT blob record -> rec-reset -> restore verifying *rec-blk-tr-span* reset and execution parity
        (rec-reset)
        (rec-aot-cache-begin-record 1 2 3)
        (rec-lookup tlo)
        (rec-lookup (+ tlo 16))
        (let ((nrec *rec-aot-nrec*)
              (nbytes *rec-aot-pos*))
          (declare (type u32 nrec nbytes))
          (setq *rec-aot-cache-rec* 0)
          (when (> nrec 0)
            (rec-aot-put-u32 0 +rec-aot-blob-magic+)
            (rec-aot-put-u32 4 +rec-aot-blob-ver+)
            (rec-aot-put-u32 8 nrec)
            (rec-aot-put-u32 12 (rec-aot-cache-flags))
            (rec-reset)
            (setq *rec-blk-tr-span* 7)
            (let ((loaded (rec-aot-cache-load-buf nbytes 4 bud 0)))
              (declare (type u32 loaded))
              (unless (and (= loaded nrec) (= *rec-blk-tr-span* 0))
                (setq bad (+ bad 1))))
            (setq *rec-blk-tr-span* 0)
            (lk-init *lk-b*)
            (let ((nb2 (rec-run *lk-b* +none+ 200000)))
              (declare (type u32 nb2))
              (unless (and (= na nb2) (lk-same-p *lk-a* *lk-b*)) (setq bad (+ bad 1))))))
        ;; Quiesced stale-code drop & rec-room safety under *rec-world-stopped* = 1 (runtime PRX load path)
        (setq *rec-world-stopped* 1)
        (rec-code-gone)
        (rec-drop-stale-quiesced)
        (unless (and (= *rec-stale* 0) (= *rec-gone-all* 0) (= *rec-held* 0))
          (setq bad (+ bad 1)))
        (let ((g0 *rec-gen*))
          (declare (type u32 g0))
          (rec-room g0 1)
          (when (= *rec-gen* g0) (setq bad (+ bad 1))))
        (setq *rec-world-stopped* 0)
        (host-write-string "ppu-pretrans: ")
        (host-write-string (if (= bad 0) "ok" "FAIL"))
        (host-newline)))

    (if (= bad 0) 0 1)))

#-ctil (main)
