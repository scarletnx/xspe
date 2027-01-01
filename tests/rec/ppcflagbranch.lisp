;;;; ppcflagbranch.lisp - declarative SAT-proved PPC cmp* + bc fusion tests (#6703 / #2813).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies that the exact same guest-neutral flag-producer + conditional-branch pass
;;;; (src/rec/flagbranch.lisp + src/core/flagcc.lisp) triggers on PowerPC with zero guest
;;;; special-casing:
;;;;   1. Declarative discovery and SAT-proof counters (+rec-fb-branches+, +rec-fb-producers+, +rec-fb-proved-pairs+).
;;;;   2. Dead-out CR0 matrix (both targets kill CR0 before reading): 7 compares x 8 bc conds x 10 edge pairs
;;;;      x 2 XER.SO states = 1120 runs — asserts bit-exact parity, 42 fused, 42 CR0-elided, 0 bso/bns fused.
;;;;   3. Live-out CR0 matrix (targets exit with CR0 live): 1120 runs — asserts bit-exact 32-bit CR (incl. XER.SO),
;;;;      42 fused, 0 elided.
;;;;   4. Machine-code verification: 0 [ctx + cr_off] refs when CR0 is dead, >0 when live, smaller than unfused.
;;;;   5. Non-CR0 slice fusion (cr2 dead + live) and mismatched CR field (cmpw cr2 + blt cr0 MUST NOT fuse).
;;;;   6. Fused PPC self-loop (dead-out CR0 elided + live-out CR0 exact).
;;;;   7. Fused PPC diamond region (cmpw + blt + arm + join, dead-out + live-out CR0).

(in-package :rec)

(defun lv2-syscall (cpu) (declare (type ppu cpu) (ignore cpu)) nil)
(defun hle-trap (cpu index) (declare (type ppu cpu) (ignore cpu index)) nil)

(defconstant +org+  #x10000)
(defconstant +stop+ #x3FFF0)

(declaim (type ppu *a* *b*))
(defvar *a* (make-ppu))
(defvar *b* (make-ppu))

(defmacro ppcw (insn)
  (aref (coerce (ppu-assemble (list insn) 0) 'vector) 0))

(defun init-pair (r4 r5 cr0 xer0)
  (declare (type u64 r4 r5 xer0) (type u32 cr0))
  (dotimes (i 32)
    (setf (aref (ppu-gpr *a*) i) 0 (aref (ppu-gpr *b*) i) 0))
  (setf (aref (ppu-gpr *a*) 4) r4 (aref (ppu-gpr *b*) 4) r4
        (aref (ppu-gpr *a*) 5) r5 (aref (ppu-gpr *b*) 5) r5
        (aref (ppu-gpr *a*) 7) 11 (aref (ppu-gpr *b*) 7) 11
        (aref (ppu-gpr *a*) 8) 22 (aref (ppu-gpr *b*) 8) 22
        (ppu-cr *a*) cr0 (ppu-cr *b*) cr0
        (ppu-xer *a*) xer0 (ppu-xer *b*) xer0
        (ppu-vscr *a*) #x10000 (ppu-vscr *b*) #x10000
        (ppu-lr *a*) +stop+ (ppu-lr *b*) +stop+
        (ppu-pc *a*) +org+ (ppu-pc *b*) +org+
        (ppu-npc *a*) +org+ (ppu-npc *b*) +org+
        (ppu-exc *a*) 0 (ppu-exc *b*) 0)
  nil)

(defun same-p ()
  (let ((ok (and (= (ppu-pc *a*) (ppu-pc *b*))
                 (= (ppu-npc *a*) (ppu-npc *b*))
                 (= (ppu-cr *a*) (ppu-cr *b*))
                 (= (ppu-lr *a*) (ppu-lr *b*)))))
    (dotimes (i 32)
      (unless (= (aref (ppu-gpr *a*) i) (aref (ppu-gpr *b*) i))
        (setq ok nil)))
    ok))

(defun run-to-stop (r4 r5 cr0 xer0)
  (declare (type u64 r4 r5 xer0) (type u32 cr0))
  (init-pair r4 r5 cr0 xer0)
  (let ((n1 (ppu-run *a* +stop+ 500))
        (n2 (rec-run *b* +stop+ 500)))
    (declare (type u32 n1 n2))
    (if (and (= n1 n2) (= (ppu-exc *a*) (ppu-exc *b*)) (same-p)) 1 0)))

(defun edge-a (k)
  (declare (type u32 k))
  (case k
    (0 0) (1 0) (2 1) (3 5) (4 #xFFFFFFFF)
    (5 #x80000000) (6 #x7FFFFFFF) (7 #xFFFFFFFFFFFFFFFF)
    (8 #x8000000000000000) (t #x7FFFFFFFFFFFFFFF)))

(defun edge-b (k)
  (declare (type u32 k))
  (case k
    (0 0) (1 1) (2 0) (3 5) (4 #xFFFFFFFF)
    (5 1) (6 1) (7 0)
    (8 1) (t #xFFFFFFFFFFFFFFFF)))

;; Compare instruction words (all comparing r4 vs r5 or immediate 5 / -1 on CR0)
(defun cmp-word (k)
  (declare (type u32 k))
  (case k
    (0 (ppcw (cmpw 4 5)))
    (1 (ppcw (cmplw 4 5)))
    (2 (ppcw (cmpwi 4 5)))
    (3 (ppcw (cmpwi 4 -1)))
    (4 (ppcw (cmplwi 4 5)))
    (5 (ppcw (cmpd 4 5)))
    (t (ppcw (cmpld 4 5)))))

;; bc words branching +16 (to +org+20) on CR0 bits: 0..5 fused (blt/bge/bgt/ble/beq/bne), 6..7 unfused (bso/bns)
(defun bc-word-16 (c)
  (declare (type u32 c))
  (case c
    (0 (ppcw (bc 12 0 16))) ; blt +16
    (1 (ppcw (bc 4  0 16))) ; bge +16
    (2 (ppcw (bc 12 1 16))) ; bgt +16
    (3 (ppcw (bc 4  1 16))) ; ble +16
    (4 (ppcw (bc 12 2 16))) ; beq +16
    (5 (ppcw (bc 4  2 16))) ; bne +16
    (6 (ppcw (bc 12 3 16))) ; bso +16 (must safely stay unfused: depends on XER.SO)
    (t (ppcw (bc 4  3 16))))) ; bns +16

(defun count-disp32-refs (start end off)
  "Count occurrences of 4-byte little-endian OFF inside *rec-code*[START..END)."
  (declare (type u32 start end off))
  (let ((b0 (logand off #xFF))
        (b1 (logand (ash off -8) #xFF))
        (b2 (logand (ash off -16) #xFF))
        (b3 (logand (ash off -24) #xFF))
        (cnt 0)
        (i start))
    (declare (type u32 b0 b1 b2 b3 cnt i))
    (loop while (<= (+ i 4) end) do
      (when (and (= (aref *rec-code* i) b0)
                 (= (aref *rec-code* (+ i 1)) b1)
                 (= (aref *rec-code* (+ i 2)) b2)
                 (= (aref *rec-code* (+ i 3)) b3))
        (setq cnt (+ cnt 1)))
      (setq i (+ i 1)))
    cnt))

(define-entry main "main" ()
  (mem-write 32 +stop+ 0)

  ;; 1. Declarative discovery and SAT-proof invariants on PPC
  (host-write-string "1. discovery: br-ok=")
  (host-write-udec (if (>= +rec-fb-branches+ 1) 1 0))
  (host-write-string " prod-ok=")
  (host-write-udec (if (>= +rec-fb-producers+ 4) 1 0))
  (host-write-string " sat-ok=")
  (host-write-udec (if (>= +rec-fb-proved-pairs+ 24) 1 0))
  (host-newline)

  ;; 2. Dead-out CR0 matrix (both targets kill CR0 before blr): 7 x 8 x 10 x 2 = 1120 runs
  (let ((bad 0) (fused-cond 0) (elided-cond 0) (fused-so 0))
    (declare (type u32 bad) (type u64 fused-cond elided-cond fused-so))
    (dotimes (ci 7)
      (let ((cw (cmp-word ci)))
        (declare (type u32 cw))
        (dotimes (bc-i 8)
          (rec-reset)
          (setq *rec-fused-branches* 0 *rec-fused-flag-elided* 0)
          (mem-write 32 (+ +org+ 0) cw)
          (mem-write 32 (+ +org+ 4) (bc-word-16 bc-i))    ; -> +org+20
          (mem-write 32 (+ +org+ 8) (ppcw (addi 6 0 1)))  ; fallthrough marker
          (mem-write 32 (+ +org+ 12) (ppcw (cmpw 7 8)))   ; kills CR0
          (mem-write 32 (+ +org+ 16) (ppcw (blr)))
          (mem-write 32 (+ +org+ 20) (ppcw (addi 6 0 2))) ; taken marker
          (mem-write 32 (+ +org+ 24) (ppcw (cmpw 8 7)))   ; kills CR0
          (mem-write 32 (+ +org+ 28) (ppcw (blr)))
          (dotimes (k 10)
            (when (= (run-to-stop (edge-a k) (edge-b k) #xA5A5A5A5 0) 0)
              (setq bad (+ bad 1)))
            (when (= (run-to-stop (edge-a k) (edge-b k) #x5A5A5A5A #x80000000) 0)
              (setq bad (+ bad 1))))
          (if (< bc-i 6)
              (setq fused-cond (+ fused-cond *rec-fused-branches*)
                    elided-cond (+ elided-cond *rec-fused-flag-elided*))
              (setq fused-so (+ fused-so *rec-fused-branches*))))))
    (host-write-string "2. dead-matrix: bad=") (host-write-udec bad)
    (host-write-string " fused-cond=") (host-write-udec fused-cond)
    (host-write-string " elided-cond=") (host-write-udec elided-cond)
    (host-write-string " fused-so=") (host-write-udec fused-so)
    (host-newline))

  ;; 3. Live-out CR0 matrix (targets leave CR0 live at blr): 7 x 8 x 10 x 2 = 1120 runs
  (let ((bad 0) (fused-cond 0) (elided 0) (fused-so 0))
    (declare (type u32 bad) (type u64 fused-cond elided fused-so))
    (dotimes (ci 7)
      (let ((cw (cmp-word ci)))
        (declare (type u32 cw))
        (dotimes (bc-i 8)
          (rec-reset)
          (setq *rec-fused-branches* 0 *rec-fused-flag-elided* 0)
          (mem-write 32 (+ +org+ 0) cw)
          (mem-write 32 (+ +org+ 4) (bc-word-16 bc-i))    ; -> +org+20
          (mem-write 32 (+ +org+ 8) (ppcw (addi 6 0 1)))
          (mem-write 32 (+ +org+ 12) (ppcw (blr)))
          (mem-write 32 (+ +org+ 16) (ppcw (blr)))
          (mem-write 32 (+ +org+ 20) (ppcw (addi 6 0 2)))
          (mem-write 32 (+ +org+ 24) (ppcw (blr)))
          (dotimes (k 10)
            (when (= (run-to-stop (edge-a k) (edge-b k) #xA5A5A5A5 0) 0)
              (setq bad (+ bad 1)))
            (when (= (run-to-stop (edge-a k) (edge-b k) #x5A5A5A5A #x80000000) 0)
              (setq bad (+ bad 1))))
          (if (< bc-i 6)
              (setq fused-cond (+ fused-cond *rec-fused-branches*)
                    elided (+ elided *rec-fused-flag-elided*))
              (setq fused-so (+ fused-so *rec-fused-branches*))))))
    (host-write-string "3. live-matrix: bad=") (host-write-udec bad)
    (host-write-string " fused-cond=") (host-write-udec fused-cond)
    (host-write-string " elided=") (host-write-udec elided)
    (host-write-string " fused-so=") (host-write-udec fused-so)
    (host-newline))

  ;; 4. Machine-code verification: 0 [ctx + cr_off] refs when CR0 dead-out, >0 when live-out,
  ;;    and strictly fewer host bytes than unfused (cmpw; addi; blt).
  ;;    Disable superblock extension here so *rec-pos* isolates the 2-insn cmpw+bc block
  ;;    without pulling the fall-through CR0-killer into the same byte slice.
  (let ((cr-off (slot-offset isa.ppc::ppu isa.ppc::cr))
        (saved-sblk *rec-sblk-enabled*)
        (dead-bytes 0) (dead-refs 0) (live-bytes 0) (live-refs 0) (unfused-bytes 0))
    (declare (type u32 cr-off dead-bytes dead-refs live-bytes live-refs unfused-bytes)
             (type u8 saved-sblk))
    (setq *rec-sblk-enabled* 0)
    ;; Dead-out fused: cmpw r4, r5; blt +16 (both targets kill CR0)
    (rec-reset)
    (mem-write 32 (+ +org+ 0) (ppcw (cmpw 4 5)))
    (mem-write 32 (+ +org+ 4) (ppcw (bc 12 0 16)))
    (mem-write 32 (+ +org+ 8) (ppcw (addi 6 0 1)))
    (mem-write 32 (+ +org+ 12) (ppcw (cmpw 7 8)))
    (mem-write 32 (+ +org+ 16) (ppcw (blr)))
    (mem-write 32 (+ +org+ 20) (ppcw (addi 6 0 2)))
    (mem-write 32 (+ +org+ 24) (ppcw (cmpw 8 7)))
    (mem-write 32 (+ +org+ 28) (ppcw (blr)))
    (rec-lookup +org+)
    (setq dead-bytes *rec-pos*
          dead-refs (count-disp32-refs 0 *rec-pos* cr-off))
    ;; Live-out fused: cmpw r4, r5; blt +16 (targets exit with CR0 live)
    (rec-reset)
    (mem-write 32 (+ +org+ 0) (ppcw (cmpw 4 5)))
    (mem-write 32 (+ +org+ 4) (ppcw (bc 12 0 16)))
    (mem-write 32 (+ +org+ 8) (ppcw (addi 6 0 1)))
    (mem-write 32 (+ +org+ 12) (ppcw (blr)))
    (mem-write 32 (+ +org+ 20) (ppcw (addi 6 0 2)))
    (mem-write 32 (+ +org+ 24) (ppcw (blr)))
    (rec-lookup +org+)
    (setq live-bytes *rec-pos*
          live-refs (count-disp32-refs 0 *rec-pos* cr-off))
    ;; Unfused dead-out: cmpw r4, r5; addi r6, r6, 1; blt +16
    (rec-reset)
    (mem-write 32 (+ +org+ 0) (ppcw (cmpw 4 5)))
    (mem-write 32 (+ +org+ 4) (ppcw (addi 6 6 1)))
    (mem-write 32 (+ +org+ 8) (ppcw (bc 12 0 16)))
    (mem-write 32 (+ +org+ 12) (ppcw (addi 6 0 1)))
    (mem-write 32 (+ +org+ 16) (ppcw (cmpw 7 8)))
    (mem-write 32 (+ +org+ 20) (ppcw (blr)))
    (mem-write 32 (+ +org+ 24) (ppcw (addi 6 0 2)))
    (mem-write 32 (+ +org+ 28) (ppcw (cmpw 8 7)))
    (mem-write 32 (+ +org+ 32) (ppcw (blr)))
    (rec-lookup +org+)
    (setq unfused-bytes *rec-pos*
          *rec-sblk-enabled* saved-sblk)
    (host-write-string "4. codegen: dead-cr-refs=") (host-write-udec dead-refs)
    (host-write-string " live-cr-refs-ok=") (host-write-udec (if (> live-refs 0) 1 0))
    (host-write-string " smaller-dead=") (host-write-udec (if (< dead-bytes unfused-bytes) 1 0))
    (host-newline))

  ;; 5. Non-CR0 slice (cr2 dead + live) and mismatched CR field (cmpw cr2 + blt cr0 MUST NOT fuse)
  (let ((bad 0) (cr2-fused 0) (cr2-elided 0) (mis-fused 0))
    (declare (type u32 bad) (type u64 cr2-fused cr2-elided mis-fused))
    ;; 5a. Dead-out cr2: cmpw cr2, r4, r5; blt cr2 (bi=8), +16 (both targets kill cr2)
    (rec-reset)
    (setq *rec-fused-branches* 0 *rec-fused-flag-elided* 0)
    (mem-write 32 (+ +org+ 0) (ppcw (cmp 2 0 4 5)))
    (mem-write 32 (+ +org+ 4) (ppcw (bc 12 8 16)))
    (mem-write 32 (+ +org+ 8) (ppcw (addi 6 0 11)))
    (mem-write 32 (+ +org+ 12) (ppcw (cmp 2 0 7 8)))
    (mem-write 32 (+ +org+ 16) (ppcw (blr)))
    (mem-write 32 (+ +org+ 20) (ppcw (addi 6 0 22)))
    (mem-write 32 (+ +org+ 24) (ppcw (cmp 2 0 8 7)))
    (mem-write 32 (+ +org+ 28) (ppcw (blr)))
    (dotimes (k 6)
      (when (= (run-to-stop (edge-a k) (edge-b k) #x12345678 #x80000000) 0)
        (setq bad (+ bad 1))))
    (setq cr2-fused (+ cr2-fused *rec-fused-branches*)
          cr2-elided (+ cr2-elided *rec-fused-flag-elided*))
    ;; 5b. Live-out cr2: preserve all other 7 CR nibbles bit-identically
    (rec-reset)
    (setq *rec-fused-branches* 0 *rec-fused-flag-elided* 0)
    (mem-write 32 (+ +org+ 0) (ppcw (cmp 2 0 4 5)))
    (mem-write 32 (+ +org+ 4) (ppcw (bc 12 8 12)))
    (mem-write 32 (+ +org+ 8) (ppcw (addi 6 0 11)))
    (mem-write 32 (+ +org+ 12) (ppcw (blr)))
    (mem-write 32 (+ +org+ 16) (ppcw (addi 6 0 22)))
    (mem-write 32 (+ +org+ 20) (ppcw (blr)))
    (dotimes (k 6)
      (when (= (run-to-stop (edge-a k) (edge-b k) #xFEDCBA98 #x80000000) 0)
        (setq bad (+ bad 1))))
    (setq cr2-fused (+ cr2-fused *rec-fused-branches*)
          cr2-elided (+ cr2-elided *rec-fused-flag-elided*))
    ;; 5c. Mismatched CR field (cmpw cr2, r4, r5; blt cr0, +12): MUST NOT fuse
    (rec-reset)
    (setq *rec-fused-branches* 0)
    (mem-write 32 (+ +org+ 0) (ppcw (cmp 2 0 4 5)))
    (mem-write 32 (+ +org+ 4) (ppcw (bc 12 0 12)))
    (mem-write 32 (+ +org+ 8) (ppcw (addi 6 0 11)))
    (mem-write 32 (+ +org+ 12) (ppcw (blr)))
    (mem-write 32 (+ +org+ 16) (ppcw (addi 6 0 22)))
    (mem-write 32 (+ +org+ 20) (ppcw (blr)))
    (when (= (run-to-stop 1 5 #x00000000 0) 0) (setq bad (+ bad 1)))
    (when (= (run-to-stop 1 5 #x80000000 0) 0) (setq bad (+ bad 1)))
    (when (= (run-to-stop 5 1 #x80000000 0) 0) (setq bad (+ bad 1)))
    (setq mis-fused *rec-fused-branches*)
    (host-write-string "5. slices: bad=") (host-write-udec bad)
    (host-write-string " cr2-fused=") (host-write-udec cr2-fused)
    (host-write-string " cr2-elided=") (host-write-udec cr2-elided)
    (host-write-string " mis-fused=") (host-write-udec mis-fused)
    (host-newline))

  ;; 6. Fused PPC self-loop: loop: addi r4, r4, 1; cmpw r4, r5; blt loop
  (let ((bad 0) (fused 0) (elided 0))
    (declare (type u32 bad) (type u64 fused elided))
    ;; 6a. Dead-out CR0 self-loop (exit kills CR0)
    (rec-reset)
    (setq *rec-fused-branches* 0 *rec-fused-flag-elided* 0)
    (mem-write 32 (+ +org+ 0) (ppcw (addi 4 4 1)))
    (mem-write 32 (+ +org+ 4) (ppcw (cmpw 4 5)))
    (mem-write 32 (+ +org+ 8) (ppcw (bc 12 0 -8)))
    (mem-write 32 (+ +org+ 12) (ppcw (cmpw 7 8)))
    (mem-write 32 (+ +org+ 16) (ppcw (blr)))
    (when (= (run-to-stop 0 25 #x00000000 0) 0) (setq bad (+ bad 1)))
    (when (= (run-to-stop 24 25 #x00000000 #x80000000) 0) (setq bad (+ bad 1)))
    (setq fused (+ fused *rec-fused-branches*)
          elided (+ elided *rec-fused-flag-elided*))
    ;; 6b. Live-out CR0 self-loop (exit blr leaves CR0 live)
    (rec-reset)
    (setq *rec-fused-branches* 0 *rec-fused-flag-elided* 0)
    (mem-write 32 (+ +org+ 0) (ppcw (addi 4 4 1)))
    (mem-write 32 (+ +org+ 4) (ppcw (cmpw 4 5)))
    (mem-write 32 (+ +org+ 8) (ppcw (bc 12 0 -8)))
    (mem-write 32 (+ +org+ 12) (ppcw (blr)))
    (when (= (run-to-stop 0 25 #x00000000 0) 0) (setq bad (+ bad 1)))
    (when (= (run-to-stop 24 25 #x00000000 #x80000000) 0) (setq bad (+ bad 1)))
    (setq fused (+ fused *rec-fused-branches*)
          elided (+ elided *rec-fused-flag-elided*))
    (host-write-string "6. ppc-loop: bad=") (host-write-udec bad)
    (host-write-string " fused=") (host-write-udec fused)
    (host-write-string " elided=") (host-write-udec elided)
    (host-newline))

  ;; 7. Fused PPC diamond region: cmpw r4, r5; blt +8; addi r6, r6, 1; addi r6, r6, 2; ...
  (let ((bad 0) (fused 0) (elided 0))
    (declare (type u32 bad) (type u64 fused elided))
    ;; 7a. Dead-out diamond (join kills CR0)
    (rec-reset)
    (setq *rec-fused-branches* 0 *rec-fused-flag-elided* 0)
    (mem-write 32 (+ +org+ 0) (ppcw (cmpw 4 5)))
    (mem-write 32 (+ +org+ 4) (ppcw (bc 12 0 8)))
    (mem-write 32 (+ +org+ 8) (ppcw (addi 6 6 1)))
    (mem-write 32 (+ +org+ 12) (ppcw (addi 6 6 2)))
    (mem-write 32 (+ +org+ 16) (ppcw (cmpw 7 8)))
    (mem-write 32 (+ +org+ 20) (ppcw (blr)))
    (dotimes (k 10)
      (when (= (run-to-stop (edge-a k) (edge-b k) #xA5A5A5A5 0) 0) (setq bad (+ bad 1))))
    (setq fused (+ fused *rec-fused-branches*)
          elided (+ elided *rec-fused-flag-elided*))
    ;; 7b. Live-out diamond (join leaves CR0 live)
    (rec-reset)
    (setq *rec-fused-branches* 0 *rec-fused-flag-elided* 0)
    (mem-write 32 (+ +org+ 0) (ppcw (cmpw 4 5)))
    (mem-write 32 (+ +org+ 4) (ppcw (bc 12 0 8)))
    (mem-write 32 (+ +org+ 8) (ppcw (addi 6 6 1)))
    (mem-write 32 (+ +org+ 12) (ppcw (addi 6 6 2)))
    (mem-write 32 (+ +org+ 16) (ppcw (blr)))
    (dotimes (k 10)
      (when (= (run-to-stop (edge-a k) (edge-b k) #x5A5A5A5A #x80000000) 0) (setq bad (+ bad 1))))
    (setq fused (+ fused *rec-fused-branches*)
          elided (+ elided *rec-fused-flag-elided*))
    (host-write-string "7. ppc-diamond: bad=") (host-write-udec bad)
    (host-write-string " fused=") (host-write-udec fused)
    (host-write-string " elided=") (host-write-udec elided)
    (host-newline))
  0)

#-ctil (main)
