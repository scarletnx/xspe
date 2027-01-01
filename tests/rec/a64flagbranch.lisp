;;;; a64flagbranch.lisp - declarative SAT-proved A64 flag-producer + B.cond fusion tests (#6703 / #2813).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. Declarative discovery and SAT-proof counters (+rec-fb-branches+, +rec-fb-producers+, +rec-fb-proved-pairs+).
;;;;   2. All 16 B.cond codes (EQ/NE/CS/CC/MI/PL/VS/VC/HI/LS/GE/LT/GT/LE/AL/NV) x 13 producers
;;;;      (CMP64/CMP32/CMP64-IMM/CMN64/SUBS64/SUBS64-RD-RN/SUBS64-RD-RM/SUBS64-RD-RN-RM/
;;;;      ADDS64/ADDS32-IMM/ANDS64/TST64/TST32) across edge values (0, 1, -1, INT_MIN, INT_MAX,
;;;;      UINT_MAX, carry/borrow, signed overflow) for both dead-out NZCV (elided) and live-out NZCV
;;;;      (EFLAGS-preserving pack4) — asserting bit-identical PC, all 32 GPRs, and live NZCV vs a64-step.
;;;;   3. Zero [ctx + nzcv_off] references in dead-out fused machine code, exactly 1 store (0 loads) in
;;;;      live-out fused machine code, and strictly smaller host code than unfused CMP; ADD; B.cond.
;;;;   4. Fused self-loop back-edge (SUBS X1, X1, #1; B.NE loop) for both dead-out and live-out NZCV.
;;;;   5. Fused diamond region (CMP X1, X2; B.LT +12; ADD arm; ADD join) for both dead-out and live-out NZCV.

(in-package :rec)

(defconstant +org+ #x8000000)

(defconstant +brk-0+           #xD4200000) ; brk #0
(defconstant +adds-kill+       #xB1000862) ; adds x2, x3, #2 (kills all 4 NZCV bits)
(defconstant +adds-kill-w+     #x31000CC5) ; adds w5, w6, #3 (kills all 4 NZCV bits)
(defconstant +add-spacer+      #x91000463) ; add  x3, x3, #1 (breaks adjacency without touching NZCV)
(defconstant +add-join+        #x91000863) ; add  x3, x3, #2
(defconstant +bcond-8-base+    #x54000040) ; b.<cond> +8
(defconstant +bcond-12-base+   #x54000060) ; b.<cond> +12
(defconstant +bcond-m4-ne+     #x54FFFFE1) ; b.ne -4
(defconstant +subs-x1-x1-1+    #xF1000421) ; subs x1, x1, #1
(defconstant +add-x2-x2-1+     #x91000442) ; add  x2, x2, #1 (warms up hot alias for x2)
(defconstant +subs-x2-x10-x2+  #xEB020142) ; subs x2, x10, x2 (cold plan-a=x10, aliased plan-b=x2, rd==rm)

;; Producer encodings
(defconstant +p-cmp64-reg+     #xEB02003F) ; subs xzr, x1, x2
(defconstant +p-cmp32-imm+     #x7100143F) ; subs wzr, w1, #5
(defconstant +p-cmp64-imm+     #xF100143F) ; subs xzr, x1, #5
(defconstant +p-cmn64-reg+     #xAB02003F) ; adds xzr, x1, x2
(defconstant +p-subs64-reg+    #xEB020020) ; subs x0,  x1, x2
(defconstant +p-subs64-rd-rn+  #xEB020021) ; subs x1,  x1, x2 (rd == rn)
(defconstant +p-subs64-rd-rm+  #xEB020022) ; subs x2,  x1, x2 (rd == rm)
(defconstant +p-subs64-rd-all+ #xEB010021) ; subs x1,  x1, x1 (rd == rn == rm)
(defconstant +p-adds64-reg+    #xAB020020) ; adds x0,  x1, x2
(defconstant +p-adds32-imm+    #x31000420) ; adds w0,  w1, #1
(defconstant +p-ands64-reg+    #xEA020020) ; ands x0,  x1, x2
(defconstant +p-tst64-reg+     #xEA02003F) ; ands xzr, x1, x2
(defconstant +p-tst32-reg+     #x6A02003F) ; ands wzr, w1, w2

(declaim (type a64 *a* *b*))
(defvar *a* (make-a64))
(defvar *b* (make-a64))

(defun init-pair (x1 x2 nzcv0)
  (declare (type u64 x1 x2) (type u32 nzcv0))
  (dotimes (i 32)
    (setf (aref (a64-x *a*) i) 0 (aref (a64-x *b*) i) 0))
  (setf (aref (a64-x *a*) 1) x1 (aref (a64-x *b*) 1) x1
        (aref (a64-x *a*) 2) x2 (aref (a64-x *b*) 2) x2
        (aref (a64-x *a*) 3) 10 (aref (a64-x *b*) 3) 10
        (aref (a64-x *a*) 6) 20 (aref (a64-x *b*) 6) 20
        (aref (a64-x *a*) 10) x1 (aref (a64-x *b*) 10) x1
        (a64-nzcv *a*) nzcv0 (a64-nzcv *b*) nzcv0
        (a64-pc *a*) +org+ (a64-pc *b*) +org+
        (a64-npc *a*) 0 (a64-npc *b*) 0
        (a64-exc *a*) 0 (a64-exc *b*) 0)
  nil)

(defun same-p ()
  (let ((ok (and (= (a64-pc *a*) (a64-pc *b*))
                 (= (a64-nzcv *a*) (a64-nzcv *b*))
                 (= (a64-exc *a*) (a64-exc *b*)))))
    (dotimes (i 32)
      (unless (= (aref (a64-x *a*) i) (aref (a64-x *b*) i))
        (setq ok nil)))
    ok))

(defun run-check (x1 x2 nzcv0)
  (declare (type u64 x1 x2) (type u32 nzcv0))
  (init-pair x1 x2 nzcv0)
  (let ((n (rec-run *b* #xFFFFFFFFFFFFFFFF 200)))
    (declare (type u32 n))
    (dotimes (k n) (a64-step *a*))
    (if (same-p) 1 0)))

(defun edge-a (k)
  (declare (type u32 k))
  (case k
    (0 0) (1 0) (2 1) (3 5) (4 #xFFFFFFFFFFFFFFFF)
    (5 #x8000000000000000) (6 #x7FFFFFFFFFFFFFFF) (7 #x7FFFFFFFFFFFFFFF)
    (8 #x80000000) (9 #x7FFFFFFF) (10 #xFFFFFFFF) (t #x8000000000000001)))

(defun edge-b (k)
  (declare (type u32 k))
  (case k
    (0 0) (1 1) (2 0) (3 5) (4 #xFFFFFFFFFFFFFFFF)
    (5 1) (6 1) (7 #xFFFFFFFFFFFFFFFF)
    (8 1) (9 1) (10 1) (t #x8000000000000000)))

(defun prod-word (k)
  (declare (type u32 k))
  (case k
    (0 +p-cmp64-reg+)
    (1 +p-cmp32-imm+)
    (2 +p-cmp64-imm+)
    (3 +p-cmn64-reg+)
    (4 +p-subs64-reg+)
    (5 +p-subs64-rd-rn+)
    (6 +p-subs64-rd-rm+)
    (7 +p-subs64-rd-all+)
    (8 +p-adds64-reg+)
    (9 +p-adds32-imm+)
    (10 +p-ands64-reg+)
    (11 +p-tst64-reg+)
    (t +p-tst32-reg+)))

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
  (host-wmem-reserve 39)

  ;; 1. Declarative discovery and SAT-proof invariants
  (host-write-string "1. discovery: br-ok=")
  (host-write-udec (if (>= +rec-fb-branches+ 1) 1 0))
  (host-write-string " prod-ok=")
  (host-write-udec (if (>= +rec-fb-producers+ 10) 1 0))
  (host-write-string " sat-ok=")
  (host-write-udec (if (>= +rec-fb-proved-pairs+ 100) 1 0))
  (host-newline)

  ;; 2. Dead-out NZCV matrix: 13 producers x 16 B.cond x 12 edge pairs = 2496 differential runs
  (let ((bad 0) (fused 0) (elided 0))
    (declare (type u32 bad) (type u64 fused elided))
    (dotimes (pi 13)
      (let ((pw (prod-word pi)))
        (declare (type u32 pw))
        (dotimes (c 16)
          (rec-reset)
          (setq *rec-fused-branches* 0 *rec-fused-flag-elided* 0)
          (wmem-write 32 (+ +org+ 0) pw)
          (wmem-write 32 (+ +org+ 4) (logior +bcond-12-base+ c)) ; -> +16
          (wmem-write 32 (+ +org+ 8) +adds-kill+)
          (wmem-write 32 (+ +org+ 12) +brk-0+)
          (wmem-write 32 (+ +org+ 16) +adds-kill-w+)
          (wmem-write 32 (+ +org+ 20) +brk-0+)
          (dotimes (k 12)
            (when (= (run-check (edge-a k) (edge-b k) #xA) 0)
              (setq bad (+ bad 1))))
          (setq fused (+ fused *rec-fused-branches*)
                elided (+ elided *rec-fused-flag-elided*)))))
    ;; Expect >= 202 fused pairs out of 208 (13 * 16 = 208; ADDS/CMN reject HI/LS = 2 each)
    (host-write-string "2. dead-matrix: bad=") (host-write-udec bad)
    (host-write-string " fused-ok=") (host-write-udec (if (>= fused 202) 1 0))
    (host-write-string " elided-ok=") (host-write-udec (if (= elided fused) 1 0))
    (host-newline))

  ;; 3. Live-out NZCV matrix: 13 producers x 16 B.cond x 12 edge pairs = 2496 runs asserting exact live NZCV
  (let ((bad 0) (fused 0) (elided 0))
    (declare (type u32 bad) (type u64 fused elided))
    (dotimes (pi 13)
      (let ((pw (prod-word pi)))
        (declare (type u32 pw))
        (dotimes (c 16)
          (rec-reset)
          (setq *rec-fused-branches* 0 *rec-fused-flag-elided* 0)
          (wmem-write 32 (+ +org+ 0) pw)
          (wmem-write 32 (+ +org+ 4) (logior +bcond-12-base+ c)) ; -> +16
          (wmem-write 32 (+ +org+ 8) +brk-0+)                    ; NZCV live at fallthrough exit
          (wmem-write 32 (+ +org+ 12) +brk-0+)
          (wmem-write 32 (+ +org+ 16) +brk-0+)                   ; NZCV live at taken exit
          (dotimes (k 12)
            (when (= (run-check (edge-a k) (edge-b k) #x5) 0)
              (setq bad (+ bad 1))))
          (setq fused (+ fused *rec-fused-branches*)
                elided (+ elided *rec-fused-flag-elided*)))))
    (host-write-string "3. live-matrix: bad=") (host-write-udec bad)
    (host-write-string " fused-ok=") (host-write-udec (if (>= fused 202) 1 0))
    (host-write-string " elided=") (host-write-udec elided)
    (host-newline))

  ;; 4. Machine-code verification: 0 [ctx + nzcv_off] refs when dead-out, 1 store (0 loads) when live-out,
  ;;    and strictly fewer host bytes than unfused (CMP; ADD; B.LT).
  ;;    Disable superblock extension here so *rec-pos* isolates the 2-insn CMP+B.LT block
  ;;    without pulling the fall-through NZCV-killer into the same byte slice.
  (let ((nz-off (slot-offset isa.a64::a64 isa.a64::nzcv))
        (saved-sblk *rec-sblk-enabled*)
        (dead-bytes 0) (dead-refs 0) (live-bytes 0) (live-refs 0) (unfused-bytes 0))
    (declare (type u32 nz-off dead-bytes dead-refs live-bytes live-refs unfused-bytes)
             (type u8 saved-sblk))
    (setq *rec-sblk-enabled* 0)
    ;; Dead-out fused: CMP X1, X2; B.LT +16
    (rec-reset)
    (wmem-write 32 (+ +org+ 0) +p-cmp64-reg+)
    (wmem-write 32 (+ +org+ 4) (logior +bcond-12-base+ 11)) ; b.lt +16
    (wmem-write 32 (+ +org+ 8) +adds-kill+)
    (wmem-write 32 (+ +org+ 12) +brk-0+)
    (wmem-write 32 (+ +org+ 16) +adds-kill-w+)
    (wmem-write 32 (+ +org+ 20) +brk-0+)
    (rec-lookup +org+)
    (setq dead-bytes *rec-pos*
          dead-refs (count-disp32-refs 0 *rec-pos* nz-off))
    ;; Live-out fused: CMP X1, X2; B.LT +16 (targets are BRK #0)
    (rec-reset)
    (wmem-write 32 (+ +org+ 0) +p-cmp64-reg+)
    (wmem-write 32 (+ +org+ 4) (logior +bcond-12-base+ 11))
    (wmem-write 32 (+ +org+ 8) +brk-0+)
    (wmem-write 32 (+ +org+ 16) +brk-0+)
    (rec-lookup +org+)
    (setq live-bytes *rec-pos*
          live-refs (count-disp32-refs 0 *rec-pos* nz-off))
    ;; Unfused dead-out: CMP X1, X2; ADD X3, X3, #1; B.LT +16
    (rec-reset)
    (wmem-write 32 (+ +org+ 0) +p-cmp64-reg+)
    (wmem-write 32 (+ +org+ 4) +add-spacer+)
    (wmem-write 32 (+ +org+ 8) (logior +bcond-12-base+ 11)) ; -> +20
    (wmem-write 32 (+ +org+ 12) +adds-kill+)
    (wmem-write 32 (+ +org+ 16) +brk-0+)
    (wmem-write 32 (+ +org+ 20) +adds-kill-w+)
    (wmem-write 32 (+ +org+ 24) +brk-0+)
    (rec-lookup +org+)
    (setq unfused-bytes *rec-pos*
          *rec-sblk-enabled* saved-sblk)
    (host-write-string "4. codegen: dead-nzcv-refs=") (host-write-udec dead-refs)
    (host-write-string " live-nzcv-refs=") (host-write-udec live-refs)
    (host-write-string " smaller-dead=") (host-write-udec (if (< dead-bytes unfused-bytes) 1 0))
    (host-write-string " smaller-live=") (host-write-udec (if (< live-bytes unfused-bytes) 1 0))
    (host-newline))

  ;; 5. Fused self-loop back-edge: loop: SUBS X1, X1, #1; B.NE loop
  (let ((bad 0) (fused 0) (elided 0))
    (declare (type u32 bad) (type u64 fused elided))
    ;; 5a. Dead-out self-loop (exit kills NZCV)
    (rec-reset)
    (setq *rec-fused-branches* 0 *rec-fused-flag-elided* 0)
    (wmem-write 32 (+ +org+ 0) +subs-x1-x1-1+)
    (wmem-write 32 (+ +org+ 4) +bcond-m4-ne+)
    (wmem-write 32 (+ +org+ 8) +adds-kill+)
    (wmem-write 32 (+ +org+ 12) +brk-0+)
    (when (= (run-check 17 0 #xA) 0) (setq bad (+ bad 1)))
    (when (= (run-check 1 0 #xA) 0) (setq bad (+ bad 1)))
    (setq fused (+ fused *rec-fused-branches*)
          elided (+ elided *rec-fused-flag-elided*))
    ;; 5b. Live-out self-loop (exit reads NZCV via BRK #0)
    (rec-reset)
    (setq *rec-fused-branches* 0 *rec-fused-flag-elided* 0)
    (wmem-write 32 (+ +org+ 0) +subs-x1-x1-1+)
    (wmem-write 32 (+ +org+ 4) +bcond-m4-ne+)
    (wmem-write 32 (+ +org+ 8) +brk-0+)
    (when (= (run-check 13 0 #x5) 0) (setq bad (+ bad 1)))
    (when (= (run-check 1 0 #x5) 0) (setq bad (+ bad 1)))
    (setq fused (+ fused *rec-fused-branches*)
          elided (+ elided *rec-fused-flag-elided*))
    (host-write-string "5. self-loop: bad=") (host-write-udec bad)
    (host-write-string " fused=") (host-write-udec fused)
    (host-write-string " elided=") (host-write-udec elided)
    (host-newline))

  ;; 6. Fused diamond region: CMP X1, X2; B.LT +8 (skips ADD arm); ADD arm; ADD join; (ADDS kill / BRK)
  (let ((bad 0) (fused 0) (elided 0))
    (declare (type u32 bad) (type u64 fused elided))
    ;; 6a. Dead-out diamond (join kills NZCV)
    (rec-reset)
    (setq *rec-fused-branches* 0 *rec-fused-flag-elided* 0)
    (wmem-write 32 (+ +org+ 0) +p-cmp64-reg+)
    (wmem-write 32 (+ +org+ 4) (logior +bcond-8-base+ 11)) ; b.lt +8 -> +12
    (wmem-write 32 (+ +org+ 8) +add-spacer+)               ; arm: x3 += 1
    (wmem-write 32 (+ +org+ 12) +add-join+)                ; join: x3 += 2
    (wmem-write 32 (+ +org+ 16) +adds-kill+)               ; kills NZCV
    (wmem-write 32 (+ +org+ 20) +brk-0+)
    (dotimes (k 12)
      (when (= (run-check (edge-a k) (edge-b k) #xA) 0) (setq bad (+ bad 1))))
    (setq fused (+ fused *rec-fused-branches*)
          elided (+ elided *rec-fused-flag-elided*))
    ;; 6b. Live-out diamond (join exits to BRK #0 with NZCV live)
    (rec-reset)
    (setq *rec-fused-branches* 0 *rec-fused-flag-elided* 0)
    (wmem-write 32 (+ +org+ 0) +p-subs64-reg+)
    (wmem-write 32 (+ +org+ 4) (logior +bcond-8-base+ 11)) ; b.lt +8 -> +12
    (wmem-write 32 (+ +org+ 8) +add-spacer+)
    (wmem-write 32 (+ +org+ 12) +add-join+)
    (wmem-write 32 (+ +org+ 16) +brk-0+)
    (dotimes (k 12)
      (when (= (run-check (edge-a k) (edge-b k) #x5) 0) (setq bad (+ bad 1))))
    (setq fused (+ fused *rec-fused-branches*)
          elided (+ elided *rec-fused-flag-elided*))
    (host-write-string "6. diamond: bad=") (host-write-udec bad)
    (host-write-string " fused=") (host-write-udec fused)
    (host-write-string " elided=") (host-write-udec elided)
    (host-newline))

  ;; 7. Alias-clobber regression: ADD X2, X2, #1; ADD X2, X2, #1; SUBS X2, X10, X2; B.NE +12
  ;;    X2 is hot-aliased while X10 is cold (single ref); evaluating plan-a (X10 load) must NOT
  ;;    target X2's host alias before plan-b reads X2 (both dead-out and live-out pack4).
  (let ((bad 0) (fused 0) (elided 0))
    (declare (type u32 bad) (type u64 fused elided))
    ;; 7a. Dead-out SUBS with cold plan-a and hot-aliased rd==rm
    (rec-reset)
    (setq *rec-fused-branches* 0 *rec-fused-flag-elided* 0)
    (wmem-write 32 (+ +org+ 0) +add-x2-x2-1+)
    (wmem-write 32 (+ +org+ 4) +add-x2-x2-1+)
    (wmem-write 32 (+ +org+ 8) +subs-x2-x10-x2+)
    (wmem-write 32 (+ +org+ 12) (logior +bcond-12-base+ 1)) ; b.ne +24
    (wmem-write 32 (+ +org+ 16) +adds-kill+)
    (wmem-write 32 (+ +org+ 20) +brk-0+)
    (wmem-write 32 (+ +org+ 24) +adds-kill-w+)
    (wmem-write 32 (+ +org+ 28) +brk-0+)
    (dotimes (k 12)
      (when (= (run-check (edge-a k) (edge-b k) #xA) 0) (setq bad (+ bad 1))))
    (setq fused (+ fused *rec-fused-branches*)
          elided (+ elided *rec-fused-flag-elided*))
    ;; 7b. Live-out pack4 SUBS with cold plan-a and hot-aliased rd==rm
    (rec-reset)
    (setq *rec-fused-branches* 0 *rec-fused-flag-elided* 0)
    (wmem-write 32 (+ +org+ 0) +add-x2-x2-1+)
    (wmem-write 32 (+ +org+ 4) +add-x2-x2-1+)
    (wmem-write 32 (+ +org+ 8) +subs-x2-x10-x2+)
    (wmem-write 32 (+ +org+ 12) (logior +bcond-12-base+ 1)) ; b.ne +24
    (wmem-write 32 (+ +org+ 16) +brk-0+)
    (wmem-write 32 (+ +org+ 20) +brk-0+)
    (wmem-write 32 (+ +org+ 24) +brk-0+)
    (dotimes (k 12)
      (when (= (run-check (edge-a k) (edge-b k) #x5) 0) (setq bad (+ bad 1))))
    (setq fused (+ fused *rec-fused-branches*)
          elided (+ elided *rec-fused-flag-elided*))
    (host-write-string "7. negs-alias: bad=") (host-write-udec bad)
    (host-write-string " fused=") (host-write-udec fused)
    (host-write-string " elided=") (host-write-udec elided)
    (host-newline))
  0)

#-ctil (main)
