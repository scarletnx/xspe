;;;; a64flags.lisp - A64 backward flag liveness (NZCV) tests for DEFINE-REC-GUEST (#1298).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies that DEFINE-REC-GUEST's backward flag liveness pass:
;;;;   1. Marks NZCV dead (#xF) after ADDS/CMP overwritten before any reader,
;;;;      elides the dead NZCV computation/store (*rec-field-dead* > 0, smaller block),
;;;;      and matches a64-step bit-for-bit;
;;;;   2. Keeps NZCV live (0) across flag readers (CSEL, ADCS) while still eliding
;;;;      ADCS's own dead outgoing NZCV when overwritten afterwards;
;;;;   3. Keeps NZCV live (0) before an interpreted fallback instruction (NOP);
;;;;   4. Re-emits exact architectural NZCV if early buffer truncation (*rec-code-limit*)
;;;;      cuts a block before the overwriting flag setter;
;;;;   5. Hands NZCV to a reader right after its writer in the register, not through the state.

(in-package :rec)

(defconstant +org+ #x8000000)

;; Assembled with llvm-mc --triple=aarch64:
(defconstant +adds-w0-w1-1+ #x31000420)  ; adds w0, w1, #1
(defconstant +adds-w2-w3-2+ #x31000862)  ; adds w2, w3, #2
(defconstant +adds-w5-w6-3+ #x31000CC5)  ; adds w5, w6, #3
(defconstant +adds-x0-x1-1+ #xB1000420)  ; adds x0, x1, #1
(defconstant +add-x0-x1-1+  #x91000420)  ; add  x0, x1, #1
(defconstant +adds-x2-x3-2+ #xB1000862)  ; adds x2, x3, #2
(defconstant +cmp-w0-5+     #x7100141F)  ; subs wzr, w0, #5
(defconstant +csel-w4-eq+   #x1A8600A4)  ; csel w4, w5, w6, eq
(defconstant +adcs-w2-3-4+  #x3A040062)  ; adcs w2, w3, w4
(defconstant +subs-x0-x1-x2+ #xEB020020) ; subs x0, x1, x2
(defconstant +cmp-x1-x2+    #xEB02003F)  ; subs xzr, x1, x2
(defconstant +ands-x0-x1-x2+ #xEA020020) ; ands x0, x1, x2
(defconstant +csel-x4-base+ #x9A8600A4)  ; csel x4, x5, x6, <cond>
(defconstant +bcond-12-base+ #x54000060) ; b.<cond> #12
(defconstant +bcond-8-base+ #x54000040)  ; b.<cond> #8
(defconstant +ldr-w7-x1+    #xB9400027)  ; ldr w7, [x1]
(defconstant +str-w8-x9+    #xB9000128)  ; str w8, [x9]
(defconstant +dc-cvau-x9+   #xD50B7B29)  ; dc cvau, x9
(defconstant +ic-ivau-x9+   #xD50B7529)  ; ic ivau, x9
(defconstant +isb+          #xD5033FDF)  ; isb
(defconstant +bne-6c+       #x54000361)  ; b.ne +0x6c (from +0x14 to +0x80)
(defconstant +csel-x4-lt+   #x9A86B0A4)  ; csel x4, x5, x6, lt (reads N and V)
(defconstant +nop+          #xD503201F)  ; nop (unplanned -> interpreter fallback)
(defconstant +brk-0+        #xD4200000)  ; brk #0 (ends block)
(defconstant +svc-0+        #xD4000001)  ; svc #0 (raises SVC, ends block)
(defconstant +bl-plus40+    #x94000010)  ; bl +0x40
(defconstant +bl-minus78+   #x97FFFFE2)  ; bl -0x78 (from +0xFF8 to +0xF80)
(defconstant +ret-x30+      #xD65F03C0)  ; ret
(defconstant +bne-plus12+   #x54000061)  ; b.ne +12

(declaim (type a64 *a* *b*))
(defvar *a* (make-a64))
(defvar *b* (make-a64))

(defun init-cpu (cpu w1 w3 w4 w5 w6)
  (declare (type a64 cpu) (type u64 w1 w3 w4 w5 w6))
  (dotimes (i 32) (setf (aref (a64-x cpu) i) 0))
  (setf (aref (a64-x cpu) 1) w1
        (aref (a64-x cpu) 3) w3
        (aref (a64-x cpu) 4) w4
        (aref (a64-x cpu) 5) w5
        (aref (a64-x cpu) 6) w6
        (a64-nzcv cpu) #xA
        (a64-pc cpu) +org+
        (a64-npc cpu) 0
        (a64-exc cpu) 0)
  nil)

(defun check-run-to-brk (x1 x2 nzcv0)
  "run both interpreter and recompiler to BRK #0 and return 1 on exact state match, 0 on mismatch"
  (declare (type u64 x1 x2) (type u32 nzcv0))
  (init-cpu *a* x1 10 0 111 222)
  (init-cpu *b* x1 10 0 111 222)
  (setf (aref (a64-x *a*) 2) x2 (aref (a64-x *b*) 2) x2
        (a64-nzcv *a*) nzcv0 (a64-nzcv *b*) nzcv0)
  (let ((n (rec-run *b* #xFFFFFFFFFFFFFFFF 100)))
    (declare (type u32 n))
    (dotimes (k n) (a64-step *a*))
    (if (same-p) 1 0)))

(defun same-p ()
  (let ((ok (and (= (a64-pc *a*) (a64-pc *b*))
                 (= (a64-nzcv *a*) (a64-nzcv *b*))
                 (= (a64-exc *a*) (a64-exc *b*)))))
    (dotimes (i 32)
      (unless (= (aref (a64-x *a*) i) (aref (a64-x *b*) i))
        (setq ok nil)))
    ok))

(defun check-run (label w1 w3 w4 w5 w6)
  (declare (type u64 w1 w3 w4 w5 w6) (ignorable label))
  (init-cpu *a* w1 w3 w4 w5 w6)
  (init-cpu *b* w1 w3 w4 w5 w6)
  (let ((n (rec-run-one *b* #xFFFFFFFFFFFFFFFF 100)))
    (declare (type u32 n))
    (dotimes (k n) (a64-step *a*))
    (unless (same-p)
      (host-write-string "DIFFER nzcv=") (host-write-hex (a64-nzcv *a*) 1)
      (host-write-string "/") (host-write-hex (a64-nzcv *b*) 1)
      (host-write-string " x0=") (host-write-hex (aref (a64-x *a*) 0) 8)
      (host-write-string "/") (host-write-hex (aref (a64-x *b*) 0) 8)
      (host-write-string " x2=") (host-write-hex (aref (a64-x *a*) 2) 8)
      (host-write-string "/") (host-write-hex (aref (a64-x *b*) 2) 8)
      (host-newline))
    n))

(define-entry main "main" ()
  (host-wmem-reserve 39)
  ;; 1. Dead ADDS W0 before overwriting ADDS W2: dead[0]=15, dead[1]=0, contract variant taken
  (rec-reset)
  (setq *rec-field-dead* 0 *rec-field-commits* 0 *rec-contract-natives* 0)
  (wmem-write 32 (+ +org+ 0) +adds-w0-w1-1+)
  (wmem-write 32 (+ +org+ 4) +adds-w2-w3-2+)
  (wmem-write 32 (+ +org+ 8) +brk-0+)
  (let ((n (check-run 1 #xFFFFFFFF 5 0 0 0))
        (d0 (aref *rec-dead-fields-at* 0))
        (d1 (aref *rec-dead-fields-at* 1))
        (cn *rec-contract-natives*))
    (declare (type u32 n d0 d1) (type u64 cn))
    (host-write-string "1. dead-adds32: n=") (host-write-udec n)
    (host-write-string " dead=(") (host-write-udec d0) (host-write-string ",") (host-write-udec d1)
    (host-write-string ") contract=") (host-write-udec cn) (host-newline))

  ;; 2. Dead CMP (SUBS WZR, W0, #5) before overwriting CMP: dead[0]=15, extra dead CMP emits zero host bytes
  (rec-reset)
  (setq *rec-field-dead* 0 *rec-contract-natives* 0)
  (wmem-write 32 (+ +org+ 0) +cmp-w0-5+)
  (wmem-write 32 (+ +org+ 4) +cmp-w0-5+)
  (wmem-write 32 (+ +org+ 8) +brk-0+)
  (check-run 2 5 7 0 0 0)
  (let ((two-cmp-bytes *rec-pos*)
        (d0 (aref *rec-dead-fields-at* 0))
        (d1 (aref *rec-dead-fields-at* 1))
        (cn *rec-contract-natives*))
    (declare (type u32 two-cmp-bytes d0 d1) (type u64 cn))
    (rec-reset)
    (wmem-write 32 (+ +org+ 0) +cmp-w0-5+)
    (wmem-write 32 (+ +org+ 4) +cmp-w0-5+)
    (wmem-write 32 (+ +org+ 8) +cmp-w0-5+)
    (wmem-write 32 (+ +org+ 12) +brk-0+)
    (check-run 2 5 7 0 0 0)
    (let ((three-cmp-bytes *rec-pos*))
      (declare (type u32 three-cmp-bytes))
      (host-write-string "2. dead-cmp: dead=(") (host-write-udec d0) (host-write-string ",") (host-write-udec d1)
      (host-write-string ") contract=") (host-write-udec cn)
      (host-write-string " same-size=") (host-write-udec (if (= two-cmp-bytes three-cmp-bytes) 1 0))
      (host-newline)))

  ;; 3. Live NZCV across CSEL: dead[0]=0 (read by CSEL), dead[1]=15 (overwritten by second ADDS)
  (rec-reset)
  (wmem-write 32 (+ +org+ 0) +adds-w0-w1-1+)
  (wmem-write 32 (+ +org+ 4) +csel-w4-eq+)
  (wmem-write 32 (+ +org+ 8) +adds-w2-w3-2+)
  (wmem-write 32 (+ +org+ 12) +brk-0+)
  (check-run 3 #xFFFFFFFF 10 0 111 222)  ; w1+1 = 0 -> Z=1 -> w4=111
  (check-run 3 4 10 0 111 222)           ; w1+1 = 5 -> Z=0 -> w4=222
  (host-write-string "3. csel-reader: dead=(")
  (host-write-udec (aref *rec-dead-fields-at* 0)) (host-write-string ",")
  (host-write-udec (aref *rec-dead-fields-at* 1)) (host-write-string ",")
  (host-write-udec (aref *rec-dead-fields-at* 2)) (host-write-string ")") (host-newline)

  ;; 4. ADCS reads incoming C and writes outgoing NZCV: dead[0]=0, dead[1]=15, dead[2]=0
  (rec-reset)
  (wmem-write 32 (+ +org+ 0) +adds-w0-w1-1+)
  (wmem-write 32 (+ +org+ 4) +adcs-w2-3-4+)
  (wmem-write 32 (+ +org+ 8) +adds-w5-w6-3+)
  (wmem-write 32 (+ +org+ 12) +brk-0+)
  (check-run 4 #xFFFFFFFF 10 20 0 7)     ; C=1 -> w2 = 10 + 20 + 1 = 31
  (check-run 4 5 10 20 0 7)              ; C=0 -> w2 = 10 + 20 + 0 = 30
  (host-write-string "4. adcs-rmw: dead=(")
  (host-write-udec (aref *rec-dead-fields-at* 0)) (host-write-string ",")
  (host-write-udec (aref *rec-dead-fields-at* 1)) (host-write-string ",")
  (host-write-udec (aref *rec-dead-fields-at* 2)) (host-write-string ")") (host-newline)

  ;; 5. Interpreter fallback (NOP) conservatively keeps NZCV live before it: dead[0]=0
  (rec-reset)
  (wmem-write 32 (+ +org+ 0) +adds-w0-w1-1+)
  (wmem-write 32 (+ +org+ 4) +nop+)
  (wmem-write 32 (+ +org+ 8) +adds-w2-w3-2+)
  (wmem-write 32 (+ +org+ 12) +brk-0+)
  (check-run 5 #xFFFFFFFF 5 0 0 0)
  (host-write-string "5. fallback-fence: dead=(")
  (host-write-udec (aref *rec-dead-fields-at* 0)) (host-write-string ",")
  (host-write-udec (aref *rec-dead-fields-at* 1)) (host-write-string ",")
  (host-write-udec (aref *rec-dead-fields-at* 2)) (host-write-string ")") (host-newline)

  ;; 6. Dead shared-subexpr 64-bit ADDS: contract variant emits same size as non-flag ADD
  (rec-reset)
  (setq *rec-field-dead* 0 *rec-contract-natives* 0)
  (wmem-write 32 (+ +org+ 0) +adds-x0-x1-1+)
  (wmem-write 32 (+ +org+ 4) +adds-x2-x3-2+)
  (wmem-write 32 (+ +org+ 8) +brk-0+)
  (check-run 6 #xFFFFFFFFFFFFFFFF 9 0 0 0)
  (let ((adds-bytes *rec-pos*)
        (d0 (aref *rec-dead-fields-at* 0))
        (d1 (aref *rec-dead-fields-at* 1))
        (cn *rec-contract-natives*))
    (declare (type u32 adds-bytes d0 d1) (type u64 cn))
    (rec-reset)
    (wmem-write 32 (+ +org+ 0) +add-x0-x1-1+)
    (wmem-write 32 (+ +org+ 4) +adds-x2-x3-2+)
    (wmem-write 32 (+ +org+ 8) +brk-0+)
    (check-run 6 #xFFFFFFFFFFFFFFFF 9 0 0 0)
    (let ((add-bytes *rec-pos*))
      (declare (type u32 add-bytes))
      (host-write-string "6. dead-adds64: dead=(")
      (host-write-udec d0) (host-write-string ",")
      (host-write-udec d1)
      (host-write-string ") contract=") (host-write-udec cn)
      (host-write-string " same-size=") (host-write-udec (if (= adds-bytes add-bytes) 1 0))
      (host-newline)))

  ;; 7. Early buffer truncation forces retry with all flags live: exact NZCV at truncated exit
  (rec-reset)
  (wmem-write 32 (+ +org+ 0) +adds-w0-w1-1+)
  (wmem-write 32 (+ +org+ 4) +adds-w2-w3-2+)
  (wmem-write 32 (+ +org+ 8) +brk-0+)
  (let ((saved-limit *rec-code-limit*))
    (declare (type u32 saved-limit))
    ;; Tight limit forces (not (rec-room-p)) after instruction 0 while leaving room for 1 insn + exit
    (setq *rec-code-limit* (+ +rec-insn-max-bytes+ (* 15 36)))
    (let ((n (check-run 7 #xFFFFFFFF 5 0 0 0)))
      (declare (type u32 n))
      (setq *rec-code-limit* saved-limit)
      (host-write-string "7. trunc-retry: n=") (host-write-udec n)
      (host-write-string " dead0=") (host-write-udec (aref *rec-dead-fields-at* 0)) (host-newline)))

  ;; 8. Backward probe notes memory ops even with *rec-counting*=0 (FastMem fault safety)
  (setq *rec-noted-mem* 0 *rec-counting* 0)
  (rec-native +ldr-w7-x1+ nil)
  (let ((mem-ldr *rec-noted-mem*))
    (declare (type u8 mem-ldr))
    (setq *rec-noted-mem* 0)
    (rec-native +adds-w0-w1-1+ nil)
    (let ((mem-add *rec-noted-mem*))
      (declare (type u8 mem-add))
      (setq *rec-counting* 1)
      (host-write-string "8. mem-probe: ldr=") (host-write-udec mem-ldr)
      (host-write-string " add=") (host-write-udec mem-add) (host-newline)))

  ;; 9. A reader right after the compare takes NZCV from the register it was stored from: CMP; CSEL is smaller than
  ;; CSEL; CMP, which loads NZCV
  (rec-reset)
  (wmem-write 32 (+ +org+ 0) +cmp-w0-5+)
  (wmem-write 32 (+ +org+ 4) +csel-w4-eq+)
  (wmem-write 32 (+ +org+ 8) +brk-0+)
  (check-run 9 0 0 0 111 222)
  (let ((after *rec-pos*))
    (declare (type u32 after))
    (rec-reset)
    (wmem-write 32 (+ +org+ 0) +csel-w4-eq+)
    (wmem-write 32 (+ +org+ 4) +cmp-w0-5+)
    (wmem-write 32 (+ +org+ 8) +brk-0+)
    (check-run 9 0 0 0 111 222)
    (host-write-string "9. forwarded: smaller=") (host-write-udec (if (< after *rec-pos*) 1 0)) (host-newline))

  ;; 10. Per-bit liveness for SUBS X0, X1, X2; CSEL X4, X5, X6, <cond>; ADDS X2, X3, #2 across all 16 conditions:
  ;; exact dead mask per condition, strictly smaller code when partial bits are dead, 0 mismatches vs a64-step
  (let ((bad 0) (mask-bad 0) (al-bytes 0) (eq-bytes 0) (gt-bytes 0))
    (declare (type u32 bad mask-bad al-bytes eq-bytes gt-bytes))
    (dotimes (c 16)
      (rec-reset)
      (wmem-write 32 (+ +org+ 0) +subs-x0-x1-x2+)
      (wmem-write 32 (+ +org+ 4) (logior +csel-x4-base+ (ash c 12)))
      (wmem-write 32 (+ +org+ 8) +adds-x2-x3-2+)
      (wmem-write 32 (+ +org+ 12) +brk-0+)
      (let ((want (case (ash c -1) (0 11) (1 13) (2 7) (3 14) (4 9) (5 6) (6 2) (t 15))))
        (declare (type u32 want))
        (dotimes (p 7)
          (let ((a (case p (0 0) (1 0) (2 1) (3 5) (4 #x8000000000000000) (5 #x7FFFFFFFFFFFFFFF) (t #xFFFFFFFFFFFFFFFF)))
                (b (case p (0 0) (1 1) (2 0) (3 5) (4 1) (5 #xFFFFFFFFFFFFFFFF) (t #xFFFFFFFFFFFFFFFF))))
            (declare (type u64 a b))
            (when (= (check-run-to-brk a b #xF) 0) (setq bad (+ bad 1)))))
        (unless (= (aref *rec-dead-fields-at* 0) want) (setq mask-bad (+ mask-bad 1)))
        (when (= c 0) (setq eq-bytes *rec-pos*))
        (when (= c 12) (setq gt-bytes *rec-pos*))
        (when (= c 14) (setq al-bytes *rec-pos*))))
    (host-write-string "10. all-cond-csel: bad=") (host-write-udec bad)
    (host-write-string " mask-bad=") (host-write-udec mask-bad)
    (host-write-string " smaller=") (host-write-udec (if (and (< al-bytes eq-bytes) (< eq-bytes gt-bytes)) 1 0)) (host-newline))

  ;; 11. ANDS clears C/V to 0: when only C is live (CSEL CS, dead=13), both N and Z terms are dead,
  ;; yet NZCV must still be stored as 0 so C=0 (not stale incoming C=1)
  (let ((bad 0))
    (declare (type u32 bad))
    (rec-reset)
    (wmem-write 32 (+ +org+ 0) +ands-x0-x1-x2+)
    (wmem-write 32 (+ +org+ 4) (logior +csel-x4-base+ (ash 2 12)))  ; CSEL CS (reads C only)
    (wmem-write 32 (+ +org+ 8) +adds-x2-x3-2+)
    (wmem-write 32 (+ +org+ 12) +brk-0+)
    (when (= (check-run-to-brk #xFF #x0F #xF) 0) (setq bad (+ bad 1)))
    (when (= (check-run-to-brk #xFF #x00 #xF) 0) (setq bad (+ bad 1)))
    (host-write-string "11. ands-zero-live: dead0=") (host-write-udec (aref *rec-dead-fields-at* 0))
    (host-write-string " bad=") (host-write-udec bad) (host-newline))

  ;; 12. Same-page direct-exit per-bit liveness for non-adjacent CMP X1, X2; ADD X0, X1, #1; B.<cond> +12
  ;; across all 16 conditions when both successors overwrite NZCV before reading: exact dead mask,
  ;; strictly smaller block, 0 mismatches vs a64-step (adjacent CMP; B.<cond> fuses in rec_a64flagbranch).
  (let ((bad 0) (mask-bad 0) (eq-dead 0) (cs-dead 0) (eq-live 0))
    (declare (type u32 bad mask-bad eq-dead cs-dead eq-live))
    ;; Baseline: fallthrough has B.LT (reads NZCV) -> exit live
    (rec-reset)
    (wmem-write 32 (+ +org+ 0) +cmp-x1-x2+)
    (wmem-write 32 (+ +org+ 4) +add-x0-x1-1+)
    (wmem-write 32 (+ +org+ 8) (logior +bcond-12-base+ 0))  ; b.eq +20
    (wmem-write 32 (+ +org+ 12) (logior +bcond-8-base+ 11)) ; b.lt +20 (reads N, V)
    (wmem-write 32 (+ +org+ 16) +brk-0+)
    (wmem-write 32 (+ +org+ 20) +adds-x2-x3-2+)
    (wmem-write 32 (+ +org+ 24) +brk-0+)
    (rec-lookup +org+)
    (setq eq-live *rec-pos*)
    (let ((live-d0 (aref *rec-dead-fields-at* 0))
          (rbad 0))
      (declare (type u32 live-d0 rbad))
      (dotimes (p 6)
        (let ((a (case p (0 0) (1 5) (2 4) (3 6) (4 #x8000000000000000) (t #x7FFFFFFFFFFFFFFF)))
              (b (case p (0 0) (1 5) (2 5) (3 5) (4 1) (t #xFFFFFFFFFFFFFFFF))))
          (declare (type u64 a b))
          (when (= (check-run-to-brk a b #xA) 0) (setq rbad (+ rbad 1)))))
      (host-write-string "12. bcond-succ-reads: dead0=") (host-write-udec live-d0)
      (host-write-string " bad=") (host-write-udec rbad) (host-newline))
    ;; Both successors kill NZCV immediately (+12: ADDS; BRK, +20: ADDS; BRK)
    (dotimes (c 16)
      (rec-reset)
      (wmem-write 32 (+ +org+ 0) +cmp-x1-x2+)
      (wmem-write 32 (+ +org+ 4) +add-x0-x1-1+)
      (wmem-write 32 (+ +org+ 8) (logior +bcond-12-base+ c))  ; b.<c> -> +20
      (wmem-write 32 (+ +org+ 12) +adds-x2-x3-2+)
      (wmem-write 32 (+ +org+ 16) +brk-0+)
      (wmem-write 32 (+ +org+ 20) +adds-w5-w6-3+)
      (wmem-write 32 (+ +org+ 24) +brk-0+)
      (rec-lookup +org+)
      (let ((want (case (ash c -1) (0 11) (1 13) (2 7) (3 14) (4 9) (5 6) (6 2) (t 15))))
        (declare (type u32 want))
        (unless (= (aref *rec-dead-fields-at* 0) want) (setq mask-bad (+ mask-bad 1)))
        (when (= c 0) (setq eq-dead *rec-pos*))
        (when (= c 2) (setq cs-dead *rec-pos*))
        (dotimes (p 6)
          (let ((a (case p (0 0) (1 5) (2 4) (3 6) (4 #x8000000000000000) (t #x7FFFFFFFFFFFFFFF)))
                (b (case p (0 0) (1 5) (2 5) (3 5) (4 1) (t #xFFFFFFFFFFFFFFFF))))
            (declare (type u64 a b))
            (when (= (check-run-to-brk a b #xA) 0) (setq bad (+ bad 1)))))))
    (host-write-string "13. bcond-succ-dead: bad=") (host-write-udec bad)
    (host-write-string " mask-bad=") (host-write-udec mask-bad)
    (host-write-string " eq-smaller=") (host-write-udec (if (< eq-dead eq-live) 1 0))
    (host-write-string " cs-smaller=") (host-write-udec (if (< cs-dead eq-dead) 1 0))
    (host-newline))

  ;; 14. Multi-slot tracking + :stale-at-fault metadata (general pass ready for CR+FPSCR+XER guests)
  (let ((ok 1))
    (declare (type u32 ok))
    (rec-track-clear)
    (rec-track-add #x100 #xF 0)
    (rec-track-add #x104 #x9A07F000 #x7F000)
    (unless (and (= *rec-track-n* 2) (rec-track-p #x100) (rec-track-p #x104) (not (rec-track-p #x108)))
      (setq ok 0))
    (rec-noted-clear)
    (rec-note-field-write #x100 #xC)
    (rec-note-slot-read-mask #x100 #x3)
    (rec-note-field-write #x104 #x7F000)
    (rec-note-slot-read-mask #x104 #x80000000)
    (unless (and (= (aref *rec-noted-writes-v* 0) #xC) (= (aref *rec-noted-read-v* 0) #x3)
                 (= (aref *rec-noted-writes-v* 1) #x7F000) (= (aref *rec-noted-read-v* 1) #x80000000)
                 (= (aref *rec-track-stales* 0) 0) (= (aref *rec-track-stales* 1) #x7F000))
      (setq ok 0))
    (setf (aref *rec-dead-fields-v* 0) #xB (aref *rec-dead-fields-v* 1) #x7F000)
    (unless (and (rec-field-dead-p #x100 #x9) (not (rec-field-dead-p #x100 #x4))
                 (rec-field-dead-p #x104 #x7F000) (not (rec-field-dead-p #x104 #x80000000)))
      (setq ok 0))
    (rec-track-clear)
    (host-write-string "14. multi-slot-track: ok=") (host-write-udec ok) (host-newline))

  ;; 15. Successor scan isolation: killed[s] uses *rec-fields-killed-v* (never *rec-dead-fields-v*),
  ;; and a wide NEON successor (ADD V0.4S, V1.4S, V2.4S = #x4EA28420) never leaks *rec-wide* or *rec-two-ways*.
  (let ((bad 0) (wide-leak 0) (tw-leak 0) (dead0 0))
    (declare (type u32 bad wide-leak tw-leak dead0))
    (rec-reset)
    (wmem-write 32 (+ +org+ 0) +cmp-x1-x2+)
    (wmem-write 32 (+ +org+ 4) (logior +bcond-12-base+ 0))  ; b.eq +16
    (wmem-write 32 (+ +org+ 8) +adds-x2-x3-2+)
    (wmem-write 32 (+ +org+ 12) +brk-0+)
    (wmem-write 32 (+ +org+ 16) #x4EA28420)                ; add v0.4s, v1.4s, v2.4s (sets *rec-wide*=1)
    (wmem-write 32 (+ +org+ 20) +adds-w5-w6-3+)
    (wmem-write 32 (+ +org+ 24) +brk-0+)
    (rec-lookup +org+)
    (setq dead0 (aref *rec-dead-fields-at* 0)
          wide-leak *rec-wide*
          tw-leak *rec-two-ways*)
    (dotimes (p 4)
      (let ((a (case p (0 0) (1 5) (2 4) (t 6)))
            (b (case p (0 0) (1 5) (2 5) (t 5))))
        (declare (type u64 a b))
        (when (= (check-run-to-brk a b #xA) 0) (setq bad (+ bad 1)))))
    (host-write-string "15. succ-isolation: dead0=") (host-write-udec dead0)
    (host-write-string " wide=") (host-write-udec wide-leak)
    (host-write-string " tw=") (host-write-udec tw-leak)
    (host-write-string " bad=") (host-write-udec bad) (host-newline))

  ;; 16. FastMem partial :stale-at-fault narrowing + re-probe in rec-fields-backward:
  ;; [LDR X1, [X2]; ADDS X2, X3, #2] with mask=#xF, stale=#x3 and fm-active=1 narrows dead[0] to #x3
  ;; and keeps non-stale bits (#xC) live-in while stale bits (#x3) remain dead before the faulting load.
  (let ((ok 1))
    (declare (type u32 ok))
    (rec-track-clear)
    (rec-track-add (slot-offset isa.a64::a64 isa.a64::nzcv) #xF #x3)
    (setf (aref *rec-fl-pcs* 0) +org+
          (aref *rec-fl-words* 0) +ldr-w7-x1+
          (aref *rec-fl-skip* 0) 0
          (aref *rec-fl-pcs* 1) (+ +org+ 4)
          (aref *rec-fl-words* 1) +adds-x2-x3-2+
          (aref *rec-fl-skip* 1) 0
          (aref *rec-fields-exit-live* 0) #xF)
    (rec-fields-backward 2 #xF 1)
    (unless (and (= (aref *rec-dead-fields-at* 0) #x3)
                 (= (aref *rec-dead-fields-at* 1) 0)
                 (= *rec-fields-live-in* #xC))
      (setq ok 0))
    (rec-track-clear)
    (host-write-string "16. stale-fm-narrow: ok=") (host-write-udec ok) (host-newline))

  ;; 17. Two-slot FastMem narrowing must re-probe even when the narrowing slot has stale=0
  ;; (its dropped contract's full variant can read another slot whose bits are :stale-at-fault).
  (let ((ok 1))
    (declare (type u32 ok))
    (rec-track-clear)
    (rec-track-add (slot-offset isa.a64::a64 isa.a64::nzcv) #xF 0)
    (rec-track-add #x104 #xF #xF)
    (setf (aref *rec-fl-pcs* 0) +org+
          (aref *rec-fl-words* 0) +ldr-w7-x1+
          (aref *rec-fl-skip* 0) 0
          (aref *rec-fields-exit-live* 0) 0
          (aref *rec-fields-exit-live* 1) 0)
    (rec-fields-backward 1 0 1)
    (unless (and (= *rec-dead-fields* 0)
                 (= (aref *rec-dead-fields-v* 0) 0)
                 (= (aref *rec-dead-fields-v* 1) #xF)
                 (= (aref *rec-dead-fields-at-v* 0) 0)
                 (= (aref *rec-dead-fields-at-v* +rec-max-insns+) #xF)
                 (= (aref *rec-fields-live-in-v* 0) #xF)
                 (= (aref *rec-fields-live-in-v* 1) 0))
      (setq ok 0))
    (rec-dead-clear)
    (rec-track-clear)
    (host-write-string "17. two-slot-fm-reprobe: ok=") (host-write-udec ok) (host-newline))

  ;; 18. Mid-block SMC rewriting a same-page successor on another cache line (+0x80) from ADDS (kills NZCV)
  ;; to CSEL LT (reads N, V): (a) cmp; str [S]; dc; ic ivau [S]; isb; b.ne S keeps NZCV live before ic ivau
  ;; (dead0=0), and (b) str [S]; dc; ic ivau [S]; isb; cmp; b.ne S initially elides N/C/V (dead4=11) then
  ;; ic ivau hits *rec-tr-span*, exits the stale block before stale cmp runs, drops it, and re-translates.
  (let ((bad-a 0) (bad-b 0) (dead-a 0) (dead-b 0) (gone-a 0) (gone-b 0))
    (declare (type u32 bad-a bad-b dead-a dead-b) (type u64 gone-a gone-b))
    ;; (a) cmp before ic ivau
    (dotimes (p 4)
      (let ((a (case p (0 0) (1 1) (2 #x8000000000000000) (t 5)))
            (b (case p (0 1) (1 0) (2 1) (t 5))))
        (declare (type u64 a b))
        (rec-reset)
        (setq *rec-stale* 0 *rec-gone-all* 0 *rec-gone-n* 0)
        (wmem-write 32 (+ +org+ #x00) +cmp-x1-x2+)
        (wmem-write 32 (+ +org+ #x04) +str-w8-x9+)
        (wmem-write 32 (+ +org+ #x08) +dc-cvau-x9+)
        (wmem-write 32 (+ +org+ #x0C) +ic-ivau-x9+)
        (wmem-write 32 (+ +org+ #x10) +isb+)
        (wmem-write 32 (+ +org+ #x14) +bne-6c+)
        (wmem-write 32 (+ +org+ #x18) +adds-x2-x3-2+)
        (wmem-write 32 (+ +org+ #x1C) +brk-0+)
        (wmem-write 32 (+ +org+ #x80) +adds-x2-x3-2+)
        (wmem-write 32 (+ +org+ #x84) +brk-0+)
        (rec-lookup +org+)
        (when (= p 0) (setq dead-a (aref *rec-dead-fields-at* 0)))
        (let ((g0 *rec-lines-gone*))
          (declare (type u64 g0))
          (init-cpu *b* a 10 0 111 222)
          (setf (aref (a64-x *b*) 2) b (aref (a64-x *b*) 8) +csel-x4-lt+ (aref (a64-x *b*) 9) (+ +org+ #x80)
                (isa.a64::a64-code-gone *b*) 0)
          (let ((n (rec-run *b* #xFFFFFFFFFFFFFFFF 100)))
            (declare (type u32 n))
            (setq gone-a (+ gone-a (- *rec-lines-gone* g0)))
            (wmem-write 32 (+ +org+ #x80) +adds-x2-x3-2+)
            (init-cpu *a* a 10 0 111 222)
            (setf (aref (a64-x *a*) 2) b (aref (a64-x *a*) 8) +csel-x4-lt+ (aref (a64-x *a*) 9) (+ +org+ #x80)
                  (isa.a64::a64-code-gone *a*) 0)
            (dotimes (k n) (a64-step *a*))
            (unless (same-p) (setq bad-a (+ bad-a 1)))))))
    ;; (b) cmp after ic ivau
    (dotimes (p 4)
      (let ((a (case p (0 0) (1 1) (2 #x8000000000000000) (t 5)))
            (b (case p (0 1) (1 0) (2 1) (t 5))))
        (declare (type u64 a b))
        (rec-reset)
        (setq *rec-stale* 0 *rec-gone-all* 0 *rec-gone-n* 0)
        (wmem-write 32 (+ +org+ #x00) +str-w8-x9+)
        (wmem-write 32 (+ +org+ #x04) +dc-cvau-x9+)
        (wmem-write 32 (+ +org+ #x08) +ic-ivau-x9+)
        (wmem-write 32 (+ +org+ #x0C) +isb+)
        (wmem-write 32 (+ +org+ #x10) +cmp-x1-x2+)
        (wmem-write 32 (+ +org+ #x14) +bne-6c+)
        (wmem-write 32 (+ +org+ #x18) +adds-x2-x3-2+)
        (wmem-write 32 (+ +org+ #x1C) +brk-0+)
        (wmem-write 32 (+ +org+ #x80) +adds-x2-x3-2+)
        (wmem-write 32 (+ +org+ #x84) +brk-0+)
        (rec-lookup +org+)
        (when (= p 0) (setq dead-b (aref *rec-dead-fields-at* 4)))
        (let ((g0 *rec-lines-gone*))
          (declare (type u64 g0))
          (init-cpu *b* a 10 0 111 222)
          (setf (aref (a64-x *b*) 2) b (aref (a64-x *b*) 8) +csel-x4-lt+ (aref (a64-x *b*) 9) (+ +org+ #x80)
                (isa.a64::a64-code-gone *b*) 0)
          (let ((n (rec-run *b* #xFFFFFFFFFFFFFFFF 100)))
            (declare (type u32 n))
            (setq gone-b (+ gone-b (- *rec-lines-gone* g0)))
            (wmem-write 32 (+ +org+ #x80) +adds-x2-x3-2+)
            (init-cpu *a* a 10 0 111 222)
            (setf (aref (a64-x *a*) 2) b (aref (a64-x *a*) 8) +csel-x4-lt+ (aref (a64-x *a*) 9) (+ +org+ #x80)
                  (isa.a64::a64-code-gone *a*) 0)
            (dotimes (k n) (a64-step *a*))
            (unless (same-p) (setq bad-b (+ bad-b 1)))))))
    (host-write-string "18. smc-midblock: dead-a=") (host-write-udec dead-a)
    (host-write-string " bad-a=") (host-write-udec bad-a)
    (host-write-string " gone-a=") (host-write-udec (if (> gone-a 0) 1 0))
    (host-write-string " dead-b=") (host-write-udec dead-b)
    (host-write-string " bad-b=") (host-write-udec bad-b)
    (host-write-string " gone-b=") (host-write-udec (if (> gone-b 0) 1 0))
    (host-newline))

  ;; 19. Inlined same-page leaf call (tk=2: BL leaf .. RET) writing live NZCV via CMP X1, X2, followed by:
  ;;     (a) SVC #0 (leaves block with live NZCV), and
  ;;     (b) 4 KiB page boundary (+0xFF8 BL leaf; +0xFFC ADD) -> next page (+0x1000) B.NE + CSEL LT.
  (let ((bad-svc 0) (bad-page 0) (dead-svc 0) (dead-page 0))
    (declare (type u32 bad-svc bad-page dead-svc dead-page))
    ;; (a) BL +0x40; SVC #0; leaf at +0x40: CMP X1, X2; RET
    (rec-reset)
    (wmem-write 32 (+ +org+ #x00) +bl-plus40+)
    (wmem-write 32 (+ +org+ #x04) +svc-0+)
    (wmem-write 32 (+ +org+ #x40) +cmp-x1-x2+)
    (wmem-write 32 (+ +org+ #x44) +ret-x30+)
    (rec-lookup +org+)
    (setq dead-svc (aref *rec-dead-fields-at* 1))
    (dotimes (p 4)
      (let ((a (case p (0 0) (1 1) (2 #x8000000000000000) (t 5)))
            (b (case p (0 0) (1 0) (2 1) (t 5))))
        (declare (type u64 a b))
        (when (= (check-run-to-brk a b #xA) 0) (setq bad-svc (+ bad-svc 1)))))
    ;; (b) BL leaf at +0xFF8 (leaf at +0xF80: CMP X1, X2; RET), ADD at +0xFFC, page cross to +0x1000: B.NE +8; ADD; BRK; CSEL LT; BRK
    (rec-reset)
    (let ((start (+ +org+ #xFF8)))
      (declare (type u64 start))
      (wmem-write 32 (+ +org+ #xF80) +cmp-x1-x2+)
      (wmem-write 32 (+ +org+ #xF84) +ret-x30+)
      (wmem-write 32 (+ +org+ #xFF8) +bl-minus78+)
      (wmem-write 32 (+ +org+ #xFFC) +add-x0-x1-1+)
      (wmem-write 32 (+ +org+ #x1000) +bne-plus12+)
      (wmem-write 32 (+ +org+ #x1004) +add-x0-x1-1+)
      (wmem-write 32 (+ +org+ #x1008) +brk-0+)
      (wmem-write 32 (+ +org+ #x100C) +csel-x4-lt+)
      (wmem-write 32 (+ +org+ #x1010) +brk-0+)
      (rec-lookup start)
      (setq dead-page (aref *rec-dead-fields-at* 1))
      (dotimes (p 4)
        (let ((a (case p (0 0) (1 1) (2 #x8000000000000000) (t 5)))
              (b (case p (0 0) (1 0) (2 1) (t 5))))
          (declare (type u64 a b))
          (init-cpu *a* a 10 0 111 222)
          (init-cpu *b* a 10 0 111 222)
          (setf (aref (a64-x *a*) 2) b (aref (a64-x *b*) 2) b
                (a64-pc *a*) start (a64-pc *b*) start)
          (let ((n (rec-run *b* #xFFFFFFFFFFFFFFFF 100)))
            (declare (type u32 n))
            (dotimes (k n) (a64-step *a*))
            (unless (same-p) (setq bad-page (+ bad-page 1)))))))
    (let ((bad-max 0) (dead-max 0))
      (declare (type u32 bad-max dead-max))
      ;; (c) 61x ADD + BL leaf .. RET hitting +rec-max-insns+ (64): directly exercises Pass-1 tk=2
      ;;     stale *rec-exit-ntargets* (= leaf) clearing & invariant, with next block reading NZCV via CSEL LT!
      (rec-reset)
      (dotimes (k 61) (wmem-write 32 (+ +org+ (* 4 k)) +add-x0-x1-1+))
      ;; +0xF4 (insn 61): BL +0x40 -> +0x134 (leaf: CMP X1, X2; RET); +0xF8 (nxt): CSEL X4, X5, X6, LT; BRK #0
      (wmem-write 32 (+ +org+ #xF4) +bl-plus40+)
      (wmem-write 32 (+ +org+ #xF8) +csel-x4-lt+)
      (wmem-write 32 (+ +org+ #xFC) +brk-0+)
      (wmem-write 32 (+ +org+ #x134) +cmp-x1-x2+)
      (wmem-write 32 (+ +org+ #x138) +ret-x30+)
      (rec-lookup +org+)
      ;; CSEL LT reads N (bit 3) and V (bit 0); Z (bit 2) and C (bit 1) may be dead (mask 6), never 15!
      (setq dead-max (aref *rec-dead-fields-at* 62))
      (dotimes (p 4)
        (let ((a (case p (0 0) (1 1) (2 #x8000000000000000) (t 5)))
              (b (case p (0 0) (1 0) (2 1) (t 5))))
          (declare (type u64 a b))
          (when (= (check-run-to-brk a b #xA) 0) (setq bad-max (+ bad-max 1)))))
      (host-write-string "19. tk2-exit-clear: dead-svc=") (host-write-udec dead-svc)
      (host-write-string " bad-svc=") (host-write-udec bad-svc)
      (host-write-string " dead-page=") (host-write-udec dead-page)
      (host-write-string " bad-page=") (host-write-udec bad-page)
      (host-write-string " dead-max=") (host-write-udec dead-max)
      (host-write-string " bad-max=") (host-write-udec bad-max) (host-newline)))
  0)

#-ctil (main)
