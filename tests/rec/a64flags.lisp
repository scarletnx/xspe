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
(defconstant +ldr-w7-x1+    #xB9400027)  ; ldr w7, [x1]
(defconstant +nop+          #xD503201F)  ; nop (unplanned -> interpreter fallback)
(defconstant +brk-0+        #xD4200000)  ; brk #0 (ends block)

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
  0)

#-ctil (main)
