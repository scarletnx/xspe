;;;; ppcflags.lisp - PowerPC backward flag liveness (CR, FPSCR FR/FI/FPRF :stale-at-fault, XER.CA) tests (#6632).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies DEFINE-REC-GUEST's multi-slot backward liveness and dead-field elision on PowerPC (PPU):
;;;;   1. Multi-slot tracking registers CR (#xFFFFFFFF, stale 0), FPSCR (#x7F000, stale #x7F000),
;;;;      XER.CA (#x20000000, stale 0) with fault-map active (rec-fm-active-p = 1);
;;;;   2. Dead CR0 on add./andi./rlwinm. overwritten before any reader (smaller code, 0 mismatches vs ppu-step);
;;;;   3. Dead CR0..CR7 across cmpw/cmpwi (independent fields stay dead across other CR fields; dead cmp emits 0 bytes);
;;;;   4. CR readers (bc single-bit read drops dead XER.SO, crand reads exact bits, mfcr forces all CR live);
;;;;   5. Same-page direct-exit liveness for cmpw + beq when both successors kill CR0;
;;;;   6. Dead FPSCR FR/FI/FPRF (#x7F000) across fadds -> fmuls (smaller code, sticky bits XX/FX/OX/UX/VX* preserved);
;;;;   7. :stale-at-fault across faulting memory op (lwz): FPSCR FR/FI/FPRF stay dead across lwz while CR and XER.CA are forced live;
;;;;   8. FPSCR readers (mffs, mcrfs) force FR/FI/FPRF live; fctiwz kills FR/FI while keeping FPRF live;
;;;;   9. Dead XER.CA across addic/addic./subfic/addc/subfc/srawi -> addic (smaller code, XER.SO/OV/COUNT preserved);
;;;;  10. Live XER.CA across adde/subfe/addze/addme/subfze/subfme and mfxer (while mflr and cmpw do not read XER.CA);
;;;;  11. Simultaneous CR + FPSCR + XER.CA multi-slot dead-field elision in one block;
;;;;  12. Trap fence (twi) and early buffer truncation retry (*rec-code-limit*) preserve exact architectural state.

(in-package :rec)

(defun lv2-syscall (cpu) (declare (type ppu cpu) (ignore cpu)) nil)
(defun hle-trap (cpu index) (declare (type ppu cpu) (ignore index)) (setf (ppu-npc cpu) (ppu-lr cpu)))

(defconstant +org+  #x10000)
(defconstant +stop+ #x20000)
(defconstant +data+ #x40000)

(defconstant +cr-slot+    0)
(defconstant +fpscr-slot+ 1)
(defconstant +xer-slot+   2)

(declaim (type ppu *pa* *pb*))
(defvar *pa* (make-ppu))
(defvar *pb* (make-ppu))

(defun ppc-init (cpu r3 r4 r5 r6 r7 r8 r9 cr xer fpscr f1 f2 f3)
  (declare (type ppu cpu) (type u64 r3 r4 r5 r6 r7 r8 r9 xer f1 f2 f3) (type u32 cr fpscr))
  (dotimes (i 32)
    (setf (aref (ppu-gpr cpu) i) 0
          (aref (ppu-fpr cpu) i) 0))
  (setf (aref (ppu-gpr cpu) 3) r3
        (aref (ppu-gpr cpu) 4) r4
        (aref (ppu-gpr cpu) 5) r5
        (aref (ppu-gpr cpu) 6) r6
        (aref (ppu-gpr cpu) 7) r7
        (aref (ppu-gpr cpu) 8) r8
        (aref (ppu-gpr cpu) 9) r9
        (aref (ppu-gpr cpu) 31) +data+
        (aref (ppu-fpr cpu) 1) f1
        (aref (ppu-fpr cpu) 2) f2
        (aref (ppu-fpr cpu) 3) f3
        (ppu-cr cpu) cr
        (ppu-xer cpu) xer
        (ppu-fpscr cpu) fpscr
        (ppu-lr cpu) +stop+
        (ppu-ctr cpu) 7
        (ppu-pc cpu) +org+
        (ppu-npc cpu) (+ +org+ 4)
        (ppu-exc cpu) 0)
  nil)

(defun ppc-same-p ()
  (let ((ok (and (= (ppu-pc *pa*) (ppu-pc *pb*))
                 (= (ppu-cr *pa*) (ppu-cr *pb*))
                 (= (ppu-xer *pa*) (ppu-xer *pb*))
                 (= (ppu-fpscr *pa*) (ppu-fpscr *pb*))
                 (= (ppu-lr *pa*) (ppu-lr *pb*))
                 (= (ppu-ctr *pa*) (ppu-ctr *pb*))
                 (= (ppu-exc *pa*) (ppu-exc *pb*)))))
    (dotimes (i 32)
      (unless (and (= (aref (ppu-gpr *pa*) i) (aref (ppu-gpr *pb*) i))
                   (= (aref (ppu-fpr *pa*) i) (aref (ppu-fpr *pb*) i)))
        (setq ok nil)))
    ok))

(defun ppc-check (r3 r4 r5 r6 r7 r8 r9 cr xer fpscr f1 f2 f3)
  "run both interpreter and recompiler to +STOP+ (or exception) -> 1 on exact state match, 0 on mismatch"
  (declare (type u64 r3 r4 r5 r6 r7 r8 r9 xer f1 f2 f3) (type u32 cr fpscr))
  (ppc-init *pa* r3 r4 r5 r6 r7 r8 r9 cr xer fpscr f1 f2 f3)
  (ppc-init *pb* r3 r4 r5 r6 r7 r8 r9 cr xer fpscr f1 f2 f3)
  (let ((nb (rec-run *pb* +stop+ 200))
        (na (ppu-run *pa* +stop+ 200)))
    (declare (type u32 na nb))
    (unless (and (= na nb) (ppc-same-p))
      (host-write-string "DIFFER n=") (host-write-udec na) (host-write-string "/") (host-write-udec nb)
      (host-write-string " cr=") (host-write-hex (ppu-cr *pa*) 8) (host-write-string "/") (host-write-hex (ppu-cr *pb*) 8)
      (host-write-string " xer=") (host-write-hex (ppu-xer *pa*) 16) (host-write-string "/") (host-write-hex (ppu-xer *pb*) 16)
      (host-write-string " fpscr=") (host-write-hex (ppu-fpscr *pa*) 8) (host-write-string "/") (host-write-hex (ppu-fpscr *pb*) 8)
      (host-write-string " pc=") (host-write-hex (ppu-pc *pa*) 8) (host-write-string "/") (host-write-hex (ppu-pc *pb*) 8)
      (host-write-string " exc=") (host-write-udec (ppu-exc *pa*)) (host-write-string "/") (host-write-udec (ppu-exc *pb*))
      (host-newline)
      (return-from ppc-check 0))
    1))

(defun ppc-check-one (r3 r4 r5 r6 r7 r8 r9 cr xer fpscr f1 f2 f3)
  "run one recompiled block and same step count in interpreter -> 1 on exact match, 0 on mismatch"
  (declare (type u64 r3 r4 r5 r6 r7 r8 r9 xer f1 f2 f3) (type u32 cr fpscr))
  (ppc-init *pa* r3 r4 r5 r6 r7 r8 r9 cr xer fpscr f1 f2 f3)
  (ppc-init *pb* r3 r4 r5 r6 r7 r8 r9 cr xer fpscr f1 f2 f3)
  (let ((n (rec-run-one *pb* +stop+ 200)))
    (declare (type u32 n))
    (dotimes (k n) (ppu-step *pa*))
    (if (ppc-same-p) 1 0)))

(defun dead-at (slot i)
  (declare (type u32 slot i))
  (aref *rec-dead-fields-at-v* (+ (* slot +rec-max-insns+) i)))

(defmacro load-prog-at (base &rest program)
  (let ((words (ppu-assemble program (eval base))))
    `(progn
       ,@(loop for w in words for k from 0
               collect `(mem-write 32 (+ ,base ,(* 4 k)) ,w)))))

(defmacro load-prog (&rest program)
  `(progn
     (rec-reset)
     (load-prog-at +org+ ,@program)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *has-fp-plans*
    (and (rest (assoc 'isa.ppc::fadds isel::*ppcflags-plans*))
         (rest (assoc 'isa.ppc::fmuls isel::*ppcflags-plans*))
         (rest (assoc 'isa.ppc::fctiwz isel::*ppcflags-plans*))
         t)))

(defmacro has-fp-plans () (if *has-fp-plans* 1 0))

(define-entry main "main" ()
  (mem-write 32 +data+ #x12345678)
  (mem-write 32 (+ +data+ 4) #x89ABCDEF)

  ;; 1. Tracked slots & fault-map active
  (host-write-string "1. fm-active=") (host-write-udec (rec-fm-active-p)) (host-newline)

  ;; 2. Dead CR0 on add. before overwriting add.: dead[CR][0] = #xF0000000, dead[CR][1] = 0, smaller than live
  (let ((bad 0) (dead-bytes 0) (add-bytes 0))
    (declare (type u32 bad dead-bytes add-bytes))
    (load-prog (add. 3 4 5) (add. 6 7 8) (blr))
    (rec-lookup +org+)
    (setq dead-bytes *rec-pos*)
    (let ((d0 (dead-at +cr-slot+ 0))
          (d1 (dead-at +cr-slot+ 1)))
      (declare (type u32 d0 d1))
      (when (= (ppc-check 0 5 7 0 #xFFFFFFFFFFFFFFFF 1 0 #x12345678 #x80000000 0 0 0 0) 0) (setq bad (+ bad 1)))
      (when (= (ppc-check 0 #xFFFFFFFFFFFFFFFE 1 0 0 0 0 #xA5A5A5A5 #x00000000 0 0 0 0) 0) (setq bad (+ bad 1)))
      (load-prog (add 3 4 5) (add. 6 7 8) (blr))
      (rec-lookup +org+)
      (setq add-bytes *rec-pos*)
      ;; Also verify rlwinm. and andi. dead CR0 elision
      (load-prog (rlwinm. 3 4 3 0 31) (andi. 6 7 #xFF) (add. 8 3 6) (blr))
      (rec-lookup +org+)
      (unless (and (= (dead-at +cr-slot+ 0) #xF0000000) (= (dead-at +cr-slot+ 1) #xF0000000)) (setq bad (+ bad 1)))
      (when (= (ppc-check 0 #x12345678 0 0 #x800000FF 0 0 #xABCDEF01 #x80000000 0 0 0 0) 0) (setq bad (+ bad 1)))
      (let ((b-live-add 0) (b-dead-add 0))
        (declare (type u32 b-live-add b-dead-add))
        (load-prog (add. 3 4 5) (mfcr 9) (add. 6 7 8) (blr))
        (rec-lookup +org+)
        (setq b-live-add *rec-pos*)
        (load-prog (mfcr 9) (add. 3 4 5) (add. 6 7 8) (blr))
        (rec-lookup +org+)
        (setq b-dead-add *rec-pos*)
        (host-write-string "2. dead-cr0-add.: dead=(")
        (host-write-hex d0 8) (host-write-string ",") (host-write-hex d1 8)
        (host-write-string ") same-as-add=") (host-write-udec (if (= dead-bytes add-bytes) 1 0))
        (host-write-string " bad=") (host-write-udec bad) (host-newline)
        (host-write-string "measure: add. bytes live=") (host-write-udec b-live-add)
        (host-write-string " dead=") (host-write-udec b-dead-add) (host-newline))))

  ;; 3. Dead CR0..CR7 across cmpw (all 8 fields) + independent field preserved across intervening CR3
  (let ((bad 0) (mask-bad 0) (size-bad 0))
    (declare (type u32 bad mask-bad size-bad))
    (macrolet ((test-bf (bf)
                 (let ((want (ash #xF (- 28 (* 4 bf)))))
                   `(progn
                      (load-prog (cmpw ,bf 3 4) (cmpw ,bf 5 6) (blr))
                      (rec-lookup +org+)
                      (let ((b2 *rec-pos*))
                        (declare (type u32 b2))
                        (unless (= (dead-at +cr-slot+ 0) ,want) (setq mask-bad (+ mask-bad 1)))
                        (when (= (ppc-check 1 2 5 3 0 0 0 #x76543210 #x80000000 0 0 0 0) 0) (setq bad (+ bad 1)))
                        (when (= (ppc-check 9 9 4 4 0 0 0 #x01234567 #x00000000 0 0 0 0) 0) (setq bad (+ bad 1)))
                        (load-prog (cmpw ,bf 5 6) (blr))
                        (rec-lookup +org+)
                        (unless (= *rec-pos* b2) (setq size-bad (+ size-bad 1))))))))
      (test-bf 0) (test-bf 1) (test-bf 2) (test-bf 3)
      (test-bf 4) (test-bf 5) (test-bf 6) (test-bf 7))
    ;; CR0 stays dead across cmpw cr3 (both CR0 and CR3 are dead after insn 0)
    (load-prog (cmpw 0 3 4) (cmpw 3 5 6) (cmpw 0 7 8) (blr))
    (rec-lookup +org+)
    (unless (= (dead-at +cr-slot+ 0) #xF00F0000) (setq mask-bad (+ mask-bad 1)))
    (when (= (ppc-check 1 2 3 4 5 5 0 #x13579BDF #x80000000 0 0 0 0) 0) (setq bad (+ bad 1)))
    (host-write-string "3. dead-cr0-cr7: mask-bad=") (host-write-udec mask-bad)
    (host-write-string " size-bad=") (host-write-udec size-bad)
    (host-write-string " bad=") (host-write-udec bad) (host-newline))

  ;; 4. CR readers: crand reads exact bits (keeping them live), mfcr forces all CR live, bc reads single bit
  (let ((bad 0) (d-crand 0) (d-mfcr 0))
    (declare (type u32 bad d-crand d-mfcr))
    ;; crand 8, 8, 10 reads CR2.LT (bit 23) and CR2.EQ (bit 21); CR2.GT (bit 22) and CR2.SO (bit 20) stay dead!
    (load-prog (cmpw 2 3 4) (crand 8 8 10) (cmpw 2 5 6) (blr))
    (rec-lookup +org+)
    (setq d-crand (dead-at +cr-slot+ 0))
    (when (= (ppc-check 1 2 5 3 0 0 0 #xAAAAAAAA #x80000000 0 0 0 0) 0) (setq bad (+ bad 1)))
    (when (= (ppc-check 4 4 2 9 0 0 0 #x55555555 #x00000000 0 0 0 0) 0) (setq bad (+ bad 1)))
    ;; mfcr forces all of CR live before it
    (load-prog (add. 3 4 5) (mfcr 9) (add. 6 7 8) (blr))
    (rec-lookup +org+)
    (setq d-mfcr (dead-at +cr-slot+ 0))
    (when (= (ppc-check 0 5 7 0 0 0 0 #x12345678 #x80000000 0 0 0 0) 0) (setq bad (+ bad 1)))
    ;; fcmpu clears CR2.SO (bit 20) to 0 when only CR2.SO is live (bc reading bit 11); must not leave stale 1!
    (load-prog (fcmpu 2 1 2) (bc 12 11 taken) (cmpw 2 5 6) (blr) taken (cmpw 2 7 8) (blr))
    (when (= (ppc-check 0 0 0 1 2 3 4 #xFFFFFFFF 0 0 #x3FF0000000000000 #x4000000000000000 0) 0) (setq bad (+ bad 1)))
    (when (= (ppc-check 0 0 0 1 2 3 4 #xFFFFFFFF 0 0 #x7FF8000000000000 #x4000000000000000 0) 0) (setq bad (+ bad 1)))
    (host-write-string "4. cr-readers: crand-dead=") (host-write-hex d-crand 8)
    (host-write-string " mfcr-dead=") (host-write-hex d-mfcr 8)
    (host-write-string " bad=") (host-write-udec bad) (host-newline))

  ;; 5. Same-page direct-exit liveness for cmpw + beq: both successors kill CR0 -> only CR0.EQ (bit 29) live,
  ;;    CR0.LT/GT/SO (#xD0000000) dead -> drops XER.SO load+shift+mask+or (strictly smaller!)
  (let ((bad 0) (dead-d0 0) (live-d0 0) (b-dead 0) (b-live 0))
    (declare (type u32 bad dead-d0 live-d0 b-dead b-live))
    ;; Baseline: fallthrough reads CR0.LT via blt -> CR0.LT/EQ live, SO dead unless read by bso
    (load-prog (cmpw 0 3 4) (beq taken) (bso taken) (blr) taken (cmpw 0 5 6) (blr))
    (rec-lookup +org+)
    (setq live-d0 (dead-at +cr-slot+ 0) b-live *rec-pos*)
    (when (= (ppc-check 3 3 1 2 0 0 0 #x11111111 #x80000000 0 0 0 0) 0) (setq bad (+ bad 1)))
    (when (= (ppc-check 3 4 1 2 0 0 0 #x11111111 #x80000000 0 0 0 0) 0) (setq bad (+ bad 1)))
    ;; Both successors kill CR0 immediately
    (load-prog (cmpw 0 3 4) (beq taken) (cmpw 0 5 6) (blr) taken (add. 7 8 9) (blr))
    (rec-lookup +org+)
    (setq dead-d0 (dead-at +cr-slot+ 0) b-dead *rec-pos*)
    (when (= (ppc-check 3 3 1 2 0 5 6 #x11111111 #x80000000 0 0 0 0) 0) (setq bad (+ bad 1)))
    (when (= (ppc-check 2 5 7 3 0 5 6 #x22222222 #x80000000 0 0 0 0) 0) (setq bad (+ bad 1)))
    (when (= (ppc-check 9 1 7 3 0 5 6 #x33333333 #x00000000 0 0 0 0) 0) (setq bad (+ bad 1)))
    (host-write-string "5. cr-succ: dead0=") (host-write-hex dead-d0 8)
    (host-write-string " live0=") (host-write-hex live-d0 8)
    (host-write-string " smaller=") (host-write-udec (if (< b-dead b-live) 1 0))
    (host-write-string " bad=") (host-write-udec bad) (host-newline)
    (host-write-string "measure: cmpw+beq bytes live=") (host-write-udec b-live)
    (host-write-string " dead-so=") (host-write-udec b-dead) (host-newline))

  ;; 6. Dead FPSCR FR/FI/FPRF (#x7F000) across fadds -> fmuls (smaller block, sticky bits preserved!)
  (let ((bad 0) (d0 0) (d1 0) (b-dead 0) (b-live 0))
    (declare (type u32 bad d0 d1 b-dead b-live))
    (load-prog (fadds 4 1 2) (fmuls 5 4 3) (blr))
    (rec-lookup +org+)
    (setq d0 (dead-at +fpscr-slot+ 0) d1 (dead-at +fpscr-slot+ 1) b-dead *rec-pos*)
    ;; Exact & inexact with XX=0 and XX=1, negative, zero, Inf, NaN
    (when (= (ppc-check 0 0 0 0 0 0 0 0 0 #x82000000 #x3FF0000000000000 #x3FF8000000000000 #x4000000000000000) 0) (setq bad (+ bad 1)))
    (when (= (ppc-check 0 0 0 0 0 0 0 0 0 #x00000000 #x3FF0000000000000 #x3FB999999999999A #x4000000000000000) 0) (setq bad (+ bad 1)))
    (when (= (ppc-check 0 0 0 0 0 0 0 0 0 #x82000000 #xBFF0000000000000 #x3FB999999999999A #x4008000000000000) 0) (setq bad (+ bad 1)))
    (when (= (ppc-check 0 0 0 0 0 0 0 0 0 #x00000000 #x7FF0000000000000 #xFFF0000000000000 #x4000000000000000) 0) (setq bad (+ bad 1)))
    (when (= (ppc-check 0 0 0 0 0 0 0 0 0 #x00000000 #x3FF0000000000000 #xBFF0000000000000 #x4000000000000000) 0) (setq bad (+ bad 1)))
    ;; Also check Rc=1 fadds. (CR1 shares FPSCR root) with dead FPSCR FR/FI/FPRF
    (load-prog (fadds. 4 1 2) (fmuls 5 4 3) (blr))
    (when (= (ppc-check 0 0 0 0 0 0 0 #x12345678 0 #x82000000 #x3FF0000000000000 #x3FB999999999999A #x4000000000000000) 0) (setq bad (+ bad 1)))
    ;; Compare identical 4-insn blocks: (mffs; fadds; fmuls; blr) [fadds dead] vs (fadds; mffs; fmuls; blr) [fadds live]
    (load-prog (mffs 6) (fadds 4 1 2) (fmuls 5 4 3) (blr))
    (rec-lookup +org+)
    (setq b-dead *rec-pos*)
    (load-prog (fadds 4 1 2) (mffs 6) (fmuls 5 4 3) (blr))
    (rec-lookup +org+)
    (setq b-live *rec-pos*)
    (let ((ok (if (= (has-fp-plans) 1)
                  (if (and (= d0 #x7F000) (= d1 0) (if (< b-live 2000) (< b-dead b-live) (<= b-dead b-live))) 1 0)
                  1)))
      (declare (type u32 ok))
      (host-write-string "6. dead-fpscr: ok=") (host-write-udec ok)
      (host-write-string " bad=") (host-write-udec bad) (host-newline)
      (host-write-string "measure: fadds+fmuls bytes live=") (host-write-udec b-live)
      (host-write-string " dead=") (host-write-udec b-dead)
      (host-write-string " d0=") (host-write-hex d0 8) (host-newline)))

  ;; 7. :stale-at-fault across faulting memory op (lwz) with fault-map active:
  ;;    FPSCR FR/FI/FPRF stay dead across lwz, while CR and XER.CA are forced live!
  (let ((bad 0) (d-fpscr 0) (d-cr 0) (d-xer 0))
    (declare (type u32 bad d-fpscr d-cr d-xer))
    (load-prog (fadds 4 1 2) (lwz 6 0 31) (fmuls 5 4 3) (blr))
    (rec-lookup +org+)
    (setq d-fpscr (dead-at +fpscr-slot+ 0))
    (when (= (ppc-check 0 0 0 0 0 0 0 0 0 #x82000000 #x3FF0000000000000 #x3FB999999999999A #x4000000000000000) 0) (setq bad (+ bad 1)))
    (load-prog (add. 3 4 5) (lwz 6 0 31) (add. 7 8 9) (blr))
    (rec-lookup +org+)
    (setq d-cr (dead-at +cr-slot+ 0))
    (when (= (ppc-check 0 5 7 0 0 1 2 #x12345678 0 0 0 0 0) 0) (setq bad (+ bad 1)))
    (load-prog (addic 3 4 1) (lwz 6 0 31) (addic 7 8 2) (blr))
    (rec-lookup +org+)
    (setq d-xer (dead-at +xer-slot+ 0))
    (when (= (ppc-check 0 #xFFFFFFFFFFFFFFFF 0 0 0 5 0 0 #x80000000 0 0 0 0) 0) (setq bad (+ bad 1)))
    (let ((ok (if (and (= d-cr 0) (= d-xer 0)
                       (or (= (has-fp-plans) 0) (= d-fpscr #x7F000)))
                  1 0)))
      (declare (type u32 ok))
      (host-write-string "7. stale-at-fault-lwz: ok=") (host-write-udec ok)
      (host-write-string " cr=") (host-write-hex d-cr 8)
      (host-write-string " xer=") (host-write-hex d-xer 8)
      (host-write-string " bad=") (host-write-udec bad) (host-newline)))

  ;; 8. FPSCR readers (mffs, mcrfs) force FR/FI/FPRF live; fctiwz keeps FPRF live while killing FR/FI
  (let ((bad 0) (d-mffs 0) (d-mcrfs 0) (d-fctiwz 0))
    (declare (type u32 bad d-mffs d-mcrfs d-fctiwz))
    (load-prog (fadds 4 1 2) (mffs 6) (fmuls 5 4 3) (blr))
    (rec-lookup +org+)
    (setq d-mffs (dead-at +fpscr-slot+ 0))
    (when (= (ppc-check 0 0 0 0 0 0 0 0 0 #x82000000 #x3FF0000000000000 #x3FB999999999999A #x4000000000000000) 0) (setq bad (+ bad 1)))
    (load-prog (fadds 4 1 2) (mcrfs 3 4) (fmuls 5 4 3) (blr))
    (rec-lookup +org+)
    (setq d-mcrfs (dead-at +fpscr-slot+ 0))
    (when (= (ppc-check 0 0 0 0 0 0 0 0 0 #x82000000 #x3FF0000000000000 #x3FB999999999999A #x4000000000000000) 0) (setq bad (+ bad 1)))
    (load-prog (fadds 4 1 2) (fctiwz 5 4) (blr))
    (rec-lookup +org+)
    (setq d-fctiwz (dead-at +fpscr-slot+ 0))
    (when (= (ppc-check 0 0 0 0 0 0 0 0 0 #x82000000 #x3FF8000000000000 #x3FF0000000000000 0) 0) (setq bad (+ bad 1)))
    (let ((ok (if (and (= d-mffs 0) (= d-mcrfs 0)
                       (or (= (has-fp-plans) 0) (= d-fctiwz #x60000)))
                  1 0)))
      (declare (type u32 ok))
      (host-write-string "8. fpscr-readers: ok=") (host-write-udec ok)
      (host-write-string " bad=") (host-write-udec bad) (host-newline)))

  ;; 9. Dead XER.CA across addic/addic./subfic/addc/subfc/srawi -> addic (smaller code, SO/OV/COUNT preserved!)
  (let ((bad 0) (mask-bad 0) (b-addic 0) (b-addi 0))
    (declare (type u32 bad mask-bad b-addic b-addi))
    (load-prog (addic 3 4 1) (addic 5 6 2) (blr))
    (rec-lookup +org+)
    (setq b-addic *rec-pos*)
    (unless (and (= (dead-at +xer-slot+ 0) #x20000000) (= (dead-at +xer-slot+ 1) 0)) (setq mask-bad (+ mask-bad 1)))
    (when (= (ppc-check 0 #xFFFFFFFFFFFFFFFF 0 5 0 0 0 0 #xC0000055 0 0 0 0) 0) (setq bad (+ bad 1)))
    (when (= (ppc-check 0 10 0 #xFFFFFFFFFFFFFFFE 0 0 0 0 #x0000002A 0 0 0 0) 0) (setq bad (+ bad 1)))
    (load-prog (addi 3 4 1) (addic 5 6 2) (blr))
    (rec-lookup +org+)
    (setq b-addi *rec-pos*)
    ;; Other CA writers: addic., subfic, addc, subfc, srawi, and OE=1 addco preserving OV/SO
    (load-prog (subfic 3 4 5) (addc 5 6 7) (subfc 8 4 5) (srawi 9 8 3) (addic 3 3 1) (blr))
    (rec-lookup +org+)
    (unless (and (= (dead-at +xer-slot+ 0) #x20000000)
                 (= (dead-at +xer-slot+ 1) #x20000000)
                 (= (dead-at +xer-slot+ 2) #x20000000)
                 (= (dead-at +xer-slot+ 3) #x20000000)
                 (= (dead-at +xer-slot+ 4) 0))
      (setq mask-bad (+ mask-bad 1)))
    (when (= (ppc-check 0 10 0 #xFFFFFFFFFFFFFFFF 5 0 0 0 #xC0000033 0 0 0 0) 0) (setq bad (+ bad 1)))
    (when (= (ppc-check 0 #x80000001 0 3 7 0 0 0 #x00000011 0 0 0 0) 0) (setq bad (+ bad 1)))
    ;; OE=1 addco preserves XER.SO and XER.OV accurately while killing incoming XER.CA
    (load-prog (addic 3 4 1) (addco 5 6 7) (blr))
    (rec-lookup +org+)
    (unless (= (dead-at +xer-slot+ 0) #x20000000) (setq mask-bad (+ mask-bad 1)))
    (when (= (ppc-check 0 #xFFFFFFFFFFFFFFFF 0 #x7FFFFFFFFFFFFFFF 1 0 0 0 #x00000017 0 0 0 0) 0) (setq bad (+ bad 1)))
    (when (= (ppc-check 0 5 0 10 20 0 0 0 #x40000000 0 0 0 0) 0) (setq bad (+ bad 1)))
    (let ((b-live-addic 0) (b-dead-addic 0))
      (declare (type u32 b-live-addic b-dead-addic))
      (load-prog (addic 3 4 1) (mfxer 9) (addic 5 6 2) (blr))
      (rec-lookup +org+)
      (setq b-live-addic *rec-pos*)
      (load-prog (mfxer 9) (addic 3 4 1) (addic 5 6 2) (blr))
      (rec-lookup +org+)
      (setq b-dead-addic *rec-pos*)
      (host-write-string "9. dead-xer-ca: mask-bad=") (host-write-udec mask-bad)
      (host-write-string " same-as-addi=") (host-write-udec (if (= b-addic b-addi) 1 0))
      (host-write-string " bad=") (host-write-udec bad) (host-newline)
      (host-write-string "measure: addic bytes live=") (host-write-udec b-live-addic)
      (host-write-string " dead=") (host-write-udec b-dead-addic) (host-newline)))

  ;; 10. Live XER.CA readers (adde/subfe/addze/addme/subfze/subfme, mfxer) vs non-readers (mflr, cmpw)
  (let ((bad 0) (mask-bad 0))
    (declare (type u32 bad mask-bad))
    (load-prog (addic 3 4 1) (adde 5 6 7) (addic 8 9 2) (blr))
    (rec-lookup +org+)
    (unless (and (= (dead-at +xer-slot+ 0) 0)
                 (= (dead-at +xer-slot+ 1) #x20000000)
                 (= (dead-at +xer-slot+ 2) 0))
      (setq mask-bad (+ mask-bad 1)))
    (when (= (ppc-check 0 #xFFFFFFFFFFFFFFFF 0 10 20 0 5 0 #x80000000 0 0 0 0) 0) (setq bad (+ bad 1)))
    (when (= (ppc-check 0 5 0 10 20 0 5 0 #x00000000 0 0 0 0) 0) (setq bad (+ bad 1)))
    ;; subfe / addze / addme / subfze / subfme
    (load-prog (addic 3 4 1) (subfe 5 6 7) (addze 8 5) (addme 9 8) (subfze 3 9) (subfme 4 3) (addic 5 4 1) (blr))
    (rec-lookup +org+)
    (unless (and (= (dead-at +xer-slot+ 0) 0) (= (dead-at +xer-slot+ 5) #x20000000))
      (setq mask-bad (+ mask-bad 1)))
    (when (= (ppc-check 0 #xFFFFFFFFFFFFFFFF 0 10 20 0 5 0 #x00000000 0 0 0 0) 0) (setq bad (+ bad 1)))
    (when (= (ppc-check 0 3 0 20 10 0 5 0 #x20000000 0 0 0 0) 0) (setq bad (+ bad 1)))
    ;; mfxer reads XER.CA -> live
    (load-prog (addic 3 4 1) (mfxer 9) (addic 5 6 2) (blr))
    (rec-lookup +org+)
    (unless (= (dead-at +xer-slot+ 0) 0) (setq mask-bad (+ mask-bad 1)))
    (when (= (ppc-check 0 #xFFFFFFFFFFFFFFFF 0 5 0 0 0 0 #x80000000 0 0 0 0) 0) (setq bad (+ bad 1)))
    ;; mflr and cmpw do NOT read XER.CA -> XER.CA stays dead!
    (load-prog (addic 3 4 1) (mflr 9) (cmpw 0 3 4) (addic 5 6 2) (blr))
    (rec-lookup +org+)
    (unless (= (dead-at +xer-slot+ 0) #x20000000) (setq mask-bad (+ mask-bad 1)))
    (when (= (ppc-check 0 #xFFFFFFFFFFFFFFFF 0 5 0 0 0 0 #x80000000 0 0 0 0) 0) (setq bad (+ bad 1)))
    (host-write-string "10. live-xer-ca: mask-bad=") (host-write-udec mask-bad)
    (host-write-string " bad=") (host-write-udec bad) (host-newline))

  ;; 11. Multi-slot simultaneous interaction: CR + FPSCR + XER.CA in one block
  (let ((bad 0) (ok 1) (b-opt 0))
    (declare (type u32 bad ok b-opt))
    (load-prog
      (addic. 3 4 1)         ; 0: CR0 dead, XER.CA dead
      (fadds 4 1 2)          ; 1: FPSCR FR/FI/FPRF dead
      (cmpw 2 3 5)           ; 2: CR2 dead
      (addic 6 7 2)          ; 3: XER.CA dead
      (andi. 8 3 #xFF)       ; 4: overwrites CR0 (live at exit)
      (srawi 9 6 3)          ; 5: overwrites XER.CA (live at exit)
      (cmpw 2 8 9)           ; 6: overwrites CR2 (live at exit)
      (fmuls 5 4 3)          ; 7: overwrites FPSCR FR/FI/FPRF (live at exit)
      (blr))
    (rec-lookup +org+)
    (setq b-opt *rec-pos*)
    (unless (and (= (dead-at +cr-slot+ 0) #xF0F00000)
                 (= (dead-at +xer-slot+ 0) #x20000000)
                 (= (dead-at +cr-slot+ 2) #xF0F00000)
                 (= (dead-at +xer-slot+ 3) #x20000000)
                 (or (= (has-fp-plans) 0) (= (dead-at +fpscr-slot+ 1) #x7F000)))
      (setq ok 0))
    (when (= (ppc-check 0 #xFFFFFFFFFFFFFFFF 7 0 #xFFFFFFFFFFFFFFFE 0 0 #x12345678 #x80000055 #x82000000
                        #x3FF0000000000000 #x3FB999999999999A #x4000000000000000) 0)
      (setq bad (+ bad 1)))
    (when (= (ppc-check 0 42 7 0 99 0 0 #xABCDEF01 #x00000000 #x00000000
                        #xBFF0000000000000 #x3FF8000000000000 #x4008000000000000) 0)
      (setq bad (+ bad 1)))
    (host-write-string "11. multi-slot: ok=") (host-write-udec ok)
    (host-write-string " bad=") (host-write-udec bad) (host-newline)
    (host-write-string "measure: multi-slot bytes=") (host-write-udec b-opt) (host-newline))

  ;; 12. Trap fence (twi) and early buffer truncation retry preserve exact CR/XER/FPSCR
  (let ((bad 0) (d-twi 0) (d-trunc 0))
    (declare (type u32 bad d-twi d-trunc))
    (load-prog (add. 3 4 5) (twi 4 3 0) (add. 6 7 8) (blr))
    (rec-lookup +org+)
    (setq d-twi (dead-at +cr-slot+ 0))
    ;; Both trapping (r4+r5 == 0 -> exc=1) and non-trapping (r4+r5 != 0 -> completes)
    (when (= (ppc-check 0 0 0 0 1 2 0 #x12345678 0 0 0 0 0) 0) (setq bad (+ bad 1)))
    (when (= (ppc-check 0 5 7 0 1 2 0 #x12345678 0 0 0 0 0) 0) (setq bad (+ bad 1)))
    ;; Early buffer truncation retry: find a tight *rec-code-limit* that truncates mid-block (1 <= len < 4)
    (let ((saved-limit *rec-code-limit*)
          (lim (+ +rec-insn-max-bytes+ 4)))
      (declare (type u32 saved-limit lim))
      (loop
        (load-prog (addic. 3 4 1) (addic. 5 6 2) (addic. 7 8 3) (blr))
        (setq *rec-code-limit* lim)
        (let ((s (rec-lookup +org+)))
          (declare (type u32 s))
          (when (and (< s (ash 1 (rec-slot-bits))) (> (aref *rec-len* s) 0) (< (aref *rec-len* s) 4))
            (return)))
        (setq lim (+ lim 16))
        (when (> lim saved-limit) (return)))
      (when (= (ppc-check-one 0 #xFFFFFFFFFFFFFFFF 0 5 0 7 0 #x12345678 #x80000000 0 0 0 0) 0)
        (setq bad (+ bad 1)))
      (setq d-trunc (logior (dead-at +cr-slot+ 0) (dead-at +xer-slot+ 0)))
      (setq *rec-code-limit* saved-limit))
    (host-write-string "12. fences: twi-dead=") (host-write-hex d-twi 8)
    (host-write-string " trunc-dead=") (host-write-hex d-trunc 8)
    (host-write-string " bad=") (host-write-udec bad) (host-newline))

  ;; 13. Inlined same-page leaf call (tk=2: bl leaf .. blr) writing live CR0 and XER.CA, followed by
  ;;     (a) a hook (sc 0) before bne + adde, and (b) a 4 KiB page boundary before bne + adde:
  ;;     stale *rec-exit-target0* (= leaf) must NOT fool flag liveness into eliding CR0 or XER.CA!
  (let ((bad-hook 0) (bad-page 0) (d-cr-hook 0) (d-xer-hook 0) (d-cr-page 0) (d-xer-page 0))
    (declare (type u32 bad-hook bad-page d-cr-hook d-xer-hook d-cr-page d-xer-page))
    ;; (a) bl leaf followed immediately by hook (sc 0)
    (load-prog
      (bl leaf)
      (sc 0)
      (bne 0 taken)
      (adde 7 8 9)
      (blr)
      taken
      (addi 7 8 100)
      (adde 7 7 9)
      (blr)
      leaf
      (cmpwi 0 3 0)
      (addic 5 4 1)
      (blr))
    (rec-lookup +org+)
    (setq d-cr-hook (dead-at +cr-slot+ 1)
          d-xer-hook (dead-at +xer-slot+ 2))
    (when (= (ppc-check 0 #xFFFFFFFFFFFFFFFF 0 0 0 10 20 #xFFFFFFFF #x00000000 0 0 0 0) 0) (setq bad-hook (+ bad-hook 1)))
    (when (= (ppc-check 5 10 0 0 0 10 20 #x20000000 #x20000000 0 0 0 0) 0) (setq bad-hook (+ bad-hook 1)))
    (when (= (ppc-check 0 10 0 0 0 10 20 #x00000000 #x20000000 0 0 0 0) 0) (setq bad-hook (+ bad-hook 1)))
    (when (= (ppc-check 7 #xFFFFFFFFFFFFFFFF 0 0 0 10 20 #xFFFFFFFF #x00000000 0 0 0 0) 0) (setq bad-hook (+ bad-hook 1)))
    ;; (b) bl leaf near 4 KiB page end (+org+ + #xFF8) -> addi at #xFFC -> page boundary at +org+ + #x1000 -> bne + adde
    (rec-reset)
    (let ((start (+ +org+ #xFF8)))
      (declare (type u64 start))
      (load-prog-at (+ +org+ #xF80)
        leaf
        (cmpwi 0 3 0)
        (addic 5 4 1)
        (blr))
      (load-prog-at (+ +org+ #xFF8)
        (bl #x10F80)
        (addi 6 6 1)
        (bne 0 taken)
        (adde 7 8 9)
        (blr)
        taken
        (addi 7 8 100)
        (adde 7 7 9)
        (blr))
      (rec-lookup start)
      (setq d-cr-page (dead-at +cr-slot+ 1)
            d-xer-page (dead-at +xer-slot+ 2))
      (dotimes (c 4)
        (let ((r3 (if (= (logand c 1) 0) 0 5))
              (r4 (if (= (logand c 2) 0) #xFFFFFFFFFFFFFFFF 10))
              (cr0 (if (= (logand c 1) 0) #xFFFFFFFF #x20000000))
              (xer0 (if (= (logand c 2) 0) #x00000000 #x20000000)))
          (declare (type u64 r3 r4 xer0) (type u32 cr0))
          (ppc-init *pa* r3 r4 0 0 0 10 20 cr0 xer0 0 0 0 0)
          (ppc-init *pb* r3 r4 0 0 0 10 20 cr0 xer0 0 0 0 0)
          (setf (ppu-pc *pa*) start (ppu-npc *pa*) (+ start 4)
                (ppu-pc *pb*) start (ppu-npc *pb*) (+ start 4))
          (let ((nb (rec-run *pb* +stop+ 200))
                (na (ppu-run *pa* +stop+ 200)))
            (declare (type u32 na nb))
            (unless (and (= na nb) (ppc-same-p))
              (setq bad-page (+ bad-page 1)))))))
    ;; (c) folded same-page jump (tk=1: b mid) directly into a hook (sc 0) before bne + adde:
    ;;     directly exercises Pass-1 tk=1 + hook stale *rec-exit-ntargets* clearing & invariant!
    (let ((bad-tk1 0) (d-cr-tk1 0) (d-xer-tk1 0))
      (declare (type u32 bad-tk1 d-cr-tk1 d-xer-tk1))
      (load-prog
        (cmpwi 0 3 0)
        (addic 5 4 1)
        (b mid)
        (addi 6 6 99)
        mid
        (sc 0)
        (bne 0 taken)
        (adde 7 8 9)
        (blr)
        taken
        (addi 7 8 100)
        (adde 7 7 9)
        (blr))
      (rec-lookup +org+)
      (setq d-cr-tk1 (dead-at +cr-slot+ 0)
            d-xer-tk1 (dead-at +xer-slot+ 1))
      (when (= (ppc-check 0 #xFFFFFFFFFFFFFFFF 0 0 0 10 20 #xFFFFFFFF #x00000000 0 0 0 0) 0) (setq bad-tk1 (+ bad-tk1 1)))
      (when (= (ppc-check 5 10 0 0 0 10 20 #x20000000 #x20000000 0 0 0 0) 0) (setq bad-tk1 (+ bad-tk1 1)))
      (host-write-string "13. tk2-exit-clear: hook=(")
      (host-write-hex d-cr-hook 8) (host-write-string ",") (host-write-hex d-xer-hook 8)
      (host-write-string ") bad-hook=") (host-write-udec bad-hook)
      (host-write-string " page=(")
      (host-write-hex d-cr-page 8) (host-write-string ",") (host-write-hex d-xer-page 8)
      (host-write-string ") bad-page=") (host-write-udec bad-page)
      (host-write-string " tk1=(")
      (host-write-hex d-cr-tk1 8) (host-write-string ",") (host-write-hex d-xer-tk1 8)
      (host-write-string ") bad-tk1=") (host-write-udec bad-tk1) (host-newline)))
  0)

#-ctil (main)
