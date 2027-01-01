;;;; ppccfgflags.lisp - Guest-neutral PowerPC PPU CFG flag-liveness, memoization,
;;;; SMC invalidation, and Pass-ON vs Pass-OFF parity proof suite (#2813 Passo 2).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Proves 100% guest-neutrality across a second ISA (PowerPC PPU):
;;;;   - Compile-time derived call classification (bl/bcl LK=1 = call -> LIVE; b/bc LK=0 = branch);
;;;;   - Multi-hop cross-page CFG traversal, memoization hits, (pc, mode) key isolation, and
;;;;     conservative LIVE stops on bl/blr/sc;
;;;;   - Cross-page SMC memo invalidation via rec-code-range-gone + rec-drop-stale;
;;;;   - Pass-ON vs Pass-OFF vs ppu-step parity + simulated save-state checkpoint resume.

(in-package :rec)

(defun lv2-syscall (cpu)
  (declare (type ppu cpu))
  (setf (aref (ppu-gpr cpu) 3) (wrap 64 (+ (aref (ppu-gpr cpu) 3) 1000))))
(defun hle-trap (cpu index)
  (declare (type ppu cpu) (ignore index))
  (setf (ppu-npc cpu) (ppu-lr cpu)))

(defconstant +org+  #x10000)
(defconstant +pg1+  #x11000)
(defconstant +pg2+  #x12000)
(defconstant +stop+ #x1F000)

;; Explicit safe cross-page predicate for standalone PPC test (toggleable to verify same-page default)
(declaim (type u8 *test-ppc-allow-xpg*))
(defparameter *test-ppc-allow-xpg* 1)
(defun rec-cfg-code-ok-p (pc)
  (declare (type u64 pc))
  (cond ((= pc 0) nil)
        ((= *test-ppc-allow-xpg* 0)
         (and (/= *rec-cfg-root-pc* 0)
              (= (ash pc -12) (ash *rec-cfg-root-pc* -12))))
        (t
         (and (>= pc +org+) (< pc +stop+)))))

(defun put-p (addr word)
  (declare (type u64 addr) (type u32 word))
  (mem-write 32 addr word))

(defmacro put-vec (addr arr)
  (let ((a (gensym "A")) (i (gensym "I")))
    `(let ((,a ,addr))
       (declare (type u64 ,a))
       (dotimes (,i (length ,arr))
         (put-p (+ ,a (* 4 ,i)) (aref ,arr ,i))))))

(declaim (type ppu *pa* *pb* *pc*))
(defvar *pa* (make-ppu))
(defvar *pb* (make-ppu))
(defvar *pc* (make-ppu))

(defun init-ppu (cpu r3 r4 r5 r6 cr0 xer0)
  (declare (type ppu cpu) (type u64 r3 r4 r5 r6 xer0) (type u32 cr0))
  (dotimes (i 32) (setf (aref (ppu-gpr cpu) i) 0))
  (setf (aref (ppu-gpr cpu) 3) r3
        (aref (ppu-gpr cpu) 4) r4
        (aref (ppu-gpr cpu) 5) r5
        (aref (ppu-gpr cpu) 6) r6
        (aref (ppu-gpr cpu) 7) 111
        (aref (ppu-gpr cpu) 8) 222
        (ppu-cr cpu) cr0
        (ppu-xer cpu) xer0
        (ppu-lr cpu) +stop+
        (ppu-ctr cpu) 0
        (ppu-pc cpu) +org+
        (ppu-npc cpu) 0
        (ppu-exc cpu) 0)
  nil)

(defun ppu-same-p (a b)
  (declare (type ppu a b))
  (let ((ok (and (= (ppu-pc a) (ppu-pc b))
                 (= (ppu-cr a) (ppu-cr b))
                 (= (ppu-xer a) (ppu-xer b))
                 (= (ppu-lr a) (ppu-lr b))
                 (= (ppu-exc a) (ppu-exc b)))))
    (dotimes (i 32)
      (unless (= (aref (ppu-gpr a) i) (aref (ppu-gpr b) i))
        (setq ok nil)))
    ok))

(defun check-ppc-run (r3 r4 r5 r6 cr0 xer0 &optional (max 200))
  (declare (type u64 r3 r4 r5 r6 xer0) (type u32 cr0 max))
  (init-ppu *pa* r3 r4 r5 r6 cr0 xer0)
  (init-ppu *pb* r3 r4 r5 r6 cr0 xer0)
  (let ((n (rec-run *pb* +stop+ max)))
    (declare (type u32 n))
    (dotimes (k n) (ppu-step *pa*))
    (if (ppu-same-p *pa* *pb*) 1 0)))

(defun check-ppc-parity (r3 r4 r5 r6 cr0 xer0 &optional (max 200) (cut 5))
  (declare (type u64 r3 r4 r5 r6 xer0) (type u32 cr0 max cut))
  (init-ppu *pa* r3 r4 r5 r6 cr0 xer0)
  (ppu-run *pa* +stop+ max)
  ;; CFG-OFF
  (setq *rec-cfg-liveness* 0)
  (rec-reset)
  (init-ppu *pb* r3 r4 r5 r6 cr0 xer0)
  (rec-run *pb* +stop+ max)
  (unless (ppu-same-p *pa* *pb*) (return-from check-ppc-parity 0))
  ;; CFG-ON
  (setq *rec-cfg-liveness* 1)
  (rec-reset)
  (init-ppu *pb* r3 r4 r5 r6 cr0 xer0)
  (rec-run *pb* +stop+ max)
  (unless (ppu-same-p *pa* *pb*) (return-from check-ppc-parity 0))
  ;; Save-state cut under CFG-ON -> rec-reset -> interpreter resume
  (rec-reset)
  (init-ppu *pc* r3 r4 r5 r6 cr0 xer0)
  (let ((n1 (rec-run *pc* +stop+ cut)))
    (declare (type u32 n1))
    (rec-reset)
    (when (and (< n1 max) (/= (ppu-pc *pc*) +stop+) (= (ppu-exc *pc*) 0))
      (ppu-run *pc* +stop+ (- max n1))))
  (if (ppu-same-p *pa* *pc*) 1 0))

;; Assemble static PPC test programs at compile time via ppu-assemble
(defmacro define-ppc-cfg-progs ()
  (let* (;; Call vs branch classification words
         (w-b   (first (ppu-assemble '((b 16)) +org+)))
         (w-bl  (first (ppu-assemble '((bl 16)) +org+)))
         (w-bc  (first (ppu-assemble '((beq 16)) +org+)))
         (w-bcl (logior w-bc 1))
         ;; 2. Cross-page 3-hop PPC chain (+org+ -> +pg1+ -> +pg2+) ending at blr / bl / sc
         (p-hop-0   (ppu-assemble `((addi 9 3 1) (b ,(- +pg1+ (+ +org+ 4)))) +org+))
         (p-hop-1   (ppu-assemble `((addi 10 4 2) (b ,(- +pg2+ (+ +pg1+ 4)))) +pg1+))
         (p-hop-blr (ppu-assemble '((addi 11 5 3) (blr)) +pg2+))
         (p-hop-bl  (ppu-assemble '((bl 8) (blr) (addi 11 5 4) (blr)) +pg2+))
         (p-hop-sc  (ppu-assemble '((sc 0) (blr)) +pg2+))
         ;; 3. Cross-page SMC:
         ;;    +org+: cmpw 0, 3, 4; bne +pg1+; cmpw 0, 7, 8; blr
         ;;    +pg1+ (v1): cmpw 0, 7, 8; addi 11, 7, 1; blr
         ;;    +pg1+ (v2): blt +12; addi 11, 8, 1; blr; addi 11, 7, 2; blr (reads CR0.LT!)
         (p-smc-a  (ppu-assemble `((cmpw 0 3 4) (bne ,(- +pg1+ (+ +org+ 4))) (cmpw 0 7 8) (blr)) +org+))
         (p-smc-b1 (ppu-assemble '((cmpw 0 7 8) (addi 11 7 1) (blr)) +pg1+))
         (p-smc-b2 (ppu-assemble '((blt take) (addi 11 8 1) (blr) take (addi 11 7 2) (blr)) +pg1+))
         ;; 4. Parity suite (multi-hop branches, CR0/CR1/XER.CA, calls bl/blr)
         (p-par (ppu-assemble
                 '((mflr 26)
                   (cmpw 0 3 4)
                   (addc 9 3 4)
                   (beq eq_arm)
                   (b ne_hop)
                   eq_arm
                   (cmpw 1 5 6)
                   (adde 10 9 5)
                   (b after_d)
                   ne_hop
                   (b ne_arm)
                   ne_arm
                   (cmpw 0 5 6)
                   (addc 10 5 6)
                   (b after_d)
                   after_d
                   (bl helper)
                   (cmpw 0 10 7)
                   (bgt done)
                   (addi 10 10 3)
                   done
                   (cmpw 0 10 8)
                   (mtlr 26)
                   (blr)
                   helper
                   (cmpw 0 3 5)
                   (addc 11 3 5)
                   (blr))
                 +org+)))
    `(progn
       (defconstant +w-b+ ,w-b)
       (defconstant +w-bl+ ,w-bl)
       (defconstant +w-bc+ ,w-bc)
       (defconstant +w-bcl+ ,w-bcl)
       (declaim (type (simple-array u32 (,(length p-hop-0))) *p-hop-0*)
                (type (simple-array u32 (,(length p-hop-1))) *p-hop-1*)
                (type (simple-array u32 (,(length p-hop-blr))) *p-hop-blr*)
                (type (simple-array u32 (,(length p-hop-bl))) *p-hop-bl*)
                (type (simple-array u32 (,(length p-hop-sc))) *p-hop-sc*)
                (type (simple-array u32 (,(length p-smc-a))) *p-smc-a*)
                (type (simple-array u32 (,(length p-smc-b1))) *p-smc-b1*)
                (type (simple-array u32 (,(length p-smc-b2))) *p-smc-b2*)
                (type (simple-array u32 (,(length p-par))) *p-par*))
       (defparameter *p-hop-0* (make-array ,(length p-hop-0) :element-type '(unsigned-byte 32) :initial-contents ',p-hop-0))
       (defparameter *p-hop-1* (make-array ,(length p-hop-1) :element-type '(unsigned-byte 32) :initial-contents ',p-hop-1))
       (defparameter *p-hop-blr* (make-array ,(length p-hop-blr) :element-type '(unsigned-byte 32) :initial-contents ',p-hop-blr))
       (defparameter *p-hop-bl* (make-array ,(length p-hop-bl) :element-type '(unsigned-byte 32) :initial-contents ',p-hop-bl))
       (defparameter *p-hop-sc* (make-array ,(length p-hop-sc) :element-type '(unsigned-byte 32) :initial-contents ',p-hop-sc))
       (defparameter *p-smc-a* (make-array ,(length p-smc-a) :element-type '(unsigned-byte 32) :initial-contents ',p-smc-a))
       (defparameter *p-smc-b1* (make-array ,(length p-smc-b1) :element-type '(unsigned-byte 32) :initial-contents ',p-smc-b1))
       (defparameter *p-smc-b2* (make-array ,(length p-smc-b2) :element-type '(unsigned-byte 32) :initial-contents ',p-smc-b2))
       (defparameter *p-par* (make-array ,(length p-par) :element-type '(unsigned-byte 32) :initial-contents ',p-par)))))

(define-ppc-cfg-progs)

(define-entry main "main" ()
  ;; 1. PPC call vs branch classification (derived from DEFINSN alone)
  (let ((ok (if (and (rec-call-p +w-bl+)
                     (rec-call-p +w-bcl+)
                     (not (rec-call-p +w-b+))
                     (not (rec-call-p +w-bc+)))
                1 0)))
    (declare (type u32 ok))
    (host-write-string "1. ppc-call-p: ok=") (host-write-udec ok) (host-newline))

  ;; 2. Cross-page 3-hop PPC CFG traversal, memoization, (pc, mode) isolation, and conservative stops
  (let ((ok 1))
    (declare (type u32 ok))
    (put-vec +org+ *p-hop-0*)
    (put-vec +pg1+ *p-hop-1*)
    (put-vec +pg2+ *p-hop-blr*)
    (setq *rec-cfg-liveness* 1)
    (rec-reset)
    (let ((h0 *rec-cfg-hits*) (m0 *rec-cfg-misses*))
      (declare (type u64 h0 m0))
      ;; First query (mode=0): traverses +org+ -> +pg1+ -> +pg2+ (3 pages), ends at blr (LIVE)
      (rec-cfg-liveness-query +org+ 0)
      (unless (and (= (aref *rec-cfg-out-live* 0) #xFFFFFFFF)
                   (= *rec-cfg-out-pgn* 3)
                   (= (- *rec-cfg-misses* m0) 1))
        (setq ok 0))
      ;; Repeat same (pc, mode=0): must HIT memo table!
      (rec-cfg-liveness-query +org+ 0)
      (unless (and (= (- *rec-cfg-hits* h0) 1)
                   (= (- *rec-cfg-misses* m0) 1)
                   (= *rec-cfg-out-pgn* 3))
        (setq ok 0))
      ;; Same PC with mode=1: must MISS (proves (pc, mode) key isolation!)
      (rec-cfg-liveness-query +org+ 1)
      (unless (= (- *rec-cfg-misses* m0) 2) (setq ok 0))
      ;; Repeat (pc, mode=1): must HIT!
      (rec-cfg-liveness-query +org+ 1)
      (unless (= (- *rec-cfg-hits* h0) 2) (setq ok 0)))
    ;; Conservative LIVE on bl and sc at page 2
    (put-vec +pg2+ *p-hop-bl*)
    (rec-reset)
    (rec-cfg-liveness-query +org+ 0)
    (unless (and (= (aref *rec-cfg-out-live* 0) #xFFFFFFFF) (= *rec-cfg-out-pgn* 3)) (setq ok 0))
    (put-vec +pg2+ *p-hop-sc*)
    (rec-reset)
    (rec-cfg-liveness-query +org+ 0)
    (unless (and (= (aref *rec-cfg-out-live* 0) #xFFFFFFFF) (= *rec-cfg-out-pgn* 3)) (setq ok 0))
    ;; Verify safe same-page default restriction (*test-ppc-allow-xpg* = 0):
    ;; standalone call with *rec-cfg-root-pc* = 0 must NOT self-authorize (pgn = 0),
    ;; while block translation with *rec-cfg-root-pc* = +org+ stops at Page 0 boundary (pgn = 1).
    (setq *test-ppc-allow-xpg* 0)
    (rec-reset)
    (setq *rec-cfg-root-pc* 0)
    (rec-cfg-liveness-query +org+ 0)
    (unless (and (= (aref *rec-cfg-out-live* 0) #xFFFFFFFF) (= *rec-cfg-out-pgn* 0)) (setq ok 0))
    (setq *rec-cfg-root-pc* +org+)
    (rec-cfg-liveness-query +org+ 0)
    (setq *rec-cfg-root-pc* 0)
    (unless (and (= (aref *rec-cfg-out-live* 0) #xFFFFFFFF) (= *rec-cfg-out-pgn* 1)) (setq ok 0))
    (setq *test-ppc-allow-xpg* 1)
    (host-write-string "2. ppc-cfg-memo: ok=") (host-write-udec ok) (host-newline))

  ;; 3. Cross-page PPC SMC invalidation (memo eviction on +pg2+ rewrite + runtime +pg1+ rewrite)
  (let ((ok 1) (bad 0))
    (declare (type u32 ok bad))
    ;; (a) Memo entry depending on +pg2+ must be evicted by rec-code-range-gone(+pg2+, 4096),
    ;; while disjoint ranges skip the memo-table scan (#6708)
    (put-vec +org+ *p-hop-0*)
    (put-vec +pg1+ *p-hop-1*)
    (put-vec +pg2+ *p-hop-blr*)
    (setq *rec-cfg-liveness* 1)
    (rec-reset)
    (rec-cfg-liveness-query +org+ 0)
    (let ((ep0 *rec-cfg-epoch*) (sc0 *rec-cfg-inval-scans*)
          (inv0 *rec-cfg-invals*) (h0 *rec-cfg-hits*) (m0 *rec-cfg-misses*))
      (declare (type u32 ep0) (type u64 sc0 inv0 h0 m0))
      ;; Disjoint range above +pg2+: bumps epoch without scanning memo table
      (rec-code-range-gone (+ +pg2+ #x2000) #x1000)
      (unless (and (/= *rec-cfg-epoch* ep0)
                   (= *rec-cfg-inval-scans* sc0)
                   (= *rec-cfg-invals* inv0)
                   (= *rec-cfg-pg-lo* (ash +org+ -12))
                   (= *rec-cfg-pg-hi* (ash +pg2+ -12)))
        (setq ok 0))
      (rec-cfg-liveness-query +org+ 0)
      (unless (and (= (- *rec-cfg-hits* h0) 1) (= *rec-cfg-misses* m0)) (setq ok 0))
      ;; Overlapping range on +pg2+: scans once, evicts entry, resets bounds
      (rec-code-range-gone +pg2+ #x1000)
      (unless (and (= (- *rec-cfg-inval-scans* sc0) 1)
                   (> *rec-cfg-invals* inv0)
                   (= *rec-cfg-active* 0)
                   (= *rec-cfg-pg-lo* #xFFFFFFFFFFFFFFFF)
                   (= *rec-cfg-pg-hi* 0))
        (setq ok 0))
      (rec-cfg-liveness-query +org+ 0)
      (unless (= (- *rec-cfg-misses* m0) 1) (setq ok 0)))
    ;; (b) Runtime cross-page rewrite from cmpw to blt
    (put-vec +org+ *p-smc-a*)
    (put-vec +pg1+ *p-smc-b1*)
    (rec-reset)
    (setq *rec-stale* 0 *rec-gone-all* 0 *rec-gone-n* 0)
    (when (= (check-ppc-run 5 5 0 0 #xA0000000 0) 0) (setq bad (+ bad 1)))
    (put-vec +pg1+ *p-smc-b2*)
    (rec-code-range-gone +pg1+ #x1000)
    (rec-drop-stale)
    (when (= (check-ppc-run 1 5 0 0 #x00000000 0) 0) (setq bad (+ bad 1)))
    (when (= (check-ppc-run 9 5 0 0 #xF0000000 0) 0) (setq bad (+ bad 1)))
    (host-write-string "3. ppc-smc: ok=") (host-write-udec ok)
    (host-write-string " bad=") (host-write-udec bad) (host-newline))

  ;; 4. PPC Pass-ON vs Pass-OFF vs ppu-step parity + save-state checkpoint
  (let ((bad 0) (cases 0))
    (declare (type u32 bad cases))
    (put-vec +org+ *p-par*)
    (dotimes (i 12)
      (let ((r3 (case (mod i 4) (0 5) (1 1) (2 9) (t #xFFFFFFFF)))
            (r4 (case (mod i 3) (0 5) (1 2) (t #xFFFFFFFF)))
            (r5 (+ 10 i))
            (r6 (if (= (logand i 1) 0) (+ 10 i) 3))
            (cr0 (ash (logand i #xF) 28))
            (xer0 (if (= (logand i 2) 0) 0 #x20000000)))
        (declare (type u64 r3 r4 r5 r6 xer0) (type u32 cr0))
        (setq cases (+ cases 1))
        (when (= (check-ppc-parity r3 r4 r5 r6 cr0 xer0 200 (+ 2 (mod i 4))) 0)
          (setq bad (+ bad 1)))))
    (host-write-string "4. ppc-parity: cases=") (host-write-udec cases)
    (host-write-string " bad=") (host-write-udec bad) (host-newline))
  0)

#-ctil (main)
