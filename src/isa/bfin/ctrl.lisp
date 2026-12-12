;;;; ctrl.lisp - Blackfin control flow, stack, condition-code, loop and debug semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Formats covered (17 of 38):
;;;;   16-bit: progctrl, cactrl, pushpopreg, pushpopmult, ccmv, ccflag,
;;;;           cc2dreg, cc2stat, brcc, ujump, regmv, pseudodbg, pseudochr
;;;;   32-bit: loopsetup, calla, linkage, pseudodbg-assert

(in-package :isa.bfin)

;;; ---- ProgCtrl (16-bit: NOP, RTS/RTI/RTX/RTN/RTE, IDLE/CSYNC/SSYNC, CLI/STI,
;;;                 JUMP/CALL (Preg)/(PC+Preg), RAISE, EXCPT, TESTSET) --------

(defbfin16 progctrl (:asm "progctrl" prgfunc poprnd)
  (:doc "Program control: NOP, returns, sync, CLI/STI, indirect JUMP/CALL, RAISE, EXCPT, TESTSET")
  (case prgfunc
    (0 (if (= poprnd 0) nil (raise :illegal))) ; NOP
    (1 (case poprnd
         (0 (branch-to (bfin-rets cpu)))             ; RTS
         (1 (branch-to (bfin-reti cpu)))             ; RTI
         (2 (branch-to (bfin-retx cpu)))             ; RTX
         (3 (branch-to (bfin-retn cpu)))             ; RTN
         (4 (branch-to (bfin-rete cpu)))             ; RTE
         (t (raise :illegal))))
    (2 (case poprnd
         (0 (setf (bfin-halted cpu) 1) (raise :idle)) ; IDLE
         (3 nil)                                      ; CSYNC
         (4 nil)                                      ; SSYNC
         (5 (raise :emu))                             ; EMUEXCPT
         (t (raise :illegal))))
    (3 (if (< poprnd 8)                         ; CLI Dreg
           (progn
             (set-reg d poprnd (bfin-imask cpu))
             (setf (bfin-imask cpu) (logand (bfin-imask cpu) #x001F)))
           (raise :illegal)))
    (4 (if (< poprnd 8)                         ; STI Dreg
           (setf (bfin-imask cpu) (reg d poprnd))
           (raise :illegal)))
    (5 (if (< poprnd 8)                         ; JUMP (Preg)
           (branch-to (reg p poprnd))
           (raise :illegal)))
    (6 (if (< poprnd 8)                         ; CALL (Preg)
           (progn
             (setf (bfin-rets cpu) (wrap 32 (+ (insn-pc) 2)))
             (branch-to (reg p poprnd)))
           (raise :illegal)))
    (7 (if (< poprnd 8)                         ; CALL (PC + Preg)
           (progn
             (setf (bfin-rets cpu) (wrap 32 (+ (insn-pc) 2)))
             (branch-to (wrap 32 (+ (insn-pc) (reg p poprnd)))))
           (raise :illegal)))
    (8 (if (< poprnd 8)                         ; JUMP (PC + Preg)
           (branch-to (wrap 32 (+ (insn-pc) (reg p poprnd))))
           (raise :illegal)))
    (9 (setf (bfin-exc-arg cpu) poprnd)         ; RAISE uimm4
       (raise :raise))
    (10 (setf (bfin-exc-arg cpu) poprnd)        ; EXCPT uimm4
        (setf (bfin-retx cpu) (wrap 32 (+ (insn-pc) 2)))
        (setf (bfin-seqstat cpu) (logior (logand (bfin-seqstat cpu) #xFFFFFFC0) (logand poprnd #x3F)))
        (raise :excpt))
    (11 (if (<= poprnd 5)                       ; TESTSET (Preg) - atomic byte test-and-set bit 7
            (let* ((addr (reg p poprnd))
                   (b (mem 8 addr)))
              (bfin-set-astat-bit cpu +astat-cc+ (if (= b 0) 1 0))
              (set-mem 8 addr (logior b #x80)))
            (raise :illegal)))
    (t (raise :illegal))))

;;; ---- CaCTRL (16-bit: PREFETCH / FLUSHINV / FLUSH / IFLUSH [Preg] / [Preg++])

(defbfin16 cactrl (:asm "cactrl" a op reg)
  (:doc "Cache control: PREFETCH, FLUSHINV, FLUSH, IFLUSH with optional cache-line post-increment")
  (declare (ignore op))
  ;; Architectural cache maintenance is transparent in flat memory; a=1 advances Preg by 32-byte line.
  (when (= a 1)
    (set-reg p reg (wrap 32 (+ (reg p reg) 32)))))

;;; ---- PushPopReg (16-bit: [--SP] = allreg / allreg = [SP++]) ---------------

(defbfin16 pushpopreg (:asm "pushpopreg" w grp reg)
  (:doc "Push or pop a single architected register using SP (P6)")
  (cond
    ((and (= w 1) (bfin-allreg-valid-p grp reg) (not (and (= grp 1) (= reg 6))))
     (let ((sp (wrap 32 (- (reg p 6) 4))))
       (set-reg p 6 sp)
       (set-mem 32 sp (bfin-allreg-read cpu grp reg))))
    ((and (= w 0) (bfin-allreg-valid-p grp reg) (not (and (= grp 1) (= reg 6))))
     (let* ((sp (reg p 6))
            (val (mem 32 sp)))
       (set-reg p 6 (wrap 32 (+ sp 4)))
       (bfin-allreg-write cpu grp reg val)))
    (t (raise :illegal))))

;;; ---- PushPopMultiple (16-bit: [--SP] = (R7:dr, P5:pr) / (R7:dr, P5:pr) = [SP++])

(defbfin16 pushpopmult (:asm "pushpopmult" d p w dr pr)
  (:doc "Push or pop multiple data (R7:dr) and pointer (P5:pr) registers")
  (if (or (> pr 5) (and (= d 0) (= p 0)))
      (raise :illegal)
      (if (= w 1)
          ;; Push: R7 down to R[dr], then P5 down to P[pr]
          (let ((sp (reg p 6)))
            (when (= d 1)
              (let ((k 7))
                (loop
                  (setq sp (wrap 32 (- sp 4)))
                  (set-mem 32 sp (reg d k))
                  (when (= k dr) (return))
                  (setq k (- k 1)))))
            (when (= p 1)
              (let ((k 5))
                (loop
                  (setq sp (wrap 32 (- sp 4)))
                  (set-mem 32 sp (reg p k))
                  (when (= k pr) (return))
                  (setq k (- k 1)))))
            (set-reg p 6 sp))
          ;; Pop: P[pr] up to P5, then R[dr] up to R7 (reverse of push)
          (let ((sp (reg p 6)))
            (when (= p 1)
              (let ((k pr))
                (loop
                  (set-reg p k (mem 32 sp))
                  (setq sp (wrap 32 (+ sp 4)))
                  (when (= k 5) (return))
                  (setq k (+ k 1)))))
            (when (= d 1)
              (let ((k dr))
                (loop
                  (set-reg d k (mem 32 sp))
                  (setq sp (wrap 32 (+ sp 4)))
                  (when (= k 7) (return))
                  (setq k (+ k 1)))))
            (set-reg p 6 sp)))))

;;; ---- ccMV (16-bit: IF CC / IF !CC dst = src) ------------------------------

(defbfin16 ccmv (:asm "ccmv" tf d s dst src)
  (:doc "Conditional move between D/P registers based on ASTAT.CC")
  (let ((cc (bfin-astat-bit cpu +astat-cc+)))
    (when (= cc tf)
      (let ((val (if (= s 0) (reg d src) (reg p src))))
        (if (= d 0)
            (set-reg d dst val)
            (set-reg p dst val))))))

;;; ---- CCflag (16-bit: CC = x ==/< /<= y [signed/unsigned], A0 vs A1) -------

(defbfin16 ccflag (:asm "ccflag" i opc g y x)
  (:doc "Compare data/pointer registers, immediates, or accumulators and write ASTAT.CC")
  (if (and (>= opc 5) (= i 0) (= g 0) (= x 0) (= y 0))
      (let* ((a0s (bfin-acc-sext40 (bfin-a0 cpu)))
             (a1s (bfin-acc-sext40 (bfin-a1 cpu)))
             (res (case opc
                    (5 (if (= a0s a1s) 1 0))
                    (6 (if (< a0s a1s) 1 0))
                    (t (if (<= a0s a1s) 1 0)))))
        (bfin-set-astat-bit cpu +astat-cc+ res))
      (if (< opc 5)
          (let* ((lhs (if (= g 0) (reg d x) (reg p x)))
                 (rhs (cond ((= i 0) (if (= g 0) (reg d y) (reg p y)))
                            ((< opc 3) (wrap 32 (bfin-sext32 y 3)))
                            (t y)))
                 (ls (bfin-sext32 lhs 32))
                 (rs (bfin-sext32 rhs 32))
                 (res (case opc
                        (0 (if (= lhs rhs) 1 0))
                        (1 (if (< ls rs) 1 0))
                        (2 (if (<= ls rs) 1 0))
                        (3 (if (< lhs rhs) 1 0))
                        (t (if (<= lhs rhs) 1 0)))))
            (bfin-set-astat-bit cpu +astat-cc+ res))
          (raise :illegal))))

;;; ---- CC2dreg (16-bit: Dreg = CC, CC = Dreg, CC = !CC) ---------------------

(defbfin16 cc2dreg (:asm "cc2dreg" op reg)
  (:doc "Move between ASTAT.CC and Dreg, or invert CC")
  (case op
    (0 (set-reg d reg (bfin-astat-bit cpu +astat-cc+)))
    (1 (bfin-set-astat-bit cpu +astat-cc+ (if (/= (reg d reg) 0) 1 0)))
    (3 (if (= reg 0)
           (bfin-set-astat-bit cpu +astat-cc+ (logxor 1 (bfin-astat-bit cpu +astat-cc+)))
           (raise :illegal)))
    (t (raise :illegal))))

;;; ---- CC2stat (16-bit: CC {= |= &= ^=} ASTAT[cbit] / ASTAT[cbit] op= CC) ---

(defbfin16 cc2stat (:asm "cc2stat" d op cbit)
  (:doc "Move or bitwise combine ASTAT.CC with another ASTAT status bit")
  (if (= cbit 5)
      (raise :illegal)
      (let* ((cc (bfin-astat-bit cpu +astat-cc+))
             (sb (bfin-astat-bit cpu cbit)))
        (if (= d 0)
            (bfin-set-astat-bit cpu +astat-cc+
              (case op (0 sb) (1 (logior cc sb)) (2 (logand cc sb)) (t (logxor cc sb))))
            (bfin-set-astat-bit cpu cbit
              (case op (0 cc) (1 (logior sb cc)) (2 (logand sb cc)) (t (logxor sb cc))))))))

;;; ---- BRCC (16-bit: IF CC / IF !CC JUMP pcrel10 [(BP)]) --------------------

(defbfin16 brcc (:asm "brcc" tf b offset)
  (:doc "Conditional PC-relative branch (signed 10-bit halfword offset)")
  (declare (ignore b))
  (when (= (bfin-astat-bit cpu +astat-cc+) tf)
    (let ((disp (ash (bfin-sext32 offset 10) 1)))
      (branch-to (wrap 32 (+ (insn-pc) disp))))))

;;; ---- UJUMP (16-bit: JUMP.S pcrel12) ---------------------------------------

(defbfin16 ujump (:asm "ujump" offset)
  (:doc "Short unconditional PC-relative jump (signed 12-bit halfword offset)")
  (let ((disp (ash (bfin-sext32 offset 12) 1)))
    (branch-to (wrap 32 (+ (insn-pc) disp)))))

;;; ---- REGMV (16-bit: allreg = allreg) --------------------------------------

(defbfin16 regmv (:asm "regmv" gd gs dst src)
  (:doc "Register-to-register move across the Blackfin register file")
  (if (and (bfin-allreg-valid-p gs src) (bfin-allreg-valid-p gd dst))
      (bfin-allreg-write cpu gd dst (bfin-allreg-read cpu gs src))
      (raise :illegal)))

;;; ---- LoopSetup (32-bit: LSETUP (pc+soff*2, pc+eoff*2) LCc [= Preg [>> 1]])

(defbfin32 loopsetup (:asm "loopsetup" rop c soffset reg eoffset)
  (:doc "Zero-overhead hardware loop setup (LTc, LBc and optional LCc)")
  (if (or (> reg 7) (= rop 2))
      (raise :illegal)
      (let ((lt (wrap 32 (+ (insn-pc) (ash soffset 1))))
            (lb (wrap 32 (+ (insn-pc) (ash eoffset 1)))))
        (if (= c 0)
            (progn
              (setf (bfin-lt0 cpu) lt (bfin-lb0 cpu) lb)
              (case rop
                (1 (setf (bfin-lc0 cpu) (reg p reg)))
                (3 (setf (bfin-lc0 cpu) (ash (reg p reg) -1)))))
            (progn
              (setf (bfin-lt1 cpu) lt (bfin-lb1 cpu) lb)
              (case rop
                (1 (setf (bfin-lc1 cpu) (reg p reg)))
                (3 (setf (bfin-lc1 cpu) (ash (reg p reg) -1)))))))))

;;; ---- CALLa (32-bit: CALL / JUMP.L pcrel24) --------------------------------

(defbfin32 calla (:asm "calla" s addr)
  (:doc "Long PC-relative CALL (s=1) or JUMP.L (s=0) (signed 24-bit halfword offset)")
  (let ((target (wrap 32 (+ (insn-pc) (ash (bfin-sext32 addr 24) 1)))))
    (when (= s 1)
      (setf (bfin-rets cpu) (wrap 32 (+ (insn-pc) 4))))
    (branch-to target)))

;;; ---- Linkage (32-bit: LINK framesize*4 / UNLINK) --------------------------

(defbfin32 linkage (:asm "linkage" r framesize)
  (:doc "Stack frame allocation (LINK) and teardown (UNLINK)")
  (if (= r 0)
      ;; LINK uimm16s4: [--SP] = RETS; [--SP] = FP; FP = SP; SP -= framesize*4
      (let* ((sp1 (wrap 32 (- (reg p 6) 4)))
             (sp2 (wrap 32 (- sp1 4))))
        (set-mem 32 sp1 (bfin-rets cpu))
        (set-mem 32 sp2 (reg p 7))
        (set-reg p 7 sp2)
        (set-reg p 6 (wrap 32 (- sp2 (ash framesize 2)))))
      ;; UNLINK: SP = FP; FP = [SP++]; RETS = [SP++]
      (let* ((fp (reg p 7))
             (old-fp (mem 32 fp))
             (old-rets (mem 32 (wrap 32 (+ fp 4)))))
        (set-reg p 7 old-fp)
        (setf (bfin-rets cpu) old-rets)
        (set-reg p 6 (wrap 32 (+ fp 8))))))

;;; ---- Simulator / debug pseudo-instructions (binutils bfin-dis.c) ----------

(defbfin16 pseudodbg (:asm "pseudodbg" fn grp reg)
  (:doc "Blackfin simulator debug/halt/abort/outc pseudo-instruction")
  (cond
    ((and (= fn 3) (= reg 3)) (raise :abort))
    ((and (= fn 3) (= reg 4)) (setf (bfin-halted cpu) 1) (raise :halt))
    ((and (= fn 3) (= reg 5)) (setf (bfin-halted cpu) 1) (raise :halt))
    ((and (= fn 2) (= grp 0)) (setf (bfin-outc-last cpu) (logand (reg d reg) #xFF)))
    (t nil)))

(defbfin16 pseudochr (:asm "pseudochr" ch)
  (:doc "Blackfin simulator OUTC immediate character pseudo-instruction")
  (setf (bfin-outc-last cpu) ch))

(defbfin32 pseudodbg-assert (:asm "pseudodbg-assert" dbgop grp regtest expected)
  (:doc "Blackfin simulator DBGA/DBGAL/DBGAH register halfword assertion")
  (let* ((v (bfin-allreg-read cpu grp regtest))
         (actual (if (or (= dbgop 0) (= dbgop 2))
                     (logand v #xFFFF)
                     (logand (ash v -16) #xFFFF))))
    (unless (= actual expected)
      (raise :assert))))
