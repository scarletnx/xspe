;;;; exec.lisp - General Instrument CP1610 complete 10-bit decoder, semantics, timing, and step loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every 10-bit decle (000h..3FFh) is decoded via DEFINSN and DEFINE-EXECUTOR
;;;; ([GI-CP1600], [MAME] src/devices/cpu/cp1610/cp1610.cpp).
;;;;
;;;; Cycle counts follow [GI-CP1600] & [MAME]:
;;;;   - Implied control (HLT, SDBD, EIS, DIS, TCI, CLRC, SETC): 4 cycles
;;;;   - 1-op register (INCR, DECR, COMR, NEGR, ADCR, GSWD, NOP, SIN, RSWD): 6 cycles
;;;;   - Shift/rotate: 6 cycles (by 1), 8 cycles (by 2)
;;;;   - Reg-to-reg (MOVR, ADDR, SUBR, CMPR, ANDR, XORR): 6 cycles (+1 if dst=R7 on write)
;;;;   - Jump / JSR: 12 cycles (J/JE/JD), 13 cycles (JSR/JSRE/JSRD)
;;;;   - Conditional branches (Bcc / BEXT): 7 cycles not taken, 9 cycles taken
;;;;   - Memory Direct: MVO 11 cycles; MVI/ALU 10 cycles (+1 if dst=R7 on write)
;;;;   - Memory Indirect / Immediate: MVO@ 9 cycles; MVI@/ALU@ 8 cycles (R1..R5, R7),
;;;;     11 cycles (R6 stack pop), +2 cycles when SDBD double-byte read is active,
;;;;     +1 cycle if dst=R7 on write (except R6 pop which stays 11 cycles).

(in-package :isa.cp1610)

;;; ---- Register & Fetch Helpers ------------------------------------------------------------

(defun cp1610-reg (cpu r)
  (declare (type cp1610 cpu) (type u8 r))
  (aref (cp1610-r cpu) (logand r 7)))

(defun cp1610-set-reg (cpu r v)
  (declare (type cp1610 cpu) (type u8 r) (type u16 v))
  (setf (aref (cp1610-r cpu) (logand r 7)) v)
  nil)

(defsemantics cp1610 cp-fetch16 ()
  "fetch 16-bit word at R7 and post-increment R7"
  (let* ((pc (reg gpr 7))
         (w (cp1610-read16 pc)))
    (declare (type u16 pc w))
    (set-reg gpr 7 (wrap 16 (+ pc 1)))
    w))

(defsemantics cp1610 cp-fetch10 ()
  "fetch 10-bit instruction decle at R7 and post-increment R7"
  (logand (cp-fetch16 cpu) #x3FF))

(defsemantics cp1610 cp-inhibit-irq ()
  "mark the just-executed instruction as non-interruptible"
  (set-reg-field flags intrm 1)
  nil)

;;; ---- Flag Helpers ------------------------------------------------------------------------

(defsemantics cp1610 cp-set-sz ((res u16))
  "update S (bit 15) and Z flags from 16-bit RES"
  (set-reg-fields flags
    s (bit-at res 15)
    z (b2i (= res 0)))
  nil)

(defsemantics cp1610 cp-set-sz7 ((res u16))
  "update S (bit 7 quirk for right shifts & SWAP) and Z (16-bit) from RES ([GI-CP1600], [MAME])"
  (set-reg-fields flags
    s (bit-at res 7)
    z (b2i (= res 0)))
  nil)

(defsemantics cp1610 cp-alu-add ((a u16) (b u16))
  "16-bit A + B updating S, Z, O, C -> 16-bit sum"
  (let ((res (wrap 16 (+ a b))))
    (declare (type u16 res))
    (set-reg-fields flags
      s (bit-at res 15)
      z (b2i (= res 0))
      o (add-overflow 16 a b)
      c (carry-out 16 a b))
    res))

(defsemantics cp1610 cp-alu-sub ((a u16) (b u16))
  "16-bit A - B (= A + ~B + 1) updating S, Z, O, C (C=1 when no borrow) -> 16-bit diff"
  (let* ((inv (logxor b #xFFFF))
         (sum (+ (the u32 a) (the u32 inv) 1))
         (res (wrap 16 sum)))
    (declare (type u32 inv sum) (type u16 res))
    (set-reg-fields flags
      s (bit-at res 15)
      z (b2i (= res 0))
      o (sub-overflow 16 a b)
      c (b2i (>= sum #x10000)))
    res))

;;; ---- Memory Operand Helpers (Direct, Indirect, Stack, Immediate, SDBD) -------------------

(defsemantics cp1610 cp-read-indirect ((m u8))
  "read 16-bit operand for indirect/immediate mode M (1..7), honoring R4/R5 post-inc, R6 pre-dec, R7 imm, and SDBD"
  (let ((sdbd (reg-field flags d)))
    (declare (type u8 sdbd))
    (cond
      ((= m 6)
       ;; R6 stack pop: pre-decrement R6, single 16-bit word read (SDBD does not double-pop)
       (let ((sp (wrap 16 (- (reg gpr 6) 1))))
         (declare (type u16 sp))
         (set-reg gpr 6 sp)
         (cp1610-read16 sp)))
      ((or (= m 4) (= m 5) (= m 7))
       ;; Auto-increment R4, R5, or R7 (immediate)
       (let ((ea (reg gpr m)))
         (declare (type u16 ea))
         (if (= sdbd 1)
             (let* ((lo (logand (cp1610-read16 ea) #xFF))
                    (ea1 (wrap 16 (+ ea 1)))
                    (hi (logand (cp1610-read16 ea1) #xFF)))
               (declare (type u16 lo ea1 hi))
               (set-reg gpr m (wrap 16 (+ ea 2)))
               (logior lo (ash hi 8)))
             (progn
               (set-reg gpr m (wrap 16 (+ ea 1)))
               (cp1610-read16 ea)))))
      (t
       ;; Non-auto-increment R1..R3
       (let ((ea (reg gpr m)))
         (declare (type u16 ea))
         (if (= sdbd 1)
             (let ((lo (logand (cp1610-read16 ea) #xFF))
                   (hi (logand (cp1610-read16 (wrap 16 (+ ea 1))) #xFF)))
               (declare (type u16 lo hi))
               (logior lo (ash hi 8)))
             (cp1610-read16 ea)))))))

(defsemantics cp1610 cp-ind-cycles ((m u8) (d u8) (writes-dst u8))
  "cycle count for indirect/immediate read memory op on address reg M and dest reg D"
  (let ((sdbd (reg-field flags d)))
    (declare (type u8 sdbd))
    (cond
      ((= m 6) 11)
      (t (+ 8
            (if (= sdbd 1) 2 0)
            (if (and (= writes-dst 1) (= d 7)) 1 0))))))

;;; ---- Group 0: Implied, Control, Jump/JSR, Single-Register --------------------------------

(definsn cp1610 hlt "0000000000"
  (:asm "hlt")
  (:doc "Halt processor until interrupt")
  (setf (cp1610-halt cpu) 1)
  4)

(definsn cp1610 sdbd "0000000001"
  (:asm "sdbd")
  (:doc "Set Double Byte Data prefix for next instruction (non-interruptible)")
  (set-reg-fields flags d 1 intrm 1)
  4)

(definsn cp1610 eis "0000000010"
  (:asm "eis")
  (:doc "Enable Interrupt System (non-interruptible)")
  (set-reg-fields flags i 1 intrm 1)
  4)

(definsn cp1610 dis "0000000011"
  (:asm "dis")
  (:doc "Disable Interrupt System (non-interruptible)")
  (set-reg-fields flags i 0 intrm 1)
  4)

(definsn cp1610 j "0000000100"
  (:asm "j")
  (:doc "Jump / Jump to Subroutine (J, JE, JD, JSR, JSRE, JSRD; 3-word instruction)")
  (let* ((w1 (cp-fetch10 cpu))
         (w2 (cp-fetch10 cpu))
         (rr (bit-field w1 8 2))
         (ff (bit-field w1 0 2))
         (target (logior (ash (logand w1 #xFC) 8) w2))
         (ret (reg gpr 7)))
    (declare (type u16 w1 w2 target ret) (type u8 rr ff))
    (case rr
      (0 (set-reg gpr 4 ret))
      (1 (set-reg gpr 5 ret))
      (2 (set-reg gpr 6 ret)))
    (case ff
      (1 (set-reg-field flags i 1))
      (2 (set-reg-field flags i 0)))
    (set-reg gpr 7 target)
    (if (= rr 3) 12 13)))

(definsn cp1610 tci "0000000101"
  (:asm "tci")
  (:doc "Terminate Current Interrupt (non-interruptible)")
  (cp-inhibit-irq cpu)
  4)

(definsn cp1610 clrc "0000000110"
  (:asm "clrc")
  (:doc "Clear Carry flag (non-interruptible)")
  (set-reg-fields flags c 0 intrm 1)
  4)

(definsn cp1610 setc "0000000111"
  (:asm "setc")
  (:doc "Set Carry flag (non-interruptible)")
  (set-reg-fields flags c 1 intrm 1)
  4)

(definsn cp1610 incr "0000001 r:3"
  (:asm "incr" r)
  (:doc "Increment register R (sets S, Z only)")
  (let ((res (wrap 16 (+ (reg gpr r) 1))))
    (declare (type u16 res))
    (set-reg gpr r res)
    (cp-set-sz cpu res)
    6))

(definsn cp1610 decr "0000010 r:3"
  (:asm "decr" r)
  (:doc "Decrement register R (sets S, Z only)")
  (let ((res (wrap 16 (- (reg gpr r) 1))))
    (declare (type u16 res))
    (set-reg gpr r res)
    (cp-set-sz cpu res)
    6))

(definsn cp1610 comr "0000011 r:3"
  (:asm "comr" r)
  (:doc "Ones-complement register R (sets S, Z)")
  (let ((res (logxor (reg gpr r) #xFFFF)))
    (declare (type u16 res))
    (set-reg gpr r res)
    (cp-set-sz cpu res)
    6))

(definsn cp1610 negr "0000100 r:3"
  (:asm "negr" r)
  (:doc "Twos-complement negate register R (sets S, Z, O, C)")
  (let ((res (cp-alu-sub cpu 0 (reg gpr r))))
    (declare (type u16 res))
    (set-reg gpr r res)
    6))

(definsn cp1610 adcr "0000101 r:3"
  (:asm "adcr" r)
  (:doc "Add Carry flag to register R (sets S, Z, O, C)")
  (let ((res (cp-alu-add cpu (reg gpr r) (reg-field flags c))))
    (declare (type u16 res))
    (set-reg gpr r res)
    6))

(definsn cp1610 gswd "00001100 d:2"
  (:asm "gswd" d)
  (:doc "Get Status Word into R0..R3: bits 7..4 hold S,Z,O,C, duplicated into high byte bits 15..12 *(unverified)*")
  (let ((f (logand (reg flags) #xF0)))
    (declare (type u16 f))
    ;; S,Z,O,C appear in bits 7..4 (used by RSWD and 8-bit scratchpad saves) and mirrored in bits 15..12
    ;; from the CP1600's 8-bit internal bus *(unverified: high-byte mirror bits 15..12 vs 11..8)*
    (set-reg gpr d (logior f (ash f 8)))
    (cp-inhibit-irq cpu)
    6))

(definsn cp1610 nop "000011010 m:1"
  (:asm "nop" m)
  (:doc "No operation (non-interruptible)")
  (cp-inhibit-irq cpu)
  6)

(definsn cp1610 sin "000011011 m:1"
  (:asm "sin" m)
  (:doc "Software Interrupt pulse (non-interruptible)")
  (cp-inhibit-irq cpu)
  6)

(definsn cp1610 rswd "0000111 r:3"
  (:asm "rswd" r)
  (:doc "Return Status Word from bits 7..4 of R (non-interruptible)")
  (let ((v (reg gpr r)))
    (declare (type u16 v))
    (set-reg-fields flags
      s (bit-at v 7)
      z (bit-at v 6)
      o (bit-at v 5)
      c (bit-at v 4)
      intrm 1)
    6))

;;; ---- Shift & Rotate Group (040h..07Fh, R0..R3 only, all non-interruptible) ---------------

(definsn cp1610 swap "0001000 m:1 r:2"
  (:asm "swap" r m)
  (:doc "Swap bytes (m=0) or duplicate low byte into both bytes (m=1); S from bit 7")
  (let* ((v (reg gpr r))
         (lo (logand v #xFF))
         (hi (ash v -8))
         (res (if (= m 0)
                  (logior (ash lo 8) hi)
                  (logior (ash lo 8) lo))))
    (declare (type u16 v lo hi res))
    (set-reg gpr r res)
    (cp-set-sz7 cpu res)
    (cp-inhibit-irq cpu)
    (if (= m 0) 6 8)))

(definsn cp1610 sll "0001001 m:1 r:2"
  (:asm "sll" r m)
  (:doc "Shift Logical Left by 1 (m=0) or 2 (m=1); sets S (bit 15), Z")
  (let ((res (wrap 16 (ash (reg gpr r) (if (= m 0) 1 2)))))
    (declare (type u16 res))
    (set-reg gpr r res)
    (cp-set-sz cpu res)
    (cp-inhibit-irq cpu)
    (if (= m 0) 6 8)))

(definsn cp1610 rlc "0001010 m:1 r:2"
  (:asm "rlc" r m)
  (:doc "Rotate Left through C (m=0) or O:C pair (m=1); sets S (bit 15), Z, C[, O]")
  (let ((v (reg gpr r))
        (oc (reg-field flags c))
        (oo (reg-field flags o)))
    (declare (type u16 v) (type u8 oc oo))
    (if (= m 0)
        (let ((res (logior (wrap 16 (ash v 1)) oc)))
          (declare (type u16 res))
          (set-reg gpr r res)
          (set-reg-fields flags s (bit-at res 15) z (b2i (= res 0)) c (bit-at v 15) intrm 1)
          6)
        (let ((res (logior (wrap 16 (ash v 2)) (ash oo 1) oc)))
          (declare (type u16 res))
          (set-reg gpr r res)
          (set-reg-fields flags s (bit-at res 15) z (b2i (= res 0)) o (bit-at v 15) c (bit-at v 14) intrm 1)
          8))))

(definsn cp1610 sllc "0001011 m:1 r:2"
  (:asm "sllc" r m)
  (:doc "Shift Logical Left into C (m=0) or O:C (m=1); sets S (bit 15), Z, C[, O]")
  (let ((v (reg gpr r)))
    (declare (type u16 v))
    (if (= m 0)
        (let ((res (wrap 16 (ash v 1))))
          (declare (type u16 res))
          (set-reg gpr r res)
          (set-reg-fields flags s (bit-at res 15) z (b2i (= res 0)) c (bit-at v 15) intrm 1)
          6)
        (let ((res (wrap 16 (ash v 2))))
          (declare (type u16 res))
          (set-reg gpr r res)
          (set-reg-fields flags s (bit-at res 15) z (b2i (= res 0)) o (bit-at v 15) c (bit-at v 14) intrm 1)
          8))))

(definsn cp1610 slr "0001100 m:1 r:2"
  (:asm "slr" r m)
  (:doc "Shift Logical Right by 1 (m=0) or 2 (m=1); sets S (bit 7), Z")
  (let ((res (ash (reg gpr r) (if (= m 0) -1 -2))))
    (declare (type u16 res))
    (set-reg gpr r res)
    (cp-set-sz7 cpu res)
    (cp-inhibit-irq cpu)
    (if (= m 0) 6 8)))

(definsn cp1610 sar "0001101 m:1 r:2"
  (:asm "sar" r m)
  (:doc "Shift Arithmetic Right by 1 (m=0) or 2 (m=1); sets S (bit 7), Z")
  (let* ((v (reg gpr r))
         (sgn (if (logbitp 15 v) 1 0))
         (res (if (= m 0)
                  (logior (ash v -1) (if (= sgn 1) #x8000 0))
                  (logior (ash v -2) (if (= sgn 1) #xC000 0)))))
    (declare (type u16 v res) (type u8 sgn))
    (set-reg gpr r res)
    (cp-set-sz7 cpu res)
    (cp-inhibit-irq cpu)
    (if (= m 0) 6 8)))

(definsn cp1610 rrc "0001110 m:1 r:2"
  (:asm "rrc" r m)
  (:doc "Rotate Right through C (m=0) or O:C pair (m=1); sets S (bit 7), Z, C[, O]")
  (let ((v (reg gpr r))
        (oc (reg-field flags c))
        (oo (reg-field flags o)))
    (declare (type u16 v) (type u8 oc oo))
    (if (= m 0)
        (let ((res (logior (ash v -1) (ash (the u16 oc) 15))))
          (declare (type u16 res))
          (set-reg gpr r res)
          (set-reg-fields flags s (bit-at res 7) z (b2i (= res 0)) c (bit-at v 0) intrm 1)
          6)
        (let ((res (logior (ash v -2) (ash (the u16 oo) 15) (ash (the u16 oc) 14))))
          (declare (type u16 res))
          (set-reg gpr r res)
          (set-reg-fields flags s (bit-at res 7) z (b2i (= res 0)) o (bit-at v 1) c (bit-at v 0) intrm 1)
          8))))

(definsn cp1610 sarc "0001111 m:1 r:2"
  (:asm "sarc" r m)
  (:doc "Shift Arithmetic Right into C (m=0) or O:C (m=1); sets S (bit 7), Z, C[, O]")
  (let* ((v (reg gpr r))
         (sgn (if (logbitp 15 v) 1 0)))
    (declare (type u16 v) (type u8 sgn))
    (if (= m 0)
        (let ((res (logior (ash v -1) (if (= sgn 1) #x8000 0))))
          (declare (type u16 res))
          (set-reg gpr r res)
          (set-reg-fields flags s (bit-at res 7) z (b2i (= res 0)) c (bit-at v 0) intrm 1)
          6)
        (let ((res (logior (ash v -2) (if (= sgn 1) #xC000 0))))
          (declare (type u16 res))
          (set-reg gpr r res)
          (set-reg-fields flags s (bit-at res 7) z (b2i (= res 0)) o (bit-at v 1) c (bit-at v 0) intrm 1)
          8))))

;;; ---- Group 1: Register-to-Register Operations (080h..1FFh) -------------------------------

(defmacro defcp-regop (name opbits doc writes-dst &body expr)
  `(definsn cp1610 ,name ,(concatenate 'string opbits " s:3 d:3")
     (:asm ,(string-downcase (symbol-name name)) s d)
     (:doc ,doc)
     (let ((src (reg gpr s))
           (dst (reg gpr d)))
       (declare (type u16 src dst) (ignorable dst))
       ,@expr
       ,(if writes-dst '(if (= d 7) 7 6) 6))))

(defcp-regop movr "0010" "Move Register (Rd <- Rs; sets S, Z)" t
  (set-reg gpr d src)
  (cp-set-sz cpu src))

(defcp-regop addr "0011" "Add Register (Rd <- Rd + Rs; sets S, Z, O, C)" t
  (set-reg gpr d (cp-alu-add cpu dst src)))

(defcp-regop subr "0100" "Subtract Register (Rd <- Rd - Rs; sets S, Z, O, C)" t
  (set-reg gpr d (cp-alu-sub cpu dst src)))

(defcp-regop cmpr "0101" "Compare Register (Rd - Rs; sets S, Z, O, C)" nil
  (cp-alu-sub cpu dst src))

(defcp-regop andr "0110" "Bitwise AND Register (Rd <- Rd & Rs; sets S, Z)" t
  (let ((res (logand dst src)))
    (declare (type u16 res))
    (set-reg gpr d res)
    (cp-set-sz cpu res)))

(defcp-regop xorr "0111" "Bitwise XOR Register (Rd <- Rd ^ Rs; sets S, Z)" t
  (let ((res (logxor dst src)))
    (declare (type u16 res))
    (set-reg gpr d res)
    (cp-set-sz cpu res)))

;;; ---- Group 2: Conditional Branches (200h..23Fh) ------------------------------------------

(defsemantics cp1610 cp-cond-p ((cc u8))
  "evaluate CP1610 4-bit branch condition CC (0..15; bit 3 inverts base condition 0..7)"
  (let* ((s (reg-field flags s))
         (z (reg-field flags z))
         (o (reg-field flags o))
         (c (reg-field flags c))
         (base (case (logand cc 7)
                 (0 1)                               ; B / NOPP
                 (1 c)                               ; BC (BLGE) / BNC (BLLT)
                 (2 o)                               ; BOV / BNOV
                 (3 (logxor s 1))                    ; BPL / BMI
                 (4 z)                               ; BEQ / BNEQ
                 (5 (logxor s o))                    ; BLT / BGE
                 (6 (logior (logxor s o) z))         ; BLE / BGT
                 (t (logxor s c)))))                 ; BUSC / BESC
    (declare (type u8 s z o c base))
    (if (logbitp 3 cc) (logxor base 1) base)))

(defsemantics cp1610 cp-branch ((dir u8) (take u8))
  "fetch 16-bit displacement word and take branch when TAKE=1 (dir=0 fwd, dir=1 bwd 1's-comp)"
  (let ((disp (cp-fetch16 cpu)))
    (declare (type u16 disp))
    (if (= take 1)
        (let ((pc (reg gpr 7)))
          (declare (type u16 pc))
          (set-reg gpr 7
            (if (= dir 0)
                (wrap 16 (+ pc disp))
                (wrap 16 (- pc disp 1))))
          9)
        7)))

(definsn cp1610 bcc "10000 dir:1 cc:4"
  (:asm "bcc" dir cc)
  (:doc "Conditional relative branch (16 conditions: B, BC/BLGE, BOV, BPL, BEQ, BLT, BLE, BUSC and inverses)")
  (cp-branch cpu dir (cp-cond-p cpu cc)))

(definsn cp1610 bext "10001 dir:1 cc:4"
  (:asm "bext" dir cc)
  (:doc "Branch on External Condition EBCA0..3")
  (cp-branch cpu dir (if (/= (cp1610-bext cc) 0) 1 0)))

;;; ---- Group 3: Memory Reference Operations (240h..3FFh) -----------------------------------

(definsn cp1610 mvo "1001000 s:3"
  (:asm "mvo" s)
  (:doc "Move Out Direct: mem[addr] <- Rs")
  (let ((ea (cp-fetch16 cpu)))
    (declare (type u16 ea))
    (cp1610-write16 ea (reg gpr s))
    11))

(definsn cp1610 mvo@ "1001 m:3!000 s:3"
  (:asm "mvo@" s m)
  (:doc "Move Out Indirect: mem[Rm] <- Rs (R4/R5/R6/R7 post-increment)")
  (let ((ea (reg gpr m)))
    (declare (type u16 ea))
    (cp1610-write16 ea (reg gpr s))
    (when (>= m 4)
      (set-reg gpr m (wrap 16 (+ ea 1))))
    9))

(defmacro defcp-memop (dir-name ind-name opbits doc writes-dst &body expr)
  `(progn
     (definsn cp1610 ,dir-name ,(concatenate 'string opbits "000 d:3")
       (:asm ,(string-downcase (symbol-name dir-name)) d)
       (:doc ,(concatenate 'string doc " (Direct)"))
       (let* ((ea (cp-fetch16 cpu))
              (val (cp1610-read16 ea))
              (dst (reg gpr d)))
         (declare (type u16 ea val dst) (ignorable dst))
         ,@expr
         ,(if writes-dst '(if (= d 7) 11 10) 10)))
     (definsn cp1610 ,ind-name ,(concatenate 'string opbits " m:3!000 d:3")
       (:asm ,(string-downcase (symbol-name ind-name)) m d)
       (:doc ,(concatenate 'string doc " (Indirect / Immediate with SDBD support)"))
       (let* ((cyc (cp-ind-cycles cpu m d ,(if writes-dst 1 0)))
              (val (cp-read-indirect cpu m))
              (dst (reg gpr d)))
         (declare (type u32 cyc) (type u16 val dst) (ignorable dst))
         ,@expr
         cyc))))

(defcp-memop mvi mvi@ "1010" "Move In (Rd <- operand; flags unchanged)" t
  (set-reg gpr d val))

(defcp-memop add add@ "1011" "Add (Rd <- Rd + operand; sets S, Z, O, C)" t
  (set-reg gpr d (cp-alu-add cpu dst val)))

(defcp-memop sub sub@ "1100" "Subtract (Rd <- Rd - operand; sets S, Z, O, C)" t
  (set-reg gpr d (cp-alu-sub cpu dst val)))

(defcp-memop cmp cmp@ "1101" "Compare (Rd - operand; sets S, Z, O, C)" nil
  (cp-alu-sub cpu dst val))

(defcp-memop and and@ "1110" "Bitwise AND (Rd <- Rd & operand; sets S, Z)" t
  (let ((res (logand dst val)))
    (declare (type u16 res))
    (set-reg gpr d res)
    (cp-set-sz cpu res)))

(defcp-memop xor xor@ "1111" "Bitwise XOR (Rd <- Rd ^ operand; sets S, Z)" t
  (let ((res (logxor dst val)))
    (declare (type u16 res))
    (set-reg gpr d res)
    (cp-set-sz cpu res)))

;;; ---- Decoder & Executor ------------------------------------------------------------------

(defsemantics cp1610 cp1610-illegal ((insn (unsigned-byte 10)))
  (setf (cp1610-exc cpu) +exc-refused+
        (cp1610-refused cpu) insn)
  4)

(define-decoder cp1610-decode cp1610)
(define-executor cp1610-execute cp1610 :illegal cp1610-illegal)

;;; ---- Reset, Interrupt Delivery, Step & Run -----------------------------------------------

(defun cp1610-reset (cpu &optional (reset-pc #x1000))
  "reset CP1610 state: clear R0..R6, set R7/PC to RESET-PC (default 1000h), disable IRQs"
  (declare (type cp1610 cpu) (type u16 reset-pc))
  (dotimes (i 7) (setf (aref (cp1610-r cpu) i) 0))
  (setf (aref (cp1610-r cpu) 7) reset-pc
        (cp1610-pc cpu) reset-pc
        (cp1610-npc cpu) reset-pc
        (cp1610-flags cpu) 0
        (cp1610-halt cpu) 0
        (cp1610-irq cpu) 0
        (cp1610-irq-vec cpu) #x1004
        (cp1610-cycles cpu) 0
        (cp1610-exc cpu) +exc-none+
        (cp1610-refused cpu) 0)
  nil)

(defun cp1610-take-irq (cpu)
  "service INTRM maskable interrupt: push R7 onto R6 stack, clear I, vector to irq-vec (1004h)"
  (declare (type cp1610 cpu))
  (let ((sp (aref (cp1610-r cpu) 6))
        (pc (aref (cp1610-r cpu) 7))
        (vec (cp1610-irq-vec cpu)))
    (declare (type u16 sp pc vec))
    (cp1610-write16 sp pc)
    (setf (aref (cp1610-r cpu) 6) (wrap 16 (+ sp 1))
          (aref (cp1610-r cpu) 7) vec
          (cp1610-pc cpu) vec
          (cp1610-npc cpu) vec
          (cp1610-halt cpu) 0
          (cp1610-flags cpu) (logand (cp1610-flags cpu) (logxor +flag-i+ #xFF))
          (cp1610-cycles cpu) (wrap 64 (+ (cp1610-cycles cpu) 12)))
    12))

(defun cp1610-step (cpu)
  "execute one CP1610 instruction (or service a pending INTRM interrupt) -> cycles consumed"
  (declare (type cp1610 cpu))
  (with-isa (cp1610)
    ;; Check maskable INTRM before instruction fetch (blocked when I=0, D=1, or INTRM-inhibit=1)
    (when (and (/= (cp1610-irq cpu) 0)
               (/= (logand (cp1610-flags cpu) +flag-i+) 0)
               (= (logand (cp1610-flags cpu) (logior +flag-d+ +flag-intrm+)) 0))
      (return-from cp1610-step (cp1610-take-irq cpu)))
    (when (/= (cp1610-halt cpu) 0)
      (setf (cp1610-cycles cpu) (wrap 64 (+ (cp1610-cycles cpu) 4)))
      (return-from cp1610-step 4))
    ;; Clear previous non-interruptible latch before fetching & executing
    (setf (cp1610-flags cpu) (logand (cp1610-flags cpu) (logxor +flag-intrm+ #xFF))
          (cp1610-pc cpu) (aref (cp1610-r cpu) 7))
    (let* ((op (cp-fetch10 cpu))
           (cyc (cp1610-execute cpu op)))
      (declare (type (unsigned-byte 10) op) (type u32 cyc))
      ;; Clear SDBD prefix after every instruction except SDBD itself (001h)
      (when (/= op 1)
        (setf (cp1610-flags cpu) (logand (cp1610-flags cpu) (logxor +flag-d+ #xFF))))
      (setf (cp1610-npc cpu) (aref (cp1610-r cpu) 7)
            (cp1610-cycles cpu) (wrap 64 (+ (cp1610-cycles cpu) cyc)))
      cyc)))

(define-isa-run-loop cp1610-run :state cp1610 :step cp1610-step :max-type u32
  :while (and (= (cp1610-exc cpu) +exc-none+) (= (cp1610-halt cpu) 0)))
