;;;; alu.lisp - Sharp SM8500 memory/register helpers, 8/16-bit ALU, shifts, bit ops, MULT/DIV, conditions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Core arithmetic, flag computation (PS1: C Z S V D H B I), working-register
;;;; indexing via PS0[7:3], big-endian 16-bit pairs, and 16 branch conditions
;;;; [MAME src/devices/cpu/sm8500/sm8500.cpp, sm85ops.h].

(in-package :isa.sm8500)

;;; ---- Bus & Fetch Helpers -----------------------------------------------------------------------

(defun sm8500-add-cycles (cpu n)
  (declare (type sm8500 cpu) (type u32 n))
  (setf (sm8500-cycles cpu) (wrap 64 (+ (sm8500-cycles cpu) n)))
  nil)

(defun sm8500-rd8 (a)
  (declare (type u16 a))
  (sm8500-bus-read8 a))

(defun sm8500-wr8 (a v)
  (declare (type u16 a) (type u8 v))
  (sm8500-bus-write8 a v)
  nil)

(defun sm8500-rd16 (a)
  "Big-endian 16-bit read at A."
  (declare (type u16 a))
  (let ((hi (sm8500-rd8 a))
        (lo (sm8500-rd8 (wrap 16 (+ a 1)))))
    (declare (type u8 hi lo))
    (logior (ash hi 8) lo)))

(defun sm8500-wr16 (a v)
  "Big-endian 16-bit write at A."
  (declare (type u16 a) (type u16 v))
  (sm8500-wr8 a (wrap 8 (ash v -8)))
  (sm8500-wr8 (wrap 16 (+ a 1)) (wrap 8 v))
  nil)

(defun sm8500-data-rd8 (cpu a)
  "Read 8 bits, honouring active DM external data-memory prefix."
  (declare (type sm8500 cpu) (type u16 a))
  (if (/= (sm8500-dm cpu) 0)
      (sm8500-bus-dm-read8 a)
      (sm8500-bus-read8 a)))

(defun sm8500-data-wr8 (cpu a v)
  "Write 8 bits, honouring active DM external data-memory prefix."
  (declare (type sm8500 cpu) (type u16 a) (type u8 v))
  (if (/= (sm8500-dm cpu) 0)
      (sm8500-bus-dm-write8 a v)
      (sm8500-bus-write8 a v))
  nil)

(defun sm8500-fetch8 (cpu)
  (declare (type sm8500 cpu))
  (let* ((pc (sm8500-pc cpu))
         (v (sm8500-rd8 pc)))
    (declare (type u16 pc) (type u8 v))
    (setf (sm8500-pc cpu) (wrap 16 (+ pc 1)))
    v))

(defun sm8500-fetch16 (cpu)
  (declare (type sm8500 cpu))
  (let* ((hi (sm8500-fetch8 cpu))
         (lo (sm8500-fetch8 cpu)))
    (declare (type u8 hi lo))
    (logior (ash hi 8) lo)))

;;; ---- Working Register File (R0-R15 / RR0-RR14 via PS0[7:3]) ------------------------------------

(defun sm8500-wreg-addr (cpu r)
  "Map 4-bit working register R (0..15) into internal RAM page 0 using PS0[7:3] [MAME]."
  (declare (type sm8500 cpu) (type u8 r))
  (wrap 8 (+ (logand (sm8500-ps0 cpu) #xF8) (logand r #x0F))))

(defun sm8500-get-r (cpu r)
  (declare (type sm8500 cpu) (type u8 r))
  (sm8500-rd8 (sm8500-wreg-addr cpu r)))

(defun sm8500-set-r (cpu r v)
  (declare (type sm8500 cpu) (type u8 r v))
  (sm8500-wr8 (sm8500-wreg-addr cpu r) v)
  nil)

(defun sm8500-get-rr (cpu r)
  "Read 16-bit big-endian working register pair RR(r):RR(r+1)."
  (declare (type sm8500 cpu) (type u8 r))
  (let ((a (sm8500-wreg-addr cpu r)))
    (declare (type u8 a))
    (logior (ash (sm8500-rd8 a) 8)
            (sm8500-rd8 (wrap 8 (+ a 1))))))

(defun sm8500-set-rr (cpu r v)
  "Write 16-bit big-endian working register pair RR(r):RR(r+1)."
  (declare (type sm8500 cpu) (type u8 r) (type u16 v))
  (let ((a (sm8500-wreg-addr cpu r)))
    (declare (type u8 a))
    (sm8500-wr8 a (wrap 8 (ash v -8)))
    (sm8500-wr8 (wrap 8 (+ a 1)) (wrap 8 v)))
  nil)

;;; ---- PS1 Flag Helpers (C Z S V D H B I) --------------------------------------------------------

(defsemantics sm8500 sm8500-set-zsv ((r u8) (v u8))
  (set-reg-fields ps1
    zf (b2i (= r 0))
    sf (bit-at r 7)
    vf v)
  r)

(defsemantics sm8500 sm8500-set-zs16 ((r u16))
  (set-reg-fields ps1
    zf (b2i (= r 0))
    sf (bit-at r 15))
  r)

;;; ---- 8-Bit ALU Operations [MAME sm85ops.h] -----------------------------------------------------

(defsemantics sm8500 sm8500-add8 ((a u8) (b u8) (cin u8))
  (let* ((res (wrap 8 (+ a b cin)))
         (c (carry-out 8 a b cin))
         (v (add-overflow 8 a b cin))
         (h (carry-out 4 a b cin)))
    (declare (type u8 res c v h))
    (set-reg-fields ps1
      cf c zf (b2i (= res 0)) sf (bit-at res 7) vf v df 0 hf h)
    res))

(defsemantics sm8500 sm8500-sub8 ((a u8) (b u8) (bin u8))
  (let* ((res (wrap 8 (- a b bin)))
         (c (borrow-out 8 a b bin))
         (v (sub-overflow 8 a b bin))
         (h (borrow-out 4 a b bin)))
    (declare (type u8 res c v h))
    (set-reg-fields ps1
      cf c zf (b2i (= res 0)) sf (bit-at res 7) vf v df 1 hf h)
    res))

(defsemantics sm8500 sm8500-logic8 ((res u8))
  (set-reg-fields ps1
    zf (b2i (= res 0)) sf (bit-at res 7) vf 0)
  res)

(defsemantics sm8500 sm8500-alu8 ((op u8) (a u8) (b u8))
  "Execute 8-bit binary ALU OP (0=CMP,1=ADD,2=SUB,3=ADC,4=SBC,5=AND,6=OR,7=XOR)."
  (case op
    (0 (sm8500-sub8 cpu a b 0) a)
    (1 (sm8500-add8 cpu a b 0))
    (2 (sm8500-sub8 cpu a b 0))
    (3 (sm8500-add8 cpu a b (reg-field ps1 cf)))
    (4 (sm8500-sub8 cpu a b (reg-field ps1 cf)))
    (5 (sm8500-logic8 cpu (logand a b)))
    (6 (sm8500-logic8 cpu (logior a b)))
    (t (sm8500-logic8 cpu (logxor a b)))))

(defsemantics sm8500 sm8500-inc8 ((a u8))
  (let* ((res (wrap 8 (+ a 1)))
         (v (b2i (= a #x7F))))
    (declare (type u8 res v))
    (set-reg-fields ps1 zf (b2i (= res 0)) sf (bit-at res 7) vf v)
    res))

(defsemantics sm8500 sm8500-dec8 ((a u8))
  (let* ((res (wrap 8 (- a 1)))
         (v (b2i (= a #x80))))
    (declare (type u8 res v))
    (set-reg-fields ps1 zf (b2i (= res 0)) sf (bit-at res 7) vf v)
    res))

(defsemantics sm8500 sm8500-neg8 ((a u8))
  (sm8500-sub8 cpu 0 a 0))

(defsemantics sm8500 sm8500-da8 ((a u8))
  "Decimal Adjust (DA) using PS1 D, C, and H flags [MAME sm85ops.h]."
  (let ((res a)
        (cf (reg-field ps1 cf))
        (hf (reg-field ps1 hf))
        (df (reg-field ps1 df))
        (adj 0)
        (new-c (reg-field ps1 cf)))
    (declare (type u8 res cf hf df adj new-c))
    (when (or (= hf 1) (> (logand a #x0F) 9))
      (setq adj (logior adj #x06)))
    (when (or (= cf 1) (> a #x99))
      (setq adj (logior adj #x60) new-c 1))
    (setq res (if (= df 1) (wrap 8 (- a adj)) (wrap 8 (+ a adj))))
    (set-reg-fields ps1 cf new-c zf (b2i (= res 0)) sf (bit-at res 7))
    res))

;;; ---- Shifts, Rotates, Swap ---------------------------------------------------------------------

(defsemantics sm8500 sm8500-rr8 ((a u8))
  (let* ((b0 (bit-at a 0))
         (res (logior (ash a -1) (ash b0 7))))
    (declare (type u8 b0 res))
    (set-reg-fields ps1 cf b0 zf (b2i (= res 0)) sf (bit-at res 7) vf 0)
    res))

(defsemantics sm8500 sm8500-rl8 ((a u8))
  (let* ((b7 (bit-at a 7))
         (res (wrap 8 (logior (ash a 1) b7))))
    (declare (type u8 b7 res))
    (set-reg-fields ps1 cf b7 zf (b2i (= res 0)) sf (bit-at res 7) vf 0)
    res))

(defsemantics sm8500 sm8500-rrc8 ((a u8))
  (let* ((b0 (bit-at a 0))
         (res (logior (ash a -1) (ash (reg-field ps1 cf) 7))))
    (declare (type u8 b0 res))
    (set-reg-fields ps1 cf b0 zf (b2i (= res 0)) sf (bit-at res 7) vf 0)
    res))

(defsemantics sm8500 sm8500-rlc8 ((a u8))
  (let* ((b7 (bit-at a 7))
         (res (wrap 8 (logior (ash a 1) (reg-field ps1 cf)))))
    (declare (type u8 b7 res))
    (set-reg-fields ps1 cf b7 zf (b2i (= res 0)) sf (bit-at res 7) vf 0)
    res))

(defsemantics sm8500 sm8500-srl8 ((a u8))
  (let* ((b0 (bit-at a 0))
         (res (ash a -1)))
    (declare (type u8 b0 res))
    (set-reg-fields ps1 cf b0 zf (b2i (= res 0)) sf 0 vf 0)
    res))

(defsemantics sm8500 sm8500-sra8 ((a u8))
  (let* ((b0 (bit-at a 0))
         (res (logior (ash a -1) (logand a #x80))))
    (declare (type u8 b0 res))
    (set-reg-fields ps1 cf b0 zf (b2i (= res 0)) sf (bit-at res 7) vf 0)
    res))

(defsemantics sm8500 sm8500-sll8 ((a u8))
  (let* ((b7 (bit-at a 7))
         (res (wrap 8 (ash a 1))))
    (declare (type u8 b7 res))
    (set-reg-fields ps1 cf b7 zf (b2i (= res 0)) sf (bit-at res 7) vf 0)
    res))

(defsemantics sm8500 sm8500-swap8 ((a u8))
  (let ((res (logior (ash (logand a #x0F) 4) (ash a -4))))
    (declare (type u8 res))
    (set-reg-fields ps1 zf (b2i (= res 0)) sf (bit-at res 7))
    res))

;;; ---- 16-Bit ALU, MULT, DIV, EXTS ---------------------------------------------------------------

(defsemantics sm8500 sm8500-add16 ((a u16) (b u16) (cin u8))
  (let* ((res (wrap 16 (+ a b cin)))
         (c (carry-out 16 a b cin))
         (v (add-overflow 16 a b cin)))
    (declare (type u16 res) (type u8 c v))
    (set-reg-fields ps1
      cf c zf (b2i (= res 0)) sf (bit-at res 15) vf v df 0)
    res))

(defsemantics sm8500 sm8500-sub16 ((a u16) (b u16) (bin u8))
  (let* ((res (wrap 16 (- a b bin)))
         (c (borrow-out 16 a b bin))
         (v (sub-overflow 16 a b bin)))
    (declare (type u16 res) (type u8 c v))
    (set-reg-fields ps1
      cf c zf (b2i (= res 0)) sf (bit-at res 15) vf v df 1)
    res))

(defsemantics sm8500 sm8500-alu16 ((op u8) (a u16) (b u16))
  "Execute 16-bit binary ALU OP (0=CMPW,1=ADDW,2=SUBW,3=ADCW,4=SBCW,5=ANDW,6=ORW,7=XORW)."
  (case op
    (0 (sm8500-sub16 cpu a b 0) a)
    (1 (sm8500-add16 cpu a b 0))
    (2 (sm8500-sub16 cpu a b 0))
    (3 (sm8500-add16 cpu a b (reg-field ps1 cf)))
    (4 (sm8500-sub16 cpu a b (reg-field ps1 cf)))
    (5 (let ((r (logand a b))) (declare (type u16 r)) (sm8500-set-zs16 cpu r) (set-reg-field ps1 vf 0) r))
    (6 (let ((r (logior a b))) (declare (type u16 r)) (sm8500-set-zs16 cpu r) (set-reg-field ps1 vf 0) r))
    (t (let ((r (logxor a b))) (declare (type u16 r)) (sm8500-set-zs16 cpu r) (set-reg-field ps1 vf 0) r))))

(defsemantics sm8500 sm8500-mult ((a u8) (b u8))
  "Unsigned 8x8 -> 16 multiply (MULT) [MAME sm85ops.h]."
  (let ((res (wrap 16 (* a b))))
    (declare (type u16 res))
    (set-reg-fields ps1 zf (b2i (= res 0)) sf (bit-at res 15) vf 0 cf 0)
    res))

(defsemantics sm8500 sm8500-div ((dividend u16) (divisor u8))
  "Unsigned 16/8 -> (quotient << 8) | remainder (DIV); sets V=1 on divide by zero or overflow [MAME]."
  (if (= divisor 0)
      (progn
        (set-reg-fields ps1 vf 1 cf 1)
        dividend)
      (let* ((q (floor dividend divisor))
             (r (mod dividend divisor)))
        (declare (type u32 q r))
        (if (> q #xFF)
            (progn
              (set-reg-fields ps1 vf 1 cf 0 zf 0 sf 0)
              dividend)
            (let ((q8 (wrap 8 q)) (r8 (wrap 8 r)))
              (declare (type u8 q8 r8))
              (set-reg-fields ps1 vf 0 cf 0 zf (b2i (= q8 0)) sf (bit-at q8 7))
              (logior (ash q8 8) r8))))))

(defsemantics sm8500 sm8500-exts ((lo u8))
  "Sign-extend 8-bit LO into 16 bits (EXTS) [MAME]."
  (let ((res (wrap 16 (sext 8 lo))))
    (declare (type u16 res))
    (set-reg-fields ps1 zf (b2i (= res 0)) sf (bit-at res 15) vf 0)
    res))

;;; ---- Condition Codes (BR cc) [MAME sm85ops.h] --------------------------------------------------

(defun sm8500-cond-p (ps1 cc)
  "Evaluate 4-bit SM8500 branch condition CC against PS1 (C Z S V D H B I):
   0=F, 1=LT, 2=LE, 3=ULE, 4=OV, 5=MI, 6=Z, 7=C,
   8=T, 9=GE, A=GT, B=UGT, C=NOV, D=PL, E=NZ, F=NC."
  (declare (type u8 ps1 cc))
  (let ((c (bit-at ps1 7))
        (z (bit-at ps1 6))
        (s (bit-at ps1 5))
        (v (bit-at ps1 4)))
    (declare (type u8 c z s v))
    (case (logand cc #x0F)
      (#x0 0)
      (#x1 (logxor s v))
      (#x2 (logior z (logxor s v)))
      (#x3 (logior c z))
      (#x4 v)
      (#x5 s)
      (#x6 z)
      (#x7 c)
      (#x8 1)
      (#x9 (logxor 1 (logxor s v)))
      (#xA (logxor 1 (logior z (logxor s v))))
      (#xB (logxor 1 (logior c z)))
      (#xC (logxor 1 v))
      (#xD (logxor 1 s))
      (#xE (logxor 1 z))
      (t   (logxor 1 c)))))
