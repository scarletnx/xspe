;;;; state.lisp - Analog Devices Blackfin architected state and helpers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [BFINPRM] chapters 2-4:
;;;;   - 8 x 32-bit data registers R0..R7 (also addressed as 16-bit halves .L/.H)
;;;;   - 8 x 32-bit pointer registers P0..P5, SP (P6), FP (P7)
;;;;   - 4 x DAG sets: index I0..I3, modify M0..M3, base B0..B3, circular length L0..L3
;;;;   - 2 x 40-bit DSP accumulators A0, A1 (A0.X/A0.W, A1.X/A1.W)
;;;;   - ASTAT status register (AZ, AN, AC0_COPY, V_COPY, CC, AQ, RND_MOD,
;;;;     AC0, AC1, AV0, AV0S, AV1, AV1S, V, VS)
;;;;   - Zero-overhead hardware loops: LC0/LT0/LB0, LC1/LT1/LB1
;;;;   - Return & system registers: RETS, RETI, RETX, RETN, RETE, USP, SEQSTAT,
;;;;     SYSCFG, EMUDAT, CYCLES, CYCLES2, IMASK
;;;;   - Mixed 16-bit / 32-bit / 64-bit multi-issue little-endian instruction stream.

(in-package :isa.bfin)

(defisa bfin16 :width 16 :endian :little :state bfin
  :doc "Analog Devices Blackfin 16-bit instruction formats")

(defisa bfin32 :width 32 :endian :little :state bfin
  :doc "Analog Devices Blackfin 32-bit instruction formats")

(defstruct (bfin (:conc-name bfin-))
  (d (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8)))
  (preg (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8)))
  (i (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (m (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (b (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (l (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (a0 0 :type (unsigned-byte 64))       ; 40-bit accumulator A0 [39:0]
  (a1 0 :type (unsigned-byte 64))       ; 40-bit accumulator A1 [39:0]
  (astat 0 :type (unsigned-byte 32))    ; arithmetic status register
  (rets 0 :type (unsigned-byte 32))     ; subroutine return address
  (reti 0 :type (unsigned-byte 32))     ; interrupt return address
  (retx 0 :type (unsigned-byte 32))     ; exception return address
  (retn 0 :type (unsigned-byte 32))     ; NMI return address
  (rete 0 :type (unsigned-byte 32))     ; emulation return address
  (lc0 0 :type (unsigned-byte 32))      ; loop counter 0
  (lt0 0 :type (unsigned-byte 32))      ; loop top 0
  (lb0 0 :type (unsigned-byte 32))      ; loop bottom 0
  (lc1 0 :type (unsigned-byte 32))      ; loop counter 1
  (lt1 0 :type (unsigned-byte 32))      ; loop top 1
  (lb1 0 :type (unsigned-byte 32))      ; loop bottom 1
  (cycles 0 :type (unsigned-byte 32))   ; cycle counter low
  (cycles2 0 :type (unsigned-byte 32))  ; cycle counter high
  (usp 0 :type (unsigned-byte 32))      ; user stack pointer
  (seqstat 0 :type (unsigned-byte 32))  ; sequencer status
  (syscfg 0 :type (unsigned-byte 32))   ; system configuration
  (emudat 0 :type (unsigned-byte 32))   ; emulation data
  (imask #xFFFF :type (unsigned-byte 32)) ; interrupt mask (CLI/STI)
  (pc 0 :type (unsigned-byte 32))       ; current instruction byte address
  (npc 0 :type (unsigned-byte 32))      ; next instruction byte address
  (exc 0 :type (unsigned-byte 8))       ; pending exception/trap
  (exc-arg 0 :type (unsigned-byte 8))   ; EXCPT/RAISE vector or debug code
  (outc-last 0 :type (unsigned-byte 8)) ; last character emitted by OUTC
  (halted 0 :type (unsigned-byte 8)))   ; 1 after IDLE/HLT

;;; ASTAT bit positions ([BINUTILS] opcodes/bfin-dis.c decode_statbits)
(defconstant +astat-az+ 0)
(defconstant +astat-an+ 1)
(defconstant +astat-ac0-copy+ 2)
(defconstant +astat-v-copy+ 3)
(defconstant +astat-cc+ 5)
(defconstant +astat-aq+ 6)
(defconstant +astat-rnd-mod+ 8)
(defconstant +astat-ac0+ 12)
(defconstant +astat-ac1+ 13)
(defconstant +astat-av0+ 16)
(defconstant +astat-av0s+ 17)
(defconstant +astat-av1+ 18)
(defconstant +astat-av1s+ 19)
(defconstant +astat-v+ 24)
(defconstant +astat-vs+ 25)

;;; pending exceptions / traps (bfin-exc)
(defconstant +exc-none+ 0)
(defconstant +exc-illegal+ 1)
(defconstant +exc-excpt+ 2)
(defconstant +exc-raise+ 3)
(defconstant +exc-emu+ 4)
(defconstant +exc-idle+ 5)
(defconstant +exc-halt+ 6)
(defconstant +exc-abort+ 7)
(defconstant +exc-assert+ 8)

(defexceptions bfin :place (bfin-exc cpu)
  :kinds ((:illegal +exc-illegal+) (:excpt +exc-excpt+)
          (:raise +exc-raise+) (:emu +exc-emu+)
          (:idle +exc-idle+) (:halt +exc-halt+)
          (:abort +exc-abort+) (:assert +exc-assert+)))

(defregs bfin
  (d :count 8 :width 32 :role :gpr :slot bfin-d)
  (p :count 8 :width 32 :role :gpr :slot bfin-preg)
  (i :count 4 :width 32 :slot bfin-i)
  (m :count 4 :width 32 :slot bfin-m)
  (b :count 4 :width 32 :slot bfin-b)
  (l :count 4 :width 32 :slot bfin-l)
  (a0 :width 64 :slot bfin-a0)
  (a1 :width 64 :slot bfin-a1)
  (astat :width 32 :role :flags :codes (az an ac0-copy v-copy cc aq ac0 ac1 av0 av0s av1 av1s v vs) :slot bfin-astat
         :fields ((az 0) (an 1) (ac0-copy 2) (v-copy 3) (cc 5) (aq 6)
                  (rnd-mod 8) (ac0 12) (ac1 13)
                  (av0 16) (av0s 17) (av1 18) (av1s 19) (v 24) (vs 25)))
  (rets :width 32 :slot bfin-rets)
  (lc0 :width 32 :slot bfin-lc0)
  (lt0 :width 32 :slot bfin-lt0)
  (lb0 :width 32 :slot bfin-lb0)
  (lc1 :width 32 :slot bfin-lc1)
  (lt1 :width 32 :slot bfin-lt1)
  (lb1 :width 32 :slot bfin-lb1))

(defcontrol bfin :pc (bfin-pc cpu) :npc (bfin-npc cpu)
  :addr-width 32 :storage 32 :insn-bytes :variable :rel-base :pc)

(defmem bfin :order :le :addr-width 32)

;;; ---- bit-level, accumulator and saturation helpers ------------------------

(defun bfin-astat-bit (cpu bit)
  "Read ASTAT bit BIT (0..31) as 0 or 1."
  (declare (type bfin cpu) (type (unsigned-byte 8) bit))
  (logand (ash (bfin-astat cpu) (- (logand bit 31))) 1))

(defun bfin-set-astat-bit (cpu bit val)
  "Write ASTAT bit BIT (0..31) to 0 or 1."
  (declare (type bfin cpu) (type (unsigned-byte 8) bit) (type (unsigned-byte 8) val))
  (let* ((b (logand bit 31))
         (mask (ash 1 b))
         (cur (bfin-astat cpu)))
    (setf (bfin-astat cpu)
          (if (/= val 0)
              (logior cur mask)
              (logand cur (logxor #xFFFFFFFF mask)))))
  nil)

(defun bfin-dreg-lo (cpu r)
  (declare (type bfin cpu) (type (unsigned-byte 8) r))
  (logand (aref (bfin-d cpu) (logand r 7)) #xFFFF))

(defun bfin-dreg-hi (cpu r)
  (declare (type bfin cpu) (type (unsigned-byte 8) r))
  (logand (ash (aref (bfin-d cpu) (logand r 7)) -16) #xFFFF))

(defun bfin-set-dreg-lo (cpu r val)
  (declare (type bfin cpu) (type (unsigned-byte 8) r) (type (unsigned-byte 32) val))
  (let ((idx (logand r 7)))
    (setf (aref (bfin-d cpu) idx)
          (logior (logand (aref (bfin-d cpu) idx) #xFFFF0000)
                  (logand val #xFFFF))))
  nil)

(defun bfin-set-dreg-hi (cpu r val)
  (declare (type bfin cpu) (type (unsigned-byte 8) r) (type (unsigned-byte 32) val))
  (let ((idx (logand r 7)))
    (setf (aref (bfin-d cpu) idx)
          (logior (logand (aref (bfin-d cpu) idx) #xFFFF)
                  (ash (logand val #xFFFF) 16))))
  nil)

(defun bfin-sext32 (val bits)
  "Sign-extend BITS-bit unsigned value VAL to a signed 64-bit integer."
  (declare (type (unsigned-byte 32) val) (type (unsigned-byte 8) bits))
  (let* ((sh (- bits 1))
         (sign-bit (ash 1 sh))
         (mask (- (ash 1 bits) 1))
         (v (logand val mask)))
    (if (/= (logand v sign-bit) 0)
        (- v (ash 1 bits))
        v)))

(defun bfin-acc-sext40 (u)
  "Sign-extend 40-bit unsigned accumulator value U to a signed 64-bit integer."
  (declare (type (unsigned-byte 64) u))
  (let ((v (logand u #xFFFFFFFFFF)))
    (if (/= (logand v #x8000000000) 0)
        (- v #x10000000000)
        v)))

(defun bfin-acc-pack40 (s)
  "Pack signed 64-bit integer S into a 40-bit unsigned accumulator value."
  (declare (type (signed-byte 64) s))
  (logand s #xFFFFFFFFFF))

(defun bfin-sat40 (s)
  "Saturate signed 64-bit integer S to signed 40-bit range [-2^39, 2^39-1]."
  (declare (type (signed-byte 64) s))
  (cond ((> s #x7FFFFFFFFF) #x7FFFFFFFFF)
        ((< s (- #x8000000000)) (- #x8000000000))
        (t s)))

(defun bfin-sat32 (s)
  "Saturate signed 64-bit integer S to signed 32-bit range [-2^31, 2^31-1]."
  (declare (type (signed-byte 64) s))
  (cond ((> s #x7FFFFFFF) #x7FFFFFFF)
        ((< s (- #x80000000)) (- #x80000000))
        (t s)))

(defun bfin-sat32u (s)
  "Saturate signed 64-bit integer S to unsigned 32-bit range [0, 2^32-1]."
  (declare (type (signed-byte 64) s))
  (cond ((> s #xFFFFFFFF) #xFFFFFFFF)
        ((< s 0) 0)
        (t s)))

(defun bfin-sat16 (s)
  "Saturate signed 64-bit integer S to signed 16-bit range [-32768, 32767]."
  (declare (type (signed-byte 64) s))
  (cond ((> s 32767) 32767)
        ((< s -32768) -32768)
        (t s)))

(defun bfin-sat16u (s)
  "Saturate signed 64-bit integer S to unsigned 16-bit range [0, 65535]."
  (declare (type (signed-byte 64) s))
  (cond ((> s 65535) 65535)
        ((< s 0) 0)
        (t s)))

(defun bfin-set-az-an (cpu res)
  "Update ASTAT AZ and AN from 32-bit result RES."
  (declare (type bfin cpu) (type (unsigned-byte 32) res))
  (bfin-set-astat-bit cpu +astat-az+ (if (= res 0) 1 0))
  (bfin-set-astat-bit cpu +astat-an+ (if (/= (logand res #x80000000) 0) 1 0))
  nil)

(defsemantics bfin32 bfin-set-add32-flags ((a (unsigned-byte 32)) (b (unsigned-byte 32)) (res (unsigned-byte 32)))
  "Update ASTAT AZ, AN, AC0/AC0_COPY, V/V_COPY/VS for 32-bit A + B -> RES."
  (let* ((sum (+ (the (unsigned-byte 64) a) (the (unsigned-byte 64) b)))
         (c (if (> sum #xFFFFFFFF) 1 0))
         (sa (logand (ash a -31) 1))
         (sb (logand (ash b -31) 1))
         (sr (logand (ash res -31) 1))
         (v (if (and (= sa sb) (/= sr sa)) 1 0)))
    (bfin-set-az-an cpu res)
    (bfin-set-astat-bit cpu +astat-ac0+ c)
    (bfin-set-astat-bit cpu +astat-ac0-copy+ c)
    (bfin-set-astat-bit cpu +astat-v+ v)
    (bfin-set-astat-bit cpu +astat-v-copy+ v)
    (when (/= v 0) (bfin-set-astat-bit cpu +astat-vs+ 1)))
  nil)

(defsemantics bfin32 bfin-set-sub32-flags ((a (unsigned-byte 32)) (b (unsigned-byte 32)) (res (unsigned-byte 32)))
  "Update ASTAT AZ, AN, AC0/AC0_COPY (not-borrow), V/V_COPY/VS for 32-bit A - B -> RES."
  (let* ((c (if (>= a b) 1 0))
         (sa (logand (ash a -31) 1))
         (sb (logand (ash b -31) 1))
         (sr (logand (ash res -31) 1))
         (v (if (and (/= sa sb) (/= sr sa)) 1 0)))
    (bfin-set-az-an cpu res)
    (bfin-set-astat-bit cpu +astat-ac0+ c)
    (bfin-set-astat-bit cpu +astat-ac0-copy+ c)
    (bfin-set-astat-bit cpu +astat-v+ v)
    (bfin-set-astat-bit cpu +astat-v-copy+ v)
    (when (/= v 0) (bfin-set-astat-bit cpu +astat-vs+ 1)))
  nil)

(defun bfin-set-v (cpu v)
  "Update V, V_COPY and sticky VS."
  (declare (type bfin cpu) (type (unsigned-byte 8) v))
  (bfin-set-astat-bit cpu +astat-v+ v)
  (bfin-set-astat-bit cpu +astat-v-copy+ v)
  (when (/= v 0) (bfin-set-astat-bit cpu +astat-vs+ 1))
  nil)

(defun bfin-set-av (cpu which v)
  "Update AV0/AV0S (WHICH=0) or AV1/AV1S (WHICH=1)."
  (declare (type bfin cpu) (type (unsigned-byte 8) which v))
  (if (= which 0)
      (progn
        (bfin-set-astat-bit cpu +astat-av0+ v)
        (when (/= v 0) (bfin-set-astat-bit cpu +astat-av0s+ 1)))
      (progn
        (bfin-set-astat-bit cpu +astat-av1+ v)
        (when (/= v 0) (bfin-set-astat-bit cpu +astat-av1s+ 1))))
  nil)

;;; ---- DAG circular and bit-reversed addressing -----------------------------

(defsemantics bfin32 bfin-dag-add ((idx (unsigned-byte 8)) (delta (signed-byte 64)))
  "Add signed 32-bit DELTA to DAG index I[IDX], honouring circular buffer B[IDX]/L[IDX]."
  (let* ((k (logand idx 3))
         (cur (reg i k))
         (len (reg l k))
         (base (reg b k)))
    (if (= len 0)
        (set-reg i k (wrap 32 (+ (the (signed-byte 64) cur) delta)))
        (let* ((nxt (+ (the (signed-byte 64) cur) delta))
               (top (+ (the (signed-byte 64) base) (the (signed-byte 64) len)))
               (res (cond ((and (>= delta 0) (>= nxt top)) (- nxt (the (signed-byte 64) len)))
                          ((and (< delta 0) (< nxt (the (signed-byte 64) base))) (+ nxt (the (signed-byte 64) len)))
                          (t nxt))))
          (set-reg i k (wrap 32 res)))))
  nil)

(defun bfin-bitrev32 (x)
  "Reverse all 32 bits of X."
  (declare (type (unsigned-byte 32) x))
  (let ((r 0))
    (declare (type (unsigned-byte 32) r))
    (dotimes (k 32 r)
      (when (/= (logand (ash x (- k)) 1) 0)
        (setq r (logior r (ash 1 (- 31 k))))))))

(defun bfin-brev-add (a b)
  "Bit-reversed addition used by FFT addressing (I += M (BREV), P += P (BREV))."
  (declare (type (unsigned-byte 32) a b))
  (bfin-bitrev32 (wrap 32 (+ (bfin-bitrev32 a) (bfin-bitrev32 b)))))

;;; ---- full register file addressing (decode_allregs: grp 0..7, reg 0..7) ---

(defun bfin-allreg-valid-p (grp reg)
  "True if (GRP, REG) names a valid architected register in decode_allregs."
  (declare (type (unsigned-byte 8) grp reg))
  (case (logand grp 7)
    ((0 1 2 3 6 7) t)
    (4 (or (<= reg 3) (= reg 6) (= reg 7)))
    (t nil)))

(defsemantics bfin32 bfin-allreg-read ((grp (unsigned-byte 8)) (reg (unsigned-byte 8)))
  "Read 32-bit value of register (GRP, REG) per Blackfin decode_allregs."
  (let ((g (logand grp 7)) (r (logand reg 7)))
    (case g
      (0 (reg d r))
      (1 (reg p r))
      (2 (if (< r 4) (reg i r) (reg m (- r 4))))
      (3 (if (< r 4) (reg b r) (reg l (- r 4))))
      (4 (case r
           (0 (wrap 32 (bfin-sext32 (logand (ash (reg a0) -32) #xFF) 8)))
           (1 (wrap 32 (reg a0)))
           (2 (wrap 32 (bfin-sext32 (logand (ash (reg a1) -32) #xFF) 8)))
           (3 (wrap 32 (reg a1)))
           (6 (reg astat))
           (7 (reg rets))
           (t 0)))
      (6 (case r
           (0 (reg lc0)) (1 (reg lt0)) (2 (reg lb0))
           (3 (reg lc1)) (4 (reg lt1)) (5 (reg lb1))
           (6 (bfin-cycles cpu)) (7 (bfin-cycles2 cpu))
           (t 0)))
      (7 (case r
           (0 (bfin-usp cpu)) (1 (bfin-seqstat cpu)) (2 (bfin-syscfg cpu))
           (3 (bfin-reti cpu)) (4 (bfin-retx cpu)) (5 (bfin-retn cpu))
           (6 (bfin-rete cpu)) (7 (bfin-emudat cpu))
           (t 0)))
      (t 0))))

(defsemantics bfin32 bfin-allreg-write ((grp (unsigned-byte 8)) (reg (unsigned-byte 8)) (val (unsigned-byte 32)))
  "Write 32-bit VAL to register (GRP, REG) per Blackfin decode_allregs."
  (let ((g (logand grp 7)) (r (logand reg 7)) (v (wrap 32 val)))
    (case g
      (0 (set-reg d r v))
      (1 (set-reg p r v))
      (2 (if (< r 4)
             (set-reg i r v)
             (set-reg m (- r 4) v)))
      (3 (if (< r 4)
             (set-reg b r v)
             (set-reg l (- r 4) v)))
      (4 (case r
           (0 (set-reg a0 (logior (logand (reg a0) #xFFFFFFFF)
                                          (ash (the (unsigned-byte 64) (logand v #xFF)) 32))))
           (1 (set-reg a0 (logior (logand (reg a0) #xFF00000000)
                                          (the (unsigned-byte 64) v))))
           (2 (set-reg a1 (logior (logand (reg a1) #xFFFFFFFF)
                                          (ash (the (unsigned-byte 64) (logand v #xFF)) 32))))
           (3 (set-reg a1 (logior (logand (reg a1) #xFF00000000)
                                          (the (unsigned-byte 64) v))))
           (6 (set-reg astat v))
           (7 (set-reg rets v))))
      (6 (case r
           (0 (set-reg lc0 v)) (1 (set-reg lt0 v)) (2 (set-reg lb0 v))
           (3 (set-reg lc1 v)) (4 (set-reg lt1 v)) (5 (set-reg lb1 v))
           (6 (setf (bfin-cycles cpu) v)) (7 (setf (bfin-cycles2 cpu) v))))
      (7 (case r
           (0 (setf (bfin-usp cpu) v)) (1 (setf (bfin-seqstat cpu) v)) (2 (setf (bfin-syscfg cpu) v))
           (3 (setf (bfin-reti cpu) v)) (4 (setf (bfin-retx cpu) v)) (5 (setf (bfin-retn cpu) v))
           (6 (setf (bfin-rete cpu) v)) (7 (setf (bfin-emudat cpu) v))))))
  nil)
