;;;; huc6280.lisp - Hudson HuC6280 instructions: SXY/SAX/SAY, CLA/CLX/CLY, ST0-ST2, TAM/TMA, CSL/CSH, BSR, SET, TST, block transfers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.m6502)

;;; ---- register swaps and clears -------------------------------------------------------------

(defop (sxy :huc6280) "Swap X and Y" :imp ((:imp #x02))
  (let ((x (reg-x)))
    (set-r8 +rx+ (reg-y))
    (set-r8 +ry+ x)))

(defop (sax :huc6280) "Swap A and X" :imp ((:imp #x22))
  (let ((a (reg-a)))
    (set-r8 +ra+ (reg-x))
    (set-r8 +rx+ a)))

(defop (say :huc6280) "Swap A and Y" :imp ((:imp #x42))
  (let ((a (reg-a)))
    (set-r8 +ra+ (reg-y))
    (set-r8 +ry+ a)))

(defop (cla :huc6280) "Clear Accumulator" :imp ((:imp #x62))
  (set-r8 +ra+ 0))

(defop (clx :huc6280) "Clear X" :imp ((:imp #x82))
  (set-r8 +rx+ 0))

(defop (cly :huc6280) "Clear Y" :imp ((:imp #xC2))
  (set-r8 +ry+ 0))

;;; ---- speed control and T-flag --------------------------------------------------------------

(defop (csl :huc6280) "Change Speed Low (1.79 MHz)" :imp ((:imp #x54))
  (setf (m6502-spd cpu) 0))

(defop (csh :huc6280) "Change Speed High (7.16 MHz)" :imp ((:imp #xD4))
  (setf (m6502-spd cpu) 1))

(defop (set :huc6280) "Set Memory Operation Flag T" :imp ((:imp #xF4))
  (set-reg-field p tf 1))

;;; ---- direct VDC immediate stores (bypass MPR, write to physical hardware bank FFh) --------

(defmacro huc-io-wr (phys v)
  `(progn (tick) (set-mem 8 ,phys ,v) nil))

(defop (st0 :huc6280) "Store Immediate to VDC Address Register (1FE000h)" :read ((:imm #x03))
  (huc-io-wr #x1FE000 v))

(defop (st1 :huc6280) "Store Immediate to VDC Data Low (1FE002h)" :read ((:imm #x13))
  (huc-io-wr #x1FE002 v))

(defop (st2 :huc6280) "Store Immediate to VDC Data High (1FE003h)" :read ((:imm #x23))
  (huc-io-wr #x1FE003 v))

;;; ---- MPR banking (TMA / TAM) ---------------------------------------------------------------

(defop (tma :huc6280) "Transfer Memory Page Register to Accumulator" :read ((:imm #x43))
  (io)
  (dotimes (i 8)
    (when (/= (logand v (ash 1 i)) 0)
      (set-r8 +ra+ (aref (m6502-mpr cpu) i)))))

(defop (tam :huc6280) "Transfer Accumulator to Memory Page Register(s)" :read ((:imm #x53))
  (io)
  (let ((a (wrap 8 (reg-a))))
    (dotimes (i 8)
      (when (/= (logand v (ash 1 i)) 0)
        (setf (aref (m6502-mpr cpu) i) a)))))

;;; ---- BSR (Branch to Subroutine) ------------------------------------------------------------

(defop (bsr :huc6280) "Branch to Subroutine" :none ((:rel #x44))
  (fetch 1)
  (let* ((ret (wrap 16 (+ (insn-pc) 1)))
         (target (wrap 16 (+ (insn-pc) 2 (sext 8 rel)))))
    (push-byte (ash ret -8))
    (push-byte (wrap 8 ret))
    (branch-to target)))

;;; ---- TST #imm, mem (3-byte zp/zpx, 4-byte abs/absx) ----------------------------------------

(defmacro huc-tst (mask memv)
  `(let ((mv ,memv) (mk ,mask))
     (set-reg-field p n (ldb (byte 1 7) mv))
     (set-reg-field p v (ldb (byte 1 6) mv))
     (set-reg-field p z (b2i (= (logand mk mv) 0)))))

(defop (tst :huc6280) "Test Memory Bits with Immediate (Zero Page)" :none ((:zprel #x83))
  ;; operand byte 1 = imm (in zp field), byte 2 = zero-page addr (in rel field)
  (let ((imm-b (bus-rd (+ (insn-pc) 1)))
        (zp-b  (bus-rd (+ (insn-pc) 2))))
    (huc-tst imm-b (bus-rd (zpa zp-b)))))

(defop (tst :huc6280) "Test Memory Bits with Immediate (Zero Page,X)" :none ((:zprel #xA3))
  (let ((imm-b (bus-rd (+ (insn-pc) 1)))
        (zp-b  (bus-rd (+ (insn-pc) 2))))
    (huc-tst imm-b (bus-rd (zpa (+ zp-b (reg-x)))))))

(defop (tst :huc6280) "Test Memory Bits with Immediate (Absolute)" :none ((:abs #x93))
  ;; 4-byte instruction: op, imm, addr_lo, addr_hi
  (let* ((imm-b (bus-rd (+ (insn-pc) 1)))
         (lo (bus-rd (+ (insn-pc) 2)))
         (hi (bus-rd (+ (insn-pc) 3)))
         (ea (logior lo (ash hi 8))))
    (huc-tst imm-b (bus-rd ea))
    (branch-to (wrap 16 (+ (insn-pc) 4)))))

(defop (tst :huc6280) "Test Memory Bits with Immediate (Absolute,X)" :none ((:abs #xB3))
  ;; 4-byte instruction: op, imm, addr_lo, addr_hi
  (let* ((imm-b (bus-rd (+ (insn-pc) 1)))
         (lo (bus-rd (+ (insn-pc) 2)))
         (hi (bus-rd (+ (insn-pc) 3)))
         (ea (wrap 16 (+ (logior lo (ash hi 8)) (reg-x)))))
    (huc-tst imm-b (bus-rd ea))
    (branch-to (wrap 16 (+ (insn-pc) 4)))))

;;; ---- 7-byte Block Transfers (TII, TDD, TIN, TIA, TAI) --------------------------------------
;;; Format: opcode, src_lo, src_hi, dst_lo, dst_hi, len_lo, len_hi (len=0 means 65536).
;;; Interrupts are held off for the entire transfer (ipoll cleared at end).

(defmacro huc-block-transfer (kind)
  `(let* ((s-lo (bus-rd (+ (insn-pc) 1)))
          (s-hi (bus-rd (+ (insn-pc) 2)))
          (d-lo (bus-rd (+ (insn-pc) 3)))
          (d-hi (bus-rd (+ (insn-pc) 4)))
          (l-lo (bus-rd (+ (insn-pc) 5)))
          (l-hi (bus-rd (+ (insn-pc) 6)))
          (src (logior s-lo (ash s-hi 8)))
          (dst (logior d-lo (ash d-hi 8)))
          (raw-len (logior l-lo (ash l-hi 8)))
          (cnt (if (= raw-len 0) 65536 raw-len))
          (alt 0))
     (dotimes (k cnt)
       (let ((b (bus-rd ,(case kind
                           (:tai '(wrap 16 (+ src alt)))
                           (t 'src)))))
         (bus-wr ,(case kind
                    (:tia '(wrap 16 (+ dst alt)))
                    (t 'dst))
                 b)
         ,(case kind
            (:tii '(setq src (wrap 16 (+ src 1)) dst (wrap 16 (+ dst 1))))
            (:tdd '(setq src (wrap 16 (- src 1)) dst (wrap 16 (- dst 1))))
            (:tin '(setq src (wrap 16 (+ src 1))))
            (:tia '(setq src (wrap 16 (+ src 1)) alt (logxor alt 1)))
            (:tai '(setq dst (wrap 16 (+ dst 1)) alt (logxor alt 1))))))
     (set-reg ipoll 0)
     (branch-to (wrap 16 (+ (insn-pc) 7)))))

(defop (tii :huc6280) "Transfer Increment Increment" :none ((:imp #x73)) (huc-block-transfer :tii))
(defop (tdd :huc6280) "Transfer Decrement Decrement" :none ((:imp #xC3)) (huc-block-transfer :tdd))
(defop (tin :huc6280) "Transfer Increment None"      :none ((:imp #xD3)) (huc-block-transfer :tin))
(defop (tia :huc6280) "Transfer Increment Alternate" :none ((:imp #xE3)) (huc-block-transfer :tia))
(defop (tai :huc6280) "Transfer Alternate Increment" :none ((:imp #xF3)) (huc-block-transfer :tai))
