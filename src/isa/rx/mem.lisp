;;;; mem.lisp - Renesas RX moves, stack, exchange, conditional set, and string/RMPA instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rx)

;;; ---- MOV / MOVU ----

(defrx mov_rm (:doc "Store Register to dsp5[rd]")
  (let ((addr (wrap 32 (+ (aref (rx-r cpu) rd) (ash (logand dsp #xFFFF) sz)))))
    (declare (type u32 addr))
    (rx-mem-st sz addr (aref (rx-r cpu) rs))))

(defrx mov_mr (:doc "Load Signed from dsp5[rs] to rd")
  (let ((addr (wrap 32 (+ (aref (rx-r cpu) rs) (ash (logand dsp #xFFFF) sz)))))
    (declare (type u32 addr))
    (setf (aref (rx-r cpu) rd) (rx-mem-ld-s sz addr))))

(defrx mov_ir (:doc "Move Immediate to Register")
  (setf (aref (rx-r cpu) rd) (wrap 32 imm)))

(defrx mov_im (:doc "Store Immediate to dsp[rd]")
  (let ((addr (wrap 32 (+ (aref (rx-r cpu) rd) (ash (logand dsp #xFFFF) sz)))))
    (declare (type u32 addr))
    (rx-mem-st sz addr (wrap 32 imm))))

(defrx mov_ar (:doc "Load Signed from [ri, rb] to rd")
  (let ((addr (wrap 32 (+ (aref (rx-r cpu) rb) (ash (aref (rx-r cpu) ri) sz)))))
    (declare (type u32 addr))
    (setf (aref (rx-r cpu) rd) (rx-mem-ld-s sz addr))))

(defrx mov_ra (:doc "Store Register rs to [ri, rb]")
  (let ((addr (wrap 32 (+ (aref (rx-r cpu) rb) (ash (aref (rx-r cpu) ri) sz)))))
    (declare (type u32 addr))
    (rx-mem-st sz addr (aref (rx-r cpu) rs))))

(defrx mov_mm (:doc "General Move (reg-reg, reg-mem, mem-reg, mem-mem)")
  (cond
    ((and (= lds 3) (= ldd 3))
     (let ((v (aref (rx-r cpu) rs)))
       (declare (type u32 v))
       (setf (aref (rx-r cpu) rd)
             (case sz
               (0 (wrap 32 (sext 8 (logand v #xFF))))
               (1 (wrap 32 (sext 16 (logand v #xFFFF))))
               (t v)))))
    ((= lds 3)
     ;; mov.<bwl> rd, dsp[rs] (note RX field swap when lds=3)
     (let ((addr (rx-index-addr cpu ldd sz rs)))
       (declare (type u32 addr))
       (rx-mem-st sz addr (aref (rx-r cpu) rd))))
    ((= ldd 3)
     (let ((addr (rx-index-addr cpu lds sz rs)))
       (declare (type u32 addr))
       (setf (aref (rx-r cpu) rd) (rx-mem-ld-s sz addr))))
    (t
     (let* ((saddr (rx-index-addr cpu lds sz rs))
            (val (rx-mem-ld-s sz saddr))
            (daddr (rx-index-addr cpu ldd sz rd)))
       (declare (type u32 saddr val daddr))
       (rx-mem-st sz daddr val)))))

(defrx mov_rp (:doc "Store Register to [rd+] or [-rd]")
  (let ((val (aref (rx-r cpu) rs))
        (step (ash 1 sz)))
    (declare (type u32 val step))
    (when (= ad 1)
      (setf (aref (rx-r cpu) rd) (wrap 32 (- (aref (rx-r cpu) rd) step))))
    (rx-mem-st sz (aref (rx-r cpu) rd) val)
    (when (= ad 0)
      (setf (aref (rx-r cpu) rd) (wrap 32 (+ (aref (rx-r cpu) rd) step))))))

(defrx mov_pr (:doc "Load Signed from [rd+] or [-rd] into rs")
  (let ((step (ash 1 sz)))
    (declare (type u32 step))
    (when (= ad 1)
      (setf (aref (rx-r cpu) rd) (wrap 32 (- (aref (rx-r cpu) rd) step))))
    (let ((val (rx-mem-ld-s sz (aref (rx-r cpu) rd))))
      (declare (type u32 val))
      (when (= ad 0)
        (setf (aref (rx-r cpu) rd) (wrap 32 (+ (aref (rx-r cpu) rd) step))))
      (setf (aref (rx-r cpu) rs) val))))

(defrx movu_mr (:doc "Load Unsigned from dsp[rs] to rd")
  (let ((addr (wrap 32 (+ (aref (rx-r cpu) rs) (ash (logand dsp #xFFFF) sz)))))
    (declare (type u32 addr))
    (setf (aref (rx-r cpu) rd) (rx-mem-ld-u sz addr))))

(defrx movu_rr (:doc "Zero-Extend Register Byte/Word to Longword")
  (let ((v (aref (rx-r cpu) rs)))
    (declare (type u32 v))
    (setf (aref (rx-r cpu) rd)
          (if (= sz 0) (logand v #xFF) (logand v #xFFFF)))))

(defrx movu_ar (:doc "Load Unsigned from [ri, rb] to rd")
  (let ((addr (wrap 32 (+ (aref (rx-r cpu) rb) (ash (aref (rx-r cpu) ri) sz)))))
    (declare (type u32 addr))
    (setf (aref (rx-r cpu) rd) (rx-mem-ld-u sz addr))))

(defrx movu_pr (:doc "Load Unsigned from [rd+] or [-rd] into rs")
  (let ((step (ash 1 sz)))
    (declare (type u32 step))
    (when (= ad 1)
      (setf (aref (rx-r cpu) rd) (wrap 32 (- (aref (rx-r cpu) rd) step))))
    (let ((val (rx-mem-ld-u sz (aref (rx-r cpu) rd))))
      (declare (type u32 val))
      (when (= ad 0)
        (setf (aref (rx-r cpu) rd) (wrap 32 (+ (aref (rx-r cpu) rd) step))))
      (setf (aref (rx-r cpu) rs) val))))

;;; ---- Stack (PUSH, POP, PUSHM, POPM, PUSHC, POPC) ----

(defrx push_r (:doc "Push Register onto Stack")
  (rx-push cpu sz (aref (rx-r cpu) rs)))

(defrx push_m (:doc "Push Memory Operand onto Stack")
  (let* ((addr (rx-index-addr cpu ld sz rs))
         (val (rx-mem-ld-u sz addr)))
    (declare (type u32 addr val))
    (rx-push cpu sz val)))

(defrx pushc (:doc "Push Control Register onto Stack")
  (rx-push cpu 2 (rx-cr-read cpu cr)))

(defrx pushm (:doc "Push Multiple Registers rs..rs2 (high to low)")
  (let ((r rs2))
    (declare (type s64 r))
    (loop while (>= r rs) do
      (rx-push cpu 2 (aref (rx-r cpu) (logand r 15)))
      (setq r (- r 1)))))

(defrx pop (:doc "Pop 32-bit Value from Stack into rd")
  (setf (aref (rx-r cpu) rd) (rx-pop cpu 2)))

(defrx popc (:doc "Pop 32-bit Value from Stack into Control Register")
  (rx-cr-write cpu cr (rx-pop cpu 2)))

(defrx popm (:doc "Pop Multiple Registers rd..rd2 (low to high)")
  (let ((r rd))
    (declare (type s64 r))
    (loop while (and (<= r rd2) (< r 16)) do
      (setf (aref (rx-r cpu) (logand r 15)) (rx-pop cpu 2))
      (setq r (+ r 1)))))

;;; ---- XCHG and SCCnd ----

(defrx xchg_rr (:doc "Exchange Two Registers")
  (let ((a (aref (rx-r cpu) rs))
        (b (aref (rx-r cpu) rd)))
    (declare (type u32 a b))
    (setf (aref (rx-r cpu) rs) b
          (aref (rx-r cpu) rd) a)))

(defrx xchg_mr (:doc "Exchange Memory and Register")
  (let* ((sz (rx-mi-size mi))
         (addr (rx-index-addr cpu ld sz rs))
         (mval (case mi
                 (0 (wrap 32 (sext 8 (mem-read 8 addr :le))))
                 (1 (wrap 32 (sext 16 (mem-read 16 addr :le))))
                 (2 (mem-read 32 addr :le))
                 (3 (mem-read 16 addr :le))
                 (t (mem-read 8 addr :le))))
         (rval (aref (rx-r cpu) rd)))
    (declare (type u8 sz) (type u32 addr mval rval))
    (rx-mem-st sz addr rval)
    (setf (aref (rx-r cpu) rd) mval)))

(defrx sccnd (:doc "Set Conditionally (1 if cd true else 0)")
  (let ((val (if (rx-psw-cond cpu cd) 1 0)))
    (declare (type u32 val))
    (if (= ld 3)
        (setf (aref (rx-r cpu) rd) val)
        (let ((addr (rx-index-addr cpu ld sz rd)))
          (declare (type u32 addr))
          (rx-mem-st sz addr val)))))

;;; ---- String and RMPA instructions ----

(defrx smovf (:doc "String Move Forward: R3 bytes from [R2+] to [R1+]")
  (loop while (/= (aref (rx-r cpu) 3) 0) do
    (let ((b (mem-read 8 (aref (rx-r cpu) 2) :le)))
      (declare (type u8 b))
      (mem-write 8 (aref (rx-r cpu) 1) b :le)
      (setf (aref (rx-r cpu) 1) (wrap 32 (+ (aref (rx-r cpu) 1) 1))
            (aref (rx-r cpu) 2) (wrap 32 (+ (aref (rx-r cpu) 2) 1))
            (aref (rx-r cpu) 3) (wrap 32 (- (aref (rx-r cpu) 3) 1))))))

(defrx smovb (:doc "String Move Backward: R3 bytes from [R2-] to [R1-]")
  (loop while (/= (aref (rx-r cpu) 3) 0) do
    (let ((b (mem-read 8 (aref (rx-r cpu) 2) :le)))
      (declare (type u8 b))
      (mem-write 8 (aref (rx-r cpu) 1) b :le)
      (setf (aref (rx-r cpu) 1) (wrap 32 (- (aref (rx-r cpu) 1) 1))
            (aref (rx-r cpu) 2) (wrap 32 (- (aref (rx-r cpu) 2) 1))
            (aref (rx-r cpu) 3) (wrap 32 (- (aref (rx-r cpu) 3) 1))))))

(defrx smovu (:doc "String Move Until NUL: up to R3 bytes from [R2+] to [R1+]")
  (let ((done nil))
    (loop while (and (not done) (/= (aref (rx-r cpu) 3) 0)) do
      (let ((b (mem-read 8 (aref (rx-r cpu) 2) :le)))
        (declare (type u8 b))
        (mem-write 8 (aref (rx-r cpu) 1) b :le)
        (setf (aref (rx-r cpu) 1) (wrap 32 (+ (aref (rx-r cpu) 1) 1))
              (aref (rx-r cpu) 2) (wrap 32 (+ (aref (rx-r cpu) 2) 1))
              (aref (rx-r cpu) 3) (wrap 32 (- (aref (rx-r cpu) 3) 1)))
        (when (= b 0) (setq done t))))))

(defrx sstr (:doc "String Store: R3 elements of size SZ from R2 into [R1+]")
  (let ((step (ash 1 sz))
        (val (aref (rx-r cpu) 2)))
    (declare (type u32 step val))
    (loop while (/= (aref (rx-r cpu) 3) 0) do
      (rx-mem-st sz (aref (rx-r cpu) 1) val)
      (setf (aref (rx-r cpu) 1) (wrap 32 (+ (aref (rx-r cpu) 1) step))
            (aref (rx-r cpu) 3) (wrap 32 (- (aref (rx-r cpu) 3) 1))))))

(defrx scmpu (:doc "String Compare Until NUL or Mismatch")
  (let ((done nil))
    (loop while (and (not done) (/= (aref (rx-r cpu) 3) 0)) do
      (let ((a (mem-read 8 (aref (rx-r cpu) 1) :le))
            (b (mem-read 8 (aref (rx-r cpu) 2) :le)))
        (declare (type u8 a b))
        (setf (aref (rx-r cpu) 1) (wrap 32 (+ (aref (rx-r cpu) 1) 1))
              (aref (rx-r cpu) 2) (wrap 32 (+ (aref (rx-r cpu) 2) 1))
              (aref (rx-r cpu) 3) (wrap 32 (- (aref (rx-r cpu) 3) 1)))
        (rx-set-flag cpu +psw-z+ (if (= a b) 1 0))
        (rx-set-flag cpu +psw-c+ (if (>= a b) 1 0))
        (when (or (/= a b) (= a 0))
          (setq done t))))))

(defrx suntil (:doc "String Search Until Match with R2")
  (let ((step (ash 1 sz))
        (target (case sz
                  (0 (logand (aref (rx-r cpu) 2) #xFF))
                  (1 (logand (aref (rx-r cpu) 2) #xFFFF))
                  (t (aref (rx-r cpu) 2))))
        (done nil))
    (declare (type u32 step target))
    (loop while (and (not done) (/= (aref (rx-r cpu) 3) 0)) do
      (let ((v (rx-mem-ld-u sz (aref (rx-r cpu) 1))))
        (declare (type u32 v))
        (setf (aref (rx-r cpu) 1) (wrap 32 (+ (aref (rx-r cpu) 1) step))
              (aref (rx-r cpu) 3) (wrap 32 (- (aref (rx-r cpu) 3) 1)))
        (rx-set-flag cpu +psw-z+ (if (= v target) 1 0))
        (rx-set-flag cpu +psw-c+ (if (>= v target) 1 0))
        (when (= v target) (setq done t))))))

(defrx swhile (:doc "String Search While Matching R2")
  (let ((step (ash 1 sz))
        (target (case sz
                  (0 (logand (aref (rx-r cpu) 2) #xFF))
                  (1 (logand (aref (rx-r cpu) 2) #xFFFF))
                  (t (aref (rx-r cpu) 2))))
        (done nil))
    (declare (type u32 step target))
    (loop while (and (not done) (/= (aref (rx-r cpu) 3) 0)) do
      (let ((v (rx-mem-ld-u sz (aref (rx-r cpu) 1))))
        (declare (type u32 v))
        (setf (aref (rx-r cpu) 1) (wrap 32 (+ (aref (rx-r cpu) 1) step))
              (aref (rx-r cpu) 3) (wrap 32 (- (aref (rx-r cpu) 3) 1)))
        (rx-set-flag cpu +psw-z+ (if (= v target) 1 0))
        (rx-set-flag cpu +psw-c+ (if (>= v target) 1 0))
        (when (/= v target) (setq done t))))))

(defrx rmpa (:doc "Repeat Multiply-Accumulate (R6:R5:R4 += [R1+] * [R2+] for R3 elements)")
  (let ((step (ash 1 sz))
        (acc-lo (aref (rx-r cpu) 4))
        (acc-mid (aref (rx-r cpu) 5))
        (acc-hi (aref (rx-r cpu) 6))
        (ov 0))
    (declare (type u32 step acc-lo acc-mid acc-hi) (type u8 ov))
    (loop while (/= (aref (rx-r cpu) 3) 0) do
      (let* ((a (sext 32 (rx-mem-ld-s sz (aref (rx-r cpu) 1))))
             (b (sext 32 (rx-mem-ld-s sz (aref (rx-r cpu) 2))))
             (prod (* a b))
             (acc64 (logior (ash (the u64 acc-mid) 32) acc-lo))
             (sum64 (wrap 64 (+ acc64 (wrap 64 prod))))
             (carry (if (< prod 0)
                        (if (> sum64 acc64) -1 0)
                        (if (< sum64 acc64) 1 0)))
             (new-hi (wrap 32 (+ (sext 32 acc-hi) carry))))
        (declare (type s64 a b prod carry) (type u64 acc64 sum64) (type u32 new-hi))
        (when (/= (if (logbitp 31 new-hi) -1 0) (sext 32 new-hi))
          (setq ov 1))
        (setq acc-lo (ldb (byte 32 0) sum64)
              acc-mid (ldb (byte 32 32) sum64)
              acc-hi new-hi)
        (setf (aref (rx-r cpu) 1) (wrap 32 (+ (aref (rx-r cpu) 1) step))
              (aref (rx-r cpu) 2) (wrap 32 (+ (aref (rx-r cpu) 2) step))
              (aref (rx-r cpu) 3) (wrap 32 (- (aref (rx-r cpu) 3) 1)))))
    (setf (aref (rx-r cpu) 4) acc-lo
          (aref (rx-r cpu) 5) acc-mid
          (aref (rx-r cpu) 6) acc-hi)
    (rx-set-flag cpu +psw-o+ ov)
    (rx-set-flag cpu +psw-s+ (if (logbitp 31 acc-hi) 1 0))))
