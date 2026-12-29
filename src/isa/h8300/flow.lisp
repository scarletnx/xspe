;;;; flow.lisp - H8/300 family branches, jumps, calls, returns, traps and control register operations.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.h8300)

;;; ---- Conditional branches (8-bit and 16-bit displacements)

(defmacro def-h8-bcc (prefix doc cond-expr)
  (flet ((sym (s) (intern (concatenate 'string (symbol-name prefix) s) :isa.h8300)))
    `(progn
       (defh8 ,(sym ".R8") (:doc ,doc)
         (when ,cond-expr
           (let ((d (sext 8 (ash disp 1))))
             (branch-now (addr-mask (wrap 32 (+ (h8-npc cpu) d)))))))
       (defh8 ,(sym ".R16") (:doc ,doc)
         (let ((d (sext 16 (mcall fetch16))))
           (when ,cond-expr
             (branch-now (addr-mask (wrap 32 (+ (h8-npc cpu) d))))))))))

(def-h8-bcc bra "BRA/BT" t)
(def-h8-bcc brn "BRN/BF" nil)
(def-h8-bcc bhi "BHI (C=0 and Z=0)" (and (= (reg-field ccr c) 0) (= (reg-field ccr z) 0)))
(def-h8-bcc bls "BLS (C=1 or Z=1)" (or (= (reg-field ccr c) 1) (= (reg-field ccr z) 1)))
(def-h8-bcc bcc "BCC/BHS (C=0)" (= (reg-field ccr c) 0))
(def-h8-bcc bcs "BCS/BLO (C=1)" (= (reg-field ccr c) 1))
(def-h8-bcc bne "BNE (Z=0)" (= (reg-field ccr z) 0))
(def-h8-bcc beq "BEQ (Z=1)" (= (reg-field ccr z) 1))
(def-h8-bcc bvc "BVC (V=0)" (= (reg-field ccr v) 0))
(def-h8-bcc bvs "BVS (V=1)" (= (reg-field ccr v) 1))
(def-h8-bcc bpl "BPL (N=0)" (= (reg-field ccr n) 0))
(def-h8-bcc bmi "BMI (N=1)" (= (reg-field ccr n) 1))
(def-h8-bcc bge "BGE (N=V)" (= (reg-field ccr n) (reg-field ccr v)))
(def-h8-bcc blt "BLT (N/=V)" (/= (reg-field ccr n) (reg-field ccr v)))
(def-h8-bcc bgt "BGT (Z=0 and N=V)" (and (= (reg-field ccr z) 0) (= (reg-field ccr n) (reg-field ccr v))))
(def-h8-bcc ble "BLE (Z=1 or N/=V)" (or (= (reg-field ccr z) 1) (/= (reg-field ccr n) (reg-field ccr v))))

;; H8SX: BRA/S branches after the next instruction, its delay slot (the step does it); then indexed branches
(defh8 bra-s.r8 (:doc "BRA/S d:8 (H8SX)")
  (let ((d (sext 8 (ash disp 1))))
    (setf (h8-slot cpu) 1 (h8-hold cpu) 1
          (h8-target cpu) (addr-mask (wrap 32 (+ (h8-npc cpu) d))))))
(defh8 bra.rlow (:doc "BRA ERn.B (H8SX)")
  (branch-now (addr-mask (wrap 32 (+ (h8-npc cpu) (* (ldb (byte 8 0) (mcall r32 rs)) 2))))))
(defh8 bra.rlow-2 (:doc "BRA ERn.W (H8SX)")
  (branch-now (addr-mask (wrap 32 (+ (h8-npc cpu) (* (ldb (byte 16 0) (mcall r32 rs)) 2))))))
(defh8 bra.rs32 (:doc "BRA ERn.L (H8SX)")
  (branch-now (addr-mask (wrap 32 (+ (h8-npc cpu) (* (mcall r32 rs) 2))))))

;;; ---- BSR / JMP / JSR / RTS / RTE / RTS/L / RTE/L / TRAPA / NOP / SLEEP / BPT

(defh8fn push-pc ((ret (unsigned-byte 32)))
  (prop-case :addr-bits
    (16 (mcall push16 (ldb (byte 16 0) ret)))
    (t (mcall push32 (addr-mask ret))))
  0)

(defh8fn (pop-pc (unsigned-byte 32)) ()
  (prop-case :addr-bits
    (16 (mcall pop16))
    (t (addr-mask (mcall pop32)))))

(defh8 bsr.r8 (:doc "BSR d:8")
  (let ((d (sext 8 disp)))
    (mcall push-pc (h8-npc cpu))
    (branch-now (addr-mask (wrap 32 (+ (h8-npc cpu) d))))))

(defh8 bsr.r16 (:doc "BSR d:16")
  (let ((d (sext 16 (mcall fetch16))))
    (mcall push-pc (h8-npc cpu))
    (branch-now (addr-mask (wrap 32 (+ (h8-npc cpu) d))))))

(defh8 bsr.rlow (:doc "BSR ERn.B (H8SX)")
  (mcall push-pc (h8-npc cpu))
  (branch-now (addr-mask (wrap 32 (+ (h8-npc cpu) (* (ldb (byte 8 0) (mcall r32 rs)) 2))))))
(defh8 bsr.rlow-2 (:doc "BSR ERn.W (H8SX)")
  (mcall push-pc (h8-npc cpu))
  (branch-now (addr-mask (wrap 32 (+ (h8-npc cpu) (* (ldb (byte 16 0) (mcall r32 rs)) 2))))))
(defh8 bsr.rs32 (:doc "BSR ERn.L (H8SX)")
  (mcall push-pc (h8-npc cpu))
  (branch-now (addr-mask (wrap 32 (+ (h8-npc cpu) (* (mcall r32 rs) 2))))))

(defh8 jmp.ind (:doc "JMP @ERn")
  (branch-now (addr-mask (mcall rp rs))))
(defh8 jmp.x (:doc "JMP @aa:24 (or @aa:16 on H8/300)")
  (let ((lo (mcall fetch16)))
    (branch-now (addr-mask (logior (ash d 16) lo)))))
(defh8 jmp.x-2 (:doc "JMP @aa:32 (H8SX)")
  (branch-now (addr-mask (mcall fetch32))))
(defh8 jmp.mi8 (:doc "JMP @@aa:8")
  (let ((target (prop-case :addr-bits
                  (16 (mcall rd16 abs))
                  (t (addr-mask (mcall rd32 abs))))))
    (branch-now target)))
;; extended memory indirect: the vectors H'80 to H'FF, at 4 * (vec + H'80); VBR does not move them ([H8SX-SM] 1.8.11)
(defh8 jmp.vi7 (:doc "JMP @@vec:7 (H8SX)")
  (branch-now (addr-mask (mcall rd32 (* (+ abs #x80) 4)))))

(defh8 jsr.ind (:doc "JSR @ERn")
  (let ((target (addr-mask (mcall rp rs))))
    (mcall push-pc (h8-npc cpu))
    (branch-now target)))
(defh8 jsr.x (:doc "JSR @aa:24 (or @aa:16 on H8/300)")
  (let ((lo (mcall fetch16)))
    (mcall push-pc (h8-npc cpu))
    (branch-now (addr-mask (logior (ash d 16) lo)))))
(defh8 jsr.x-2 (:doc "JSR @aa:32 (H8SX)")
  (let ((target (addr-mask (mcall fetch32))))
    (mcall push-pc (h8-npc cpu))
    (branch-now target)))
(defh8 jsr.mi8 (:doc "JSR @@aa:8")
  (let ((target (prop-case :addr-bits
                  (16 (mcall rd16 abs))
                  (t (addr-mask (mcall rd32 abs))))))
    (mcall push-pc (h8-npc cpu))
    (branch-now target)))
(defh8 jsr.vi7 (:doc "JSR @@vec:7 (H8SX)")
  (let ((target (addr-mask (mcall rd32 (* (+ abs #x80) 4)))))
    (mcall push-pc (h8-npc cpu))
    (branch-now target)))

(defh8 rts (:doc "RTS")
  (branch-now (mcall pop-pc)))

(defh8 rte (:doc "RTE")
  (prop-case :addr-bits
    (16 (let* ((ccrw (mcall pop16))
               (ret (mcall pop16)))
          (set-reg ccr (ldb (byte 8 8) ccrw))
          (branch-now ret)))
    (24 (when (= (h8-exr-valid cpu) 1)
          (set-reg exr (logand (ldb (byte 8 8) (mcall pop16)) #x87)))
        (let ((frame (mcall pop32)))
          (set-reg ccr (ldb (byte 8 24) frame))
          (setf (h8-hold cpu) 1)
          (branch-now (addr-mask frame))))
    ;; maximum mode: EXR and CCR in one word, then the PC in 32 bits ([H8SX-SM] figure 1.7)
    (t (let* ((frame (mcall pop16)) (ret (mcall pop32)))
         (set-reg exr (logand (ldb (byte 8 8) frame) #x87))
         (set-reg ccr (ldb (byte 8 0) frame))
         (setf (h8-hold cpu) 1)
         (branch-now ret)))))

(defh8 rts-l.rs32.rd32 (:doc "RTS/L ER(d-s)-ERd (H8SX)")
  (let ((cnt (+ rs 1)) (k 0))
    (declare (type (unsigned-byte 32) cnt k))
    (loop while (< k cnt)
          do (mcall pop-er (logand (- rd k) 7))
             (setq k (+ k 1)))
    (branch-now (mcall pop-pc))))

(defh8 rte-l.rs32.rd32 (:doc "RTE/L ER(d-s)-ERd (H8SX)")
  (let ((cnt (+ rs 1)) (k 0))
    (declare (type (unsigned-byte 32) cnt k))
    (loop while (< k cnt)
          do (mcall pop-er (logand (- rd k) 7))
             (setq k (+ k 1)))
    (let* ((frame (mcall pop16)) (ret (mcall pop32)))
      (set-reg exr (logand (ldb (byte 8 8) frame) #x87))
      (set-reg ccr (ldb (byte 8 0) frame))
      (setf (h8-hold cpu) 1)
      (branch-now ret))))

(defh8 trapa.i2 (:doc "TRAPA #imm:2")
  (case imm
    (0 (raise :trapa0))
    (1 (raise :trapa1))
    (2 (raise :trapa2))
    (t (raise :trapa3))))

(defh8 bpt (:doc "BPT (breakpoint trap)")
  (raise :bpt))

(defh8 nop (:doc "NOP") 0)

(defh8 sleep (:doc "SLEEP")
  (setf (h8-stop cpu) 1))

;;; ---- Control register operations: LDC, STC, ANDC, ORC, XORC
;;; EXR has T and I2 to I0; its bits 6 to 3 read as 1. No interrupt is accepted between one of LDC, ANDC, ORC and
;;; XORC and the next instruction ([H8S-SM] 3.3.5 (2), [H8SX-SM] table 3.1). In memory a control register takes
;;; the upper byte of a word; the manuals do not give the lower byte STC writes: the register again here.

(defmacro get-cr (cr) (ecase cr (ccr '(reg ccr)) (exr '(logior (reg exr) #x78))))
(defmacro load-cr (cr v)
  `(progn ,(ecase cr (ccr `(set-reg ccr ,v)) (exr `(set-reg exr (logand ,v #x87))))
          (setf (h8-hold cpu) 1)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *h8-cr-addresses*
    ;; tag, for a load (register field rs), for a store (rd): ea is the address
    '(("ind" (mcall rp n))
      ("d16" (let ((d (sext 16 (mcall fetch16)))) (wrap 32 (+ (mcall rp n) d))))
      ("a16" (mcall abs16-addr (mcall fetch16)))
      ("a32" (mcall fetch32)))
    "operand tag -> its address, from the register field n")

  (defun h8-cr-sym (fmt &rest args) (intern (string-upcase (apply #'format nil fmt args)) :isa.h8300)))

(defmacro def-h8-control-registers ()
  `(progn
     ,@(loop for cr in '(ccr exr)
             append
             `((defh8 ,(h8-cr-sym "andc.i8.~A" cr) (:doc "ANDC #xx:8, CCR/EXR") (load-cr ,cr (logand (reg ,cr) imm)))
               (defh8 ,(h8-cr-sym "orc.i8.~A" cr) (:doc "ORC #xx:8, CCR/EXR") (load-cr ,cr (logior (reg ,cr) imm)))
               (defh8 ,(h8-cr-sym "xorc.i8.~A" cr) (:doc "XORC #xx:8, CCR/EXR") (load-cr ,cr (logxor (reg ,cr) imm)))
               (defh8 ,(h8-cr-sym "ldc.i8.~A" cr) (:doc "LDC #xx:8, CCR/EXR") (load-cr ,cr imm))
               (defh8 ,(h8-cr-sym "ldc.rs8.~A" cr) (:doc "LDC Rs, CCR/EXR") (load-cr ,cr (mcall r8 rs)))
               (defh8 ,(h8-cr-sym "stc.~A.rd8" cr) (:doc "STC CCR/EXR, Rd") (mcall set-r8 rd (get-cr ,cr)))
               ,@(loop for (tag addr) in *h8-cr-addresses*
                       for reg = (member tag '("ind" "d16") :test #'string=)
                       collect `(defh8 ,(h8-cr-sym "ldc.~A.~A" tag cr) (:doc "LDC.W <EAs>, CCR/EXR")
                                  (let* (,@(when reg '((n rs))) (ea ,addr))
                                    (load-cr ,cr (ldb (byte 8 8) (mcall rd16 ea)))))
                       collect `(defh8 ,(h8-cr-sym "stc.~A.~A" cr tag) (:doc "STC.W CCR/EXR, <EAd>")
                                  (let* (,@(when reg '((n rd))) (ea ,addr) (v (get-cr ,cr)))
                                    (mcall wr16 ea (logior (ash v 8) v)))))
               (defh8 ,(h8-cr-sym "ldc.pinc.~A" cr) (:doc "LDC.W @ERs+, CCR/EXR")
                 (let ((ea (mcall rp rs)))
                   (load-cr ,cr (ldb (byte 8 8) (mcall rd16 ea)))
                   (mcall set-rp rs (wrap 32 (+ ea 2)))))
               (defh8 ,(h8-cr-sym "stc.~A.pdec" cr) (:doc "STC.W CCR/EXR, @-ERd")
                 (let ((ea (wrap 32 (- (mcall rp rd) 2))) (v (get-cr ,cr)))
                   (mcall set-rp rd ea)
                   (mcall wr16 ea (logior (ash v 8) v))))
               (defh8 ,(h8-cr-sym "~A.d32" cr) (:doc "LDC/STC.W @(d:32, ERs), CCR/EXR (014x 78r0 6B20/6BA0)")
                 (let* ((w2 (mcall fetch16)) (d (mcall fetch32)) (ea (wrap 32 (+ (mcall rp rs) d))))
                   (cond ((= w2 #x6B20) (load-cr ,cr (ldb (byte 8 8) (mcall rd16 ea))))
                         ((= w2 #x6BA0) (let ((v (get-cr ,cr))) (mcall wr16 ea (logior (ash v 8) v))))
                         (t (raise :illegal)))))))))
(def-h8-control-registers)

;; VBR has its upper 20 bits, SBR its upper 24; the others read as 0 ([H8SX-SM] 1.5.5, 1.5.6)
(defh8 ldc.rs32.vbrsbr (:doc "LDC.L ERs, VBR/SBR (H8SX)")
  (if (= cr 0)
      (set-reg vbr (logand (mcall r32 rs) #xFFFFF000))
      (set-reg sbr (logand (mcall r32 rs) #xFFFFFF00))))
(defh8 stc.vbrsbr.rd32 (:doc "STC.L VBR/SBR, ERd (H8SX)")
  (mcall set-r32 rd (if (= cr 0) (reg vbr) (reg sbr))))
