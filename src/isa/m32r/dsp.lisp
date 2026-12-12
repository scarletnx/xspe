;;;; dsp.lisp - M32R/M32RX/M32R2 56-bit DSP multiply-accumulate and accumulator instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Base M32R (:m32r-only) has a single 56-bit signed accumulator a0 and implicit-a0
;;;; encodings; M32RX/M32R2 (:m32rx) adds accumulator a1, explicit-accumulator forms
;;;; (machi-a .. rach-dsi), and sadd/mulwu1/macwu1/maclh1/msblo. All semantics follow
;;;; [M32R2MAN] and GNU binutils' cpu/m32r.cpu [BINUTILS].

(in-package :isa.m32r)

;;; ---- shared DSP computation helpers ---------------------------------------

(defun m32r-prod-hi (a b)
  "Signed 16x16 product of high halfwords of A and B, shifted left 16 (48-bit signed in s64)."
  (declare (type (unsigned-byte 32) a b))
  (let ((ha (sext 16 (bit-field a 16 16)))
        (hb (sext 16 (bit-field b 16 16))))
    (sext 48 (ash (* (the (signed-byte 64) ha) (the (signed-byte 64) hb)) 16))))

(defun m32r-prod-lo (a b)
  "Signed 16x16 product of low halfwords of A and B, shifted left 16 (48-bit signed in s64)."
  (declare (type (unsigned-byte 32) a b))
  (let ((la (sext 16 (bit-field a 0 16)))
        (lb (sext 16 (bit-field b 0 16))))
    (sext 48 (ash (* (the (signed-byte 64) la) (the (signed-byte 64) lb)) 16))))

(defun m32r-prod-whi (a b)
  "Signed 32x16 product of A and high halfword of B (48-bit signed in s64)."
  (declare (type (unsigned-byte 32) a b))
  (let ((sa (sext 32 a))
        (hb (sext 16 (bit-field b 16 16))))
    (* (the (signed-byte 64) sa) (the (signed-byte 64) hb))))

(defun m32r-prod-wlo (a b)
  "Signed 32x16 product of A and low halfword of B (48-bit signed in s64)."
  (declare (type (unsigned-byte 32) a b))
  (let ((sa (sext 32 a))
        (lb (sext 16 (bit-field b 0 16))))
    (* (the (signed-byte 64) sa) (the (signed-byte 64) lb))))

(defun m32r-do-rac (cpu dst src shift)
  "Round accumulator SRC shifted left by SHIFT (1 or 2) to 32-bit Q31 in bits [47:16] of DST."
  (declare (type m32r cpu) (type (unsigned-byte 8) dst src shift))
  (let* ((a (m32r-acc-read cpu src))
         (v (+ (ash a shift) #x8000))
         (hi #x00007FFFFFFF0000)
         (lo (- #x0000800000000000))
         (r (cond ((> v hi) hi)
                  ((< v lo) lo)
                  (t (logand v (lognot #xFFFF))))))
    (m32r-acc-write cpu dst r)))

(defun m32r-do-rach (cpu dst src shift)
  "Round accumulator SRC shifted left by SHIFT (1 or 2) to 16-bit Q15 in bits [47:32] of DST."
  (declare (type m32r cpu) (type (unsigned-byte 8) dst src shift))
  (let* ((a (m32r-acc-read cpu src))
         (v (+ (ash a shift) #x80000000))
         (hi #x00007FFF00000000)
         (lo (- #x0000800000000000))
         (r (cond ((> v hi) hi)
                  ((< v lo) lo)
                  (t (logand v (lognot #xFFFFFFFF))))))
    (m32r-acc-write cpu dst r)))

;;; ---- multiply into accumulator (M32R implicit a0 / M32RX explicit acc) ----

(defm32r mulhi (:asm "mulhi" r1 r2) (:doc "Multiply high halfwords into a0 (M32R)")
  (m32r-acc-write cpu 0 (m32r-prod-hi (reg gpr r1) (reg gpr r2))))

(defm32r mulhi-a (:asm "mulhi" r1 r2 acc) (:doc "Multiply high halfwords into accumulator (M32RX)")
  (m32r-acc-write cpu acc (m32r-prod-hi (reg gpr r1) (reg gpr r2))))

(defm32r mullo (:asm "mullo" r1 r2) (:doc "Multiply low halfwords into a0 (M32R)")
  (m32r-acc-write cpu 0 (m32r-prod-lo (reg gpr r1) (reg gpr r2))))

(defm32r mullo-a (:asm "mullo" r1 r2 acc) (:doc "Multiply low halfwords into accumulator (M32RX)")
  (m32r-acc-write cpu acc (m32r-prod-lo (reg gpr r1) (reg gpr r2))))

(defm32r mulwhi (:asm "mulwhi" r1 r2) (:doc "Multiply 32x16 high into a0 (M32R)")
  (m32r-acc-write cpu 0 (m32r-prod-whi (reg gpr r1) (reg gpr r2))))

(defm32r mulwhi-a (:asm "mulwhi" r1 r2 acc) (:doc "Multiply 32x16 high into accumulator (M32RX)")
  (m32r-acc-write cpu acc (m32r-prod-whi (reg gpr r1) (reg gpr r2))))

(defm32r mulwlo (:asm "mulwlo" r1 r2) (:doc "Multiply 32x16 low into a0 (M32R)")
  (m32r-acc-write cpu 0 (m32r-prod-wlo (reg gpr r1) (reg gpr r2))))

(defm32r mulwlo-a (:asm "mulwlo" r1 r2 acc) (:doc "Multiply 32x16 low into accumulator (M32RX)")
  (m32r-acc-write cpu acc (m32r-prod-wlo (reg gpr r1) (reg gpr r2))))

;;; ---- multiply-accumulate (M32R implicit a0 / M32RX explicit acc) ----------

(defm32r machi (:asm "machi" r1 r2) (:doc "Multiply-accumulate high halfwords into a0 (M32R)")
  (m32r-acc-write cpu 0 (+ (m32r-acc-read cpu 0) (m32r-prod-hi (reg gpr r1) (reg gpr r2)))))

(defm32r machi-a (:asm "machi" r1 r2 acc) (:doc "Multiply-accumulate high halfwords into accumulator (M32RX)")
  (m32r-acc-write cpu acc (+ (m32r-acc-read cpu acc) (m32r-prod-hi (reg gpr r1) (reg gpr r2)))))

(defm32r maclo (:asm "maclo" r1 r2) (:doc "Multiply-accumulate low halfwords into a0 (M32R)")
  (m32r-acc-write cpu 0 (+ (m32r-acc-read cpu 0) (m32r-prod-lo (reg gpr r1) (reg gpr r2)))))

(defm32r maclo-a (:asm "maclo" r1 r2 acc) (:doc "Multiply-accumulate low halfwords into accumulator (M32RX)")
  (m32r-acc-write cpu acc (+ (m32r-acc-read cpu acc) (m32r-prod-lo (reg gpr r1) (reg gpr r2)))))

(defm32r macwhi (:asm "macwhi" r1 r2) (:doc "Multiply-accumulate 32x16 high into a0 (M32R)")
  (m32r-acc-write cpu 0 (+ (m32r-acc-read cpu 0) (m32r-prod-whi (reg gpr r1) (reg gpr r2)))))

(defm32r macwhi-a (:asm "macwhi" r1 r2 acc) (:doc "Multiply-accumulate 32x16 high into accumulator (M32RX)")
  (m32r-acc-write cpu acc (+ (m32r-acc-read cpu acc) (m32r-prod-whi (reg gpr r1) (reg gpr r2)))))

(defm32r macwlo (:asm "macwlo" r1 r2) (:doc "Multiply-accumulate 32x16 low into a0 (M32R)")
  (m32r-acc-write cpu 0 (+ (m32r-acc-read cpu 0) (m32r-prod-wlo (reg gpr r1) (reg gpr r2)))))

(defm32r macwlo-a (:asm "macwlo" r1 r2 acc) (:doc "Multiply-accumulate 32x16 low into accumulator (M32RX)")
  (m32r-acc-write cpu acc (+ (m32r-acc-read cpu acc) (m32r-prod-wlo (reg gpr r1) (reg gpr r2)))))

;;; ---- M32RX dual-accumulator extensions ------------------------------------

(defm32r sadd (:asm "sadd") (:doc "Shift a1 right 16 and add into a0 (M32RX)")
  (m32r-acc-write cpu 0 (+ (m32r-acc-read cpu 0) (ash (m32r-acc-read cpu 1) -16))))

(defm32r mulwu1 (:asm "mulwu1" r1 r2) (:doc "Multiply signed 32 by unsigned low 16 into a1 (M32RX)")
  (let* ((sa (sext 32 (reg gpr r1)))
         (ub (bit-field (reg gpr r2) 0 16))
         (p (sext 48 (* (the (signed-byte 64) sa) (the (signed-byte 64) ub)))))
    (m32r-acc-write cpu 1 p)))

(defm32r macwu1 (:asm "macwu1" r1 r2) (:doc "Multiply-accumulate signed 32 by unsigned low 16 into a1 (M32RX)")
  (let* ((sa (sext 32 (reg gpr r1)))
         (ub (bit-field (reg gpr r2) 0 16))
         (p (* (the (signed-byte 64) sa) (the (signed-byte 64) ub))))
    (m32r-acc-write cpu 1 (+ (m32r-acc-read cpu 1) p))))

(defm32r maclh1 (:asm "maclh1" r1 r2) (:doc "Multiply-accumulate low 16 by high 16 into a1 (M32RX)")
  (let* ((la (sext 16 (bit-field (reg gpr r1) 0 16)))
         (hb (sext 16 (bit-field (reg gpr r2) 16 16)))
         (p (ash (the (signed-byte 64) (sext 32 (wrap 32 (* la hb)))) 16)))
    (m32r-acc-write cpu 1 (+ (m32r-acc-read cpu 1) p))))

(defm32r msblo (:asm "msblo" r1 r2) (:doc "Multiply-subtract low halfwords from a0 (M32RX)")
  (let* ((la (sext 16 (bit-field (reg gpr r1) 0 16)))
         (lb (sext 16 (bit-field (reg gpr r2) 0 16)))
         (p (ash (the (signed-byte 64) (sext 32 (wrap 32 (* la lb)))) 16)))
    (m32r-acc-write cpu 0 (- (m32r-acc-read cpu 0) p))))

;;; ---- move from/to accumulator ---------------------------------------------

(defm32r mvfachi (:asm "mvfachi" r1) (:doc "Move high word of a0 to register (M32R)")
  (set-reg gpr r1 (wrap 32 (ash (m32r-acc-read cpu 0) -32))))

(defm32r mvfachi-a (:asm "mvfachi" r1 accs) (:doc "Move high word of accumulator to register (M32RX)")
  (set-reg gpr r1 (wrap 32 (ash (m32r-acc-read cpu accs) -32))))

(defm32r mvfaclo (:asm "mvfaclo" r1) (:doc "Move low word of a0 to register (M32R)")
  (set-reg gpr r1 (wrap 32 (m32r-acc-read cpu 0))))

(defm32r mvfaclo-a (:asm "mvfaclo" r1 accs) (:doc "Move low word of accumulator to register (M32RX)")
  (set-reg gpr r1 (wrap 32 (m32r-acc-read cpu accs))))

(defm32r mvfacmi (:asm "mvfacmi" r1) (:doc "Move middle word [47:16] of a0 to register (M32R)")
  (set-reg gpr r1 (wrap 32 (ash (m32r-acc-read cpu 0) -16))))

(defm32r mvfacmi-a (:asm "mvfacmi" r1 accs) (:doc "Move middle word [47:16] of accumulator to register (M32RX)")
  (set-reg gpr r1 (wrap 32 (ash (m32r-acc-read cpu accs) -16))))

(defm32r mvtachi (:asm "mvtachi" r1) (:doc "Move register to high word of a0 (M32R)")
  (let ((lo (logand (m32r-a0 cpu) #xFFFFFFFF))
        (hi (ash (the (signed-byte 64) (sext 32 (reg gpr r1))) 32)))
    (m32r-acc-write cpu 0 (logior hi lo))))

(defm32r mvtachi-a (:asm "mvtachi" r1 accs) (:doc "Move register to high word of accumulator (M32RX)")
  (let* ((raw (if (= (logand accs 1) 0) (m32r-a0 cpu) (m32r-a1 cpu)))
         (lo (logand raw #xFFFFFFFF))
         (hi (ash (the (signed-byte 64) (sext 32 (reg gpr r1))) 32)))
    (m32r-acc-write cpu accs (logior hi lo))))

(defm32r mvtaclo (:asm "mvtaclo" r1) (:doc "Move register to low word of a0 (M32R)")
  (let ((hi (logand (m32r-acc-read cpu 0) (lognot #xFFFFFFFF))))
    (m32r-acc-write cpu 0 (logior hi (reg gpr r1)))))

(defm32r mvtaclo-a (:asm "mvtaclo" r1 accs) (:doc "Move register to low word of accumulator (M32RX)")
  (let ((hi (logand (m32r-acc-read cpu accs) (lognot #xFFFFFFFF))))
    (m32r-acc-write cpu accs (logior hi (reg gpr r1)))))

;;; ---- round accumulator ----------------------------------------------------

(defm32r rac (:asm "rac") (:doc "Round a0 shifted left 1 to 32-bit Q31 (M32R)")
  (m32r-do-rac cpu 0 0 1))

(defm32r rac-dsi (:asm "rac" accd accs (imm1 imm1)) (:doc "Round accumulator to 32-bit Q31 (M32RX)")
  (m32r-do-rac cpu accd accs (+ imm1 1)))

(defm32r rach (:asm "rach") (:doc "Round a0 shifted left 1 to 16-bit Q15 (M32R)")
  (m32r-do-rach cpu 0 0 1))

(defm32r rach-dsi (:asm "rach" accd accs (imm1 imm1)) (:doc "Round accumulator to 16-bit Q15 (M32RX)")
  (m32r-do-rach cpu accd accs (+ imm1 1)))
