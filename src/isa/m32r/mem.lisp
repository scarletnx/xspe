;;;; mem.lisp - M32R/M32RX/M32R2 loads, stores, lock/unlock and bit memory operations.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Big-endian byte-addressed loads and stores, register indirect, 16-bit signed
;;;; displacement, post-increment (ld @r+, sth @r+, stb @r+), pre-increment
;;;; (st @+r), pre-decrement (st @-r, push), atomic lock/unlock, and MSB-first
;;;; byte bit operations (bset, bclr, btst) [M32R2MAN] [BINUTILS].

(in-package :isa.m32r)

;;; ---- loads ----------------------------------------------------------------

(defm32r ld (:asm "ld" r1 r2) (:doc "Load word indirect")
  (set-reg gpr r1 (mem 32 (reg gpr r2))))

(defm32r ld-d (:asm "ld-d" r1 r2 (simm16 simm16)) (:doc "Load word with 16-bit signed displacement")
  (set-reg gpr r1 (mem 32 (wrap 32 (+ (reg gpr r2) (sext 16 simm16))))))

(defm32r ldb (:asm "ldb" r1 r2) (:doc "Load signed byte indirect")
  (set-reg gpr r1 (wrap 32 (sext 8 (mem 8 (reg gpr r2))))))

(defm32r ldb-d (:asm "ldb-d" r1 r2 (simm16 simm16)) (:doc "Load signed byte with displacement")
  (set-reg gpr r1 (wrap 32 (sext 8 (mem 8 (wrap 32 (+ (reg gpr r2) (sext 16 simm16))))))))

(defm32r ldub (:asm "ldub" r1 r2) (:doc "Load unsigned byte indirect")
  (set-reg gpr r1 (mem 8 (reg gpr r2))))

(defm32r ldub-d (:asm "ldub-d" r1 r2 (simm16 simm16)) (:doc "Load unsigned byte with displacement")
  (set-reg gpr r1 (mem 8 (wrap 32 (+ (reg gpr r2) (sext 16 simm16))))))

(defm32r ldh (:asm "ldh" r1 r2) (:doc "Load signed halfword indirect")
  (set-reg gpr r1 (wrap 32 (sext 16 (mem 16 (reg gpr r2))))))

(defm32r ldh-d (:asm "ldh-d" r1 r2 (simm16 simm16)) (:doc "Load signed halfword with displacement")
  (set-reg gpr r1 (wrap 32 (sext 16 (mem 16 (wrap 32 (+ (reg gpr r2) (sext 16 simm16))))))))

(defm32r lduh (:asm "lduh" r1 r2) (:doc "Load unsigned halfword indirect")
  (set-reg gpr r1 (mem 16 (reg gpr r2))))

(defm32r lduh-d (:asm "lduh-d" r1 r2 (simm16 simm16)) (:doc "Load unsigned halfword with displacement")
  (set-reg gpr r1 (mem 16 (wrap 32 (+ (reg gpr r2) (sext 16 simm16))))))

(defm32r ld-plus (:asm "ld-plus" r1 r2) (:doc "Load word post-increment (+4); alias pop when r2=sp")
  (let* ((addr (reg gpr r2))
         (val (mem 32 addr)))
    (set-reg gpr r2 (wrap 32 (+ addr 4)))
    (set-reg gpr r1 val)))

;;; ---- stores ---------------------------------------------------------------

(defm32r st (:asm "st" r1 r2) (:doc "Store word indirect")
  (set-mem 32 (reg gpr r2) (reg gpr r1)))

(defm32r st-d (:asm "st-d" r1 r2 (simm16 simm16)) (:doc "Store word with 16-bit signed displacement")
  (set-mem 32 (wrap 32 (+ (reg gpr r2) (sext 16 simm16))) (reg gpr r1)))

(defm32r stb (:asm "stb" r1 r2) (:doc "Store byte indirect")
  (set-mem 8 (reg gpr r2) (wrap 8 (reg gpr r1))))

(defm32r stb-d (:asm "stb-d" r1 r2 (simm16 simm16)) (:doc "Store byte with displacement")
  (set-mem 8 (wrap 32 (+ (reg gpr r2) (sext 16 simm16))) (wrap 8 (reg gpr r1))))

(defm32r sth (:asm "sth" r1 r2) (:doc "Store halfword indirect")
  (set-mem 16 (reg gpr r2) (wrap 16 (reg gpr r1))))

(defm32r sth-d (:asm "sth-d" r1 r2 (simm16 simm16)) (:doc "Store halfword with displacement")
  (set-mem 16 (wrap 32 (+ (reg gpr r2) (sext 16 simm16))) (wrap 16 (reg gpr r1))))

(defm32r st-plus (:asm "st-plus" r1 r2) (:doc "Store word pre-increment (@+r2)")
  (let ((addr (wrap 32 (+ (reg gpr r2) 4)))
        (val (reg gpr r1)))
    (set-mem 32 addr val)
    (set-reg gpr r2 addr)))

(defm32r st-minus (:asm "st-minus" r1 r2) (:doc "Store word pre-decrement (@-r2); alias push when r2=sp")
  (let ((addr (wrap 32 (- (reg gpr r2) 4)))
        (val (reg gpr r1)))
    (set-mem 32 addr val)
    (set-reg gpr r2 addr)))

(defm32r sth-plus (:asm "sth-plus" r1 r2) (:doc "Store halfword post-increment (@r2+, M32RX)")
  (let ((addr (reg gpr r2))
        (val (wrap 16 (reg gpr r1))))
    (set-mem 16 addr val)
    (set-reg gpr r2 (wrap 32 (+ addr 2)))))

(defm32r stb-plus (:asm "stb-plus" r1 r2) (:doc "Store byte post-increment (@r2+, M32RX)")
  (let ((addr (reg gpr r2))
        (val (wrap 8 (reg gpr r1))))
    (set-mem 8 addr val)
    (set-reg gpr r2 (wrap 32 (+ addr 1)))))

;;; ---- atomic lock / unlock -------------------------------------------------

(defm32r lock (:asm "lock" r1 r2) (:doc "Load word and set lock flag")
  (setf (m32r-lock cpu) 1)
  (set-reg gpr r1 (mem 32 (reg gpr r2))))

(defm32r unlock (:asm "unlock" r1 r2) (:doc "Conditionally store word if locked, then clear lock flag")
  (when (/= (m32r-lock cpu) 0)
    (set-mem 32 (reg gpr r2) (reg gpr r1)))
  (setf (m32r-lock cpu) 0))

;;; ---- bit manipulation (MSB-0 within byte: bit 0 = #x80, bit 7 = #x01) -----

(defm32r bset (:asm "bset" uimm3 r2 (simm16 simm16)) (:doc "Set bit in memory byte (MSB-0)")
  (let* ((addr (wrap 32 (+ (reg gpr r2) (sext 16 simm16))))
         (mask (ash 1 (- 7 uimm3))))
    (set-mem 8 addr (logior (mem 8 addr) mask))))

(defm32r bclr (:asm "bclr" uimm3 r2 (simm16 simm16)) (:doc "Clear bit in memory byte (MSB-0)")
  (let* ((addr (wrap 32 (+ (reg gpr r2) (sext 16 simm16))))
         (mask (logand #xFF (lognot (ash 1 (- 7 uimm3))))))
    (set-mem 8 addr (logand (mem 8 addr) mask))))

(defm32r btst (:asm "btst" uimm3 r2) (:doc "Test bit in register low byte (MSB-0) into C")
  (m32r-set-cond cpu (bit-at (reg gpr r2) (- 7 uimm3))))
