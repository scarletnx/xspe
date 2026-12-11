;;;; ldst.lisp - Xtensa loads and stores: the core's, L32R, the narrow ones, the conditional store, the window handlers' L32E and S32E.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [XTISA] 3.6.3 and 6. Every access is in the configuration's byte
;;;; order (defmem, state.lisp) at AR[s] plus a zero-extended offset scaled
;;;; by the access's size; WITH-EA (state.lisp) applies the alignment rule.
;;;; A load writes its register only after the access.

(in-package :isa.xtensa)

(defxt l8ui (:rri8 imm8 0 ss tt 2) (:asm "l8ui" tt ss imm8) (:doc "L8UI at, as, 0..255") (:ar ss tt)
  (with-ea (a 8 (+ (reg ar ss) imm8))
    (set-reg ar tt (mem 8 a))))
(defxt l16ui (:rri8 imm8 1 ss tt 2) (:asm "l16ui" tt ss (:scale imm8 2)) (:doc "L16UI at, as, 0..510")
  (:ar ss tt)
  (with-ea (a 16 (+ (reg ar ss) (ash imm8 1)))
    (set-reg ar tt (mem 16 a))))
(defxt l16si (:rri8 imm8 9 ss tt 2) (:asm "l16si" tt ss (:scale imm8 2)) (:doc "L16SI at, as, 0..510")
  (:ar ss tt)
  (with-ea (a 16 (+ (reg ar ss) (ash imm8 1)))
    (set-reg ar tt (wrap 32 (sext 16 (mem 16 a))))))
(defxt l32i (:rri8 imm8 2 ss tt 2) (:asm "l32i" tt ss (:scale imm8 4)) (:doc "L32I at, as, 0..1020")
  (:ar ss tt)
  (with-ea (a 32 (+ (reg ar ss) (ash imm8 2)))
    (set-reg ar tt (mem 32 a))))
(defxt s8i (:rri8 imm8 4 ss tt 2) (:asm "s8i" tt ss imm8) (:doc "S8I at, as, 0..255") (:ar ss tt)
  (with-ea (a 8 (+ (reg ar ss) imm8))
    (set-mem 8 a (wrap 8 (reg ar tt)))))
(defxt s16i (:rri8 imm8 5 ss tt 2) (:asm "s16i" tt ss (:scale imm8 2)) (:doc "S16I at, as, 0..510")
  (:ar ss tt)
  (with-ea (a 16 (+ (reg ar ss) (ash imm8 1)))
    (set-mem 16 a (wrap 16 (reg ar tt)))))
(defxt s32i (:rri8 imm8 6 ss tt 2) (:asm "s32i" tt ss (:scale imm8 4)) (:doc "S32I at, as, 0..1020")
  (:ar ss tt)
  (with-ea (a 32 (+ (reg ar ss) (ash imm8 2)))
    (set-mem 32 a (reg ar tt))))

;; the Multiprocessor Synchronization Option's acquire load and release
;; store [XTISA] 4.3.12: on one processor, L32I and S32I
(defxt l32ai (:rri8 imm8 11 ss tt 2) (:asm "l32ai" tt ss (:scale imm8 4)) (:doc "L32AI at, as, 0..1020")
  (:feature :release-sync) (:ar ss tt)
  (with-ea (a 32 (+ (reg ar ss) (ash imm8 2)))
    (set-reg ar tt (mem 32 a))))
(defxt s32ri (:rri8 imm8 15 ss tt 2) (:asm "s32ri" tt ss (:scale imm8 4)) (:doc "S32RI at, as, 0..1020")
  (:feature :release-sync) (:ar ss tt)
  (with-ea (a 32 (+ (reg ar ss) (ash imm8 2)))
    (set-mem 32 a (reg ar tt))))

;; L32R at, label: vAddr <- (LITBASE[31:12]||0^12 when LITBASE[0]=1, else (PC+3)[31:2]||00) + (1^14 || imm16 || 00) [XTISA] 6, L32R.
(defxt l32r (:ri16 imm16 tt 1) (:asm "l32r" tt (:l32r imm16)) (:doc "L32R at, label") (:ar tt)
  (let ((base (feature-case
                (:extended-l32r
                 (if (= (logand (reg litbase) 1) 1)
                     (logandc2 (reg litbase) #xFFF)
                     (logandc2 (+ (insn-pc) 3) 3)))
                (t (logandc2 (+ (insn-pc) 3) 3)))))
    (with-ea (a 32 (+ base (ash imm16 2) #xFFFC0000))
      (set-reg ar tt (mem 32 a)))))

;; the Code Density Option's L32I.N and S32I.N at, as, 0..60
(defxt l32i.n (:rrrn imm4 ss tt 8) (:asm "l32i.n" tt ss (:scale imm4 4)) (:doc "L32I.N at, as, 0..60")
  (:feature :density) (:ar ss tt)
  (with-ea (a 32 (+ (reg ar ss) (ash imm4 2)))
    (set-reg ar tt (mem 32 a))))
(defxt s32i.n (:rrrn imm4 ss tt 9) (:asm "s32i.n" tt ss (:scale imm4 4)) (:doc "S32I.N at, as, 0..60")
  (:feature :density) (:ar ss tt)
  (with-ea (a 32 (+ (reg ar ss) (ash imm4 2)))
    (set-mem 32 a (reg ar tt))))

;; S32C1I at, as, 0..1020: the word is read; when it equals SCOMPARE1, at
;; is stored; at <- the word read [XTISA] 4.3.13, 6 S32C1I. ATOMCTL's
;; choices for memory without a cache are not described (README.md).
(defxt s32c1i (:rri8 imm8 14 ss tt 2) (:asm "s32c1i" tt ss (:scale imm8 4)) (:doc "S32C1I at, as, 0..1020")
  (:feature :s32c1i) (:ar ss tt)
  (with-ea (a 32 (+ (reg ar ss) (ash imm8 2)))
    (let ((old (mem 32 a)))
      (when (= old (reg scompare1))
        (set-mem 32 a (reg ar tt)))
      (set-reg ar tt old))))

;; L32E and S32E at, as, -64..-4: the window handlers' accesses, at AR[s] +
;; (1^26 || r || 00) [XTISA] 6, L32E. Privileged. No MMU is described, so
;; the ring they use (PS.RING) changes nothing.
(defxt l32e (:rrr 0 9 imm4 ss tt 0) (:asm "l32e" tt ss (:l32e imm4)) (:doc "L32E at, as, -64..-4")
  (:feature :windowed) (:privileged) (:ar ss tt)
  (with-ea (a 32 (+ (reg ar ss) (ash imm4 2) #xFFFFFFC0))
    (set-reg ar tt (mem 32 a))))
(defxt s32e (:rrr 4 9 imm4 ss tt 0) (:asm "s32e" tt ss (:l32e imm4)) (:doc "S32E at, as, -64..-4")
  (:feature :windowed) (:privileged) (:ar ss tt)
  (with-ea (a 32 (+ (reg ar ss) (ash imm4 2) #xFFFFFFC0))
    (set-mem 32 a (reg ar tt))))
