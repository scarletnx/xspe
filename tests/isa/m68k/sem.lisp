;;;; sem.lisp - 680x0 semantics on sample values, per model: results, condition codes, exceptions and frames.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The opcode words are m68k-elf-as's (binutils 2.44, -m68020 / -m68040 /
;;;; -mcpu32), each with its assembler text; the expected values are
;;;; worked out from [M68000PM] chapter 4 (the instruction's operation
;;;; and its "Condition Codes" table) and chapter 6 (the frames). Every
;;;; handler of vector V is at #x2000 + 4V, so the PC after an exception
;;;; names the vector.

(in-package :isa.m68k)

(defconstant +h+ #x2000)
(defun handler (v) (+ +h+ (* 4 v)))
(loop for v from 2 below 64 do (mem-write 32 (* 4 v) (handler v)))

(defparameter *all* (m68k-models))
(defparameter *020+* '(:m68ec020 :m68020 :m68ec030 :m68030 :m68ec040 :m68lc040 :m68040
                       :m68ec060 :m68lc060 :m68060))

(defun t1 (m words what &key (d nil) (a nil) (ccr 0) (sr nil) mem check)
  "run WORDS once in model M with D (an alist n -> value), A, the CCR (or SR);
   MEM ((addr bits value) ...) written first; CHECK a function of the CPU"
  (dolist (x mem) (wmem (second x) (first x) (third x)))
  (let ((cpu (setup m words)))
    (dolist (x d) (set-d cpu (car x) (cdr x)))
    (dolist (x a) (set-a cpu (car x) (cdr x)))
    (if sr (setf (m68k-sr cpu) sr) (set-ccr cpu ccr))
    (steps m cpu)
    (funcall check cpu)
    (when (and what (/= (m68k-stop cpu) 0))
      (want m (format nil "~A: stop" what) (m68k-stop cpu) 0))
    cpu))

(dolist (m *all*)
  ;; ADD.B D1,D0: #x78 + #xF0 = #x168: the byte #x68, carry; no overflow (+ and -)
  (t1 m '(#xD001) "add.b" :d '((0 . #x12345678) (1 . #xF0))
      :check (lambda (c) (want m "add.b d1,d0" (dreg c 0) #x12345668)
               (want m "add.b ccr X C" (ccr c) #x11)))
  ;; SUB.W D1,D0: #x8000 - 1 = #x7FFF, overflow (- minus + gives +)
  (t1 m '(#x9041) "sub.w" :d '((0 . #x00008000) (1 . 1))
      :check (lambda (c) (want m "sub.w d1,d0" (dreg c 0) #x7FFF) (want m "sub.w ccr V" (ccr c) #x02)))
  ;; ADDX.L D1,D0: -1 + 0 + X = 0 with carry; Z unchanged (set before)
  (t1 m '(#xD181) "addx.l" :d '((0 . #xFFFFFFFF) (1 . 0)) :ccr #x14
      :check (lambda (c) (want m "addx.l d1,d0" (dreg c 0) 0) (want m "addx.l ccr X Z C" (ccr c) #x15)))
  ;; ADDX.L: a non-zero result clears Z
  (t1 m '(#xD181) "addx.l" :d '((0 . 1) (1 . 1)) :ccr #x04
      :check (lambda (c) (want m "addx.l 1+1 clears Z" (ccr c) 0)))
  ;; NEGX.B D0: 0 - 1 - 0 = #xFF, borrow, negative
  (t1 m '(#x4000) "negx.b" :d '((0 . 1))
      :check (lambda (c) (want m "negx.b d0" (dreg c 0) #xFF) (want m "negx.b ccr X N C" (ccr c) #x19)))
  ;; NEGX.B D0: 0 - #x80 - 0 = #x80, overflow V; 0 - 0 - 0 = 0 preserves Z
  (t1 m '(#x4000) "negx.b ovf" :d '((0 . #x80))
      :check (lambda (c) (want m "negx.b 80" (dreg c 0) #x80) (want m "negx.b ccr X N V C" (ccr c) #x1B)))
  (t1 m '(#x4000) "negx.b zero" :d '((0 . 0)) :ccr #x04
      :check (lambda (c) (want m "negx.b 0 keeps Z" (ccr c) #x04)))
  ;; SUBX.B D1,D0: #x80 - 1 - 0 = #x7F, overflow V, clears Z; 0 - 0 - 1 = #xFF, X N C
  (t1 m '(#x9101) "subx.b ovf" :d '((0 . #x80) (1 . 1)) :ccr #x04
      :check (lambda (c) (want m "subx.b 80-1" (dreg c 0) #x7F) (want m "subx.b ccr V" (ccr c) #x02)))
  (t1 m '(#x9101) "subx.b borrow" :d '((0 . 0) (1 . 0)) :ccr #x14
      :check (lambda (c) (want m "subx.b 0-0-1" (dreg c 0) #xFF) (want m "subx.b ccr X N C" (ccr c) #x19)))
  ;; CMP.L D1,D0: 5 - 7: N C, X kept
  (t1 m '(#xB081) "cmp.l" :d '((0 . 5) (1 . 7)) :ccr #x10
      :check (lambda (c) (want m "cmp.l ccr X N C" (ccr c) #x19) (want m "cmp.l d0 unchanged" (dreg c 0) 5)))
  ;; DIVU.W D1,D0: 100003 / 10 = 10000 rem 3
  (t1 m '(#x80C1) "divu.w" :d '((0 . 100003) (1 . 10))
      :check (lambda (c) (want m "divu.w d1,d0" (dreg c 0) #x00032710) (want m "divu.w ccr" (ccr c) 0)))
  ;; DIVU.W overflow: V, the operand unchanged
  (t1 m '(#x80C1) "divu.w" :d '((0 . #x100000) (1 . 1))
      :check (lambda (c) (want m "divu.w overflow: d0 kept" (dreg c 0) #x100000)
               (want m "divu.w overflow: V" (logand (ccr c) 2) 2)))
  ;; DIVS.W D1,D0: -7 / 2 = -3 rem -1
  (t1 m '(#x81C1) "divs.w" :d '((0 . #xFFFFFFF9) (1 . 2))
      :check (lambda (c) (want m "divs.w -7/2" (dreg c 0) #xFFFFFFFD) (want m "divs.w ccr N" (ccr c) #x08)))
  ;; DIVU.W by zero: vector 5, the next instruction's PC stacked
  (t1 m '(#x80C1) nil :d '((0 . 1) (1 . 0))
      :check (lambda (c)
               (want m "divu.w /0: vector 5" (m68k-pc c) (handler 5))
               (want m "divu.w /0: stacked PC" (mem-read 32 (+ (areg c 7) 2)) #x1002)
               (want m "divu.w /0: C clear" (logand (ccr c) 1) 0)))
  ;; ASL.W #3,D0: #x1234 -> #x91A0; the sign changed: V; last bit out (13) 0
  (t1 m '(#xE740) "asl.w" :d '((0 . #x1234))
      :check (lambda (c) (want m "asl.w #3,d0" (dreg c 0) #x91A0) (want m "asl.w ccr N V" (ccr c) #x0A)))
  ;; ASL.W #1,D0 without sign change: positive #x0001 -> #x0002 (V=0), negative #xFFFE -> #xFFFC (X N C, V=0)
  (t1 m '(#xE340) "asl.w +no-v" :d '((0 . #x0001))
      :check (lambda (c) (want m "asl.w #1,1" (dreg c 0) #x0002) (want m "asl.w #1,1 ccr" (ccr c) #x00)))
  (t1 m '(#xE340) "asl.w -no-v" :d '((0 . #xFFFE))
      :check (lambda (c) (want m "asl.w #1,-2" (dreg c 0) #xFFFC) (want m "asl.w #1,-2 ccr X N C" (ccr c) #x19)))
  ;; ROXR.L D1,D0: 1 rotated right through X=1: #x80000000, X C from bit 0
  (t1 m '(#xE2B0) "roxr.l" :d '((0 . 1) (1 . 1)) :ccr #x10
      :check (lambda (c) (want m "roxr.l d1,d0" (dreg c 0) #x80000000) (want m "roxr.l ccr X N C" (ccr c) #x19)))
  ;; ASR.B #1,D0: #x81 -> #xC0, C X 1
  (t1 m '(#xE200) "asr.b" :d '((0 . #x81))
      :check (lambda (c) (want m "asr.b #1,d0" (dreg c 0) #xC0) (want m "asr.b ccr X N C" (ccr c) #x19)))
  ;; LSR.L D1,D0 with a count of 0: C cleared, X kept
  (t1 m '(#xE2A8) "lsr.l" :d '((0 . #x80000000) (1 . 0)) :ccr #x11
      :check (lambda (c) (want m "lsr.l #0: d0" (dreg c 0) #x80000000) (want m "lsr.l #0: ccr X N" (ccr c) #x18)))
  ;; LSR.L D1,D0 by 32: all out, the last bit out is bit 31
  (t1 m '(#xE2A8) "lsr.l" :d '((0 . #x80000000) (1 . 32))
      :check (lambda (c) (want m "lsr.l #32: d0" (dreg c 0) 0) (want m "lsr.l #32: ccr X Z C" (ccr c) #x15)))
  ;; SBCD D1,D0: #x00 - #x01 - X(1) = #x98, borrow
  (t1 m '(#x8101) "sbcd" :d '((0 . 0) (1 . 1)) :ccr #x10
      :check (lambda (c) (want m "sbcd 00-01-1" (dreg c 0) #x98) (want m "sbcd X C" (logand (ccr c) #x11) #x11)))
  ;; SBCD D1,D0: #x50 - #x50 - 0 = #x00, no borrow, Z preserved
  (t1 m '(#x8101) "sbcd zero" :d '((0 . #x50) (1 . #x50)) :ccr #x04
      :check (lambda (c) (want m "sbcd 50-50" (dreg c 0) 0) (want m "sbcd 50-50 Z kept" (logand (ccr c) #x15) #x04)))
  ;; ABCD D1,D0: #x45 + #x38 = #x83
  (t1 m '(#xC101) "abcd" :d '((0 . #x45) (1 . #x38))
      :check (lambda (c) (want m "abcd 45+38" (dreg c 0) #x83) (want m "abcd X C" (logand (ccr c) #x11) 0)))
  ;; NBCD D0: 0 - #x01 = #x99, borrow; 0 - 0 = 0 no borrow
  (t1 m '(#x4800) "nbcd" :d '((0 . 1))
      :check (lambda (c) (want m "nbcd 01" (dreg c 0) #x99) (want m "nbcd X C" (logand (ccr c) #x11) #x11)))
  (t1 m '(#x4800) "nbcd 00" :d '((0 . 0)) :ccr #x04
      :check (lambda (c) (want m "nbcd 00" (dreg c 0) 0) (want m "nbcd 00 ccr" (logand (ccr c) #x15) #x04)))
  ;; ROXL.B #8,D0 / ROXR.B #8,D0 (q=0 -> 8) and ROXL.L D1,D0 by 33 (33 mod 33 = 0)
  (t1 m '(#xE110) "roxl.b #8" :d '((0 . #xA5)) :ccr #x10
      :check (lambda (c) (want m "roxl.b #8,d0" (logand (dreg c 0) #xFF) #xD2) (want m "roxl.b #8 ccr X N C" (ccr c) #x19)))
  (t1 m '(#xE010) "roxr.b #8" :d '((0 . #xA5)) :ccr #x10
      :check (lambda (c) (want m "roxr.b #8,d0" (logand (dreg c 0) #xFF) #x4B) (want m "roxr.b #8 ccr X C" (ccr c) #x11)))
  (t1 m '(#xE3B0) "roxl.l #33" :d '((0 . #x12345678) (1 . 33)) :ccr #x10
      :check (lambda (c) (want m "roxl.l #33,d0" (dreg c 0) #x12345678) (want m "roxl.l #33 ccr X C" (ccr c) #x11)))
  ;; ASL.L D1,D0 by 32: result 0, C=X=bit0, V=(d0 /= 0)
  (t1 m '(#xE3A0) "asl.l #32" :d '((0 . 1) (1 . 32))
      :check (lambda (c) (want m "asl.l #32,d0" (dreg c 0) 0) (want m "asl.l #32 ccr X Z V C" (ccr c) #x17)))
  ;; ASR.L D1,D0 by 40: all sign bits, X=C=1
  (t1 m '(#xE2A0) "asr.l #40" :d '((0 . #x80000000) (1 . 40))
      :check (lambda (c) (want m "asr.l #40,d0" (dreg c 0) #xFFFFFFFF) (want m "asr.l #40 ccr X N C" (ccr c) #x19)))
  ;; MOVE.W D0,(A0)+
  (t1 m '(#x30C0) "move.w" :d '((0 . #x8001)) :a '((0 . #x3000))
      :check (lambda (c) (want m "move.w d0,(a0)+: memory" (mem-read 16 #x3000) #x8001)
               (want m "move.w: a0 + 2" (areg c 0) #x3002) (want m "move.w ccr N" (ccr c) #x08)))
  ;; MOVEM.L D0-D1/A0,-(A7): the list reversed, D0 at the lowest address
  (t1 m '(#x48E7 #xC080) "movem.l" :d '((0 . #x11111111) (1 . #x22222222)) :a '((0 . #x33333333))
      :check (lambda (c) (want m "movem.l: a7" (areg c 7) #x7FF4)
               (want m "movem.l: d0 at 7FF4" (mem-read 32 #x7FF4) #x11111111)
               (want m "movem.l: a0 at 7FFC" (mem-read 32 #x7FFC) #x33333333)))
  ;; MOVEM.W (A7)+,D2-D3: words sign-extended
  (t1 m '(#x4C9F #x000C) "movem.w" :mem '((#x7000 16 #x8000) (#x7002 16 #x0001)) :a '((7 . #x7000))
      :check (lambda (c) (want m "movem.w: d2" (dreg c 2) #xFFFF8000) (want m "movem.w: d3" (dreg c 3) 1)
               (want m "movem.w: a7" (areg c 7) #x7004)))
  ;; BRA.S .+4
  (t1 m '(#x6002) "bra.s" :check (lambda (c) (want m "bra.s .+4" (m68k-pc c) #x1004)))
  ;; BSR.W .+#x100: the return address pushed
  (t1 m '(#x6100 #x00FE) "bsr.w"
      :check (lambda (c) (want m "bsr.w: pc" (m68k-pc c) #x1100) (want m "bsr.w: return" (mem-read 32 (areg c 7)) #x1004)))
  ;; DBF D0: 2 -> 1, branch; 0 -> #xFFFF, fall through
  (t1 m '(#x51C8 #xFFFC) "dbf" :d '((0 . 2))
      :check (lambda (c) (want m "dbf: d0" (dreg c 0) 1) (want m "dbf: branch" (m68k-pc c) #xFFE)))
  (t1 m '(#x51C8 #xFFFC) "dbf" :d '((0 . #x10000))
      :check (lambda (c) (want m "dbf 0: d0.w -1" (dreg c 0) #x1FFFF) (want m "dbf 0: falls through" (m68k-pc c) #x1004)))
  ;; TRAP #5: vector 37, the next PC stacked
  (t1 m '(#x4E45) nil
      :check (lambda (c) (want m "trap #5: vector 37" (m68k-pc c) (handler 37))
               (want m "trap #5: stacked PC" (mem-read 32 (+ (areg c 7) 2)) #x1002)))
  ;; ILLEGAL: vector 4, its own PC stacked; the A-line: vector 10
  (t1 m '(#x4AFC) nil
      :check (lambda (c) (want m "illegal: vector 4" (m68k-pc c) (handler 4))
               (want m "illegal: stacked PC" (mem-read 32 (+ (areg c 7) 2)) #x1000)))
  (t1 m '(#xA123) nil :check (lambda (c) (want m "a-line: vector 10" (m68k-pc c) (handler 10))))
  ;; TAS (A0)
  (t1 m '(#x4AD0) "tas" :a '((0 . #x3000)) :mem '((#x3000 8 0))
      :check (lambda (c) (want m "tas: byte" (mem-read 8 #x3000) #x80) (want m "tas ccr Z" (ccr c) #x04)))
  ;; STOP #$2000, then interrupt level 1 (autovector 25)
  (let ((c (t1 m '(#x4E72 #x2000) nil :check (lambda (c) (want m "stop: waits" (m68k-stop c) 1)))))
    (steps m c)
    (want m "stop: still waits" (m68k-pc c) #x1004)
    (setf (m68k-irq c) 1 (m68k-ivec c) +ivec-autovector+)
    (steps m c)
    (want m "irq 1: autovector 25" (m68k-pc c) (handler 25))
    (want m "irq 1: IPL 1" (ldb (byte 3 8) (m68k-sr c)) 1)
    (want m "irq 1: stacked PC" (mem-read 32 (+ (areg c 7) 2)) #x1004))
  ;; PACK D0,D1,#0 and UNPK D0,D1,#$3030 (68020 and later, not the CPU32)
  (when (member m *020+*)
    (t1 m '(#x8340 #x0000) "pack" :d '((0 . #x0305))
        :check (lambda (c) (want m "pack d0,d1,#0" (logand (dreg c 1) #xFF) #x35)))
    (t1 m '(#x8380 #x3030) "unpk" :d '((0 . #x35))
        :check (lambda (c) (want m "unpk d0,d1,#$3030" (logand (dreg c 1) #xFFFF) #x3335)))))

;;; ---- the 68000 and the 68020 and later differ ------------------------------------

(dolist (m *all*)
  (let ((odd (member m '(:m68000 :m68008 :m68010 :cpu32 :scc68070))))
    ;; MOVE.W (A0),D0 at an odd address: an address error on the 68000,
    ;; 68010 and CPU32; a misaligned access from the 68020 on
    (t1 m '(#x3010) nil :a '((0 . #x3001)) :mem '((#x3001 16 #x1234))
        :check (lambda (c)
                 (if odd
                     (progn (want m "move.w (odd): vector 3" (m68k-pc c) (handler 3))
                            (want m "move.w (odd): fault address"
                                  (mem-read 32 (+ (areg c 7) (case m ((:m68000 :m68008 :scc68070) 2) (:cpu32 8) (t 10))))
                                  #x3001))
                     (want m "move.w (odd): read" (dreg c 0) #x1234))))
    ;; LEA (8,A0,D1.L*2),A1: the 68000 has no scale *(unverified)*
    (t1 m '(#x43F0 #x1A08) "lea" :a '((0 . #x100)) :d '((1 . #x10))
        :check (lambda (c) (want m "lea (8,a0,d1.l*2)" (areg c 1)
                                 (if (member m '(:m68000 :m68008 :m68010 :scc68070)) #x118 #x128))))
    ;; MOVE.W SR,D0 in user mode: allowed on the 68000, privileged from the 68010
    (t1 m '(#x40C0) nil :sr #x0004
        :check (lambda (c)
                 (if (member m '(:m68000 :m68008 :scc68070))
                     (want m "move sr,d0 (user)" (logand (dreg c 0) #xFFFF) #x0004)
                     (want m "move sr,d0 (user): vector 8" (m68k-pc c) (handler 8)))))
    ;; MOVEC VBR,D0: from the 68010 (and the CPU32); illegal on the 68000
    (t1 m '(#x4E7A #x0801) nil
        :check (lambda (c)
                 (if (member m '(:m68000 :m68008 :scc68070))
                     (want m "movec vbr,d0: vector 4" (m68k-pc c) (handler 4))
                     (want m "movec vbr,d0" (dreg c 0) 0))))
    ;; the frame of TRAP #5: 6 bytes on the 68000, format 0 from the 68010
    (t1 m '(#x4E45) nil
        :check (lambda (c)
                 (if (member m '(:m68000 :m68008 :scc68070))
                     (want m "trap frame: 6 bytes" (areg c 7) (- #x8000 6))
                     (progn (want m "trap frame: 8 bytes" (areg c 7) (- #x8000 8))
                            (want m "trap frame: format 0, vector 37" (mem-read 16 (+ (areg c 7) 6)) (* 4 37))))))
    ;; CHK.W D1,D0 out of bounds: vector 6; format 2 from the 68020 (the
    ;; instruction's address at offset 8)
    (t1 m '(#x4181) nil :d '((0 . 9) (1 . 5))
        :check (lambda (c)
                 (want m "chk.w 9 > 5: vector 6" (m68k-pc c) (handler 6))
                 (want m "chk.w: N clear" (logand (ccr c) 8) 0)
                 (want m "chk: stacked PC (next)" (mem-read 32 (+ (areg c 7) 2)) #x1002)
                 (when (member m (cons :cpu32 *020+*))
                   (want m "chk: format 2" (mem-read 16 (+ (areg c 7) 6)) (logior #x2000 (* 4 6)))
                   (want m "chk: its address" (mem-read 32 (+ (areg c 7) 8)) #x1000))))))

;;; ---- the 68020's (and later) instructions ---------------------------------------

(dolist (m *020+*)
  (let ((no64 (member m '(:m68ec060 :m68lc060 :m68060))))
    ;; MULU.L D1,D2:D0: #xFFFFFFFF^2 = #xFFFFFFFE00000001; the 68060 traps it (vector 61)
    (t1 m '(#x4C01 #x0402) nil :d '((0 . #xFFFFFFFF) (1 . #xFFFFFFFF))
        :check (lambda (c)
                 (if no64
                     (want m "mulu.l 64: vector 61" (m68k-pc c) (handler 61))
                     (progn (want m "mulu.l d1,d2:d0 low" (dreg c 0) 1)
                            (want m "mulu.l high" (dreg c 2) #xFFFFFFFE)
                            (want m "mulu.l ccr N" (ccr c) #x08)))))
    ;; DIVS.L D1,D2:D0: -100 / 7 = -14 rem -2
    (t1 m '(#x4C41 #x0C02) nil :d '((0 . #xFFFFFF9C) (2 . #xFFFFFFFF) (1 . 7))
        :check (lambda (c)
                 (if no64
                     (want m "divs.l 64: vector 61" (m68k-pc c) (handler 61))
                     (progn (want m "divs.l quotient" (dreg c 0) #xFFFFFFF2)
                            (want m "divs.l remainder" (dreg c 2) #xFFFFFFFE)))))
    ;; DIVU.L D1,D0 (Dr = Dq: no remainder)
    (t1 m '(#x4C41 #x0000) "divu.l" :d '((0 . 100) (1 . 7))
        :check (lambda (c) (want m "divu.l d1,d0" (dreg c 0) 14)))
    ;; BFEXTU D0{4:8},D1
    (t1 m '(#xE9C0 #x1108) "bfextu" :d '((0 . #x12345678))
        :check (lambda (c) (want m "bfextu d0{4:8}" (dreg c 1) #x23)))
    ;; BFINS D1,(A0){0:12}: #xABC over #x1234 -> #xABC4
    (t1 m '(#xEFD0 #x100C) "bfins" :d '((1 . #xABC)) :a '((0 . #x3000)) :mem '((#x3000 16 #x1234))
        :check (lambda (c) (want m "bfins (a0){0:12}" (mem-read 16 #x3000) #xABC4)
                 (want m "bfins ccr N" (ccr c) #x08)))
    ;; BFFFO D0{D2:D3},D1: offset 4, width 8 of #x01000000: bit 24 is offset 7
    (t1 m '(#xEDC0 #x18A3) "bfffo" :d '((0 . #x01000000) (2 . 4) (3 . 8))
        :check (lambda (c) (want m "bfffo" (dreg c 1) 7)))
    ;; MOVE.L -(A1),(8,A2,D3.W*4)
    (t1 m '(#x25A1 #x3408) "move.l" :a '((1 . #x3004) (2 . #x3100)) :d '((3 . 2)) :mem '((#x3000 32 #xCAFEF00D))
        :check (lambda (c) (want m "move.l -(a1),(8,a2,d3.w*4)" (mem-read 32 #x3110) #xCAFEF00D)))
    ;; LEA ([4,A0],D1.W,12),A1: memory indirect, post-indexed
    (t1 m '(#x43F0 #x1126 #x0004 #x000C) "lea" :a '((0 . #x100)) :d '((1 . #x10)) :mem '((#x104 32 #x3000))
        :check (lambda (c) (want m "lea ([4,a0],d1.w,12)" (areg c 1) #x301C)))
    ;; CHK2.W (A0),D0: the bounds 10 .. 20; the 68060 traps CHK2 (vector 61)
    (t1 m '(#x02D0 #x0800) nil :a '((0 . #x3000)) :d '((0 . 25)) :mem '((#x3000 16 10) (#x3002 16 20))
        :check (lambda (c) (want m "chk2.w 25 in 10..20: vector" (m68k-pc c) (handler (if no64 61 6)))))
    (unless no64
      (t1 m '(#x02D0 #x0800) "chk2" :a '((0 . #x3000)) :d '((0 . 15)) :mem '((#x3000 16 10) (#x3002 16 20))
          :check (lambda (c) (want m "chk2.w 15 in 10..20: C" (logand (ccr c) 1) 0))))
    ;; CAS.L D0,D1,(A0): equal: D1 written
    (t1 m '(#x0ED0 #x0040) "cas.l" :a '((0 . #x3000)) :d '((0 . 5) (1 . 9)) :mem '((#x3000 32 5))
        :check (lambda (c) (want m "cas.l equal: written" (mem-read 32 #x3000) 9) (want m "cas.l ccr Z" (ccr c) #x04)))
    ;; TRAPEQ.W #1 with Z: vector 7
    (t1 m '(#x57FA #x0001) nil :ccr #x04
        :check (lambda (c) (want m "trapeq.w: vector 7" (m68k-pc c) (handler 7))
                 (want m "trapeq.w: next PC" (mem-read 32 (+ (areg c 7) 2)) #x1004)))
    ;; MOVEC D0,CACR: the model's bits only
    (t1 m '(#x4E7B #x0002) "movec" :d '((0 . #xFFFFFFFF))
        :check (lambda (c) (want m "movec d0,cacr" (m68k-cacr c) (model-prop m :cacr-mask))))))

;;; ---- the 24-bit address bus --------------------------------------------------------

(dolist (m '(:m68000 :m68010 :m68ec020 :cpu32 :m68020))
  ;; MOVE.W (A0),D0 at #x01003000: #x003000 on a 24-bit bus
  (mem-write 16 #x3000 #x5A5A)
  (t1 m '(#x3010) "move.w 24-bit" :a '((0 . #x01003000))
      :check (lambda (c) (want m "move.w (#x01003000),d0" (dreg c 0)
                               (if (eq m :m68020) (mem-read 16 #x01003000) #x5A5A)))))

;;; ---- 68060 PULSE and HALT ---------------------------------------------------------

(dolist (m '(:m68ec060 :m68lc060 :m68060))
  ;; PULSE: unprivileged no-op
  (t1 m '(#x4ACC) "pulse" :sr 0 :d '((0 . #x12345678)) :a '((7 . #x7000))
      :check (lambda (c)
               (want m "pulse: pc" (m68k-pc c) #x1002)
               (want m "pulse: d0 unchanged" (dreg c 0) #x12345678)))
  ;; HALT: privileged; enters halted state (stop 2) in supervisor mode
  (t1 m '(#x4AC8) nil
      :check (lambda (c)
               (want m "halt: stop 2" (m68k-stop c) 2)
               (want m "halt: pc" (m68k-pc c) #x1002)))
  (t1 m '(#x4AC8) nil :sr 0 :a '((7 . #x7000))
      :check (lambda (c) (want m "halt user: vector 8" (m68k-pc c) (handler 8)))))

;;; ---- CPU32 BGND and TBLS/TBLSN/TBLU/TBLUN -----------------------------------------

;; BGND: illegal instruction (vector 4) when BDM is disabled
(t1 :cpu32 '(#x4AFA) nil
    :check (lambda (c) (want :cpu32 "bgnd: vector 4" (m68k-pc c) (handler 4))))

;; TBLS.B D1:D2,D0: positive slope, half-way round up (10 -> 20, frac #x80 -> 15; upper bits kept, X kept)
(t1 :cpu32 '(#xF801 #x0802) "tbls.b pos" :d '((0 . #x12345680) (1 . 10) (2 . 20)) :ccr #x10
    :check (lambda (c)
             (want :cpu32 "tbls.b 10..20 @80" (dreg c 0) #x1234560F)
             (want :cpu32 "tbls.b pos ccr X" (ccr c) #x10)))
;; TBLS.B D1:D2,D0: negative slope tie (-1/2 -> adjustment -1: 10 -> 9 @#x80 -> 9; @#x7F -> 10)
(t1 :cpu32 '(#xF801 #x0802) "tbls.b neg tie" :d '((0 . #x00000080) (1 . 10) (2 . 9))
    :check (lambda (c) (want :cpu32 "tbls.b 10..9 @80" (dreg c 0) 9)))
(t1 :cpu32 '(#xF801 #x0802) "tbls.b neg <half" :d '((0 . #x0000007F) (1 . 10) (2 . 9))
    :check (lambda (c) (want :cpu32 "tbls.b 10..9 @7F" (dreg c 0) 10)))
;; TBLS.B D1:D2,D0: negative entries (-20 -> -10 @#x80 -> -15 = #xF1, N=1)
(t1 :cpu32 '(#xF801 #x0802) "tbls.b neg" :d '((0 . #x80) (1 . #xEC) (2 . #xF6))
    :check (lambda (c)
             (want :cpu32 "tbls.b -20..-10 @80" (dreg c 0) #xF1)
             (want :cpu32 "tbls.b neg ccr N" (ccr c) #x08)))
;; TBLU.W D1:D2,D0: unsigned #x8000 -> #x9000 @#x40 -> #x8400, upper 16 bits preserved, N=1
(t1 :cpu32 '(#xF801 #x0042) "tblu.w" :d '((0 . #xABCD0040) (1 . #x8000) (2 . #x9000))
    :check (lambda (c)
             (want :cpu32 "tblu.w 8000..9000 @40" (dreg c 0) #xABCD8400)
             (want :cpu32 "tblu.w ccr N" (ccr c) #x08)))
;; TBLS.W (A0),D0: table in memory, index 2, frac #x80 -> midpoint of 100 and 200 = 150
(t1 :cpu32 '(#xF810 #x0940) "tbls.w mem" :a '((0 . #x3000)) :d '((0 . #x0280))
    :mem '((#x3004 16 100) (#x3006 16 200))
    :check (lambda (c) (want :cpu32 "tbls.w (a0) idx 2" (dreg c 0) 150)))
;; TBLSN.B D1:D2,D0: unrounded signed, -10 -> -6 @#x40 = -2304 = #xFFFFF700 (sign-extended)
(t1 :cpu32 '(#xF801 #x0C02) "tblsn.b" :d '((0 . #x40) (1 . #xF6) (2 . #xFA))
    :check (lambda (c)
             (want :cpu32 "tblsn.b -10..-6 @40" (dreg c 0) #xFFFFF700)
             (want :cpu32 "tblsn.b ccr N" (ccr c) #x08)))
;; TBLUN.B D1:D2,D0: unrounded unsigned, #x80 -> #x82 @#x80 = #x00008100 (zero-extended)
(t1 :cpu32 '(#xF801 #x0402) "tblun.b" :d '((0 . #xFFFF0080) (1 . #x80) (2 . #x82))
    :check (lambda (c)
             (want :cpu32 "tblun.b 80..82 @80" (dreg c 0) #x00008100)
             (want :cpu32 "tblun.b ccr 0" (ccr c) 0)))
;; TBLSN.L overflow (V=1 when integer part > 2^23-1; V=0 at 2^23-1)
(t1 :cpu32 '(#xF801 #x0C82) "tblsn.l ovf" :d '((0 . 0) (1 . #x01000000) (2 . #x01000000))
    :check (lambda (c) (want :cpu32 "tblsn.l ovf V" (logand (ccr c) 2) 2)))
(t1 :cpu32 '(#xF801 #x0C82) "tblsn.l ok" :d '((0 . 0) (1 . #x007FFFFF) (2 . #x007FFFFF))
    :check (lambda (c)
             (want :cpu32 "tblsn.l max ok" (dreg c 0) #x7FFFFF00)
             (want :cpu32 "tblsn.l ok V=0" (logand (ccr c) 2) 0)))
;; TBLUN.L overflow (V=1 when integer part >= 2^24; V=0 at 2^24-1)
(t1 :cpu32 '(#xF801 #x0482) "tblun.l ovf" :d '((0 . 0) (1 . #x01000000) (2 . #x01000000))
    :check (lambda (c) (want :cpu32 "tblun.l ovf V" (logand (ccr c) 2) 2)))
(t1 :cpu32 '(#xF801 #x0482) "tblun.l ok" :d '((0 . 0) (1 . #x00FFFFFF) (2 . #x00FFFFFF))
    :check (lambda (c)
             (want :cpu32 "tblun.l max ok" (dreg c 0) #xFFFFFF00)
             (want :cpu32 "tblun.l ok V=0" (logand (ccr c) 2) 0)))
;; TBLS.L D1:D2,D0: 32-bit signed rounded (#x00010000 -> #x00020000 @#x40 -> #x00014000)
(t1 :cpu32 '(#xF801 #x0882) "tbls.l" :d '((0 . #x40) (1 . #x00010000) (2 . #x00020000))
    :check (lambda (c) (want :cpu32 "tbls.l 10000..20000 @40" (dreg c 0) #x00014000)))
;; TBLU.B (A0),D0: unsigned byte table in memory, index 1, frac #x80 (100 -> 200 -> 150, upper bits kept)
(t1 :cpu32 '(#xF810 #x0100) "tblu.b mem" :a '((0 . #x3000)) :d '((0 . #x55660180))
    :mem '((#x3001 8 100) (#x3002 8 200))
    :check (lambda (c) (want :cpu32 "tblu.b (a0) idx 1" (dreg c 0) #x55660196)))
;; TBLUN.W D1:D2,D0: 16-bit unsigned unrounded (#x8000 -> #x8002 @#x80 -> #x00800100, V=0)
(t1 :cpu32 '(#xF801 #x0442) "tblun.w" :d '((0 . #xFFFF0080) (1 . #x8000) (2 . #x8002))
    :check (lambda (c)
             (want :cpu32 "tblun.w 8000..8002 @80" (dreg c 0) #x00800100)
             (want :cpu32 "tblun.w ccr 0" (ccr c) 0)))

;;; ---- 68020 CALLM and RTM ----------------------------------------------------------

(dolist (m '(:m68ec020 :m68020))
  ;; Type $00 module call (no access level change) followed by RTM A5
  ;; Descriptor at #x3000: OPT=000 TYPE=00, entry=#x2500 (entry word #xD000 -> A5), data=#x4400
  ;; Code at #x2502: RTM A5 (#x06CD)
  (let ((c (t1 m '(#x06D0 #x0008) "callm t0" :a '((0 . #x3000) (5 . #x11223344)) :ccr #x05
               :mem '((#x3000 32 #x00000000) (#x3004 32 #x00002500) (#x3008 32 #x00004400)
                      (#x2500 16 #xD000) (#x2502 16 #x06CD))
               :check (lambda (c)
                        (want m "callm t0: pc" (m68k-pc c) #x2502)
                        (want m "callm t0: a5" (areg c 5) #x4400)
                        (want m "callm t0: sp" (areg c 7) (- #x8000 20))
                        (want m "callm t0: saved pc" (mem-read 32 (+ (areg c 7) 12)) #x1004)
                        (want m "callm t0: saved a5" (mem-read 32 (+ (areg c 7) 16)) #x11223344)))))
    ;; Modify CCR before RTM and verify RTM restores CCR, A5, PC, and pops 20 + 8 bytes
    (set-ccr c #x0A)
    (steps m c)
    (want m "rtm t0: pc" (m68k-pc c) #x1004)
    (want m "rtm t0: a5 restored" (areg c 5) #x11223344)
    (want m "rtm t0: ccr restored" (ccr c) #x05)
    (want m "rtm t0: sp popped" (areg c 7) (+ #x8000 8)))
  ;; Invalid TYPE ($02) and invalid OPT (010): Format Error (vector 14)
  (t1 m '(#x06D0 #x0000) nil :a '((0 . #x3000)) :mem '((#x3000 32 #x02000000))
      :check (lambda (c) (want m "callm bad type: vector 14" (m68k-pc c) (handler 14))))
  (t1 m '(#x06D0 #x0000) nil :a '((0 . #x3000)) :mem '((#x3000 32 #x40000000))
      :check (lambda (c) (want m "callm bad opt: vector 14" (m68k-pc c) (handler 14)))))

;; Type $01 module call on m68020 with 68851 access-level stack switch and OPT=100 argument copy
(let ((c (setup :m68020 '(#x06D0 #x0004))))
  (setf (m68k-ac c) #x00B0 (m68k-cal c) #x60)
  (set-a c 0 #x3000)
  (set-a c 5 #xAABBCCDD)
  (mem-write 32 #x8000 #xDEADBEEF)
  ;; OPT=100 (4<<29 = #x80000000), TYPE=01 (#x01000000), AL=#x20 (#x00200000)
  (mem-write 32 #x3000 #x81200000)
  (mem-write 32 #x3004 #x00002500)
  (mem-write 32 #x3008 #x00005500)
  (mem-write 32 #x300C #x00009000)
  (mem-write 16 #x2500 #xD000)
  (mem-write 16 #x2502 #x06CD)
  (steps :m68020 c)
  (want :m68020 "callm t1: cal" (m68k-cal c) #x20)
  (want :m68020 "callm t1: val" (m68k-val c) #x60)
  (want :m68020 "callm t1: new sp" (areg c 7) (- #x9000 28))
  (want :m68020 "callm t1: arg copied" (mem-read 32 (- #x9000 4)) #xDEADBEEF)
  (steps :m68020 c)
  (want :m68020 "rtm t1: cal restored" (m68k-cal c) #x60)
  (want :m68020 "rtm t1: caller sp+4" (areg c 7) #x8004)
  (want :m68020 "rtm t1: a5 restored" (areg c 5) #xAABBCCDD))

;;; ---- full encoding coverage check across all 15 models ----------------------------

(let ((undescribed 0))
  (dolist (m *all*)
    (dolist (in (isa-insn-list (m68k-model-isa m)))
      (when (equal (insn-doc in) "not described yet: refused")
        (incf undescribed))))
  (want :m68000 "undescribed encodings (all 15 models)" undescribed 0))

(summary)
