;;;; prog.lisp - assembled Blackfin DSP program (evaluated and lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exercises:
;;;;   - 32-bit immediate loads (LDIMMhalf)
;;;;   - Zero-overhead hardware loop (LSETUP) with a 64-bit multi-issue parallel
;;;;     MAC + dual DAG load packet computing the dot product of two 4-element
;;;;     16-bit vectors: [1, 2, 3, 4] . [10, 20, 30, 40] = 300 (#x012C)
;;;;   - Subroutine CALL / LINK / UNLINK / RTS computing a 32-bit sum
;;;;   - Hardware non-restoring division (DIVS + 15x DIVQ): 300 / 7 = 42 (#x2A)
;;;;   - DSP32Shift ONES popcount

(in-package :isa.bfin)

(defconstant +org+ #x1000)
(defparameter *prog*
  (coerce
   (bfin-assemble
    '(;; Setup SP = #x4000, I0 = #x2000 (vec A), I1 = #x2010 (vec B), P0 = 4 (loop count)
      (p=imm 6 #x4000)
      (ldimmhalf 1 0 0 2 0 #x2000)              ; I0 = #x2000
      (ldimmhalf 1 0 0 2 1 #x2010)              ; I1 = #x2010
      (p=imm 0 4)                              ; P0 = 4
      ;; Clear A0 and preload first pair into R0.L, R1.L
      (dsp32alu 0 0 8 0 0 0 0 0 0 0)           ; A0 = 0
      (dspldst 0 0 1 0 0)                      ; R0.L = W[I0++]
      (dspldst 0 0 1 1 1)                      ; R1.L = W[I1++]
      ;; Zero-overhead hardware loop: 4 iterations of 64-bit parallel MAC || LD || LD
      (lsetup dot-body dot-body 0 0)           ; LSETUP (dot-body, dot-body) LC0 = P0
      dot-body
      (parallel
        (dsp32mac 0 8 0 1 0 3 0 0 1 1 0 0 2 0 1) ; R2 = (A0 += R0.L * R1.L) (IS)
        (dspldst 0 0 1 0 0)                      ; || R0.L = W[I0++]
        (dspldst 0 0 1 1 1))                     ; || R1.L = W[I1++]
      ;; R2 now holds 300 (#x012C). Call subroutine to add 100 -> R3 = 400.
      (call add-hundred)
      ;; Hardware divide R4 = 300 / 7 -> 42 (#x2A)
      (mov-dd 4 2)
      (r=imm 5 7)
      (alu2op 9 5 4)                           ; DIVS (R4, R5)
      (p=imm 1 15)
      (lsetup div-body div-body 1 1)           ; LSETUP (div-body, div-body) LC1 = P1 (15)
      div-body
      (alu2op 8 5 4)                           ; DIVQ (R4, R5)
      ;; Popcount of R3 (400 = #x190 = 0b110010000 -> 3 ones) into R6.L
      (dsp32shift 0 6 3 0 6 0 3)               ; R6.L = ONES R3
      (jump.s done)
      add-hundred
      (link 16)
      (r=imm 7 100)
      (add32 3 2 7)
      (unlink)
      (rts)
      done
      (nop))
    +org+)
   'vector))
(declaim (type (simple-array (unsigned-byte 16) (41)) *prog*))

(defvar *cpu* (make-bfin))
(declaim (type bfin *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (with-isa (bfin16)
      ;; Load code halfwords
      (dotimes (i (length *prog*))
        (set-mem 16 (+ +org+ (ash i 1)) (aref *prog* i)))
      ;; Populate vectors A = [1, 2, 3, 4, 0] at #x2000 and B = [10, 20, 30, 40, 0] at #x2010
      (set-mem 16 #x2000 1) (set-mem 16 #x2002 2) (set-mem 16 #x2004 3) (set-mem 16 #x2006 4) (set-mem 16 #x2008 0)
      (set-mem 16 #x2010 10) (set-mem 16 #x2012 20) (set-mem 16 #x2014 30) (set-mem 16 #x2016 40) (set-mem 16 #x2018 0))
    (setf (bfin-pc cpu) +org+ (bfin-exc cpu) 0)
    (let ((n (bfin-run cpu (+ +org+ (ash (length *prog*) 1)) 1000)))
      (host-write-string "ran ") (host-write-dec n)
      (host-write-string " exc ") (host-write-dec (bfin-exc cpu))
      (host-newline))
    (host-write-string "dot=") (host-write-dec (aref (bfin-d cpu) 2))
    (host-write-string " sum=") (host-write-dec (aref (bfin-d cpu) 3))
    (host-write-string " div=") (host-write-dec (logand (aref (bfin-d cpu) 4) #xFFFF))
    (host-write-string " ones=") (host-write-dec (logand (aref (bfin-d cpu) 6) #xFFFF))
    (host-write-string " sp=") (host-write-hex (aref (bfin-preg cpu) 6) 4)
    (host-newline)))

#-ctil (main)
