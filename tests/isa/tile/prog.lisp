;;;; prog.lisp - assembled Tilera TILE-Gx 64-bit VLIW program (evaluated and lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exercises:
;;;;   - 2-wide X-mode parallel bundles (including single-bundle swap)
;;;;   - 3-wide Y-mode parallel bundles (ALU || ALU || LD/ST)
;;;;   - Loop summing 1..10 = 55 in a single 2-issue bundle per iteration!
;;;;   - Call/return via JAL / JR lr computing v1dotpu SIMD dot product
;;;;   - Atomic FETCHADD on shared memory cell

(in-package :isa.tile)

(defconstant +org+ #x1000)
(defparameter *prog*
  (coerce
   (tile-assemble
    '(;; Bundle 0: r1 = 10, r2 = 0 (parallel X0 || X1)
      (x (addi 1 63 10) (addi 2 63 0))
      ;; Sum loop: 2 bundles per iteration (add + decrement, then bnez)
      loop-sum
      (x (add 2 2 1) (addi 1 1 -1))
      (x (nop) (bnez 1 loop-sum))
      ;; Parallel single-bundle swap: r3=77, r4=88 -> swap to r3=88, r4=77
      (x (addi 3 63 77) (addi 4 63 88))
      (x (tile-or 3 4 63) (tile-or 4 3 63))
      ;; 3-wide Y-mode bundle: r5 = #x2000; store r3 (88) at [#x2000] while computing r6 = r2 + r4 (55+77=132)
      (x (addli 5 63 #x2000) (nop))
      (y (add 6 2 4) (nop) (st 5 3))
      ;; Atomic fetchadd [#x2000] += 12 -> old=88 in r7, mem=100; load back via Y2 into r8
      (x (addi 9 63 12) (nop))
      (x (nop) (fetchadd 7 5 9))
      (y (nop) (nop) (ld 8 5))
      ;; Call SIMD helper via JAL / JR lr
      (x (nop) (jal simd-dot))
      (x (nop) (j done))
      simd-dot
      ;; r10 = 0x0102030401020304, r11 = 0x0101010102020202 -> v1dotpu = (1+2+3+4)*2 + (1+2+3+4)*1 = 30
      (x (addli 10 63 #x0102) (addli 11 63 #x0101))
      (x (shl16insli 10 10 #x0304) (shl16insli 11 11 #x0101))
      (x (shl16insli 10 10 #x0102) (shl16insli 11 11 #x0202))
      (x (shl16insli 10 10 #x0304) (shl16insli 11 11 #x0202))
      (x (v1dotpu 12 10 11) (jr 55))
      done
      (x (nop) (nop)))
    +org+)
   'vector))
(declaim (type (simple-array (unsigned-byte 64) (18)) *prog*))

(defvar *cpu* (make-tile))
(declaim (type tile *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (with-isa (tile-x0)
      (dotimes (i (length *prog*))
        (set-mem 64 (+ +org+ (ash i 3)) (aref *prog* i))))
    (setf (tile-pc cpu) +org+ (tile-exc cpu) 0)
    (let ((n (tile-run cpu (+ +org+ (ash (length *prog*) 3)) 1000)))
      (host-write-string "bundles ") (host-write-dec n)
      (host-write-string " exc ") (host-write-dec (tile-exc cpu))
      (host-newline))
    (host-write-string "sum=") (host-write-dec (tile-r-read cpu 2))
    (host-write-string " swap=") (host-write-dec (tile-r-read cpu 3))
    (host-write-string ":") (host-write-dec (tile-r-read cpu 4))
    (host-write-string " yadd=") (host-write-dec (tile-r-read cpu 6))
    (host-write-string " atomic=") (host-write-dec (tile-r-read cpu 7))
    (host-write-string "->") (host-write-dec (tile-r-read cpu 8))
    (host-write-string " dot=") (host-write-dec (tile-r-read cpu 12))
    (host-newline)))

#-ctil (main)
