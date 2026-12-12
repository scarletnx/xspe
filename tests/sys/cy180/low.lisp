;;;; low.lisp - CDC Cyber 180 evaluated and lowered to C: runs a segmented virtual-state program
;;;;            across Segments 0, 1, 2 and 15 exercising PVA addressing, 64-bit arithmetic,
;;;;            branching, SYSC console output, and Segment 15 MMIO.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cy180)

(defparameter *prog-halves*
  (coerce
   (cy180-assemble
    '((entp 1 10)                       ; X1 = 10
      (entp 2 0)                        ; X2 = 0 (sum)
      (entp 3 1)                        ; X3 = 1
      loop-sum
      (addx 2 1)                        ; X2 += X1
      (subx 1 3)                        ; X1 -= 1
      (bnz 1 loop-sum)                  ; loop -> X2 = 55
      (mkpva 1 11 1)                    ; A1 = Ring 11, Seg 1, Off 0
      (sxd 2 1 #x0010)                  ; Seg 1 [0x10] = 55
      (lxd 4 1 #x0010)                  ; X4 = 55
      (mkpva 1 11 2)                    ; A1 = Ring 11, Seg 2, Off 0 ("HELLO, CYBER 180!")
      (entp 1 0)                        ; X1 = 0 (NUL-terminated)
      (sysc 0 2)                        ; SYSC puts(A1)
      (mkpva 3 11 15)                   ; A3 = Ring 11, Seg 15 (Console MMIO)
      (entp 5 10)                       ; X5 = '\n' (10)
      (sbyt 5 3)                        ; emit '\n' via Seg 15 MMIO
      (halt))
    0)
   'vector))

(declaim (type (simple-array u16 (22)) *prog-halves*))

(defparameter *msg-bytes*
  (make-array 18 :element-type 'u8 :initial-contents
    '(72 69 76 76 79 44 32 67 89 66 69 82 32 49 56 48 33 0))) ; "HELLO, CYBER 180!\0"

(declaim (type (simple-array u8 (18)) *msg-bytes*))

(define-entry main "main" ()
  (cy180-power-on 1 11 0 0 0)           ; Run in User Ring 11 (mon=0)!
  (setq *con-host-echo* 0)
  ;; Load code into physical Seg 0 (0x00000) and string into physical Seg 2 (0x20000)
  (dotimes (i (length *prog-halves*))
    (let ((h (aref *prog-halves* i)))
      (declare (type u16 h))
      (cy180-phys-write8 (* i 2) (ldb (byte 8 8) h))
      (cy180-phys-write8 (+ (* i 2) 1) (ldb (byte 8 0) h))))
  (dotimes (i (length *msg-bytes*))
    (cy180-phys-write8 (+ #x20000 i) (aref *msg-bytes* i)))
  (let ((steps (cy180-run-sys 1000)))
    (declare (type u32 steps))
    (say 0 "steps " (udec steps)
         " exc " (udec (cy180-exc *cpu*))
         " x2 " (udec (aref (cy180-x *cpu*) 2))
         " x4 " (udec (aref (cy180-x *cpu*) 4))
         " seg1 " (udec (cy180-phys-read64 #x10010))
         " len " (udec *con-out-len*))
    (host-write-string "out ")
    (dotimes (i *con-out-len*) (host-write-char (aref *con-out* i)))))
