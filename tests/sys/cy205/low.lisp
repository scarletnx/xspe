;;;; low.lisp - CDC Cyber 205 evaluated and lowered to C: runs a scalar + control-vector
;;;;            memory-to-memory vector program (VCMP, masked VADD, VCOMP, VSUM) and prints
;;;;            "HELLO, CYBER 205!\n" via EXJ 2 and Station Processor Channel MMIO.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cy205)

(defparameter *prog-parcels*
  (coerce
   (cy200-assemble
    '((ent 1 4)                         ; R1 = vector length 4
      (ent 2 1) (enthi 2 #x0000)        ; R2 = bit base A = 0x10000 (byte 0x2000)
      (ent 3 1) (enthi 3 #x0800)        ; R3 = bit base B = 0x10800 (byte 0x2100)
      (ent 4 1) (enthi 4 #x1000)        ; R4 = bit base C = 0x11000 (byte 0x2200)
      (ent 5 1) (enthi 5 #x1800)        ; R5 = bit base Z = 0x11800 (byte 0x2300)
      (ent 6 1) (enthi 6 #x2800)        ; R6 = bit base D = 0x12800 (byte 0x2500)
      (mkdesc 1 2 10)                   ; R10 = desc(4, A)
      (mkdesc 1 3 11)                   ; R11 = desc(4, B)
      (mkdesc 1 4 12)                   ; R12 = desc(4, C)
      (mkdesc 1 5 13)                   ; R13 = desc(4, Z)
      (mkdesc 1 6 14)                   ; R14 = desc(4, D)
      ;; Z[i] = (A[i] > B[i])
      (vcmp #x80 0 10 0 11 0 13)
      ;; Masked VADD: C[i] = A[i] + B[i] where Z[i] == 1
      (vadd 2 0 10 0 11 13 12)
      ;; Compress active A[i] into D, count -> R21
      (vcomp 0 0 10 21 0 13 14)
      ;; Sum C -> R20
      (vsum 0 0 12 0 0 0 20)
      ;; Print "HELLO, CYBER 205!" at byte 0x2400 (bit 0x12000) via EXJ 2
      (ent 1 1) (enthi 1 #x2000)
      (exj 2 0 0)
      ;; Emit '\n' directly through Station Processor Channel MMIO (bit 0x780000)
      (ent 7 #x0078) (enthi 7 #x0000)
      (ent 8 10)
      (stb 7 0 8)
      (halt))
    0)
   'vector))

(declaim (type (simple-array u32 (32)) *prog-parcels*))

(defparameter *msg-bytes*
  (make-array 18 :element-type 'u8 :initial-contents
    '(72 69 76 76 79 44 32 67 89 66 69 82 32 50 48 53 33 0))) ; "HELLO, CYBER 205!\0"

(declaim (type (simple-array u8 (18)) *msg-bytes*))

(define-entry main "main" ()
  (cy205-power-on 1 0 1)
  (setq *con-host-echo* 0)
  (dotimes (i (length *prog-parcels*))
    (isa.cy200::cy200-vmem-write32 *cpu* (* i 4) (aref *prog-parcels* i)))
  ;; A = [10, 50, 20, 80], B = [30, 10, 40, 20], C = [1, 1, 1, 1]
  ;; Z = [0, 1, 0, 1] -> C = [1, 60, 1, 100], vsum(C) = 162, compressed D = [50, 80], count = 2!
  (cy205-set-phys-word (+ #x400 0) 10)
  (cy205-set-phys-word (+ #x400 1) 50)
  (cy205-set-phys-word (+ #x400 2) 20)
  (cy205-set-phys-word (+ #x400 3) 80)
  (cy205-set-phys-word (+ #x420 0) 30)
  (cy205-set-phys-word (+ #x420 1) 10)
  (cy205-set-phys-word (+ #x420 2) 40)
  (cy205-set-phys-word (+ #x420 3) 20)
  (dotimes (i 4) (cy205-set-phys-word (+ #x440 i) 1))
  (dotimes (i (length *msg-bytes*))
    (isa.cy200::cy200-vmem-write8 *cpu* (+ #x2400 i) (aref *msg-bytes* i)))
  (let ((steps (cy205-run-sys 1000)))
    (declare (type u32 steps))
    (say 0 "steps " (udec steps)
         " exc " (udec (cy200-exc *cpu*))
         " vsum " (udec (aref (cy200-r *cpu*) 20))
         " comp " (udec (aref (cy200-r *cpu*) 21))
         " d0 " (udec (cy205-phys-word #x4A0))
         " d1 " (udec (cy205-phys-word #x4A1))
         " len " (udec *con-out-len*))
    (host-write-string "out ")
    (dotimes (i *con-out-len*) (host-write-char (aref *con-out* i)))))
