;;;; eevu0st.lisp - Deterministic PS2 EE parity and native-translation test for R5900 VU0 DMEM stores
;;;; (VSQI, VSQD, VISWR.X, VISWR.Y, VISWR.Z, VISWR.W).
;;;; Verifies that all six VU0 DMEM stores translate natively (0 block fallbacks, 0 interpreter calls on
;;;; VU0 DMEM [0x11004000..0x11004FFF]) across full/partial dest masks, vi0, vf0, wrap boundaries, and
;;;; delay slots, and trap cleanly to the interpreter on VU1 register-window accesses (bit 10 set)
;;;; without corrupting VU0 DMEM or prematurely committing vi.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defconstant +vu0st-org+ #x00900000)
(defconstant +vu0st-steps+ 2000)

(defmacro def-vu0st-prog (name len-name &rest forms)
  (let* ((ws (loop for f in forms
                   collect (apply #'isa-encode 'isa.mips::r5900 (car f) (cdr f))))
         (padded (append ws (make-list (- 48 (length ws)) :initial-element 0))))
    `(progn
       (defconstant ,len-name ,(length ws))
       (declaim (type (simple-array u32 (48)) ,name))
       (defparameter ,name (make-array 48 :element-type '(unsigned-byte 32)
                                       :initial-contents ',padded)))))

;; Program 1: Native VU0 DMEM store loop exercising all 6 instructions with vi < 0x400:
;;   - VSQI full (.xyzw), partial (.xz), vi0/vf0 (.y), dest=0 (no-store increment), wrap boundary 0x3FF -> 0x400
;;   - VSQD full (.xyzw), partial (.yw), vi0 (quadword 0, vi0 stays 0), boundary 0x400 -> 0x3FF (bit 10 clear)
;;   - VISWR.X, VISWR.Y, VISWR.Z, VISWR.W (normal vi, is=0, it=0)
;;   - VSQI in a taken branch delay slot and VISWR.W in a not-taken branch delay slot
;; Zero interpreter calls and zero translation fallbacks expected.
(def-vu0st-prog *prog-vu0-dmem* +prog-vu0-dmem-len+
  (isa.mips::vsqi    :dest 15 :fs 2 :it 1)    ; DMEM[vi1++] <- vf2.xyzw
  (isa.mips::vsqi    :dest 10 :fs 3 :it 1)    ; DMEM[vi1++] <- vf3.xz (y, w preserved)
  (isa.mips::vsqi    :dest 4  :fs 0 :it 0)    ; DMEM[0].y <- vf0.y (0.0); vi0 stays 0
  (isa.mips::vsqi    :dest 0  :fs 2 :it 1)    ; no lanes written; vi1++
  (isa.mips::vsqd    :dest 15 :fs 4 :it 2)    ; DMEM[--vi2] <- vf4.xyzw
  (isa.mips::vsqd    :dest 5  :fs 5 :it 2)    ; DMEM[--vi2] <- vf5.yw (x, z preserved)
  (isa.mips::vsqd    :dest 15 :fs 6 :it 0)    ; DMEM[0] <- vf6.xyzw; vi0 stays 0
  (isa.mips::vsqi    :dest 15 :fs 7 :it 3)    ; vi3=0x3FF -> native DMEM[0xFF], vi3=0x400
  (isa.mips::vsqd    :dest 15 :fs 8 :it 3)    ; vi3=0x400 -> q=0x3FF (bit 10 clear) -> native DMEM[0xFF], vi3=0x3FF
  (isa.mips::viswr.x :it 6 :is 4)             ; DMEM[vi4].x <- vi6
  (isa.mips::viswr.y :it 7 :is 4)             ; DMEM[vi4].y <- vi7
  (isa.mips::viswr.z :it 8 :is 4)             ; DMEM[vi4].z <- vi8
  (isa.mips::viswr.w :it 9 :is 4)             ; DMEM[vi4].w <- vi9
  (isa.mips::viswr.x :it 0 :is 5)             ; DMEM[vi5].x <- 0 (vi0)
  (isa.mips::viswr.y :it 6 :is 0)             ; DMEM[0].y <- vi6 (is=vi0)
  (isa.mips::beq     :rs 0 :rt 0 :offset 2)   ; taken branch with VSQI in delay slot
  (isa.mips::vsqi    :dest 15 :fs 9 :it 5)    ; delay slot: DMEM[vi5++] <- vf9.xyzw
  (isa.mips::addiu   :rt 15 :rs 15 :imm 99)   ; skipped
  (isa.mips::bne     :rs 0 :rt 0 :offset 2)   ; not-taken branch with VISWR.W in delay slot
  (isa.mips::viswr.w :it 7 :is 5)             ; delay slot: DMEM[vi5].w <- vi7
  (isa.mips::addiu   :rt 14 :rs 14 :imm #xFFFF)
  (isa.mips::bne     :rs 14 :rt 0 :offset #xFFEA)
  (isa.mips::sll     :rd 0 :rt 0 :sa 0)
  (isa.mips::beq     :rs 0 :rt 0 :offset #xFFFF)
  (isa.mips::sll     :rd 0 :rt 0 :sa 0))

;; Program 2: VU1 register-window trap path (bit 10 set in quadword index) for all 6 instructions:
;;   - VSQI at vi1 = 0x401 (writes VU1 vf1, increments vi1 to 0x402)
;;   - VSQD at vi2 = 0x403 (decrements vi2 to 0x402, writes VU1 vf2)
;;   - VSQD at vi3 = 0x000 (underflows to 0xFFFF -> bit 10 set -> VU1 window reg 63)
;;   - VISWR.X/Y/Z/W at vi4 = 0x405 (writes VU1 vf5 lanes x/y/z/w)
;;   - VSQI at vi5 = 0x406 in a taken branch delay slot (delay-slot trap fallback)
;; Zero translation fallbacks expected; runtime interpreter calls come strictly from the 8 window traps.
(def-vu0st-prog *prog-vu0-window* +prog-vu0-window-len+
  (isa.mips::vsqi    :dest 15 :fs 2 :it 1)    ; trap 1: VU1 vf1 <- vf2, vi1 <- 0x402
  (isa.mips::vsqd    :dest 15 :fs 3 :it 2)    ; trap 2: vi2 <- 0x402, VU1 vf2 <- vf3
  (isa.mips::vsqd    :dest 15 :fs 4 :it 3)    ; trap 3: vi3 <- 0xFFFF (bit 10 set), VU1 window 63
  (isa.mips::viswr.x :it 6 :is 4)             ; trap 4: VU1 vf5.x <- vi6
  (isa.mips::viswr.y :it 7 :is 4)             ; trap 5: VU1 vf5.y <- vi7
  (isa.mips::viswr.z :it 8 :is 4)             ; trap 6: VU1 vf5.z <- vi8
  (isa.mips::viswr.w :it 9 :is 4)             ; trap 7: VU1 vf5.w <- vi9
  (isa.mips::beq     :rs 0 :rt 0 :offset 2)   ; taken branch with trapping VSQI in delay slot
  (isa.mips::vsqi    :dest 15 :fs 5 :it 5)    ; trap 8: delay slot VU1 vf6 <- vf5, vi5 <- 0x407
  (isa.mips::addiu   :rt 15 :rs 15 :imm 99)   ; skipped
  (isa.mips::addiu   :rt 15 :rs 15 :imm 1)    ; executed after branch target
  (isa.mips::beq     :rs 0 :rt 0 :offset #xFFFF)
  (isa.mips::sll     :rd 0 :rt 0 :sa 0))

(declaim (type u32 *vu0st-fails*))
(defparameter *vu0st-fails* 0)

(defun vu0st-mix (h v)
  (declare (type u64 h v))
  (wrap 64 (* (logxor h v) #x100000001B3)))

(defun vu0st-reset (mode)
  (declare (type u32 mode))
  (let ((c sys.ps2::*ee*)
        (g (isa.mips::mips-gpr sys.ps2::*ee*))
        (vlo (isa.mips::mips-vflo sys.ps2::*ee*))
        (vhi (isa.mips::mips-vfhi sys.ps2::*ee*))
        (c2 (isa.mips::mips-cop2c sys.ps2::*ee*)))
    (dotimes (i 32)
      (setf (aref g i) 0
            (aref vlo i) (if (= i 0) 0 (wrap 64 (* (+ i 1) #x0102030405060708)))
            (aref vhi i) (if (= i 0) #x3F80000000000000 (wrap 64 (* (+ i 17) #x1112131415161718)))
            (aref c2 i) 0
            (aref (isa.vu:vu-vf sys.ps2::*vu1*) i) (if (= i 0) #x3F800000000000000000000000000000 0)))
    (dotimes (i 16)
      (setf (aref (isa.vu:vu-vi sys.ps2::*vu1*) i) 0))
    (setf (isa.mips::mips-vacc c) 0
          (isa.mips::mips-pc c) +vu0st-org+
          (isa.mips::mips-npc c) (wrap 32 (+ +vu0st-org+ 4))
          (isa.mips::mips-nnpc c) (wrap 32 (+ +vu0st-org+ 8))
          (isa.mips::mips-bd c) 0
          (isa.mips::mips-jmp c) 0
          (isa.mips::mips-exc c) 0
          (isa.mips::mips-retired c) 0)
    (setq sys.ps2::*ee-cycles* 0
          sys.ps2::*ee-retired-mark* 0
          sys.ps2::*ee-insns* 0)
    (if (= mode 1)
        (setf (aref c2 1) #x0002
              (aref c2 2) #x0080
              (aref c2 3) #x03FF
              (aref c2 4) #x0020
              (aref c2 5) #x0040
              (aref c2 6) #x1111
              (aref c2 7) #x2222
              (aref c2 8) #x3333
              (aref c2 9) #x4444
              (aref g 14) 16)
        (setf (aref c2 1) #x0401
              (aref c2 2) #x0403
              (aref c2 3) #x0000
              (aref c2 4) #x0405
              (aref c2 5) #x0406
              (aref c2 6) #x5555
              (aref c2 7) #x6666
              (aref c2 8) #x7777
              (aref c2 9) #x8888)))
  ;; Seed all 4 KiB (1024 words) of VU0 DMEM so partial-mask preservation and trap atomicity are verified
  (dotimes (i 1024)
    (mem-write 32 (+ #x11004000 (* i 4)) (wrap 32 (* (+ i 5) #x9E3779B9)) :le))
  (rec-reset)
  (rec-link-forget)
  nil)

(defun vu0st-load (arr n)
  (declare (type (simple-array u32 (48)) arr) (type u32 n))
  (dotimes (i n)
    (sys.ps2::ram-write32 (+ +vu0st-org+ (* i 4)) (aref arr i)))
  nil)

(defun vu0st-hash ()
  (let ((h #xCBF29CE484222325)
        (c sys.ps2::*ee*))
    (declare (type u64 h))
    (dotimes (i 32)
      (setq h (vu0st-mix h (aref (isa.mips::mips-gpr c) i))
            h (vu0st-mix h (aref (isa.mips::mips-vflo c) i))
            h (vu0st-mix h (aref (isa.mips::mips-vfhi c) i))
            h (vu0st-mix h (aref (isa.mips::mips-cop2c c) i))))
    (dotimes (i 32)
      (let ((v (aref (isa.vu:vu-vf sys.ps2::*vu1*) i)))
        (declare (type u128 v))
        (setq h (vu0st-mix h (ldb (byte 64 0) v))
              h (vu0st-mix h (ldb (byte 64 64) v)))))
    (dotimes (i 16)
      (setq h (vu0st-mix h (aref (isa.vu:vu-vi sys.ps2::*vu1*) i))))
    (dotimes (i 1024)
      (setq h (vu0st-mix h (mem-read 32 (+ #x11004000 (* i 4)) :le))))
    (setq h (vu0st-mix h (isa.mips::mips-pc c))
          h (vu0st-mix h (isa.mips::mips-exc c))
          h (vu0st-mix h (isa.mips::mips-retired c)))
    h))

(defun vu0st-check-native (label word)
  (declare (type string label) (type u32 word))
  (rec-reset)
  (rec-block-begin +vu0st-org+)
  (unless (rec-native word nil)
    (setq *vu0st-fails* (+ *vu0st-fails* 1))
    (host-write-string "FAIL ") (host-write-string label)
    (host-write-string " not native") (host-newline))
  nil)

(defun vu0st-run (label arr n mode max-fb max-calls)
  (declare (type string label) (type (simple-array u32 (48)) arr) (type u32 n mode max-fb max-calls))
  (let ((h-i 0) (h-r 0) (fb 0) (calls 0))
    (declare (type u64 h-i h-r fb calls))
    (vu0st-reset mode)
    (vu0st-load arr n)
    (setq *rec-enabled* 0)
    (sys.ps2::cpu-steps sys.ps2::*ee* +vu0st-steps+)
    (setq h-i (vu0st-hash))
    (vu0st-reset mode)
    (vu0st-load arr n)
    (let ((fb0 *rec-fallback*) (c0 *rec-calls-run*))
      (declare (type u64 fb0 c0))
      (setq *rec-enabled* 1)
      (sys.ps2::cpu-steps sys.ps2::*ee* +vu0st-steps+)
      (setq fb (- *rec-fallback* fb0)
            calls (- *rec-calls-run* c0)
            h-r (vu0st-hash)))
    (host-write-string label)
    (host-write-string ": hash ") (host-write-hex h-r 16)
    (host-write-string ", fallbacks ") (host-write-udec fb)
    (host-write-string ", interpreter calls ") (host-write-udec calls)
    (if (and (= h-i h-r) (<= fb max-fb) (<= calls max-calls))
        (host-write-string " PASS")
        (progn
          (setq *vu0st-fails* (+ *vu0st-fails* 1))
          (host-write-string " FAIL (interp ") (host-write-hex h-i 16)
          (host-write-string ", max-fb ") (host-write-udec max-fb)
          (host-write-string ", max-calls ") (host-write-udec max-calls)
          (host-write-string ")")))
    (host-newline))
  nil)

(define-entry main "main" ()
  (vu0st-check-native "vsqi.xyzw" #.(isa-encode 'isa.mips::r5900 'isa.mips::vsqi :dest 15 :fs 2 :it 1))
  (vu0st-check-native "vsqi.xz"   #.(isa-encode 'isa.mips::r5900 'isa.mips::vsqi :dest 10 :fs 3 :it 1))
  (vu0st-check-native "vsqi.vi0"  #.(isa-encode 'isa.mips::r5900 'isa.mips::vsqi :dest 4  :fs 0 :it 0))
  (vu0st-check-native "vsqd.xyzw" #.(isa-encode 'isa.mips::r5900 'isa.mips::vsqd :dest 15 :fs 4 :it 2))
  (vu0st-check-native "vsqd.yw"   #.(isa-encode 'isa.mips::r5900 'isa.mips::vsqd :dest 5  :fs 5 :it 2))
  (vu0st-check-native "vsqd.vi0"  #.(isa-encode 'isa.mips::r5900 'isa.mips::vsqd :dest 15 :fs 6 :it 0))
  (vu0st-check-native "viswr.x"   #.(isa-encode 'isa.mips::r5900 'isa.mips::viswr.x :it 6 :is 4))
  (vu0st-check-native "viswr.y"   #.(isa-encode 'isa.mips::r5900 'isa.mips::viswr.y :it 7 :is 4))
  (vu0st-check-native "viswr.z"   #.(isa-encode 'isa.mips::r5900 'isa.mips::viswr.z :it 8 :is 4))
  (vu0st-check-native "viswr.w"   #.(isa-encode 'isa.mips::r5900 'isa.mips::viswr.w :it 9 :is 4))
  (vu0st-run "vu0-stores-dmem"   *prog-vu0-dmem*   +prog-vu0-dmem-len+   1 0 0)
  (vu0st-run "vu0-stores-window" *prog-vu0-window* +prog-vu0-window-len+ 2 0 8)
  (host-write-string "fails ") (host-write-udec *vu0st-fails*) (host-newline)
  (if (= *vu0st-fails* 0) 0 1))

#-ctil (main)
