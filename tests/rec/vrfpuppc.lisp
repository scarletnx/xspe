;;;; vrfpuppc.lisp - VR4300 FPU moves, loads, and stores recompiled onto PPC64 (FR=0, FR=1, CU1=0).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Translates real VR4300 blocks covering all 10 COP1 data-movement instructions (mfc1, dmfc1,
;;;; mtc1, dmtc1, mov.s, mov.d, lwc1, ldc1, swc1, sdc1) into big-endian PPC64 machine code under
;;;; FR=1 (vrmode=3), FR=0 (vrmode=2), and CU1=0 (vrmode=0), verifies every emitted PPC64 word
;;;; decodes in isa.ppc:ppu-decode, executes the emitted blocks on isa.ppc:ppu-run, and checks
;;;; bit-exact 64-bit GPR, 64-bit FPR (mips-fpd), and big-endian RDRAM parity against vr4300-step.

(in-package :rec)

(defun rec-links-p () nil)

(defun isa.ppc:hle-trap (cpu index)
  (declare (type isa.ppc::ppu cpu) (type u32 index) (ignore cpu index))
  nil)

(defun isa.ppc:lv2-syscall (cpu)
  (declare (type isa.ppc::ppu cpu) (ignore cpu))
  nil)

(defconstant +ppc-code-base+ #x00400000)
(defconstant +ppc-sp-base+   #x00500000)
(defconstant +ppc-ent-base+  #x00580000)
(defconstant +ppc-ctx-base+  #x00600000)
(defconstant +ppc-ret-pc+    #x00700000)
(defconstant +ppc-mem-base+  #x00800000)
(defconstant +vr-org+        #x1000)
(defconstant +vr-data+       #x4000)

(defmacro def-vr-prog (name &rest forms)
  (let ((ws (loop for f in forms collect (apply #'isa-encode 'isa.mips::vr4300 (car f) (cdr f)))))
    `(progn
       (declaim (type (simple-array u32 (,(length ws))) ,name))
       (defparameter ,name (make-array ,(length ws) :element-type '(unsigned-byte 32)
                                       :initial-contents ',ws)))))

(def-vr-prog *vr-fpu-all10*
  (isa.mips::dmtc1 :rt 1 :fs 2)
  (isa.mips::dmtc1 :rt 2 :fs 3)
  (isa.mips::dmfc1 :rt 10 :fs 2)
  (isa.mips::dmfc1 :rt 11 :fs 3)
  (isa.mips::dmtc1 :rt 3 :fs 4)
  (isa.mips::mtc1  :rt 4 :fs 4)
  (isa.mips::mtc1  :rt 5 :fs 5)
  (isa.mips::mfc1  :rt 12 :fs 4)
  (isa.mips::mfc1  :rt 13 :fs 5)
  (isa.mips::dmfc1 :rt 14 :fs 4)
  (isa.mips::dmfc1 :rt 15 :fs 5)
  (isa.mips::mov.s :fd 6 :fs 2)
  (isa.mips::mov.d :fd 7 :fs 3)
  (isa.mips::dmfc1 :rt 16 :fs 6)
  (isa.mips::dmfc1 :rt 17 :fs 7)
  (isa.mips::ldc1  :ft 8 :rs 29 :imm 0)
  (isa.mips::ldc1  :ft 9 :rs 29 :imm 8)
  (isa.mips::sdc1  :ft 8 :rs 29 :imm 64)
  (isa.mips::sdc1  :ft 9 :rs 29 :imm 72)
  (isa.mips::dmtc1 :rt 6 :fs 10)
  (isa.mips::dmtc1 :rt 7 :fs 11)
  (isa.mips::lwc1  :ft 10 :rs 29 :imm 16)
  (isa.mips::lwc1  :ft 11 :rs 29 :imm 20)
  (isa.mips::swc1  :ft 10 :rs 29 :imm 80)
  (isa.mips::swc1  :ft 11 :rs 29 :imm 84)
  (isa.mips::mfc1  :rt 0 :fs 4)
  (isa.mips::dmfc1 :rt 0 :fs 2))

(declaim (type isa.ppc::ppu *ppu*) (type isa.mips::mips *ref* *tmp*))
(defvar *ppu* (isa.ppc::make-ppu))
(defvar *ref* (isa.mips::make-mips))
(defvar *tmp* (isa.mips::make-mips))

(defun ppc-seed-state (cpu status)
  (declare (type isa.mips::mips cpu) (type u32 status))
  (isa.mips::vr4300-reset cpu)
  (isa.mips::mips-reset cpu (+ #x80000000 +vr-org+))
  (setf (aref (isa.mips::mips-cop0 cpu) 12) status)
  (dotimes (i 32)
    (setf (aref (isa.mips::mips-gpr cpu) i) 0
          (aref (isa.mips::mips-fpd cpu) i) (wrap 64 (+ #x1122334455667700 (* i #x0101010101010101)))))
  (setf (aref (isa.mips::mips-gpr cpu) 1)  #x1122334455667788
        (aref (isa.mips::mips-gpr cpu) 2)  #x99AABBCCDDEEFF01
        (aref (isa.mips::mips-gpr cpu) 3)  #xCAFEBABE12345678
        (aref (isa.mips::mips-gpr cpu) 4)  #xFFFFFFFF87654321
        (aref (isa.mips::mips-gpr cpu) 5)  #x0000000076543210
        (aref (isa.mips::mips-gpr cpu) 6)  #xAAAA5555BBBB6666
        (aref (isa.mips::mips-gpr cpu) 7)  #xCCCC7777DDDD8888
        (aref (isa.mips::mips-gpr cpu) 29) (wrap 64 (+ #xFFFFFFFF80000000 +vr-data+)))
  nil)

(defun ppc-run-fpu-case (label status)
  (declare (type string label) (type u32 status))
  (let* ((n (length *vr-fpu-all10*))
         (pc (+ #x80000000 +vr-org+))
         (mode (logior (bit-at status 26) (ash (bit-at status 29) 1)))
         (key (logior (wrap 32 pc) (ash mode 32)))
         (ok t))
    (declare (type u32 n pc mode) (type u64 key))
    ;; Load program into flat guest memory (for rec-fetch and reference vr4300-step)
    (dotimes (i n) (isa.mips::mips-bus-write32 (+ +vr-org+ (* 4 i)) (aref *vr-fpu-all10* i)))
    ;; Break stops the block right after the program
    (isa.mips::mips-bus-write32 (+ +vr-org+ (* 4 n)) #x42000018) ; eret (outside-p)
    ;; Seed guest RDRAM data for reference run
    (dotimes (i 32)
      (isa.mips::mips-bus-write32 (+ +vr-data+ (* 4 i)) (wrap 32 (+ #x80102030 (* i #x01030507)))))
    (ppc-seed-state *ref* status)
    (dotimes (i n) (isa.mips::vr4300-step *ref*))
    ;; Translate block on PPC64 in mode KEY
    (rec-reset)
    (let* ((nat0 *rec-native*) (fb0 *rec-fallback*)
           (slot (rec-translate-key pc key 1))
           (entry (aref *rec-entry* slot))
           (code-len (- *rec-pos* entry))
           (nat (- *rec-native* nat0))
           (fb (- *rec-fallback* fb0)))
      (declare (type u32 slot entry code-len) (type u64 nat0 fb0 nat fb))
      ;; Verify every emitted PPC64 instruction decodes cleanly
      (loop for off of-type u32 from entry below (+ entry code-len) by 4 do
        (let ((w (logior (ash (aref *rec-code* off) 24) (ash (aref *rec-code* (+ off 1)) 16)
                         (ash (aref *rec-code* (+ off 2)) 8) (aref *rec-code* (+ off 3)))))
          (declare (type u32 w))
          (when (< (isa.ppc::ppu-decode w) 0) (setq ok nil))))
      (unless (and (= nat n) (= fb 0)) (setq ok nil))
      ;; Copy emitted PPC64 code, guest context, and guest RDRAM into PPU address space
      (dotimes (i (+ entry code-len))
        (mem-write 8 (+ +ppc-code-base+ i) (aref *rec-code* i)))
      ;; Seed fresh guest context in PPU memory at +ppc-ctx-base+
      (progn
        (ppc-seed-state *tmp* status)
        (dotimes (g 32)
          (mem-write 64 (+ +ppc-ctx-base+ (slot-offset isa.mips::mips gpr) (* 8 g)) (aref (isa.mips::mips-gpr *tmp*) g))
          (mem-write 64 (+ +ppc-ctx-base+ (slot-offset isa.mips::mips fpd) (* 8 g)) (aref (isa.mips::mips-fpd *tmp*) g))
          (mem-write 32 (+ +ppc-ctx-base+ (slot-offset isa.mips::mips cop0) (* 4 g)) (aref (isa.mips::mips-cop0 *tmp*) g)))
        (mem-write 32 (+ +ppc-ctx-base+ (slot-offset isa.mips::mips pc)) pc)
        (mem-write 32 (+ +ppc-ctx-base+ (slot-offset isa.mips::mips npc)) (+ pc 4))
        (mem-write 32 (+ +ppc-ctx-base+ (slot-offset isa.mips::mips nnpc)) (+ pc 8))
        (rec-entries-init-all)
        (when (>= *rec-entries-off* 0)
          (dotimes (i 4096)
            (let ((v (aref *rec-entry-tab* i)))
              (declare (type u64 v))
              (when (/= v 0)
                (mem-write 64 (+ +ppc-ent-base+ (* 8 i)) v))))
          (mem-write 64 (+ +ppc-ctx-base+ (the u32 *rec-entries-off*)) +ppc-ent-base+)))
      ;; Seed fresh big-endian guest data at +ppc-mem-base+ + +vr-data+
      (dotimes (i 32)
        (mem-write 32 (+ +ppc-mem-base+ +vr-data+ (* 4 i)) (wrap 32 (+ #x80102030 (* i #x01030507)))))
      ;; Execute PPC64 block on isa.ppc:ppu-step
      (dotimes (r 32)
        (setf (aref (isa.ppc::ppu-gpr *ppu*) r) 0
              (aref (isa.ppc::ppu-fpr *ppu*) r) 0))
      (setf (isa.ppc::ppu-cr *ppu*) 0 (isa.ppc::ppu-xer *ppu*) 0 (isa.ppc::ppu-ctr *ppu*) 0
            (isa.ppc::ppu-exc *ppu*) 0
            (aref (isa.ppc::ppu-gpr *ppu*) 1) +ppc-sp-base+
            (aref (isa.ppc::ppu-gpr *ppu*) 3) +ppc-ctx-base+
            (aref (isa.ppc::ppu-gpr *ppu*) 4) +ppc-mem-base+
            (aref (isa.ppc::ppu-gpr *ppu*) 5) 0
            (isa.ppc::ppu-lr *ppu*) +ppc-ret-pc+
            (isa.ppc::ppu-pc *ppu*) (+ +ppc-code-base+ entry))
      (let ((steps 0))
        (declare (type u32 steps))
        (loop
          (when (or (= (isa.ppc::ppu-pc *ppu*) +ppc-ret-pc+) (/= (isa.ppc::ppu-exc *ppu*) 0) (>= steps 50000))
            (return))
          (isa.ppc::ppu-step *ppu*)
          (setq steps (+ steps 1))))
      (unless (and (= (isa.ppc::ppu-pc *ppu*) +ppc-ret-pc+) (= (isa.ppc::ppu-exc *ppu*) 0)
                   (= (aref (isa.ppc::ppu-gpr *ppu*) 3) n))
        (setq ok nil))
      ;; Compare all 32 GPRs, all 32 FPRs (mips-fpd), and all 32 data words bit-for-bit
      (dotimes (g 32)
        (let ((got-g (mem-read 64 (+ +ppc-ctx-base+ (slot-offset isa.mips::mips gpr) (* 8 g))))
              (want-g (aref (isa.mips::mips-gpr *ref*) g))
              (got-f (mem-read 64 (+ +ppc-ctx-base+ (slot-offset isa.mips::mips fpd) (* 8 g))))
              (want-f (aref (isa.mips::mips-fpd *ref*) g)))
          (unless (= got-g want-g)
            (setq ok nil)
            (host-write-string "  GPR ") (host-write-udec g) (host-write-string " got ")
            (host-write-hex got-g 16) (host-write-string " want ") (host-write-hex want-g 16) (host-newline))
          (unless (= got-f want-f)
            (setq ok nil)
            (host-write-string "  FPD ") (host-write-udec g) (host-write-string " got ")
            (host-write-hex got-f 16) (host-write-string " want ") (host-write-hex want-f 16) (host-newline))))
      (dotimes (i 32)
        (let ((got-m (mem-read 32 (+ +ppc-mem-base+ +vr-data+ (* 4 i))))
              (want-m (isa.mips::mips-bus-read32 (+ +vr-data+ (* 4 i)))))
          (unless (= got-m want-m)
            (setq ok nil)
            (host-write-string "  MEM ") (host-write-udec i) (host-write-string " got ")
            (host-write-hex got-m 8) (host-write-string " want ") (host-write-hex want-m 8) (host-newline))))
      (host-write-string label) (host-write-string ": ")
      (host-write-string (if ok "same" "DIFFER"))
      (host-write-string " (native ") (host-write-udec nat)
      (host-write-string ", fallback ") (host-write-udec fb) (host-write-string ")")
      (host-newline)
      ok)))

(defun ppc-check-cu1-off ()
  "Verify CU1=0 (vrmode=0 and vrmode=1) emits 0 native instructions for all 10 COP1 ops."
  (let ((n (length *vr-fpu-all10*)) (pc (+ #x80000000 +vr-org+)) (ok t))
    (declare (type u32 n pc))
    (dotimes (i n) (isa.mips::mips-bus-write32 (+ +vr-org+ (* 4 i)) (aref *vr-fpu-all10* i)))
    (isa.mips::mips-bus-write32 (+ +vr-org+ (* 4 n)) #x42000018)
    (dotimes (mode 2)
      (rec-reset)
      (let* ((nat0 *rec-native*) (fb0 *rec-fallback*)
             (key (logior (wrap 32 pc) (ash mode 32))))
        (declare (type u64 nat0 fb0 key))
        (rec-translate-key pc key 1)
        (let ((nat (- *rec-native* nat0)) (fb (- *rec-fallback* fb0)))
          (declare (type u64 nat fb))
          (unless (and (= nat 0) (= fb n)) (setq ok nil))
          (host-write-string (if (= mode 0) "PPC64 CU1=0 FR=0: " "PPC64 CU1=0 FR=1: "))
          (host-write-string (if (and (= nat 0) (= fb n)) "all fallback" "UNEXPECTED NATIVE"))
          (host-write-string " (native ") (host-write-udec nat)
          (host-write-string ", fallback ") (host-write-udec fb) (host-write-string ")")
          (host-newline))))
    ok))

(define-entry main "main" ()
  (let ((ok t))
    (unless (ppc-run-fpu-case "PPC64 all10 FR=1" #x24000000) (setq ok nil))
    (unless (ppc-run-fpu-case "PPC64 all10 FR=0" #x20000000) (setq ok nil))
    (unless (ppc-check-cu1-off) (setq ok nil))
    (if ok 0 1)))

#-ctil (main)
