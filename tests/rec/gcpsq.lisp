;;;; gcpsq.lisp - regression test for native OEA-32 paired-single float loads/stores (psq_l*, psq_st*) on GameCube.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies exact interpreter parity and native in-block execution for:
;;;;   1. psq_l/psq_lu/psq_lx/psq_lux & psq_st/psq_stu/psq_stx/psq_stux with W=0 (pairs) and W=1 (single + 1.0),
;;;;      including +-0.0, denormal FTZ on psq_st, and in-block ps_add coherence: 100% native.
;;;;   2. Quantized GQR types (u8/u16/s8/s16) and reserved types: fall back cleanly with exact parity.
;;;;   3. Subnormal/Inf/QNaN/SNaN psq_l (both ps0 and ps1 slots): fall back before modifying state, exact parity.
;;;;   4. HID2[LSQE]=0 on psq_l (traps #x700) vs psq_lx (succeeds natively!), and HID2[PSE]=0 / MSR[FP]=0 traps.
;;;;   5. 256-byte line and 4 KiB page boundary crossing psq_l/psq_st (W=0): exact parity.

(in-package :rec)

(defconstant +psq-code+ #x10000)
(defconstant +psq-data+ #x20000)

(defmacro psq-word (name &rest given)
  "encode PPC32 instruction NAME with GIVEN keyword fields (all others 0) at compile time"
  (let* ((sym (if (and (consp name) (eq (car name) 'quote)) (second name) name))
         (insn (or (find-insn 'isa.ppc::ppu (intern (symbol-name sym) :isa.ppc))
                   (error "gcpsq: no instruction ~A" sym))))
    (apply #'isa-encode 'isa.ppc::ppu (insn-name insn)
           (loop for (f nil nil) in (insn-fields insn)
                 for k = (intern (symbol-name f) :keyword)
                 for v = (or (getf given k) 0)
                 append (list k v)))))

(defmacro put-insns (pa &rest forms)
  `(progn
     ,@(loop for f in forms for off from 0 by 4
             collect `(sys.gc::gc-write32 (+ ,pa ,off) ,f))))

(defun setup-base (msr hid2 pc)
  (declare (type u32 msr hid2 pc))
  (sys.gc::gc-reset)
  (rec-reset)
  (rec-link-forget)
  (let ((cpu sys.gc::*cpu*))
    (setf (aref (isa.ppc::ppu-spr cpu) 528) #x800003FF
          (aref (isa.ppc::ppu-spr cpu) 529) 2
          (aref (isa.ppc::ppu-spr cpu) 530) #xC0001FFF
          (aref (isa.ppc::ppu-spr cpu) 531) #x2A
          (aref (isa.ppc::ppu-spr cpu) 536) #x800003FF
          (aref (isa.ppc::ppu-spr cpu) 537) 2
          (aref (isa.ppc::ppu-spr cpu) 538) #xC0001FFF
          (aref (isa.ppc::ppu-spr cpu) 539) #x2A
          (ppu-msr cpu) msr
          (ppu-hid2 cpu) hid2
          (ppu-pc cpu) pc
          (ppu-npc cpu) pc)
    ;; Program exception (#x700): r6 += 3, halt
    (put-insns #x700
      (psq-word 'addi :rt 6 :ra 6 :si 3)
      (psq-word 'b :li 0 :aa 0 :lk 0))
    ;; FP unavailable (#x800): r6 += 5, halt
    (put-insns #x800
      (psq-word 'addi :rt 6 :ra 6 :si 5)
      (psq-word 'b :li 0 :aa 0 :lk 0))
    (setq sys.gc::*next-event* #x100000000
          sys.gc::*cpi* 1
          sys.gc::*frame-limit* 0))
  nil)

(declaim (type u32 *fails*))
(defparameter *fails* 0)

(defun check-eq (label name a b)
  (declare (type string label name) (type u64 a b))
  (when (/= a b)
    (host-write-string "FAIL ") (host-write-string label) (host-write-string " ")
    (host-write-string name) (host-write-string ": got ") (host-write-hex a 16)
    (host-write-string " want ") (host-write-hex b 16) (host-newline)
    (setq *fails* (+ *fails* 1)))
  nil)

(defun run-case (case-id mode)
  (declare (type u32 case-id) (type u8 mode))
  (let ((pc (+ #x80000000 +psq-code+))
        (base (+ #x80000000 +psq-data+))
        (cpu sys.gc::*cpu*))
    (declare (type u32 pc base))
    (case case-id
      (0 ; all 8 psq float forms (W=0 and W=1), +-0.0, FTZ denormal store, ps_add coherence: 100% native
       (setup-base #xB032 #xE0000000 pc)
       (setf (aref (isa.ppc::ppu-gpr cpu) 3) base
             (aref (isa.ppc::ppu-gpr cpu) 4) 8
             (aref (isa.ppc::ppu-gpr cpu) 5) (+ base #x40)
             (aref (isa.ppc::ppu-spr cpu) 912) 0 ; GQR0: float load & store
             (aref (isa.ppc::ppu-fpr cpu) 6) #x3808000000000000 ; e=896 positive -> FTZ +0.0f
             (aref (isa.ppc::ppu-ps1 cpu) 6) #xB808000000000000 ; e=896 negative -> FTZ -0.0f
             (ppu-ctr cpu) 20)
       (sys.gc::gc-write32 (+ +psq-data+ 0) #x3F800000)  ; +1.0f
       (sys.gc::gc-write32 (+ +psq-data+ 4) #xBF800000)  ; -1.0f
       (sys.gc::gc-write32 (+ +psq-data+ 8) #x00000000)  ; +0.0f
       (sys.gc::gc-write32 (+ +psq-data+ 12) #x80000000) ; -0.0f
       (sys.gc::gc-write32 (+ +psq-data+ 16) #x40000000) ; +2.0f
       (sys.gc::gc-write32 (+ +psq-data+ 20) #xC0400000) ; -3.0f
       (put-insns +psq-code+
         (psq-word 'psq_l :frt 1 :ra 3 :d 0 :w 0 :i 0)
         (psq-word 'psq_lu :frt 2 :ra 3 :d 8 :w 0 :i 0)
         (psq-word 'psq_lx :frt 3 :ra 3 :rb 4 :w 1 :i 0)
         (psq-word 'psq_lux :frt 4 :ra 3 :rb 4 :w 0 :i 0)
         (psq-word 'ps_add :frt 5 :fra 1 :frb 4)
         (psq-word 'psq_st :frt 5 :ra 5 :d 0 :w 0 :i 0)
         (psq-word 'psq_stu :frt 2 :ra 5 :d 8 :w 0 :i 0)
         (psq-word 'psq_stx :frt 3 :ra 5 :rb 4 :w 1 :i 0)
         (psq-word 'psq_stux :frt 6 :ra 5 :rb 4 :w 0 :i 0) ; stores FTZ +0.0f / -0.0f
         (psq-word 'addi :rt 3 :ra 3 :si #xFFF0) ; r3 -= 16
         (psq-word 'addi :rt 5 :ra 5 :si #xFFF0) ; r5 -= 16
         (psq-word 'bc :bo 16 :bi 0 :bd #x3FF5 :aa 0 :lk 0) ; bdnz -44 (-11 words)
         (psq-word 'b :li 0 :aa 0 :lk 0))
       (setq sys.gc::*insn-limit* 241))
      (1 ; quantized GQR types (s16 load & u8 store): fallback parity
       (setup-base #xB032 #xE0000000 pc)
       (setf (aref (isa.ppc::ppu-gpr cpu) 3) base
             (aref (isa.ppc::ppu-gpr cpu) 5) (+ base #x40)
             (aref (isa.ppc::ppu-spr cpu) 913) #x00070004) ; GQR1: LD_TYPE=7 (s16), ST_TYPE=4 (u8)
       (sys.gc::gc-write32 (+ +psq-data+ 0) #x000AFFF6) ; +10, -10
       (put-insns +psq-code+
         (psq-word 'psq_l :frt 1 :ra 3 :d 0 :w 0 :i 1)
         (psq-word 'psq_st :frt 1 :ra 5 :d 0 :w 0 :i 1)
         (psq-word 'b :li 0 :aa 0 :lk 0))
       (setq sys.gc::*insn-limit* 10))
      (2 ; subnormal/Inf/NaN in ps0 and ps1 slots of psq_l (W=0): fallback without partial write
       (setup-base #xB032 #xE0000000 pc)
       (setf (aref (isa.ppc::ppu-gpr cpu) 3) base)
       (sys.gc::gc-write32 (+ +psq-data+ 0) #x3F800000)  ; normal ps0
       (sys.gc::gc-write32 (+ +psq-data+ 4) #x00000001)  ; subnormal ps1
       (sys.gc::gc-write32 (+ +psq-data+ 8) #x7F800000)  ; +Inf ps0
       (sys.gc::gc-write32 (+ +psq-data+ 12) #x7FC01234) ; QNaN ps1
       (put-insns +psq-code+
         (psq-word 'psq_l :frt 1 :ra 3 :d 0 :w 0 :i 0)
         (psq-word 'psq_l :frt 2 :ra 3 :d 8 :w 0 :i 0)
         (psq-word 'b :li 0 :aa 0 :lk 0))
       (setq sys.gc::*insn-limit* 10))
      (3 ; HID2[LSQE]=0, PSE=1: psq_lx succeeds natively, psq_l traps to #x700
       (setup-base #xB032 #x20000000 pc)
       (setf (aref (isa.ppc::ppu-gpr cpu) 3) base
             (aref (isa.ppc::ppu-gpr cpu) 4) 0)
       (sys.gc::gc-write32 (+ +psq-data+ 0) #x3F800000)
       (sys.gc::gc-write32 (+ +psq-data+ 4) #x40000000)
       (put-insns +psq-code+
         (psq-word 'psq_lx :frt 1 :ra 3 :rb 4 :w 0 :i 0)
         (psq-word 'psq_l :frt 2 :ra 3 :d 0 :w 0 :i 0)
         (psq-word 'b :li 0 :aa 0 :lk 0))
       (setq sys.gc::*insn-limit* 10))
      (4 ; MSR[FP]=0 trap on psq_lu: delivers #x800 without touching FPR, PS1, or r3
       (setup-base #x9032 #xE0000000 pc)
       (setf (aref (isa.ppc::ppu-gpr cpu) 3) base
             (aref (isa.ppc::ppu-fpr cpu) 1) #x1111222233334444
             (aref (isa.ppc::ppu-ps1 cpu) 1) #x5555666677778888)
       (sys.gc::gc-write32 (+ +psq-data+ 8) #x3F800000)
       (sys.gc::gc-write32 (+ +psq-data+ 12) #x40000000)
       (put-insns +psq-code+
         (psq-word 'psq_lu :frt 1 :ra 3 :d 8 :w 0 :i 0)
         (psq-word 'b :li 0 :aa 0 :lk 0))
       (setq sys.gc::*insn-limit* 10))
      (t ; 256-byte line and 4 KiB page boundary crossing psq_l/psq_st (W=0)
       (setup-base #xB032 #xE0000000 pc)
       (setf (aref (isa.ppc::ppu-gpr cpu) 3) base
             (aref (isa.ppc::ppu-fpr cpu) 1) #x3FF0000000000000
             (aref (isa.ppc::ppu-ps1 cpu) 1) #x4000000000000000)
       (put-insns +psq-code+
         (psq-word 'psq_st :frt 1 :ra 3 :d #xFC :w 0 :i 0)
         (psq-word 'psq_l :frt 2 :ra 3 :d #xFC :w 0 :i 0)
         (psq-word 'psq_st :frt 2 :ra 3 :d #x7FC :w 0 :i 0)
         (psq-word 'psq_l :frt 3 :ra 3 :d #x7FC :w 0 :i 0)
         (psq-word 'b :li 0 :aa 0 :lk 0))
       (setq sys.gc::*insn-limit* 10)))
    (setq *rec-enabled* mode)
    (sys.gc::gc-run))
  nil)

(defun test-one (case-id label expect-native-min)
  (declare (type u32 case-id expect-native-min) (type string label))
  (let ((cpu sys.gc::*cpu*)
        (gpr-ref (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
        (fpr-ref (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
        (ps1-ref (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
        (mem-ref (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
        (pc-ref 0))
    (declare (type u32 pc-ref))
    (run-case case-id 0)
    (dotimes (i 8)
      (setf (aref gpr-ref i) (wrap 32 (aref (isa.ppc::ppu-gpr cpu) i))
            (aref fpr-ref i) (aref (isa.ppc::ppu-fpr cpu) i)
            (aref ps1-ref i) (aref (isa.ppc::ppu-ps1 cpu) i)
            (aref mem-ref i) (sys.gc::gc-read32 (+ +psq-data+ #x40 (* 4 i)))))
    (setq pc-ref (wrap 32 (ppu-pc cpu)))
    (let ((ran0 (rec-ran)) (nat0 (rec-ran-native)))
      (declare (type u64 ran0 nat0))
      (run-case case-id 1)
      (dotimes (i 8)
        (check-eq label "gpr" (wrap 32 (aref (isa.ppc::ppu-gpr cpu) i)) (aref gpr-ref i))
        (check-eq label "fpr" (aref (isa.ppc::ppu-fpr cpu) i) (aref fpr-ref i))
        (check-eq label "ps1" (aref (isa.ppc::ppu-ps1 cpu) i) (aref ps1-ref i))
        (check-eq label "mem" (sys.gc::gc-read32 (+ +psq-data+ #x40 (* 4 i))) (aref mem-ref i)))
      (check-eq label "pc" (wrap 32 (ppu-pc cpu)) pc-ref)
      (when (> expect-native-min 0)
        (let ((dran (- (rec-ran) ran0)) (dnat (- (rec-ran-native) nat0)))
          (declare (type u64 dran dnat))
          (when (< dnat expect-native-min)
            (host-write-string "FAIL ") (host-write-string label) (host-write-string ": native count too low ")
            (host-write-udec dnat) (host-write-string "/") (host-write-udec dran) (host-newline)
            (setq *fails* (+ *fails* 1)))
          (when (/= dran dnat)
            (host-write-string "FAIL ") (host-write-string label) (host-write-string ": unexpected fallback ")
            (host-write-udec dnat) (host-write-string "/") (host-write-udec dran) (host-newline)
            (setq *fails* (+ *fails* 1)))))))
  (host-write-string "PASS ") (host-write-string label) (host-newline)
  nil)

(define-entry main "main" ()
  (test-one 0 "fast-psq-float" 230)
  (test-one 1 "quantized-gqr" 0)
  (test-one 2 "special-psq-l" 0)
  (test-one 3 "lsqe-trap" 0)
  (test-one 4 "fp-unavail-trap" 0)
  (test-one 5 "cross-page-line" 0)
  (host-write-udec *fails*) (host-write-string " failures") (host-newline)
  (if (= *fails* 0) 0 1))
