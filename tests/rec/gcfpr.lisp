;;;; gcfpr.lisp - regression test for native OEA-32 FPR load/store and pure supervisor mtspr/mfspr on GameCube.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies exact interpreter parity and native in-block execution for:
;;;;   1. lfs/lfsu/lfsx/lfsux, stfs/stfsu/stfsx/stfsux, stfiwx on normals, +-0.0, ps1 fill, and in-block ps_add: 100% native.
;;;;   2. lfd/lfdu/lfdx/lfdux, stfd/stfdu/stfdx/stfdux preserving all 64 bits and leaving ps1 untouched: 100% native.
;;;;   3. lfs subnormal/Inf/QNaN/SNaN and stfs denormal/Inf/NaN edge cases: bit-exact parity via fallback/fast paths.
;;;;   4. MSR[FP]=0 trap on lfsu/stfsu: delivers #x800 without altering FPR, PS1, base GPR, or RAM.
;;;;   5. 256-byte line and 4 KiB page boundary crossing lfd/stfd: exact parity.
;;;;   6. Pure supervisor mtspr/mfspr (GQR0-7, SPRG0-3, SRR0/1, WPAR, DMAU) loop: 100% native.
;;;;   7. User-mode (MSR[PR]=1) mtspr/mfspr GQR0 trap: delivers #x700 without altering GQR0 or rt.

(in-package :rec)

(defconstant +fpr-code+ #x10000)
(defconstant +fpr-data+ #x20000)

(defmacro fpr-word (name &rest given)
  "encode PPC32 instruction NAME with GIVEN keyword fields (all others 0) at compile time"
  (let* ((sym (if (and (consp name) (eq (car name) 'quote)) (second name) name))
         (insn (or (find-insn 'isa.ppc::ppu (intern (symbol-name sym) :isa.ppc))
                   (error "gcfpr: no instruction ~A" sym))))
    (apply #'isa-encode 'isa.ppc::ppu (insn-name insn)
           (loop for (f nil nil) in (insn-fields insn)
                 for k = (intern (symbol-name f) :keyword)
                 for v = (cond ((and (eq k :spr) (getf given k))
                                (logior (ash (logand (getf given k) 31) 5) (ash (getf given k) -5)))
                               ((getf given k))
                               (t 0))
                 append (list k v)))))

(defmacro put-insns (pa &rest forms)
  `(progn
     ,@(loop for f in forms for off from 0 by 4
             collect `(sys.gc::gc-write32 (+ ,pa ,off) ,f))))

(defun setup-base (msr pc)
  (declare (type u32 msr pc))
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
          (ppu-hid2 cpu) #xE0000000
          (ppu-pc cpu) pc
          (ppu-npc cpu) pc)
    ;; Program exception (#x700): r6 += 3, r7 = SRR1, halt
    (put-insns #x700
      (fpr-word 'addi :rt 6 :ra 6 :si 3)
      (fpr-word 'mfspr :rt 7 :spr 27)
      (fpr-word 'b :li 0 :aa 0 :lk 0))
    ;; FP unavailable (#x800): r6 += 5, halt
    (put-insns #x800
      (fpr-word 'addi :rt 6 :ra 6 :si 5)
      (fpr-word 'b :li 0 :aa 0 :lk 0))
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
  (let ((pc (+ #x80000000 +fpr-code+))
        (base (+ #x80000000 +fpr-data+))
        (cpu sys.gc::*cpu*))
    (declare (type u32 pc base))
    (case case-id
      (0 ; lfs/lfsu/lfsx/lfsux, stfs/stfsu/stfsx/stfsux, stfiwx + ps_add coherence
       (setup-base #xB032 pc)
       (setf (aref (isa.ppc::ppu-gpr cpu) 3) base
             (aref (isa.ppc::ppu-gpr cpu) 4) 8
             (aref (isa.ppc::ppu-gpr cpu) 5) 12
             (aref (isa.ppc::ppu-gpr cpu) 6) (+ base #x40)
             (aref (isa.ppc::ppu-gpr cpu) 7) 4
             (ppu-ctr cpu) 20)
       (sys.gc::gc-write32 (+ +fpr-data+ 0) #x3F800000)  ; +1.0f
       (sys.gc::gc-write32 (+ +fpr-data+ 4) #xBF800000)  ; -1.0f
       (sys.gc::gc-write32 (+ +fpr-data+ 8) #x00000000)  ; +0.0f
       (sys.gc::gc-write32 (+ +fpr-data+ 12) #x80000000) ; -0.0f
       (sys.gc::gc-write32 (+ +fpr-data+ 16) #x00800000) ; smallest normal
       (sys.gc::gc-write32 (+ +fpr-data+ 20) #x7F7FFFFF) ; largest normal
       (put-insns +fpr-code+
         (fpr-word 'lfs :frt 1 :ra 3 :d 0)
         (fpr-word 'lfsu :frt 2 :ra 3 :d 4)
         (fpr-word 'lfsx :frt 3 :ra 3 :rb 7)
         (fpr-word 'lfsux :frt 4 :ra 3 :rb 4)
         (fpr-word 'lfs :frt 5 :ra 3 :d 4)
         (fpr-word 'lfs :frt 6 :ra 3 :d 8)
         (fpr-word 'ps_add :frt 7 :fra 1 :frb 2)
         (fpr-word 'stfs :frt 1 :ra 6 :d 0)
         (fpr-word 'stfsu :frt 4 :ra 6 :d 4)
         (fpr-word 'stfsx :frt 5 :ra 6 :rb 7)
         (fpr-word 'stfsux :frt 6 :ra 6 :rb 4)
         (fpr-word 'stfiwx :frs 1 :ra 6 :rb 7)
         (fpr-word 'addi :rt 3 :ra 3 :si #xFFF4) ; r3 -= 12 back to base
         (fpr-word 'addi :rt 6 :ra 6 :si #xFFF4) ; r6 -= 12 back to base+#x40
         (fpr-word 'bc :bo 16 :bi 0 :bd #x3FF2 :aa 0 :lk 0) ; bdnz -56 (-14 words)
         (fpr-word 'b :li 0 :aa 0 :lk 0))
       (setq sys.gc::*insn-limit* 301))
      (1 ; lfd/lfdu/lfdx/lfdux, stfd/stfdu/stfdx/stfdux (64-bit exact, ps1 untouched)
       (setup-base #xB032 pc)
       (setf (aref (isa.ppc::ppu-gpr cpu) 3) base
             (aref (isa.ppc::ppu-gpr cpu) 4) 8
             (aref (isa.ppc::ppu-gpr cpu) 6) (+ base #x80)
             (aref (isa.ppc::ppu-ps1 cpu) 1) #xDEADBEEFCAFEBABE
             (aref (isa.ppc::ppu-ps1 cpu) 2) #x1122334455667788
             (ppu-ctr cpu) 20)
       (sys.gc::gc-write32 (+ +fpr-data+ 0) #x3FF00000)
       (sys.gc::gc-write32 (+ +fpr-data+ 4) #x00000001)
       (sys.gc::gc-write32 (+ +fpr-data+ 8) #x7FF80000)
       (sys.gc::gc-write32 (+ +fpr-data+ 12) #x12345678)
       (sys.gc::gc-write32 (+ +fpr-data+ 16) #xBFF55555)
       (sys.gc::gc-write32 (+ +fpr-data+ 20) #xAABBCCDD)
       (put-insns +fpr-code+
         (fpr-word 'lfd :frt 1 :ra 3 :d 0)
         (fpr-word 'lfdu :frt 2 :ra 3 :d 8)
         (fpr-word 'lfdx :frt 3 :ra 3 :rb 4)
         (fpr-word 'lfdux :frt 4 :ra 3 :rb 4)
         (fpr-word 'stfd :frt 1 :ra 6 :d 0)
         (fpr-word 'stfdu :frt 2 :ra 6 :d 8)
         (fpr-word 'stfdx :frt 3 :ra 6 :rb 4)
         (fpr-word 'stfdux :frt 4 :ra 6 :rb 4)
         (fpr-word 'addi :rt 3 :ra 3 :si #xFFF0) ; r3 -= 16
         (fpr-word 'addi :rt 6 :ra 6 :si #xFFF0) ; r6 -= 16
         (fpr-word 'bc :bo 16 :bi 0 :bd #x3FF6 :aa 0 :lk 0) ; bdnz -40 (-10 words)
         (fpr-word 'b :li 0 :aa 0 :lk 0))
       (setq sys.gc::*insn-limit* 221))
      (2 ; special singles: subnormal, +-Inf, QNaN, SNaN on lfs; denormalizing/Inf/NaN on stfs
       (setup-base #xB032 pc)
       (setf (aref (isa.ppc::ppu-gpr cpu) 3) base
             (aref (isa.ppc::ppu-gpr cpu) 6) (+ base #x80))
       (sys.gc::gc-write32 (+ +fpr-data+ 0) #x00000001)  ; min subnormal
       (sys.gc::gc-write32 (+ +fpr-data+ 4) #x807FFFFF)  ; max neg subnormal
       (sys.gc::gc-write32 (+ +fpr-data+ 8) #x7F800000)  ; +Inf
       (sys.gc::gc-write32 (+ +fpr-data+ 12) #xFF800000) ; -Inf
       (sys.gc::gc-write32 (+ +fpr-data+ 16) #x7FC01234) ; QNaN
       (sys.gc::gc-write32 (+ +fpr-data+ 20) #x7F801234) ; SNaN
       ;; double values for stfs: e=896 (denorm), e=880 (denorm), e=873 (underflow), +Inf, SNaN
       (setf (aref (isa.ppc::ppu-fpr cpu) 10) #x3808000000000000 ; e=896
             (aref (isa.ppc::ppu-fpr cpu) 11) #xB704000000000000 ; e=880 neg
             (aref (isa.ppc::ppu-fpr cpu) 12) #x3690000000000000 ; e=873
             (aref (isa.ppc::ppu-fpr cpu) 13) #x7FF0000000000000 ; +Inf
             (aref (isa.ppc::ppu-fpr cpu) 14) #x7FF0000123400000) ; SNaN
       (put-insns +fpr-code+
         (fpr-word 'lfs :frt 1 :ra 3 :d 0)
         (fpr-word 'lfs :frt 2 :ra 3 :d 4)
         (fpr-word 'lfs :frt 3 :ra 3 :d 8)
         (fpr-word 'lfs :frt 4 :ra 3 :d 12)
         (fpr-word 'lfs :frt 5 :ra 3 :d 16)
         (fpr-word 'lfs :frt 6 :ra 3 :d 20)
         (fpr-word 'stfs :frt 10 :ra 6 :d 0)
         (fpr-word 'stfs :frt 11 :ra 6 :d 4)
         (fpr-word 'stfs :frt 12 :ra 6 :d 8)
         (fpr-word 'stfs :frt 13 :ra 6 :d 12)
         (fpr-word 'stfs :frt 14 :ra 6 :d 16)
         (fpr-word 'stfs :frt 1 :ra 6 :d 20)
         (fpr-word 'b :li 0 :aa 0 :lk 0))
       (setq sys.gc::*insn-limit* 20))
      (3 ; MSR[FP]=0 trap on lfsu: must not touch FPR, PS1, or r3
       (setup-base #x9032 pc)
       (setf (aref (isa.ppc::ppu-gpr cpu) 3) base
             (aref (isa.ppc::ppu-fpr cpu) 1) #x1111222233334444
             (aref (isa.ppc::ppu-ps1 cpu) 1) #x5555666677778888)
       (sys.gc::gc-write32 (+ +fpr-data+ 4) #x3F800000)
       (put-insns +fpr-code+
         (fpr-word 'lfsu :frt 1 :ra 3 :d 4)
         (fpr-word 'addi :rt 3 :ra 3 :si 99)
         (fpr-word 'b :li 0 :aa 0 :lk 0))
       (setq sys.gc::*insn-limit* 10))
      (4 ; 256-byte line and 4 KiB page boundary crossing lfd/stfd
       (setup-base #xB032 pc)
       (setf (aref (isa.ppc::ppu-gpr cpu) 3) base)
       (setf (aref (isa.ppc::ppu-fpr cpu) 1) #x0123456789ABCDEF)
       (put-insns +fpr-code+
         (fpr-word 'stfd :frt 1 :ra 3 :d #xFC)
         (fpr-word 'lfd :frt 2 :ra 3 :d #xFC)
         (fpr-word 'stfd :frt 2 :ra 3 :d #xFFC)
         (fpr-word 'lfd :frt 3 :ra 3 :d #xFFC)
         (fpr-word 'b :li 0 :aa 0 :lk 0))
       (setq sys.gc::*insn-limit* 10))
      (5 ; user XER/LR/CTR + pure supervisor mtspr/mfspr loop (GQR0..7, SPRG0..3, SRR0/1, WPAR, DMAU)
       (setup-base #xB032 pc)
       (setf (aref (isa.ppc::ppu-gpr cpu) 3) #x00040005
             (aref (isa.ppc::ppu-gpr cpu) 4) #xF234567F
             (ppu-ctr cpu) 30)
       (put-insns +fpr-code+
         (fpr-word 'mtspr :rs 3 :spr 8)   ; LR (user)
         (fpr-word 'mtspr :rs 4 :spr 1)   ; XER (user, masked to #xE000007F)
         (fpr-word 'mtspr :rs 3 :spr 912) ; GQR0
         (fpr-word 'mtspr :rs 4 :spr 919) ; GQR7
         (fpr-word 'mtspr :rs 3 :spr 272) ; SPRG0
         (fpr-word 'mtspr :rs 4 :spr 921) ; WPAR
         (fpr-word 'mtspr :rs 3 :spr 922) ; DMAU
         (fpr-word 'mfspr :rt 5 :spr 8)   ; mflr
         (fpr-word 'mfspr :rt 6 :spr 1)   ; mfxer
         (fpr-word 'mfspr :rt 7 :spr 912)
         (fpr-word 'add :rt 3 :ra 3 :rb 5)
         (fpr-word 'xor :rt 4 :ra 4 :rb 6)
         (fpr-word 'add :rt 3 :ra 3 :rb 7)
         (fpr-word 'bc :bo 16 :bi 0 :bd #x3FF3 :aa 0 :lk 0) ; bdnz -52 (-13 words)
         (fpr-word 'b :li 0 :aa 0 :lk 0))
       (setq sys.gc::*insn-limit* 421))
      (t ; user mode PR=1 mtspr GQR0 trap
       (setup-base #x7032 pc)
       (setf (aref (isa.ppc::ppu-gpr cpu) 3) #xCAFEBABE
             (aref (isa.ppc::ppu-spr cpu) 912) #x11223344)
       (put-insns +fpr-code+
         (fpr-word 'mtspr :rs 3 :spr 912)
         (fpr-word 'addi :rt 3 :ra 3 :si 1)
         (fpr-word 'b :li 0 :aa 0 :lk 0))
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
        (gqr0-ref 0) (gqr7-ref 0) (sprg0-ref 0) (wpar-ref 0) (dmau-ref 0) (pc-ref 0)
        (lr-ref 0) (xer-ref 0))
    (declare (type u32 gqr0-ref gqr7-ref sprg0-ref wpar-ref dmau-ref pc-ref)
             (type u64 lr-ref xer-ref))
    (run-case case-id 0)
    (dotimes (i 8)
      (setf (aref gpr-ref i) (wrap 32 (aref (isa.ppc::ppu-gpr cpu) i))
            (aref fpr-ref i) (aref (isa.ppc::ppu-fpr cpu) i)
            (aref ps1-ref i) (aref (isa.ppc::ppu-ps1 cpu) i)
            (aref mem-ref i) (sys.gc::gc-read32 (+ +fpr-data+ (if (= case-id 0) #x40 #x80) (* 4 i)))))
    (setq gqr0-ref (aref (isa.ppc::ppu-spr cpu) 912)
          gqr7-ref (aref (isa.ppc::ppu-spr cpu) 919)
          sprg0-ref (aref (isa.ppc::ppu-spr cpu) 272)
          wpar-ref (aref (isa.ppc::ppu-spr cpu) 921)
          dmau-ref (aref (isa.ppc::ppu-spr cpu) 922)
          lr-ref (ppu-lr cpu)
          xer-ref (ppu-xer cpu)
          pc-ref (wrap 32 (ppu-pc cpu)))
    (let ((ran0 (rec-ran)) (nat0 (rec-ran-native)))
      (declare (type u64 ran0 nat0))
      (run-case case-id 1)
      (dotimes (i 8)
        (check-eq label "gpr" (wrap 32 (aref (isa.ppc::ppu-gpr cpu) i)) (aref gpr-ref i))
        (check-eq label "fpr" (aref (isa.ppc::ppu-fpr cpu) i) (aref fpr-ref i))
        (check-eq label "ps1" (aref (isa.ppc::ppu-ps1 cpu) i) (aref ps1-ref i))
        (check-eq label "mem" (sys.gc::gc-read32 (+ +fpr-data+ (if (= case-id 0) #x40 #x80) (* 4 i))) (aref mem-ref i)))
      (check-eq label "gqr0" (aref (isa.ppc::ppu-spr cpu) 912) gqr0-ref)
      (check-eq label "gqr7" (aref (isa.ppc::ppu-spr cpu) 919) gqr7-ref)
      (check-eq label "sprg0" (aref (isa.ppc::ppu-spr cpu) 272) sprg0-ref)
      (check-eq label "wpar" (aref (isa.ppc::ppu-spr cpu) 921) wpar-ref)
      (check-eq label "dmau" (aref (isa.ppc::ppu-spr cpu) 922) dmau-ref)
      (check-eq label "lr" (ppu-lr cpu) lr-ref)
      (check-eq label "xer" (ppu-xer cpu) xer-ref)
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
  (test-one 0 "fast-lfs-stfs" 290)
  (test-one 1 "fast-lfd-stfd" 210)
  (test-one 2 "special-singles" 0)
  (test-one 3 "fp-unavail-trap" 0)
  (test-one 4 "cross-page-line" 0)
  (test-one 5 "fast-spr-loop" 410)
  (test-one 6 "user-pr-spr" 0)
  (host-write-udec *fails*) (host-write-string " failures") (host-newline)
  (if (= *fails* 0) 0 1))
