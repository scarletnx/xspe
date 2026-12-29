;;;; state.lisp - LoongArch architected state, CSRs, FCSR, CRC and width helpers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [LAREF] Vol. 1 v1.10: 32 GPRs r0-r31 (r0 hardwired 0; 64-bit on LA64,
;;;; 32-bit on LA32), 32 64-bit FPRs f0-f31 (the low bits of the 128-bit LSX
;;;; registers vr0-vr31, themselves the low half of the 256-bit LASX registers
;;;; xr0-xr31), 8 1-bit FP condition flag
;;;; registers fcc0-fcc7, 32-bit FCSR0 (with alias views FCSR1..FCSR3),
;;;; LL/SC reservation state, the CSRs, the TLB, the stable timer counter,
;;;; and pc/npc/exc.
;;;;
;;;; Two builds (XSPE_LOONGARCH_SYS, files.cmake): a user-level one, whose
;;;; accesses are the flat memory's and whose privileged instructions raise
;;;; IPE as at PLV3, and a system one with translation, exceptions, the timer
;;;; and interrupts (csr.lisp, mmu.lisp, bus.lisp, exc.lisp). *LA-SYS-ON* says
;;;; which when a form expands, so neither tests it at run time.

(in-package :isa.loongarch)

(defisa loongarch :width 32 :endian :little :state loongarch
  :doc "LoongArch32 / LoongArch64 RISC architecture")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *la-sys-on* nil "true in a system build (csr.lisp, XSPE_LOONGARCH_SYS)"))

(defmacro la-sys-case (sys user)
  "SYS in a system build, USER in a user-level one, chosen when the form expands."
  (if *la-sys-on* sys user))

(defstruct (loongarch (:conc-name loongarch-))
  (r (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (32)))
  (f (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (32)))
  (fcc (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (8)))
  (fcsr 0 :type (unsigned-byte 32))          ; FCSR0: [28:24] Cause, [20:16] Flags, [9:8] RM, [4:0] Enables
  (ll-valid 0 :type (unsigned-byte 8))       ; 1 when LL reservation is held (LLBCTL.ROLLB)
  (ll-addr 0 :type (unsigned-byte 64))       ; reserved address
  (csr (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (4096)))
  (timer 0 :type (unsigned-byte 64))         ; stable counter read by rdtime*.w / rdtime.d
  (pc 0 :type (unsigned-byte 64))
  (npc 0 :type (unsigned-byte 64))
  (exc 0 :type (unsigned-byte 8))
  (vh (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (32)))   ; bits 127:64 of vr n (LSX)
  (xh (make-array 32 :element-type '(unsigned-byte 128) :initial-element 0)
   :type (simple-array (unsigned-byte 128) (32)))  ; bits 255:128 of xr n (LASX)
  ;; the binary translation extension's (lbt.lisp)
  (scr (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (4)))    ; the scratch registers
  (eflags 0 :type (unsigned-byte 32))        ; the emulated x86 flags, where EFLAGS has them
  (ftop 0 :type (unsigned-byte 8))           ; the emulated x87 stack top, 0-7
  ;; the system build's own (csr.lisp, mmu.lisp, exc.lisp)
  (insn 0 :type (unsigned-byte 32))          ; the word in execution (BADI)
  (halted 0 :type (unsigned-byte 8))         ; 1 after IDLE until an enabled interrupt is pending
  (timer-on 0 :type (unsigned-byte 8))       ; 1 while the constant timer counts down
  (timer-due 0 :type (unsigned-byte 64))     ; the stable counter's value at its expiry
  ;; the TLB: 0-2047 the STLB (way * 256 + set), 2048-2111 the MTLB.
  ;; MISC: bit 0 E, 1-10 ASID, 13-47 VPPN, 48-53 PS; LO0 and LO1 as TLBELO0/1
  (tlb-misc (make-array 2112 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (2112)))
  (tlb-lo0 (make-array 2112 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (2112)))
  (tlb-lo1 (make-array 2112 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (2112)))
  (tlb-pick 0 :type (unsigned-byte 32))      ; the replacement counter
  ;; translations done, dropped together when TC-GEN moves (mmu.lisp)
  (tc-gen 1 :type (unsigned-byte 32))
  (tc-tag (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (tc-was (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (tc-pa (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512))))

;;; Pending exceptions (loongarch-exc)
(defconstant +exc-none+ 0)
(defconstant +exc-illegal+ 1)                ; undefined encoding
(defconstant +exc-syscall+ 2)                ; SYSCALL
(defconstant +exc-break+ 3)                  ; BREAK
(defconstant +exc-bce+ 4)                    ; Bounds Check Error (asrtle/asrtgt/ldgt/ldle/stgt/stle)
(defconstant +exc-dbcl+ 5)                   ; DBCL debug call
(defconstant +exc-idle+ 6)                   ; IDLE wait-for-interrupt

;; the rest of [LAREF] 6.2's exceptions, and what the FPU and the memory hook raise
(defconstant +exc-ale+ 7)                    ; address not aligned
(defconstant +exc-ipe+ 8)                    ; privileged instruction or resource below PLV0
(defconstant +exc-fpd+ 9)                    ; FP instruction, EUEN.FPE = 0
(defconstant +exc-sxd+ 10)                   ; LSX instruction, EUEN.SXE = 0
(defconstant +exc-asxd+ 11)                  ; LASX instruction, EUEN.ASXE = 0
(defconstant +exc-btd+ 12)                   ; LBT instruction, EUEN.BTE = 0
(defconstant +exc-fpe+ 13)                   ; enabled FP exception
(defconstant +exc-adef+ 14)                  ; fetch address error
(defconstant +exc-adem+ 15)                  ; memory access address error
(defconstant +exc-pil+ 16)                   ; load: no valid page
(defconstant +exc-pis+ 17)                   ; store: no valid page
(defconstant +exc-pif+ 18)                   ; fetch: no valid page
(defconstant +exc-pme+ 19)                   ; store to a clean page
(defconstant +exc-pnr+ 20)                   ; load from a not-readable page
(defconstant +exc-pnx+ 21)                   ; fetch from a not-executable page
(defconstant +exc-ppi+ 22)                   ; page privilege
(defconstant +exc-int+ 23)                   ; interrupt

(defexceptions loongarch :place (loongarch-exc cpu)
  :exit (return-from la-sem nil)
  :kinds ((:illegal +exc-illegal+)
          (:syscall +exc-syscall+)
          (:break +exc-break+)
          (:bce +exc-bce+)
          (:dbcl +exc-dbcl+)
          (:idle +exc-idle+)
          (:ale +exc-ale+)
          (:ipe +exc-ipe+)
          (:fpd +exc-fpd+)
          (:sxd +exc-sxd+)
          (:asxd +exc-asxd+)
          (:btd +exc-btd+)
          (:fpe +exc-fpe+)))

(defmacro la-exc-exit ()
  "Leave the instruction when a function that it called recorded an exception."
  `(unless (= (loongarch-exc cpu) +exc-none+) (return-from la-sem nil)))

(defmacro la-check-align (bytes addr)
  "ALE, with ADDR in BADV, unless ADDR is a multiple of BYTES ([LAREF] 2.2.7, 6.2)."
  (let ((g (gensym "A")))
    `(let ((,g ,addr))
       (unless (= (logand ,g ,(1- bytes)) 0)
         (la-sys-case (setf (aref (loongarch-csr cpu) +csr-badv+) ,g) nil)
         (raise :ale)))))

(defregs loongarch
  (gpr :count 32 :width 64 :zero 0 :role :gpr :slot loongarch-r)
  (fpr :count 32 :width 64 :role :fpr :slot loongarch-f)
  ;; [LAREF] and [QEMU] cpu.h fpr_t: FR n is bits 63:0 of VR n, VR n bits 127:0 of XR n. What a
  ;; narrower write leaves above its own width is architecturally undefined; here it is kept.
  (vrh :count 32 :width 64 :slot loongarch-vh :doc "bits 127:64 of vr n")
  (xrh :count 32 :width 128 :slot loongarch-xh :doc "bits 255:128 of xr n")
  (vr :count 32 :width 128 :join (fpr vrh))
  (xr :count 32 :width 256 :join (fpr vrh xrh)))

(defcontrol loongarch :pc (loongarch-pc cpu) :npc (loongarch-npc cpu)
  :addr-width 64 :insn-bytes 4 :rel-base :pc)

(defmem loongarch :order :le :addr-width 64)

;; Memory access helpers for loaders and tests outside DEFINSN: physical addresses
(defmacro la-load (n a)
  (if *la-sys-on* `(la-phys-read ,n ,a) `(with-isa (loongarch) (mem ,n ,a))))
(defmacro la-store (n a v)
  (if *la-sys-on* `(la-phys-write ,n ,a ,v) `(with-isa (loongarch) (set-mem ,n ,a ,v))))

;;; ---- Model-parametric width helpers (LA64 vs LA32) ------------------------

(defmacro la-wrap (v)
  "Wrap V to XLEN bits (64 on LA64, 32 on LA32)."
  `(feature-case (:la64 (wrap 64 ,v)) (t (wrap 32 ,v))))

(defmacro la-word-res (v)
  "Format a 32-bit word result for GPR storage: sign-extended to 64 bits on LA64,
   wrapped to 32 bits on LA32 ([LAREF] 2.1.2)."
  `(feature-case (:la64 (wrap 64 (sext 32 ,v))) (t (wrap 32 ,v))))

(defmacro la-reg-u (r)
  "Read GPR R as an unsigned XLEN-bit value."
  `(feature-case (:la64 (reg gpr ,r)) (t (wrap 32 (reg gpr ,r)))))

(defmacro la-reg-s (r)
  "Read GPR R as a signed XLEN-bit value."
  `(feature-case (:la64 (sext 64 (reg gpr ,r))) (t (sext 32 (reg gpr ,r)))))

(defmacro la-addr (a)
  "Wrap effective address A to XLEN bits."
  `(feature-case (:la64 (wrap 64 ,a)) (t (wrap 32 ,a))))

;;; ---- Bit-manipulation and CRC helpers -------------------------------------

(defun la-clz32 (v)
  (declare (type (unsigned-byte 32) v))
  (let ((n 0) (x v))
    (declare (type (unsigned-byte 32) n x))
    (loop while (and (< n 32) (= (logand x #x80000000) 0))
          do (setf x (wrap 32 (ash x 1))
                   n (+ n 1)))
    n))

(defun la-ctz32 (v)
  (declare (type (unsigned-byte 32) v))
  (let ((n 0) (x v))
    (declare (type (unsigned-byte 32) n x))
    (loop while (and (< n 32) (= (logand x 1) 0))
          do (setf x (ash x -1)
                   n (+ n 1)))
    n))

(defun la-clz64 (v)
  (declare (type (unsigned-byte 64) v))
  (let ((hi (ldb (byte 32 32) v)))
    (if (= hi 0)
        (+ 32 (la-clz32 (wrap 32 v)))
        (la-clz32 hi))))

(defun la-ctz64 (v)
  (declare (type (unsigned-byte 64) v))
  (let ((lo (wrap 32 v)))
    (if (= lo 0)
        (+ 32 (la-ctz32 (ldb (byte 32 32) v)))
        (la-ctz32 lo))))

(defun la-bitrev8 (b)
  (declare (type (unsigned-byte 8) b))
  (let ((r 0))
    (declare (type (unsigned-byte 8) r))
    (dotimes (i 8)
      (when (/= (logand b (ash 1 i)) 0)
        (setf r (logior r (ash 1 (- 7 i))))))
    r))

(defun la-bitrev32 (v)
  (declare (type (unsigned-byte 32) v))
  (logior (ash (la-bitrev8 (ldb (byte 8 0) v)) 24)
          (ash (la-bitrev8 (ldb (byte 8 8) v)) 16)
          (ash (la-bitrev8 (ldb (byte 8 16) v)) 8)
          (la-bitrev8 (ldb (byte 8 24) v))))

(defun la-bitrev64 (v)
  (declare (type (unsigned-byte 64) v))
  (logior (ash (la-bitrev32 (wrap 32 v)) 32)
          (la-bitrev32 (ldb (byte 32 32) v))))

(defun la-crc-step (crc data nbytes poly)
  "Compute reflected CRC-32 over the low NBYTES of DATA with seed CRC and
   reflected polynomial POLY ([LAREF] 2.2.8.1)."
  (declare (type (unsigned-byte 32) crc poly)
           (type (unsigned-byte 64) data)
           (type (unsigned-byte 8) nbytes))
  (let ((c crc)
        (d data))
    (declare (type (unsigned-byte 32) c)
             (type (unsigned-byte 64) d))
    (dotimes (byte nbytes)
      (declare (ignore byte))
      (setf c (logxor c (logand d #xFF))
            d (ash d -8))
      (dotimes (bit 8)
        (declare (ignore bit))
        (if (/= (logand c 1) 0)
            (setf c (logxor (ash c -1) poly))
            (setf c (ash c -1)))))
    c))

(defun la-crc32 (crc data nbytes)
  "IEEE 802.3 CRC-32 (polynomial #xEDB88320)."
  (declare (type (unsigned-byte 32) crc)
           (type (unsigned-byte 64) data)
           (type (unsigned-byte 8) nbytes))
  (la-crc-step crc data nbytes #xEDB88320))

(defun la-crcc32 (crc data nbytes)
  "Castagnoli CRC-32C (polynomial #x82F63B78)."
  (declare (type (unsigned-byte 32) crc)
           (type (unsigned-byte 64) data)
           (type (unsigned-byte 8) nbytes))
  (la-crc-step crc data nbytes #x82F63B78))

;;; ---- 64x64 -> high 64 multiply helpers (C99-clean, no 128-bit required) ---

(defun la-mulh64-u (a b)
  (declare (type (unsigned-byte 64) a b))
  (let* ((a0 (ldb (byte 32 0) a)) (a1 (ldb (byte 32 32) a))
         (b0 (ldb (byte 32 0) b)) (b1 (ldb (byte 32 32) b))
         (p00 (* a0 b0))
         (p01 (* a0 b1))
         (p10 (* a1 b0))
         (p11 (* a1 b1))
         (mid (+ (ash p00 -32) (ldb (byte 32 0) p01) (ldb (byte 32 0) p10))))
    (wrap 64 (+ p11 (ash p01 -32) (ash p10 -32) (ash mid -32)))))

(defun la-mulh64-s (a b)
  (declare (type (unsigned-byte 64) a b))
  (let ((hi (la-mulh64-u a b)))
    (when (/= (bit-at a 63) 0) (setf hi (wrap 64 (- hi b))))
    (when (/= (bit-at b 63) 0) (setf hi (wrap 64 (- hi a))))
    hi))

;;; ---- Floating-point FCSR helpers ([LAREF] 3.1.2) --------------------------

(defconstant +la-f32-qnan+ #x7FC00000)
(defconstant +la-f64-qnan+ #x7FF8000000000000)

(defun la-rm-code (cpu)
  "Decode FCSR0.RM [9:8] to core rounding code (0=:rne 2=:rtz 3=:rup 4=:rdn)."
  (declare (type loongarch cpu))
  (case (bit-field (loongarch-fcsr cpu) 8 2)
    (0 0)  ; RNE -> :rne
    (1 2)  ; RZ  -> :rtz
    (2 3)  ; RP  -> :rup
    (t 4))) ; RM -> :rdn

(defun la-accrue-fflags (cpu cflags)
  "FCSR0 after an operation with core's float flags CFLAGS (bit0=NV bit1=DZ
   bit2=OF bit3=UF bit4=NX; LoongArch's order is V Z O U I): Cause [28:24] is
   this operation's; an exception that Enables [4:0] has sets FPE and leaves
   Flags, else they are ORed into Flags [20:16] ([LAREF] 3.1.2.1, 3.1.3;
   [QEMU] target/loongarch/tcg/fpu_helper.c update_fcsr0_mask)."
  (declare (type loongarch cpu) (type (unsigned-byte 8) cflags))
  (let* ((la5 (logior (if (/= (logand cflags 1) 0) #x10 0)
                      (if (/= (logand cflags 2) 0) #x08 0)
                      (if (/= (logand cflags 4) 0) #x04 0)
                      (if (/= (logand cflags 8) 0) #x02 0)
                      (if (/= (logand cflags 16) 0) #x01 0)))
         (cur (logior (logand (loongarch-fcsr cpu) #xE0FFFFFF) (ash la5 24))))
    (declare (type (unsigned-byte 32) la5 cur))
    (if (/= (logand cur la5 #x1F) 0)
        (setf (loongarch-exc cpu) +exc-fpe+)
        (setf cur (logior cur (ash la5 16))))
    (setf (loongarch-fcsr cpu) cur)
    nil))

(defmacro la-fp-flags (cpu cflags)
  "LA-ACCRUE-FFLAGS, and the instruction ends at an enabled exception: its
   result is not written ([LAREF] 3.1.3)."
  `(progn (la-accrue-fflags ,cpu ,cflags) (la-exc-exit)))

(defmacro la-fp-commit (flags &body writes)
  "Report the core float FLAGS of an operation in FCSR0, then do WRITES (its result) unless they trap."
  `(progn (la-fp-flags cpu ,flags) ,@writes))

(defun la-fcsr-read (cpu idx)
  "Read FCSR0..FCSR3 ([LAREF] 3.1.2)."
  (declare (type loongarch cpu) (type (unsigned-byte 8) idx))
  (let ((f (loongarch-fcsr cpu)))
    (case (logand idx 3)
      (0 f)
      (1 (logand f #x0000001F))
      (2 (logand f #x1F1F0000))
      (t (logand f #x00000300)))))

(defun la-fcsr-write (cpu idx val)
  "Write FCSR0..FCSR3 ([LAREF] 3.1.2)."
  (declare (type loongarch cpu) (type (unsigned-byte 8) idx) (type (unsigned-byte 32) val))
  (let ((f (loongarch-fcsr cpu)))
    (setf (loongarch-fcsr cpu)
          (case (logand idx 3)
            (0 (logand val #x1F1F031F))
            (1 (logior (logand f (lognot #x0000001F)) (logand val #x0000001F)))
            (2 (logior (logand f (lognot #x1F1F0000)) (logand val #x1F1F0000)))
            (t (logior (logand f (lognot #x00000300)) (logand val #x00000300))))))
  nil)

;;; ---- the CSRs that both builds name ([LAREF] Vol. 1 ch. 7; csr.lisp has the rest)

(defconstant +csr-badv+ #x0007)
(defconstant +csr-tid+ #x0040)
