;;;; misc.lisp - x86-64 user-mode instructions not read by sdmgen: MMX/SSE conversions,
;;;;             FXSAVE/FXRSTOR, XSAVE/XRSTOR, RDTSCP/RDPID, RDRAND/RDSEED, UINTR, TSX, CET, PTWRITE, LOCK.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after x87x64.lisp (so x87stack.lisp's x87-fxsave, x87-fxrstor, x87-wait, x87-set-top,
;;;; x87-set-tag, x87-load80 and x87-store80 are in scope) and before tables.lisp, replacing the
;;;; matching (:unread ...) rows of gen/gp.lisp.

(in-package :isa.x86)

;;; ---- MMX registers on x87 ST0..ST7 -------------------------------------------------------

(defun x86-mmreg (cpu n)
  "MMn: low 64 bits of physical x87 register Rn ([SDM] Vol. 1, 9.5.1)"
  (declare (type x86 cpu) (type u8 n))
  (with-isa (x86) (reg mm n)))

(defun x86-set-mmreg (cpu n v)
  "MMn := V; Rn's exponent bits (79-64) all ones"
  (declare (type x86 cpu) (type u8 n) (type u64 v))
  (with-isa (x86)
    (set-reg mm n (wrap 64 v))
    (set-reg st n (dpb #xFFFF (byte 16 64) (reg st n)))
    (x87-set-tag cpu n (x87-tag (wrap 80 (reg st n)))))
  nil)

(defun x86-mmx-tags (cpu)
  (declare (type x86 cpu))
  (dotimes (n 8) (x87-set-tag cpu n (x87-tag (with-isa (x86) (wrap 80 (reg st n))))))
  nil)

(defmacro x86-mmx-enter ()
  "transition x87 FPU state to MMX: #MF if x87 exception pending, TOP := 0, tags valid"
  `(progn (x87-wait) (x87-set-top cpu 0) (x86-mmx-tags cpu)))

;;; ---- MMX / SSE-MMX instructions (gen/gp.lisp's rm, rm~2..rm~6, rmi) ----------------------

;; CVTPI2PD xmm, mm/m64 ([SDM] Vol. 2A, CVTPI2PD): two signed 32-bit ints -> two f64s.
;; Transitions to MMX state only when the source operand is an MMX register (not memory).
(defx86 rm "66 0F 2A /r"
  ((dest :reg vec 128 :w) (src :rm mm 64 :r :mem 64))
  (:asm "CVTPI2PD xmm, mm/m64") (:page "CVTPI2PD") (:vlen 128) (:cpuid :sse2)
  (when (= rm-reg-p 1) (x86-mmx-enter))
  (setq dest (dpb (x86-fp-from-int :f64 ((sext 32 (wrap 32 src)))) (byte 64 0) 0))
  (setq dest (dpb (x86-fp-from-int :f64 ((sext 32 (bit-field src 32 32)))) (byte 64 64) dest)))

;; CVTPI2PS xmm, mm/m64 ([SDM] Vol. 2A, CVTPI2PS): two signed 32-bit ints -> low two f32s;
;; upper 64 bits of DEST are preserved.
(defx86 rm~2 "NP 0F 2A /r"
  ((dest :reg vec 128 :rw) (src :rm mm 64 :r :mem 64))
  (:asm "CVTPI2PS xmm, mm/m64") (:page "CVTPI2PS") (:vlen 128) (:cpuid :sse)
  (when (= rm-reg-p 1) (x86-mmx-enter))
  (setq dest (dpb (x86-fp-from-int :f32 ((sext 32 (wrap 32 src)))) (byte 32 0) dest))
  (setq dest (dpb (x86-fp-from-int :f32 ((sext 32 (bit-field src 32 32)))) (byte 32 32) dest)))

;; CVTPS2PI mm, xmm/m64 ([SDM] Vol. 2A, CVTPS2PI): two f32s -> two signed 32-bit ints in mm.
(defx86 rm~3 "NP 0F 2D /r"
  ((dest :reg mm 64 :w) (src :rm vec 128 :r :mem 64))
  (:asm "CVTPS2PI mm, xmm/m64") (:page "CVTPS2PI") (:vlen 128) (:cpuid :sse)
  (x86-mmx-enter)
  (let ((lo (x86-fp-to-int :f32 32 :signed ((wrap 32 src))))
        (hi (x86-fp-to-int :f32 32 :signed ((bit-field src 32 32)))))
    (setq dest (dpb hi (byte 32 32) (wrap 32 lo)))))

;; CVTTPD2PI mm, xmm/m128 ([SDM] Vol. 2A, CVTTPD2PI): two f64s -> two truncated signed 32-bit ints in mm.
(defx86 rm~4 "66 0F 2C /r"
  ((dest :reg mm 64 :w) (src :rm vec 128 :r :mem 128))
  (:asm "CVTTPD2PI mm, xmm/m128") (:page "CVTTPD2PI") (:vlen 128) (:cpuid :sse2)
  (x86-mmx-enter)
  (let ((lo (x86-fp-to-int :f64 32 :signed :truncate ((wrap 64 src))))
        (hi (x86-fp-to-int :f64 32 :signed :truncate ((bit-field src 64 64)))))
    (setq dest (dpb hi (byte 32 32) (wrap 32 lo)))))

;; CVTTPS2PI mm, xmm/m64 ([SDM] Vol. 2A, CVTTPS2PI): two f32s -> two truncated signed 32-bit ints in mm.
(defx86 rm~5 "NP 0F 2C /r"
  ((dest :reg mm 64 :w) (src :rm vec 128 :r :mem 64))
  (:asm "CVTTPS2PI mm, xmm/m64") (:page "CVTTPS2PI") (:vlen 128) (:cpuid :sse)
  (x86-mmx-enter)
  (let ((lo (x86-fp-to-int :f32 32 :signed :truncate ((wrap 32 src))))
        (hi (x86-fp-to-int :f32 32 :signed :truncate ((bit-field src 32 32)))))
    (setq dest (dpb hi (byte 32 32) (wrap 32 lo)))))

;; MASKMOVQ mm1, mm2 ([SDM] Vol. 2B, MASKMOVQ): store bytes of mm1 to [RDI+i] where mm2 byte i bit 7 = 1.
(defx86 rm~6 "NP 0F F7 /r"
  ((src :reg mm 64 :r) (mask :rm mm 64 :r))
  (:asm "MASKMOVQ mm1, mm2") (:page "MASKMOVQ") (:opsize 32) (:cpuid :sse)
  (x86-mmx-enter)
  (when (= (bit-at mask 7) 1) (set-mem 8 rdi (wrap 8 src)))
  (when (= (bit-at mask 15) 1) (set-mem 8 (wrap 64 (+ rdi 1)) (bit-field src 8 8)))
  (when (= (bit-at mask 23) 1) (set-mem 8 (wrap 64 (+ rdi 2)) (bit-field src 16 8)))
  (when (= (bit-at mask 31) 1) (set-mem 8 (wrap 64 (+ rdi 3)) (bit-field src 24 8)))
  (when (= (bit-at mask 39) 1) (set-mem 8 (wrap 64 (+ rdi 4)) (bit-field src 32 8)))
  (when (= (bit-at mask 47) 1) (set-mem 8 (wrap 64 (+ rdi 5)) (bit-field src 40 8)))
  (when (= (bit-at mask 55) 1) (set-mem 8 (wrap 64 (+ rdi 6)) (bit-field src 48 8)))
  (when (= (bit-at mask 63) 1) (set-mem 8 (wrap 64 (+ rdi 7)) (bit-field src 56 8))))

;; PSHUFW mm1, mm2/m64, imm8 ([SDM] Vol. 2B, PSHUFW): shuffle 4 16-bit words by 2-bit imm8 selectors.
(defx86 rmi "NP 0F 70 /r ib"
  ((dest :reg mm 64 :w) (src :rm mm 64 :r :mem 64) (order :imm imm 8 :r))
  (:asm "PSHUFW mm1, mm2/m64, imm8") (:page "PSHUFW") (:opsize 32) (:cpuid :sse)
  (x86-mmx-enter)
  (setq dest (logior (bit-field src (* 16 (bit-field order 0 2)) 16)
                     (ash (bit-field src (* 16 (bit-field order 2 2)) 16) 16)
                     (ash (bit-field src (* 16 (bit-field order 4 2)) 16) 32)
                     (ash (bit-field src (* 16 (bit-field order 6 2)) 16) 48))))

;;; ---- FXSAVE / FXRSTOR (gen/gp.lisp's m~4, m~3) -------------------------------------------

(defx86 m~3 "NP 0F AE /1"
  ((src :rm mem 8 :r :mem 8))
  (:asm "FXRSTOR m512byte") (:page "FXRSTOR") (:opsize 32) (:cpuid :fxsr)
  (x87-fxrstor cpu src-ea))

(defx86 m~4 "NP 0F AE /0"
  ((dest :rm mem 8 :w :mem 8))
  (:asm "FXSAVE m512byte") (:page "FXSAVE") (:opsize 32) (:cpuid :fxsr)
  (x87-fxsave cpu dest-ea))

;;; ---- XSAVE / XSAVEOPT / XSAVEC / XRSTOR ([SDM] Vol. 1 Ch. 13, Vol. 2C) -------------------

(defun x86-xsave-area (cpu ea rfbm compacted)
  "save extended processor state components selected by RFBM to EA (COMPACTED 0 standard, 1 XSAVEC)"
  (declare (type x86 cpu) (type u64 ea rfbm) (type u8 compacted))
  (with-isa (x86)
    ;; bit 0: x87 legacy state (FCW, FSW, abridged FTW, ST0..ST7)
    (when (logbitp 0 rfbm)
      (set-mem 16 ea (reg fcw))
      (set-mem 16 (wrap 64 (+ ea 2)) (reg fsw))
      (let ((t8 0))
        (declare (type u8 t8))
        (dotimes (n 8) (unless (= (bit-field (reg ftw) (* 2 n) 2) 3) (setq t8 (logior t8 (ash 1 n)))))
        (set-mem 8 (wrap 64 (+ ea 4)) t8))
      (dotimes (k 8)
        (set-mem 128 (wrap 64 (+ ea 32 (* 16 k))) 0)
        (x87-store80 (wrap 64 (+ ea 32 (* 16 k))) (x87-get cpu k))))
    ;; bit 1: SSE state (MXCSR, MXCSR_MASK, XMM0..XMM15)
    (when (logbitp 1 rfbm)
      (set-mem 32 (wrap 64 (+ ea 24)) (reg mxcsr))
      (set-mem 32 (wrap 64 (+ ea 28)) #xFFFF)
      (dotimes (k 16) (set-mem 128 (wrap 64 (+ ea 160 (* 16 k))) (reg xmm k))))
    ;; XSAVE header (bytes 512..575) and extended region (bytes 576+)
    (if (= compacted 0)
        (let ((old-bv (mem 64 (wrap 64 (+ ea 512)))))
          (declare (type u64 old-bv))
          (set-mem 64 (wrap 64 (+ ea 512)) (logior (logand old-bv (wrap 64 (lognot rfbm))) rfbm))
          ;; bit 2: AVX upper halves YMMH0..YMMH15 at offset 576
          (when (logbitp 2 rfbm)
            (dotimes (k 16) (set-mem 128 (wrap 64 (+ ea 576 (* 16 k))) (reg ymmh k))))
          ;; bit 5: AVX-512 opmask k0..k7 at standard offset 1088
          (when (logbitp 5 rfbm)
            (dotimes (k 8) (set-mem 64 (wrap 64 (+ ea 1088 (* 8 k))) (reg k k)))))
        (let ((off 576))
          (declare (type u64 off))
          (set-mem 64 (wrap 64 (+ ea 512)) rfbm)
          (set-mem 64 (wrap 64 (+ ea 520)) (logior #x8000000000000000 rfbm))
          (dotimes (k 6) (set-mem 64 (wrap 64 (+ ea 528 (* 8 k))) 0))
          (when (logbitp 2 rfbm)
            (dotimes (k 16) (set-mem 128 (wrap 64 (+ ea off (* 16 k))) (reg ymmh k)))
            (setq off (+ off 256)))
          (when (logbitp 5 rfbm)
            (dotimes (k 8) (set-mem 64 (wrap 64 (+ ea off (* 8 k))) (reg k k)))
            (setq off (+ off 64))))))
  nil)

(defun x86-xrstor-area (cpu ea rfbm xcr0)
  "restore extended processor state components selected by RFBM from EA (standard or compacted)"
  (declare (type x86 cpu) (type u64 ea rfbm xcr0))
  (block x86-sem
    (with-isa (x86)
      (let* ((xstate-bv (mem 64 (wrap 64 (+ ea 512))))
             (xcomp-bv (mem 64 (wrap 64 (+ ea 520))))
             (compacted (if (logbitp 63 xcomp-bv) 1 0)))
        (declare (type u64 xstate-bv xcomp-bv) (type u8 compacted))
        ;; header validation ([SDM] Vol. 2C, XRSTOR): reserved bytes 528..575 must be 0
        (dotimes (k 6)
          (when (/= (mem 64 (wrap 64 (+ ea 528 (* 8 k)))) 0) (raise :protection)))
        (if (= compacted 0)
            (when (or (/= xcomp-bv 0)
                      (/= (logand xstate-bv (wrap 64 (lognot xcr0))) 0))
              (raise :protection))
            (when (or (/= (logand xcomp-bv (wrap 64 (lognot (logior #x8000000000000000 xcr0)))) 0)
                      (/= (logand xstate-bv (wrap 64 (lognot xcomp-bv))) 0))
              (raise :protection)))
        ;; bit 0: x87 legacy state
        (when (logbitp 0 rfbm)
          (if (logbitp 0 xstate-bv)
              (progn
                (set-reg fcw (mem 16 ea))
                (set-reg fsw (mem 16 (wrap 64 (+ ea 2))))
                (dotimes (k 8) (set-reg st (x87-phys cpu k) (x87-load80 (wrap 64 (+ ea 32 (* 16 k))))))
                (let ((t8 (mem 8 (wrap 64 (+ ea 4)))) (w 0))
                  (declare (type u8 t8) (type u16 w))
                  (dotimes (n 8)
                    (setq w (dpb (if (logbitp n t8) (x87-tag (wrap 80 (reg st n))) 3) (byte 2 (* 2 n)) w)))
                  (set-reg ftw w))
                (x87-status cpu 0 0))
              (progn
                (set-reg fcw #x37F)
                (set-reg fsw 0)
                (set-reg ftw #xFFFF)
                (dotimes (k 8) (set-reg st k 0)))))
        ;; bit 1: SSE state
        (when (logbitp 1 rfbm)
          (if (logbitp 1 xstate-bv)
              (progn
                (set-reg mxcsr (logand (mem 32 (wrap 64 (+ ea 24))) #xFFFF))
                (dotimes (k 16) (set-reg xmm k (mem 128 (wrap 64 (+ ea 160 (* 16 k)))))))
              (progn
                (set-reg mxcsr #x1F80)
                (dotimes (k 16) (set-reg xmm k 0)))))
        ;; extended component offsets
        (let ((avx-off 576)
              (k-off (if (= compacted 1)
                         (+ 576 (if (logbitp 2 xcomp-bv) 256 0))
                         1088)))
          (declare (type u64 avx-off k-off))
          ;; bit 2: AVX upper halves YMMH0..YMMH15
          (when (logbitp 2 rfbm)
            (if (logbitp 2 xstate-bv)
                (dotimes (k 16) (set-reg ymmh k (mem 128 (wrap 64 (+ ea avx-off (* 16 k))))))
                (dotimes (k 16) (set-reg ymmh k 0))))
          ;; bit 5: AVX-512 opmask k0..k7
          (when (logbitp 5 rfbm)
            (if (logbitp 5 xstate-bv)
                (dotimes (k 8) (set-reg k k (mem 64 (wrap 64 (+ ea k-off (* 8 k))))))
                (dotimes (k 8) (set-reg k k 0))))))))
  nil)

(defx86 xsave.mem "NP 0F AE /4"
  ((dest :rm mem 64 :rw :mem 8))
  (:asm "XSAVE mem") (:page "XSAVE") (:opsize 32) (:cpuid :xsave)
  (let ((rfbm (logand (x86-xcr cpu 0) (logior (wrap 32 rax) (ash (wrap 32 rdx) 32)))))
    (x86-xsave-area cpu dest-ea rfbm 0)))

(defx86 xsave64.mem "NP REX.W + 0F AE /4"
  ((dest :rm mem 64 :rw :mem 8))
  (:asm "XSAVE64 mem") (:page "XSAVE") (:opsize 64) (:cpuid :xsave)
  (let ((rfbm (logand (x86-xcr cpu 0) (logior (wrap 32 rax) (ash (wrap 32 rdx) 32)))))
    (x86-xsave-area cpu dest-ea rfbm 0)))

(defx86 xsaveopt.mem "NP 0F AE /6"
  ((dest :rm mem 64 :rw :mem 8))
  (:asm "XSAVEOPT mem") (:page "XSAVEOPT") (:opsize 32) (:cpuid :xsaveopt)
  (let ((rfbm (logand (x86-xcr cpu 0) (logior (wrap 32 rax) (ash (wrap 32 rdx) 32)))))
    (x86-xsave-area cpu dest-ea rfbm 0)))

(defx86 xsaveopt64.mem "NP REX.W + 0F AE /6"
  ((dest :rm mem 64 :rw :mem 8))
  (:asm "XSAVEOPT64 mem") (:page "XSAVEOPT") (:opsize 64) (:cpuid :xsaveopt)
  (let ((rfbm (logand (x86-xcr cpu 0) (logior (wrap 32 rax) (ash (wrap 32 rdx) 32)))))
    (x86-xsave-area cpu dest-ea rfbm 0)))

(defx86 xsavec.mem "NP 0F C7 /4"
  ((dest :rm mem 64 :w :mem 8))
  (:asm "XSAVEC mem") (:page "XSAVEC") (:opsize 32) (:cpuid :xsavec)
  (let ((rfbm (logand (x86-xcr cpu 0) (logior (wrap 32 rax) (ash (wrap 32 rdx) 32)))))
    (x86-xsave-area cpu dest-ea rfbm 1)))

(defx86 xsavec64.mem "NP REX.W + 0F C7 /4"
  ((dest :rm mem 64 :w :mem 8))
  (:asm "XSAVEC64 mem") (:page "XSAVEC") (:opsize 64) (:cpuid :xsavec)
  (let ((rfbm (logand (x86-xcr cpu 0) (logior (wrap 32 rax) (ash (wrap 32 rdx) 32)))))
    (x86-xsave-area cpu dest-ea rfbm 1)))

(defx86 xrstor.mem "NP 0F AE /5"
  ((src :rm mem 64 :r :mem 8))
  (:asm "XRSTOR mem") (:page "XRSTOR") (:opsize 32) (:cpuid :xsave)
  (let* ((xcr0 (x86-xcr cpu 0))
         (rfbm (logand xcr0 (logior (wrap 32 rax) (ash (wrap 32 rdx) 32)))))
    (x86-xrstor-area cpu src-ea rfbm xcr0)))

(defx86 xrstor64.mem "NP REX.W + 0F AE /5"
  ((src :rm mem 64 :r :mem 8))
  (:asm "XRSTOR64 mem") (:page "XRSTOR") (:opsize 64) (:cpuid :xsave)
  (let* ((xcr0 (x86-xcr cpu 0))
         (rfbm (logand xcr0 (logior (wrap 32 rax) (ash (wrap 32 rdx) 32)))))
    (x86-xrstor-area cpu src-ea rfbm xcr0)))

;;; ---- RDTSCP, RDPID, RDRAND, RDSEED -------------------------------------------------------

(defx86 rdtscp "0F 01 F9" ()
  (:asm "RDTSCP") (:page "RDTSCP") (:opsize 32)
  (let ((ts (x86-tsc cpu)))
    (psetq rax (wrap 32 ts)
           rdx (wrap 32 (ash ts -32))
           rcx (wrap 32 (x86-tsc-aux cpu)))))

(defx86 rdpid.r64 "F3 0F C7 /7"
  ((dest :rm gpr 64 :w))
  (:asm "RDPID r64") (:page "RDPID") (:opsize 64) (:cpuid :rdpid)
  (setq dest (wrap 32 (x86-tsc-aux cpu))))

(defx86 rdrand.r16 "NFx 0F C7 /6"
  ((dest :rm gpr 16 :w))
  (:asm "RDRAND r16") (:page "RDRAND") (:opsize 16) (:cpuid :rdrand)
  (setq dest (wrap 16 (x86-rdrand cpu)) cf 1 of 0 sf 0 zf 0 af 0 pf 0))

(defx86 rdrand.r32 "NFx 0F C7 /6"
  ((dest :rm gpr 32 :w))
  (:asm "RDRAND r32") (:page "RDRAND") (:opsize 32) (:cpuid :rdrand)
  (setq dest (wrap 32 (x86-rdrand cpu)) cf 1 of 0 sf 0 zf 0 af 0 pf 0))

(defx86 rdrand.r64 "NFx REX.W + 0F C7 /6"
  ((dest :rm gpr 64 :w))
  (:asm "RDRAND r64") (:page "RDRAND") (:opsize 64) (:cpuid :rdrand)
  (setq dest (wrap 64 (x86-rdrand cpu)) cf 1 of 0 sf 0 zf 0 af 0 pf 0))

(defx86 rdseed.r16 "NFx 0F C7 /7"
  ((dest :rm gpr 16 :w))
  (:asm "RDSEED r16") (:page "RDSEED") (:opsize 16) (:cpuid :rdseed)
  (setq dest (wrap 16 (x86-rdseed cpu)) cf 1 of 0 sf 0 zf 0 af 0 pf 0))

(defx86 rdseed.r32 "NFx 0F C7 /7"
  ((dest :rm gpr 32 :w))
  (:asm "RDSEED r32") (:page "RDSEED") (:opsize 32) (:cpuid :rdseed)
  (setq dest (wrap 32 (x86-rdseed cpu)) cf 1 of 0 sf 0 zf 0 af 0 pf 0))

(defx86 rdseed.r64 "NFx REX.W + 0F C7 /7"
  ((dest :rm gpr 64 :w))
  (:asm "RDSEED r64") (:page "RDSEED") (:opsize 64) (:cpuid :rdseed)
  (setq dest (wrap 64 (x86-rdseed cpu)) cf 1 of 0 sf 0 zf 0 af 0 pf 0))

;;; ---- User Interrupts (TESTUI, UIRET) -----------------------------------------------------

(defx86 testui "F3 0F 01 ED" ()
  (:asm "TESTUI") (:page "TESTUI") (:opsize 32) (:cpuid :uintr)
  (setq cf (logand (x86-uif cpu) 1) zf 0 af 0 of 0 pf 0 sf 0))

(defx86 uiret "F3 0F 01 EC" ()
  (:asm "UIRET") (:page "UIRET") (:opsize 32) (:cpuid :uintr)
  (let ((new-rip (mem 64 rsp))
        (new-rflags (mem 64 (wrap 64 (+ rsp 8))))
        (new-rsp (mem 64 (wrap 64 (+ rsp 16)))))
    (setq rip new-rip
          rsp new-rsp
          cf (bit-at new-rflags 0)
          pf (bit-at new-rflags 2)
          af (bit-at new-rflags 4)
          zf (bit-at new-rflags 6)
          sf (bit-at new-rflags 7)
          of (bit-at new-rflags 11))
    (set-reg-fields rflags df (bit-at new-rflags 10))
    (setf (x86-uif cpu) 1)))

;;; ---- TSX / RTM / TSXLDTRK (XTEST, XABORT, XEND, XSUSLDTRK, XRESLDTRK) --------------------

(defx86 xtest "NP 0F 01 D6" ()
  (:asm "XTEST") (:page "XTEST") (:opsize 32) (:cpuid :hle :rtm)
  (setq zf (if (= (x86-rtm-active cpu) 0) 1 0) cf 0 of 0 sf 0 af 0 pf 0))

(defx86 xabort.imm8 "C6 F8 ib"
  ((src :imm imm 8 :r :sext 32))
  (:asm "XABORT imm8") (:page "XABORT") (:opsize 32) (:cpuid :rtm)
  ;; outside an RTM transaction, XABORT is treated as a NOP ([SDM] Vol. 2C, XABORT)
  nil)

(defx86 xend "NP 0F 01 D5" ()
  (:asm "XEND") (:page "XEND") (:opsize 32) (:cpuid :rtm)
  ;; outside an RTM transaction, XEND raises #GP(0) ([SDM] Vol. 2C, XEND)
  (when (= (x86-rtm-active cpu) 0) (raise :protection)))

(defx86 xsusldtrk "F2 0F 01 E8" ()
  (:asm "XSUSLDTRK") (:page "XSUSLDTRK") (:opsize 32) (:cpuid :tsxldtrk)
  ;; outside an RTM transaction, XSUSLDTRK is treated as a NOP ([SDM] Vol. 2C, XSUSLDTRK)
  nil)

(defx86 xresldtrk "F2 0F 01 E9" ()
  (:asm "XRESLDTRK") (:page "XRESLDTRK") (:opsize 32) (:cpuid :tsxldtrk)
  ;; outside an RTM transaction, XRESLDTRK is treated as a NOP ([SDM] Vol. 2C, XRESLDTRK)
  nil)

;;; ---- CET user-mode shadow stack, Intel PT, LOCK ------------------------------------------

(defx86 incsspd.r32 "F3 0F AE /5"
  ((src :rm gpr 32 :r))
  (:asm "INCSSPD r32") (:page "INCSSPD/INCSSPQ") (:opsize 32) (:cpuid :cet-ss)
  ;; treated as NOP when CR4.CET = 0 or shadow stack is disabled ([SDM] Vol. 2A, INCSSPD/INCSSPQ)
  nil)

(defx86 incsspq.r64 "F3 REX.W 0F AE /5"
  ((src :rm gpr 64 :r))
  (:asm "INCSSPQ r64") (:page "INCSSPD/INCSSPQ") (:opsize 64) (:cpuid :cet-ss)
  ;; treated as NOP when CR4.CET = 0 or shadow stack is disabled ([SDM] Vol. 2A, INCSSPD/INCSSPQ)
  nil)

(defx86 saveprevssp "F3 0F 01 EA" ()
  (:asm "SAVEPREVSSP") (:page "SAVEPREVSSP") (:opsize 32) (:cpuid :cet-ss)
  ;; #UD when CR4.CET = 0 or shadow stack is disabled ([SDM] Vol. 2B, SAVEPREVSSP)
  (raise :illegal))

(defx86 ptwrite.r32/m32 "F3 0F AE /4"
  ((src :rm gpr 32 :r :mem 32))
  (:asm "PTWRITE r32/m32") (:page "PTWRITE") (:opsize 32) (:cpuid :ptwrite)
  ;; no architectural state change when Intel PT tracing is disabled ([SDM] Vol. 2B, PTWRITE)
  nil)

(defx86 lock "F0" ()
  (:asm "LOCK") (:page "LOCK") (:opsize 32)
  ;; bus-lock prefix (consumed by guest.lisp's prefix loop; no architectural register/flag effect)
  nil)

;;; ---- User-mode timed wait instructions (MONITORX, MWAITX, TPAUSE) ------------------------

(defx86 monitorx "0F 01 FA"
  ((addr :fixed gpr 64 :r :fixed 0)
   (ext :fixed gpr 32 :r :fixed 1)
   (hints :fixed gpr 32 :r :fixed 2))
  (:asm "MONITORX") (:page "MONITORX") (:opsize 32) (:cpuid :mwaitx)
  ;; arm the write-back address monitor range in RAX with extensions in ECX and hints in EDX ([APM] Vol. 3)
  nil)

(defx86 mwaitx "0F 01 FB"
  ((hints :fixed gpr 32 :r :fixed 0)
   (timeout :fixed gpr 32 :r :fixed 3)
   (ext :fixed gpr 32 :r :fixed 1))
  (:asm "MWAITX") (:page "MWAITX") (:opsize 32) (:cpuid :mwaitx)
  ;; low-power monitored wait with optional TSC timeout in EBX ([APM] Vol. 3)
  nil)

(defx86 tpause "66 0F AE /6"
  ((ctrl :rm gpr 32 :r)
   (hi :fixed gpr 32 :r :fixed 2)
   (lo :fixed gpr 32 :r :fixed 0))
  (:asm "TPAUSE r32") (:page "TPAUSE") (:opsize 32) (:cpuid :waitpkg)
  ;; timed pause until TSC reaches EDX:EAX ([SDM] Vol. 2B, TPAUSE)
  (setq cf 0 zf 0 pf 0 af 0 sf 0 of 0))
