;;;; sys.lisp - the LoongArch system build: CSRs, translation, page faults, exception entry and return, timer, interrupts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Expected values are worked by hand from [LAREF] Vol. 1 (ch. 5: translation,
;;;; ch. 6: exceptions, ch. 7: the CSRs' fields) and, where the README says that
;;;; the ISA follows it, from [QEMU] target/loongarch.

(in-package :isa.loongarch)

(let ((ok t) (n 0) (cpu (make-loongarch)))
  (labels ((check (label got want)
             (incf n)
             (unless (eql got want)
               (setq ok nil)
               (format t "FAIL ~A: got ~X want ~X~%" label got want)))
           (reg (i) (aref (loongarch-r cpu) i))
           (set-r (i v) (setf (aref (loongarch-r cpu) i) v))
           (csr (i) (la-csr-read cpu i))
           (set-csr (i v) (la-csr-write cpu i v))
           (start (pc &optional (crmd 8))
             (setf (loongarch-pc cpu) pc (loongarch-exc cpu) +exc-none+ (loongarch-halted cpu) 0)
             (set-csr 0 crmd))
           ;; LINES at physical AT, executed from virtual PC
           (put (at lines)
             (loop for l in lines for i from 0 do (la-store 32 (+ at (* 4 i)) (if (stringp l) (la-asm l) l))))
           (go-on (count) (dotimes (i count) (la-step cpu))))

    ;; 1. reset, and CSR reads and writes
    (la-reset cpu)
    (check "reset pc" (loongarch-pc cpu) #x1C000000)
    (check "reset CRMD" (csr 0) 8)
    (check "reset ASID" (csr #x18) #xA0000)
    (check "PRCFG1" (csr #x21) #x72F8)
    (check "PRCFG3" (csr #x23) #x8073F2)
    (set-csr #x5 #xFFFFFFFFFFFFFFFF) (check "ESTAT: SWI only" (csr 5) 3) (set-csr 5 0)
    (set-csr #x18 #xFFFFFFFF) (check "ASID" (csr #x18) #xA03FF) (set-csr #x18 0)
    (set-csr #x1E 13) (check "STLBPS" (csr #x1E) 13)
    (set-csr #x1E 11) (check "STLBPS bad size" (csr #x1E) 13) (set-csr #x1E 12)
    (set-csr #x19 #x111000) (set-csr #x1A #x222000)
    (set-csr 7 #x1000) (check "PGD low" (csr #x1B) #x111000)
    (set-csr 7 #xFFFF000000001000) (check "PGD high" (csr #x1B) #x222000)
    (check "no such CSR" (csr #x90) 0)
    (put #x1000 '("csrwr $r4, 0x30" "csrxchg $r4, $r5, 0x30" "csrrd $r6, 0x30" "csrwr $r7, 0x20"))
    (set-csr #xC #x8000)                              ; EENTRY
    (start #x1000)
    (set-r 4 #x12340000) (set-r 5 #xFFFF)
    (go-on 1) (check "csrwr old" (reg 4) 0)
    (set-r 4 #xABCD)
    (go-on 1) (check "csrxchg old" (reg 4) #x12340000)
    (go-on 1) (check "csrrd" (reg 6) #x1234ABCD)
    (go-on 1)                                         ; CPUID is read-only: INE (13)
    (check "write of CPUID: pc" (loongarch-pc cpu) #x8000)
    (check "write of CPUID: ESTAT" (ash (csr 5) -16) 13)
    (check "write of CPUID: ERA" (csr 6) #x100C)

    ;; 2. syscall with vectors of 2^1 instructions: EENTRY + 11 * 8; PRMD; ERTN
    (put #x2000 '("syscall 5" "addi.d $r9, $r0, 1"))
    (put (+ #x8000 (* 11 8)) '("csrrd $r8, 6" "ertn"))
    (set-csr 4 #x10000)                               ; ECFG.VS = 1
    (set-csr 7 0)
    (start #x2000 #xF)                                ; DA, IE, PLV 3
    (go-on 1)
    (check "syscall vector" (loongarch-pc cpu) (+ #x8000 88))
    (check "syscall CRMD" (csr 0) 8)
    (check "syscall PRMD" (csr 1) 7)
    (check "syscall BADI" (csr 8) (la-asm "syscall 5"))
    (go-on 1) (check "handler reads ERA" (reg 8) #x2000)
    (set-csr 6 #x2004)
    (go-on 1) (check "ertn pc" (loongarch-pc cpu) #x2004)
    (check "ertn CRMD" (csr 0) #xF)
    (go-on 1) (check "after ertn" (reg 9) 1)
    ;; at PLV3: IPE (14), and a disabled FPU is FPD (15)
    (put #x2000 '("csrrd $r9, 0" "fadd.d $f0, $f0, $f0"))
    (start #x2000 #xB) (go-on 1)
    (check "IPE" (ash (csr 5) -16) 14)
    (check "IPE leaves rd" (reg 9) 1)
    (set-csr 2 0) (start #x2004) (go-on 1)
    (check "FPD" (ash (csr 5) -16) 15)
    (set-csr 2 1) (start #x2004) (go-on 1)
    (check "FPU enabled" (loongarch-pc cpu) #x2008)
    ;; FPE: 1.0 / 0.0 with the Z enable: Cause set, Flags and fd untouched
    (setf (aref (loongarch-f cpu) 1) #x3FF0000000000000 (aref (loongarch-f cpu) 2) 0
          (aref (loongarch-f cpu) 3) 77 (loongarch-fcsr cpu) 8)
    (put #x2000 '("fdiv.d $f3, $f1, $f2"))
    (start #x2000) (go-on 1)
    (check "FPE" (ash (csr 5) -16) 18)
    (check "FPE FCSR" (loongarch-fcsr cpu) #x08000008)
    (check "FPE leaves fd" (aref (loongarch-f cpu) 3) 77)

    ;; 3. mapped mode: a window for the code, the TLB for data
    (set-csr 4 0)
    (set-csr #x180 #x9000000000000011)                ; DMW0: VSEG 9, PLV0
    (set-csr #x88 #xA000)                             ; TLBRENTRY
    (put #x3000 '("ld.w $r10, $r11, 0" "st.w $r12, $r11, 4"))
    (la-store 32 #x55010 #x80000001)
    (set-r 11 #x400010) (set-r 12 #x99) (set-r 10 5)
    (start #x9000000000003000 #x10)                   ; PG, PLV0
    (go-on 1)                                         ; no entry: refill
    (check "refill pc" (loongarch-pc cpu) #xA000)
    (check "refill TLBRBADV" (csr #x89) #x400010)
    (check "refill TLBREHI" (logand (csr #x8E) #xFFFFFFFFFFFFE000) #x400000)
    (check "refill TLBRERA" (csr #x8A) #x9000000000003001)
    (check "refill CRMD" (csr 0) 8)
    (check "refill leaves rd" (reg 10) 5)
    ;; the refill handler: a 4 KiB pair, V D (even) and V (odd, clean) at PLV0
    (put #xA000 '("tlbfill" "ertn"))
    (set-csr #x8C #x55003) (set-csr #x8D #x66001)     ; TLBRELO0/1
    (set-csr #x8E (logior #x400000 12))
    (go-on 2)
    (check "ertn from refill: pc" (loongarch-pc cpu) #x9000000000003000)
    (check "ertn from refill: CRMD" (csr 0) #x10)
    (go-on 1) (check "ld.w through the TLB" (reg 10) #xFFFFFFFF80000001)
    (go-on 1) (check "st.w through the TLB" (la-load 32 #x55014) #x99)
    (flet ((fault (label line va plv crmd-pc want &optional (badv va))
             (put #x3000 (list line))
             (set-r 11 va)
             (set-csr 7 0)
             (start crmd-pc (logior #x10 plv))
             (go-on 1)
             (check label (ash (csr 5) -16) want)
             (check (concatenate 'string label " BADV") (csr 7) badv)
             (check (concatenate 'string label " rd") (reg 10) #xFFFFFFFF80000001)))
      (let ((pc #x9000000000003000))
        (fault "PME: a store to the clean page" "st.w $r12, $r11, 0" #x401000 0 pc 4)
        (check "PME stores nothing" (la-load 32 #x66000) 0)
        (fault "ADEM: not sign-extended" "ld.w $r10, $r11, 0" #x0001000000000000 0 pc (logior 8 (ash 1 6)))
        (fault "ALE: ll.w" "ll.w $r10, $r11, 0" #x400002 0 pc 9)
        ;; entries by TLBWR at index 2050: even V=0; odd V D PLV3 NR
        (set-csr #x10 (logior 2050 (ash 12 24))) (set-csr #x11 #x600000)
        (set-csr #x12 #x77002) (set-csr #x13 (logior (ash 1 61) #x7700F))
        (start pc) (la-tlbwr cpu)
        (fault "PIL: V = 0" "ld.w $r10, $r11, 0" #x600000 0 pc 1)
        (fault "PIS: V = 0" "st.w $r10, $r11, 0" #x600000 0 pc 2)
        (fault "PNR" "ld.w $r10, $r11, 0" #x601000 0 pc 5)
        ;; a store that crosses into a page with no permission stores nothing in the first
        (la-store 32 #x66FFC #x11111111)
        (set-csr #x10 (logior 2051 (ash 12 24))) (set-csr #x11 #x700000)
        (set-csr #x12 #x66003) (set-csr #x13 #x78001)
        (la-tlbwr cpu)
        (fault "crossing store" "st.w $r12, $r11, 0" #x700FFE 0 pc 4 #x701000)
        (check "crossing store: nothing written" (la-load 32 #x66FFC) #x11111111)
        ;; TLBSRCH and TLBRD
        (set-csr #x11 #x600000) (la-tlbsrch cpu)
        (check "tlbsrch" (csr #x10) (logior 2050 (ash 12 24)))
        (set-csr #x11 0) (la-tlbrd cpu)
        (check "tlbrd EHI" (csr #x11) #x600000)
        (check "tlbrd ELO1" (csr #x13) (logior (ash 1 61) #x7700F))
        ;; the ASID: an entry of 0 is not one of 5
        (set-csr #x18 5) (set-csr #x11 #x600000) (la-tlbsrch cpu)
        (check "tlbsrch other ASID" (ash (csr #x10) -31) 1)
        (set-csr #x18 0)
        ;; INVTLB 5: that page of ASID 0 alone
        (la-invtlb cpu 5 0 #x600000)
        (la-tlbsrch cpu) (check "invtlb 5" (ash (csr #x10) -31) 1)
        (set-csr #x11 #x700000) (la-tlbsrch cpu) (check "invtlb 5 keeps others" (ash (csr #x10) -31) 0)
        ;; privilege: PLV3 code in a PLV3 window may not read a PLV0 page
        (set-csr #x181 #x8000000000000008)
        (fault "PPI" "ld.w $r10, $r11, 0" #x700000 3 #x8000000000003000 7)))

    ;; 4. the page walk: LDDIR of level 1 and LDPTE. 4 KiB pages: PTbase 12 PTwidth 9, Dir1 base 21 width 9
    (set-csr #x1C (logior 12 (ash 9 5) (ash 21 10) (ash 9 15)))
    (setf (aref (loongarch-csr cpu) #x8A) 1           ; in a refill
          (aref (loongarch-csr cpu) #x89) #x603123)
    (la-store 64 (+ #x20000 (* 3 8)) #x21000)         ; directory entry 3
    (la-store 64 (+ #x21000 (* 2 8)) #x0010000088000003)  ; PTEs 2 and 3; a software bit at 52
    (la-store 64 (+ #x21000 (* 3 8)) #x89003)
    (put #x3000 '("lddir $r4, $r5, 1" "ldpte $r4, 0" "ldpte $r4, 1"))
    (set-r 5 #x20000) (start #x3000)
    (go-on 1) (check "lddir" (reg 4) #x21000)
    (go-on 2)
    (check "ldpte 0" (csr #x8C) #x88000003)
    (check "ldpte 1" (csr #x8D) #x89003)
    (check "ldpte PS" (logand (csr #x8E) 63) 12)
    ;; a 2 MiB page in directory 1 (its entry has bit 6, G is bit 12): two halves of 2^(12 + 9 - 1) bytes
    (la-ldpte cpu #x40001043 1)
    (check "ldpte huge 1" (csr #x8D) (+ #x40000043 (ash 1 20)))
    (check "ldpte huge PS" (logand (csr #x8E) 63) 20)
    (setf (aref (loongarch-csr cpu) #x8A) 0)

    ;; 5. the timer and interrupts: one shot of 8 ticks, line 11, vector 64 + 11
    (la-reset cpu)
    (set-csr #xC #x8000) (set-csr 4 (logior #x10000 (ash 1 11)))
    (put #x5000 '("idle 0" "addi.d $r9, $r0, 3"))
    (start #x5000 #xC)
    (set-csr #x41 9)
    (check "TVAL" (csr #x42) 8)
    (go-on 1) (check "idle" (loongarch-halted cpu) 1)
    (check "TVAL counts" (csr #x42) 7)
    (go-on 7) (check "expired" (logbitp 11 (csr 5)) t)
    (check "TVAL after" (csr #x42) #xFFFFFFFFFFFC)
    (go-on 1)
    (check "interrupt vector" (loongarch-pc cpu) (+ #x8000 (* 75 8)))
    (check "interrupt ERA" (csr 6) #x5004)
    (check "interrupt Ecode" (logand (ash (csr 5) -16) 63) 0)
    (check "interrupt CRMD" (csr 0) 8)
    (set-csr #x44 1) (check "TICLR" (csr 5) 0)

    ;; 6. LLbit over ERTN, and KLO
    (setf (loongarch-ll-valid cpu) 1) (la-ertn cpu)
    (check "ertn clears LLbit" (logand (csr #x60) 1) 0)
    (setf (loongarch-ll-valid cpu) 1) (set-csr #x60 4) (la-ertn cpu)
    (check "KLO keeps it once" (csr #x60) 1)
    (la-ertn cpu) (check "and not twice" (csr #x60) 0))

  (format t "~A ~D checks (LoongArch system build)~%" (if ok "PASS" "FAIL") n)
  (unless ok (error "loongarch_sys failed")))
