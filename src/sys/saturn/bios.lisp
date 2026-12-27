;;;; bios.lisp - Saturn HLE BIOS Work RAM vector table (06000000h..060003FFh), SCU IRQ dispatch and BUP services.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; When no real 512 KiB Saturn Boot ROM is loaded (*bios-loaded* = 0), bios-install-hle
;;;; installs standard Saturn BIOS vectors and SH-2 trampolines ([LIBYAUL] bios.h /
;;;; scu/ic.h / bup/bup.h, [YABAUSE] bios.c, [JOENGINE] backup.c):
;;;;   - 06000100h..0600017Fh: SCU IRQ vectors 40h..5Fh -> Boot ROM SH-2 wrappers (00000400h..000005FFh)
;;;;     that save R0..R7/PR/MACH/MACL, call the SYS_SETUINT handler in 06000900h + vec*4,
;;;;     restore regs, and execute RTE.
;;;;   - 0600026Ch..06000358h: SYS_EXECDMP, SYS_CHKMPEG, SYS_CHGUIPR, SYS_CDINIT1/2,
;;;;     SYS_SETUINT/GETUINT, SYS_SETSINT/GETSINT, SYS_CHGSYSCK/GETSYSCK, SYS_TASSEM/CLRSEM,
;;;;     SYS_SETSCUIM/CHGSCUIM/GETSCUIM, BUP_VECTOR, BUP_Init -> Boot ROM RTS;NOP stubs
;;;;     (00000800h..0000086Ch) intercepted by saturn-bios-call.

(in-package :sys.saturn)

(defconstant +bios-stub-base+    #x00000800)
(defconstant +bios-stub-end+     #x00000870)
(defconstant +bios-empty-rts+    #x0000083C) ; empty RTS; NOP handler for unassigned SYS_SETUINT slots
(defconstant +bios-irq-stubs+    #x00000400) ; 32 x 8-byte per-vector entry stubs (vecs 40h..5Fh)
(defconstant +bios-irq-common+   #x00000500) ; common SCU IRQ trampoline (save -> JSR user -> restore -> RTE)
(defconstant +bios-slave-idle+   #x00000680) ; default Slave SH-2 idle loop (BRA self; NOP)
(defconstant +bios-empty-rte+    #x00000684) ; default RTE; NOP exception handler
(defconstant +bios-frt-ici-rte+  #x00000688) ; default Slave FRT ICI handler (clears FTCSR.ICF, RTE)

;; Stub addresses in Boot ROM (each holds 000Bh 0009h = RTS; NOP)
(defconstant +bios-fn-execdmp+   #x00000800)
(defconstant +bios-fn-chkmpeg+   #x00000804)
(defconstant +bios-fn-chguipr+   #x00000808)
(defconstant +bios-fn-cdinit2+   #x0000080C)
(defconstant +bios-fn-cdinit1+   #x00000810)
(defconstant +bios-fn-setuint+   #x00000814)
(defconstant +bios-fn-getuint+   #x00000818)
(defconstant +bios-fn-setsint+   #x0000081C)
(defconstant +bios-fn-getsint+   #x00000820)
(defconstant +bios-fn-chgsysck+  #x00000824)
(defconstant +bios-fn-tassem+    #x00000828)
(defconstant +bios-fn-clrsem+    #x0000082C)
(defconstant +bios-fn-setscuim+  #x00000830)
(defconstant +bios-fn-chgscuim+  #x00000834)
(defconstant +bios-fn-bup-init+  #x00000838)

;; BUP jump-table stubs
(defconstant +bios-fn-bup-selpart+ #x00000840)
(defconstant +bios-fn-bup-format+  #x00000844)
(defconstant +bios-fn-bup-stat+    #x00000848)
(defconstant +bios-fn-bup-write+   #x0000084C)
(defconstant +bios-fn-bup-read+    #x00000850)
(defconstant +bios-fn-bup-delete+  #x00000854)
(defconstant +bios-fn-bup-dir+     #x00000858)
(defconstant +bios-fn-bup-verify+  #x0000085C)
(defconstant +bios-fn-bup-getdate+ #x00000860)
(defconstant +bios-fn-bup-setdate+ #x00000864)

;; BUP status codes ([LIBYAUL] bup/bup.h)
(defconstant +bup-ok+          0)
(defconstant +bup-non+         1)
(defconstant +bup-unformat+    2)
(defconstant +bup-not-found+   5)

(declaim (type u8 *bios-loaded*)
         (type u32 *bios-calls*))
(defparameter *bios-loaded* 0)
(defparameter *bios-calls* 0)

(defun bios-emit16 (addr word)
  (declare (type u32 addr) (type u16 word))
  (mem-write 16 (+ +bios-base+ addr) word)
  nil)

(defun bios-emit32 (addr word)
  (declare (type u32 addr word))
  (mem-write 32 (+ +bios-base+ addr) word)
  nil)

(defun bios-wram32 (addr word)
  (declare (type u32 addr word))
  (mem-write 32 (+ +wramh-base+ (logand addr #xFFFFF)) word)
  nil)

(defun bios-wram-r32 (addr)
  (declare (type u32 addr))
  (mem-read 32 (+ +wramh-base+ (logand addr #xFFFFF))))

(defun bios-install-irq-wrapper ()
  "Install SH-2 SCU IRQ entry stubs (00000400h..000004FFh) and common dispatcher (00000500h)."
  ;; Each vector i (0..31 -> vec 40h..5Fh) at 00000400h + i*8:
  ;;   +0: mov.l r0, @-r15        (2F06)
  ;;   +2: bra   +bios-irq-common+ (Axxx)  disp = (common - (pc + 4)) >> 1
  ;;   +4: mov   #(40h + i), r0   (E0xx)  (delay slot)
  (dotimes (i 32)
    (let* ((pc (+ +bios-irq-stubs+ (* i 8)))
           (disp (logand (ash (- +bios-irq-common+ (+ pc 6)) -1) #x0FFF)))
      (declare (type u32 pc disp))
      (bios-emit16 pc       #x2F06)
      (bios-emit16 (+ pc 2) (wrap 16 (logior #xA000 disp)))
      (bios-emit16 (+ pc 4) (wrap 16 (logior #xE000 (+ #x40 i))))
      (bios-emit16 (+ pc 6) #x0009)))
  ;; Common dispatcher at 00000500h:
  ;; Save R1..R7, PR, MACH, MACL; clear SCU IST bit for vec R0; call *(06000900h + R0*4); restore; RTE.
  (let ((p +bios-irq-common+))
    (declare (type u32 p))
    ;; Save R1..R7, PR, MACH, MACL (10 longs)
    (bios-emit16 p #x2F16) (setq p (+ p 2)) ; mov.l r1, @-r15
    (bios-emit16 p #x2F26) (setq p (+ p 2)) ; mov.l r2, @-r15
    (bios-emit16 p #x2F36) (setq p (+ p 2)) ; mov.l r3, @-r15
    (bios-emit16 p #x2F46) (setq p (+ p 2)) ; mov.l r4, @-r15
    (bios-emit16 p #x2F56) (setq p (+ p 2)) ; mov.l r5, @-r15
    (bios-emit16 p #x2F66) (setq p (+ p 2)) ; mov.l r6, @-r15
    (bios-emit16 p #x2F76) (setq p (+ p 2)) ; mov.l r7, @-r15
    (bios-emit16 p #x4F22) (setq p (+ p 2)) ; sts.l pr, @-r15
    (bios-emit16 p #x4F02) (setq p (+ p 2)) ; sts.l mach, @-r15
    (bios-emit16 p #x4F12) (setq p (+ p 2))) ; sts.l macl, @-r15
  ;; Emit clean verified SH-2 machine words directly at 00000514h..00000554h:
  ;;   500: 2F16  mov.l r1, @-r15
  ;;   502: 2F26  mov.l r2, @-r15
  ;;   504: 2F36  mov.l r3, @-r15
  ;;   506: 2F46  mov.l r4, @-r15
  ;;   508: 2F56  mov.l r5, @-r15
  ;;   50A: 2F66  mov.l r6, @-r15
  ;;   50C: 2F76  mov.l r7, @-r15
  ;;   50E: 4F22  sts.l pr, @-r15
  ;;   510: 4F02  sts.l mach, @-r15
  ;;   512: 4F12  sts.l macl, @-r15
  ;;   514: 70C0  add   #-64, r0          ; r0 = vec - 40h (0..31)
  ;;   516: 4008  shll2 r0                ; r0 = (vec - 40h) * 4
  ;;   518: D10C  mov.l @(0x54C), r1      ; r1 = 00000600h (IST clear mask table)
  ;;   51A: 021E  mov.l @(r0, r1), r2     ; r2 = ~(1 << ist_bit)
  ;;   51C: D30C  mov.l @(0x550), r3      ; r3 = 25FE00A4h (SCU IST)
  ;;   51E: 2322  mov.l r2, @r3           ; clear SCU IST bit (w0c)
  ;;   520: D10C  mov.l @(0x554), r1      ; r1 = 06000A00h (user table for vec 40h..5Fh)
  ;;   522: 021E  mov.l @(r0, r1), r2     ; r2 = user handler ptr
  ;;   524: 420B  jsr   @r2               ; call user handler (returns via RTS)
  ;;   526: 0009  nop
  ;;   528: 4F16  lds.l @r15+, macl
  ;;   52A: 4F06  lds.l @r15+, mach
  ;;   52C: 4F26  lds.l @r15+, pr
  ;;   52E: 67F6  mov.l @r15+, r7
  ;;   530: 66F6  mov.l @r15+, r6
  ;;   532: 65F6  mov.l @r15+, r5
  ;;   534: 64F6  mov.l @r15+, r4
  ;;   536: 63F6  mov.l @r15+, r3
  ;;   538: 62F6  mov.l @r15+, r2
  ;;   53A: 61F6  mov.l @r15+, r1
  ;;   53C: 60F6  mov.l @r15+, r0
  ;;   53E: 002B  rte
  ;;   540: 0009  nop
  ;;   542..54A:  nop padding
  ;;   54C: 00000600 (IST clear mask table)
  ;;   550: 25FE00A4 (SCU IST)
  ;;   554: 06000A00 (SYS_SETUINT table base for vec 40h)
  ;; Check PC-relative displacements:
  ;;   at 518: ((518 & ~3) + 4) + 12*4 = 51C + 30 = 54C  (D10C)
  ;;   at 51C: ((51C & ~3) + 4) + 12*4 = 520 + 30 = 550  (D30C)
  ;;   at 520: ((520 & ~3) + 4) + 12*4 = 524 + 30 = 554  (D10C)
  (bios-emit16 #x514 #x70C0)
  (bios-emit16 #x516 #x4008)
  (bios-emit16 #x518 #xD10C)
  (bios-emit16 #x51A #x021E)
  (bios-emit16 #x51C #xD30C)
  (bios-emit16 #x51E #x2322)
  (bios-emit16 #x520 #xD10C)
  (bios-emit16 #x522 #x021E)
  (bios-emit16 #x524 #x420B)
  (bios-emit16 #x526 #x0009)
  (bios-emit16 #x528 #x4F16)
  (bios-emit16 #x52A #x4F06)
  (bios-emit16 #x52C #x4F26)
  (bios-emit16 #x52E #x67F6)
  (bios-emit16 #x530 #x66F6)
  (bios-emit16 #x532 #x65F6)
  (bios-emit16 #x534 #x64F6)
  (bios-emit16 #x536 #x63F6)
  (bios-emit16 #x538 #x62F6)
  (bios-emit16 #x53A #x61F6)
  (bios-emit16 #x53C #x60F6)
  (bios-emit16 #x53E #x002B)
  (bios-emit16 #x540 #x0009)
  (bios-emit32 #x54C #x00000600)
  (bios-emit32 #x550 #x25FE00A4)
  (bios-emit32 #x554 #x06000A00)
  ;; IST clear mask table at 00000600h (32 longs: vec 40h..4Fh -> bits 0..15, vec 50h..5Fh -> bits 16..31)
  (dotimes (i 32)
    (let ((mask (wrap 32 (lognot (ash 1 i)))))
      (declare (type u32 mask))
      (bios-emit32 (+ #x600 (* i 4)) mask)))
  nil)

(defun bios-install-hle ()
  "Populate Saturn HLE Boot ROM stubs and Work RAM-H vector table (06000000h..06000BFFh)."
  (when (/= *bios-loaded* 0) (return-from bios-install-hle nil))
  (setq *bios-calls* 0)
  ;; Write RTS; NOP at every 4-byte stub slot from 00000800h..0000086Ch
  (let ((a +bios-stub-base+))
    (declare (type u32 a))
    (loop while (< a +bios-stub-end+) do
      (bios-emit16 a #x000B)            ; rts
      (bios-emit16 (+ a 2) #x0009)      ; nop
      (setq a (+ a 4))))
  (bios-install-irq-wrapper)
  ;; Slave SH-2 idle stub (00000680h): BRA -2; NOP
  (bios-emit16 +bios-slave-idle+ #xAFFE)
  (bios-emit16 (+ +bios-slave-idle+ 2) #x0009)
  ;; Default RTE; NOP stub (00000684h)
  (bios-emit16 +bios-empty-rte+ #x002B)
  (bios-emit16 (+ +bios-empty-rte+ 2) #x0009)
  ;; Default FRT ICI stub (00000688h): clear FTCSR bit 7 at FFFFFE11h and RTE
  (bios-emit16 #x688 #x2F06)            ; mov.l r0, @-r15
  (bios-emit16 #x68A #x2F16)            ; mov.l r1, @-r15
  (bios-emit16 #x68C #xD103)            ; mov.l @(0x69C), r1
  (bios-emit16 #x68E #x6010)            ; mov.b @r1, r0
  (bios-emit16 #x690 #xC97F)            ; and #0x7F, r0
  (bios-emit16 #x692 #x2100)            ; mov.b r0, @r1
  (bios-emit16 #x694 #x61F6)            ; mov.l @r15+, r1
  (bios-emit16 #x696 #x60F6)            ; mov.l @r15+, r0
  (bios-emit16 #x698 #x002B)            ; rte
  (bios-emit16 #x69A #x0009)            ; nop
  (bios-emit32 #x69C #xFFFFFE11)
  ;; Clear Work RAM-H BIOS area 06000000h..06000BFFh
  (guest-zero +wramh-base+ #xC00)
  ;; Install default Master SH-2 SCU vectors 40h..5Fh (06000100h..0600017Ch) -> IRQ wrappers
  ;; and default empty RTS user handlers at 06000A00h..06000A7Ch (06000900h + vec*4)
  (dotimes (i 32)
    (bios-wram32 (+ #x06000100 (* i 4)) (+ +bios-irq-stubs+ (* i 8)))
    (bios-wram32 (+ #x06000A00 (* i 4)) +bios-empty-rts+))
  ;; Install default Slave SH-2 exception/IRQ vectors (06000400h..060005FCh)
  (dotimes (i 128)
    (bios-wram32 (+ #x06000400 (* i 4)) +bios-empty-rte+))
  (bios-wram32 (+ #x06000400 (* #x64 4)) +bios-frt-ici-rte+)
  ;; Boot ROM Master ready signature ("2RDY") and default Slave entry vector 94h (06000250h) ([ERINGS], [LIBYAUL])
  (bios-wram32 #x06000240 #x32524459)
  (bios-wram32 #x06000250 +bios-slave-idle+)
  ;; Install BIOS system service pointers (0600026Ch..06000358h)
  (bios-wram32 #x0600026C +bios-fn-execdmp+)
  (bios-wram32 #x06000274 +bios-fn-chkmpeg+)
  (bios-wram32 #x06000280 +bios-fn-chguipr+)
  (bios-wram32 #x0600029C +bios-fn-cdinit2+)
  (bios-wram32 #x060002DC +bios-fn-cdinit1+)
  (bios-wram32 #x06000300 +bios-fn-setuint+)
  (bios-wram32 #x06000304 +bios-fn-getuint+)
  (bios-wram32 #x06000310 +bios-fn-setsint+)
  (bios-wram32 #x06000314 +bios-fn-getsint+)
  (bios-wram32 #x06000320 +bios-fn-chgsysck+)
  (bios-wram32 #x06000324 0)            ; SYS_GETSYSCK: 0 = 26.8 MHz / 320-dot
  (bios-wram32 #x06000330 +bios-fn-tassem+)
  (bios-wram32 #x06000334 +bios-fn-clrsem+)
  (bios-wram32 #x06000340 +bios-fn-setscuim+)
  (bios-wram32 #x06000344 +bios-fn-chgscuim+)
  (bios-wram32 #x06000348 #x0000BFFF)   ; SYS_GETSCUIM: all SCU IRQs masked
  (bios-wram32 #x06000354 0)            ; BUP_VECTOR: populated by BUP_Init
  (bios-wram32 #x06000358 +bios-fn-bup-init+)
  ;; Real Saturn BIOS initializes VDP2 SPCTL (mixed RGB+palette, Type 0) and PRISA (sprite priority 7) [YMIR]
  (vdp2-write16 #x0E0 #x0020)
  (vdp2-write16 #x0F0 #x0707)
  nil)

(defun saturn-slave-on ()
  "Handle SMPC 02h SSHON: start Slave SH-2 from Boot ROM reset vector (LLE) or 06000250h (HLE) [ERINGS], [YABAUSE]."
  (let ((rom-pc (sat-read32 0))
        (rom-sp (sat-read32 4))
        (hle-pc (sat-read32 #x06000250)))
    (declare (type u32 rom-pc rom-sp hle-pc))
    (if (or (= *bios-loaded* 1)
            (and (/= rom-pc 0) (= hle-pc +bios-slave-idle+)))
        (isa.sh::sh2-start *ssh2* rom-pc (if (/= rom-sp 0) rom-sp #x060FC000))
        (let* ((entry (if (/= hle-pc 0) hle-pc +bios-slave-idle+))
               (sp-raw (sat-read32 #x060002AC))
               (sp (cond ((= sp-raw 0) #x06001000)
                         ((logbitp 31 sp-raw) (logior #x06000000 (logand sp-raw #xFFFF)))
                         (t sp-raw))))
          (declare (type u32 entry sp-raw sp))
          (isa.sh::sh2-start *ssh2* entry sp)
          (setf (sh-vbr *ssh2*) #x06000400
                (sh-sr *ssh2*) 0
                (aref *frt-tier* 1) #x81
                (aref *intc-iprb* 1) #x0F00
                (aref *intc-vcrc* 1) #x6465)
          (bios-wram32 #x06000244 #x32524453)
          (sat-update-frt-irq 1))))
  (setq *ssh2-on* 1)
  nil)

;;; ---- HLE BIOS service dispatch (SH-2 C ABI: R4..R7 args, R0 return) ----------------------

(defun saturn-bios-call (pc)
  "Execute the Saturn HLE BIOS service stub at PC before Master SH-2 runs its RTS; NOP."
  (declare (type u32 pc))
  (let* ((r (sh-r *msh2*))
         (r4 (aref r 4))
         (r5 (aref r 5))
         (r6 (aref r 6)))
    (declare (type u32 r4 r5 r6))
    (setq *bios-calls* (+ *bios-calls* 1))
    (say 3 "bios: " (hex pc 8) " r4=" (hex r4 8) " r5=" (hex r5 8) " r6=" (hex r6 8))
    (cond
      ;; 06000300h SYS_SETUINT(vec=R4, fn=R5)
      ((= pc +bios-fn-setuint+)
       (let ((vec (logand r4 #xFF)))
         (declare (type u32 vec))
         (when (and (>= vec #x40) (< vec #x60))
           (let ((fn (if (= r5 0) +bios-empty-rts+ r5)))
             (declare (type u32 fn))
             (bios-wram32 (+ #x06000900 (* vec 4)) fn)
             (bios-wram32 (+ #x06000000 (* vec 4)) (+ +bios-irq-stubs+ (* (- vec #x40) 8)))))))

      ;; 06000304h SYS_GETUINT(vec=R4) -> R0
      ((= pc +bios-fn-getuint+)
       (let ((vec (logand r4 #xFF)))
         (declare (type u32 vec))
         (setf (aref r 0) (if (and (>= vec #x40) (< vec #x60))
                              (let ((v (bios-wram-r32 (+ #x06000900 (* vec 4)))))
                                (declare (type u32 v))
                                (if (= v +bios-empty-rts+) 0 v))
                              0))))

      ;; 06000310h SYS_SETSINT(vec=R4, fn=R5)
      ((= pc +bios-fn-setsint+)
       (let* ((is-slave (if (/= (logand r4 #x100) 0) 1 0))
              (vec (logand r4 #xFF))
              (base (if (= is-slave 1) #x06000400 (sh-vbr *msh2*)))
              (fn (if (= r5 0)
                      (cond ((and (= is-slave 0) (>= vec #x40) (< vec #x60))
                             (+ +bios-irq-stubs+ (* (- vec #x40) 8)))
                            ((and (= is-slave 0) (= vec #x94))
                             +bios-slave-idle+)
                            ((and (= is-slave 1) (= vec #x64))
                             +bios-frt-ici-rte+)
                            ((= is-slave 1)
                             +bios-empty-rte+)
                            (t +bios-empty-rte+))
                      r5)))
         (declare (type u8 is-slave) (type u32 vec base fn))
         (sat-write32 (wrap 32 (+ base (* vec 4))) fn)))

      ;; 06000314h SYS_GETSINT(vec=R4) -> R0
      ((= pc +bios-fn-getsint+)
       (let* ((is-slave (if (/= (logand r4 #x100) 0) 1 0))
              (vec (logand r4 #xFF))
              (base (if (= is-slave 1) #x06000400 (sh-vbr *msh2*))))
         (declare (type u8 is-slave) (type u32 vec base))
         (setf (aref r 0) (sat-read32 (wrap 32 (+ base (* vec 4)))))))

      ;; 06000320h SYS_CHGSYSCK(mode=R4: 0=26.8MHz/320, 1=28.6MHz/352)
      ((= pc +bios-fn-chgsysck+)
       (let ((mode (logand r4 1)))
         (declare (type u32 mode))
         (bios-wram32 #x06000324 mode)
         (setq *smpc-dotsel* (wrap 8 mode))
         ;; Restore saved SCU IMS from 06000348h
         (scu-write32 #xA0 (bios-wram-r32 #x06000348))))

      ;; 06000330h SYS_TASSEM(num=R4) -> R0 (1=acquired, 0=busy)
      ((= pc +bios-fn-tassem+)
       (let* ((addr (+ +wramh-base+ #xB00 (logand r4 #xFF)))
              (old (mem-read 8 addr)))
         (declare (type u32 addr) (type u8 old))
         (if (= old 0)
             (progn (mem-write 8 addr #x80) (setf (aref r 0) 1))
             (setf (aref r 0) 0))))

      ;; 06000334h SYS_CLRSEM(num=R4)
      ((= pc +bios-fn-clrsem+)
       (mem-write 8 (+ +wramh-base+ #xB00 (logand r4 #xFF)) 0))

      ;; 06000340h SYS_SETSCUIM(mask=R4)
      ((= pc +bios-fn-setscuim+)
       (bios-wram32 #x06000348 r4)
       (scu-write32 #xA0 r4)
       (when (= (logand r4 #x8000) 0)
         (scu-write32 #xA8 1)))

      ;; 06000344h SYS_CHGSCUIM(and_mask=R4, or_mask=R5) ([LIBYAUL] scu/ic.h, [ERINGS] system_services.md)
      ((= pc +bios-fn-chgscuim+)
       (let* ((cur (bios-wram-r32 #x06000348))
              (nxt (logior (logand cur r4) r5))
              (ist (wrap 32 (sext 16 (logand (logior r4 r5) #xFFFF)))))
         (declare (type u32 cur nxt ist))
         (bios-wram32 #x06000348 nxt)
         (scu-write32 #xA0 nxt)
         (scu-write32 #xA4 ist)
         (when (= (logand (logior r4 r5) #x8000) 0)
           (scu-write32 #xA8 1))))

      ;; 06000280h SYS_CHGUIPR(table=R4)
      ((= pc +bios-fn-chguipr+)
       (dotimes (i 32)
         (bios-wram32 (+ #x06000A80 (* i 4)) (sat-read32 (wrap 32 (+ r4 (* i 4)))))))

      ;; 0600026Ch SYS_EXECDMP / 06000274h SYS_CHKMPEG / 0600029Ch/2DCh CDINIT
      ((= pc +bios-fn-execdmp+)
       (setq *saturn-stop* 1))
      ((= pc +bios-fn-chkmpeg+)
       (setf (aref r 0) 0))
      ((or (= pc +bios-fn-cdinit1+) (= pc +bios-fn-cdinit2+))
       nil)

      ;; 06000358h BUP_Init(lib=R4, work=R5, config=R6)
      ((= pc +bios-fn-bup-init+)
       (bios-wram32 #x06000354 r4)
       ;; Write 11-entry BUP jump table at lib (R4)
       (sat-write32 r4 0)
       (sat-write32 (wrap 32 (+ r4 #x04)) +bios-fn-bup-selpart+)
       (sat-write32 (wrap 32 (+ r4 #x08)) +bios-fn-bup-format+)
       (sat-write32 (wrap 32 (+ r4 #x0C)) +bios-fn-bup-stat+)
       (sat-write32 (wrap 32 (+ r4 #x10)) +bios-fn-bup-write+)
       (sat-write32 (wrap 32 (+ r4 #x14)) +bios-fn-bup-read+)
       (sat-write32 (wrap 32 (+ r4 #x18)) +bios-fn-bup-delete+)
       (sat-write32 (wrap 32 (+ r4 #x1C)) +bios-fn-bup-dir+)
       (sat-write32 (wrap 32 (+ r4 #x20)) +bios-fn-bup-verify+)
       (sat-write32 (wrap 32 (+ r4 #x24)) +bios-fn-bup-getdate+)
       (sat-write32 (wrap 32 (+ r4 #x28)) +bios-fn-bup-setdate+)
       ;; Fill BupConfig[3]: device 0 = internal 32 KiB (unit_id=1, partitions=1), 1 & 2 = none
       (when (/= r6 0)
         (sat-write16 r6 1)
         (sat-write16 (wrap 32 (+ r6 2)) 1)
         (sat-write16 (wrap 32 (+ r6 4)) 0)
         (sat-write16 (wrap 32 (+ r6 6)) 0)
         (sat-write16 (wrap 32 (+ r6 8)) 0)
         (sat-write16 (wrap 32 (+ r6 10)) 0)))

      ;; BUP jump-table services (internal 32 KiB Backup RAM = 512 blocks of 64 bytes)
      ((or (= pc +bios-fn-bup-selpart+) (= pc +bios-fn-bup-format+)
           (= pc +bios-fn-bup-write+) (= pc +bios-fn-bup-verify+))
       (setf (aref r 0) (if (= r4 0) +bup-ok+ +bup-non+)))
      ((= pc +bios-fn-bup-stat+)
       (if (= r4 0)
           (progn
             (when (/= r6 0)
               (sat-write32 r6 32768)                   ; totalsize
               (sat-write32 (wrap 32 (+ r6 4)) 512)     ; totalblock
               (sat-write32 (wrap 32 (+ r6 8)) 64)      ; blocksize
               (sat-write32 (wrap 32 (+ r6 12)) 32000)  ; freesize
               (sat-write32 (wrap 32 (+ r6 16)) 500)    ; freeblock
               (sat-write32 (wrap 32 (+ r6 20)) 490))   ; datanum
             (setf (aref r 0) +bup-ok+))
           (setf (aref r 0) +bup-non+)))
      ((or (= pc +bios-fn-bup-read+) (= pc +bios-fn-bup-delete+))
       (setf (aref r 0) (if (= r4 0) +bup-not-found+ +bup-non+)))
      ((= pc +bios-fn-bup-dir+)
       (setf (aref r 0) 0))
      ((= pc +bios-fn-bup-getdate+)
       (when (/= r5 0)
         (sat-write8 r5 16)                             ; year - 1980 (1996)
         (sat-write8 (wrap 32 (+ r5 1)) 1)              ; month
         (sat-write8 (wrap 32 (+ r5 2)) 1)              ; day
         (sat-write8 (wrap 32 (+ r5 3)) 0)              ; hour
         (sat-write8 (wrap 32 (+ r5 4)) 0)              ; min
         (sat-write8 (wrap 32 (+ r5 5)) 1)))            ; weekday
      ((= pc +bios-fn-bup-setdate+)
       (setf (aref r 0) 0))))
  nil)
