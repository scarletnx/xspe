;;;; csr.lisp - the control and status registers of a system build: names, reset values, reads, writes and their effects.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded only when XSPE_LOONGARCH_SYS is on (files.cmake), before any DEFLA
;;;; body; it turns *LA-SYS-ON* on. The registers are [LAREF] Vol. 1 ch. 7. Where
;;;; the manual leaves an implementation free, or the machine that this ISA is
;;;; compared with differs, the text follows [QEMU] target/loongarch (cpu-csr.h,
;;;; csr.c, cpu.c, tcg/csr_helper.c, tcg/timer.c) for its la464:
;;;;
;;;;   - a CSR that is not in the table reads 0 and ignores writes, and a write of
;;;;     a read-only one is INE; MERRCTL..MERRSAVE and the watchpoints are not in
;;;;     the table (no machine error is modelled, so ERTN's MERR case cannot occur);
;;;;   - a write is stored whole, reserved bits included, except where LA-CSR-WRITE
;;;;     names the register;
;;;;   - the performance counters are storage and count nothing.

(in-package :isa.loongarch)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *la-sys-on* t))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *la-csrs*
    '((crmd #x0) (prmd #x1) (euen #x2) (misc #x3 :ro) (ecfg #x4) (estat #x5) (era #x6) (badv #x7)
      (badi #x8 :ro) (eentry #xC) (tlbidx #x10) (tlbehi #x11) (tlbelo0 #x12) (tlbelo1 #x13)
      (asid #x18) (pgdl #x19) (pgdh #x1A) (pgd #x1B :ro) (pwcl #x1C) (pwch #x1D) (stlbps #x1E)
      (rvacfg #x1F) (cpuid #x20 :ro) (prcfg1 #x21 :ro) (prcfg2 #x22 :ro) (prcfg3 #x23 :ro)
      (save #x30 :rw 16) (tid #x40) (tcfg #x41) (tval #x42 :ro) (cntc #x43) (ticlr #x44)
      (llbctl #x60) (impctl1 #x80) (impctl2 #x81) (tlbrentry #x88) (tlbrbadv #x89) (tlbrera #x8A)
      (tlbrsave #x8B) (tlbrelo0 #x8C) (tlbrelo1 #x8D) (tlbrehi #x8E) (tlbrprmd #x8F)
      (merrctl #x90) (merrinfo1 #x91 :ro) (merrinfo2 #x92 :ro) (merrentry #x93) (merrera #x94) (merrsave #x95)
      (ctag #x98)
      (msgis #xA0 :rw 4) (msgir #xA4 :ro) (dmw #x180 :rw 4) (perf #x200 :rw 32)
      (dbg #x500) (dera #x501) (dsave #x502))
    "(name address [access count]): the CSRs that the model has"))

(defmacro define-la-csrs ()
  "+CSR-name+ for each, and (LA-CSR-KIND idx) -> 0 not there, 1 read and write, 2 read-only"
  `(progn
     ,@(loop for (name addr) in *la-csrs*
             unless (member name '(badv tid))        ; state.lisp has these two
               collect `(defconstant ,(intern (format nil "+CSR-~A+" name) :isa.loongarch) ,addr))
     (defun la-csr-kind (idx)
       (declare (type (unsigned-byte 32) idx))
       (cond ,@(loop for (nil addr access count) in *la-csrs*
                     for n = (or count 1)
                     collect `(,(if (= n 1) `(= idx ,addr) `(and (>= idx ,addr) (< idx ,(+ addr n))))
                               ,(if (eq access :ro) 2 1)))
             (t 0)))))

(define-la-csrs)

(defmacro la-csr (name)
  "the stored CSR NAME, a place, with no side effect"
  `(aref (loongarch-csr cpu) ,(intern (format nil "+CSR-~A+" name) :isa.loongarch)))

(defmacro la-csr-bits (name lsb width)
  `(ldb (byte ,width ,lsb) (la-csr ,name)))

(defmacro set-la-csr-bits (name lsb width value)
  `(setf (la-csr ,name)
         (logior (logand (la-csr ,name) ,(logxor #xFFFFFFFFFFFFFFFF (ash (1- (ash 1 width)) lsb)))
                 (ash (logand ,value ,(1- (ash 1 width))) ,lsb))))

(defmacro la-in-refill ()
  "TLBRERA.ISTLBR: the CPU is in the TLB refill exception"
  `(/= (logand (la-csr tlbrera) 1) 0))

(defconstant +la-palen-mask+ #xFFFFFFFFFFFF)          ; PALEN 48 (CPUCFG word 1)

(defun la-page-size-p (ps)
  "true when the MTLB can hold pages of 2^PS bytes (PRCFG2)"
  (declare (type (unsigned-byte 32) ps))
  (and (>= ps 12) (<= ps 29)))

(defun la-flush-translations (cpu)
  "forget what LA-TRANSLATE kept: the TLB, ASID, DMW or STLBPS changed"
  (declare (type loongarch cpu))
  (let ((g (wrap 32 (+ (loongarch-tc-gen cpu) 1))))
    (declare (type (unsigned-byte 32) g))
    (when (= g 0)
      (dotimes (i 512) (setf (aref (loongarch-tc-tag cpu) i) 0))
      (setq g 1))
    (setf (loongarch-tc-gen cpu) g))
  nil)

;;; ---- the constant timer ([LAREF] 7.6) --------------------------------------------------

(defconstant +la-timer-irq+ 11)                       ; ESTAT.IS bit of TI
(defconstant +la-ticks-mask+ #xFFFFFFFFFFFC)          ; TCFG.InitVal, 4 ticks a unit

(defun la-set-irq (cpu line level)
  "interrupt input LINE (0-14, ESTAT.IS's bit) to LEVEL"
  (declare (type loongarch cpu) (type (unsigned-byte 32) line level))
  (let ((bit (ash 1 (logand line 15))) (s (la-csr estat)))
    (declare (type (unsigned-byte 64) bit s))
    (setf (la-csr estat) (if (/= level 0) (logior s bit) (logand s (logxor bit #xFFFFFFFFFFFFFFFF)))))
  nil)

(defun la-timer-config (cpu v)
  "TCFG written: the count starts from InitVal, or stops"
  (declare (type loongarch cpu) (type (unsigned-byte 64) v))
  (setf (la-csr tcfg) v)
  (if (/= (logand v 1) 0)
      (setf (loongarch-timer-on cpu) 1
            (loongarch-timer-due cpu) (wrap 64 (+ (loongarch-timer cpu) (logand v +la-ticks-mask+)))
            (la-csr tval) (logand v +la-ticks-mask+))
      (setf (loongarch-timer-on cpu) 0
            (la-csr tval) 0))
  nil)

(defun la-timer-value (cpu)
  "TVAL: the ticks left; all ones in InitVal's bits after a one-shot count ended ([QEMU] tcg/timer.c)"
  (declare (type loongarch cpu))
  (if (= (loongarch-timer-on cpu) 1)
      (wrap 64 (- (loongarch-timer-due cpu) (loongarch-timer cpu)))
      (la-csr tval)))

(defun la-clock (cpu ticks)
  "the stable counter and the timer TICKS further (10 ns each at CPUCFG word 4's 100 MHz)"
  (declare (type loongarch cpu) (type (unsigned-byte 64) ticks))
  (setf (loongarch-timer cpu) (wrap 64 (+ (loongarch-timer cpu) ticks)))
  (when (and (= (loongarch-timer-on cpu) 1) (>= (loongarch-timer cpu) (loongarch-timer-due cpu)))
    (la-set-irq cpu +la-timer-irq+ 1)
    (if (/= (logand (la-csr tcfg) 2) 0)
        (setf (loongarch-timer-due cpu)
              (wrap 64 (+ (loongarch-timer cpu) (logand (la-csr tcfg) +la-ticks-mask+))))
        (setf (loongarch-timer-on cpu) 0
              (la-csr tval) +la-ticks-mask+)))
  nil)

(defun la-ticks-to-event (cpu)
  "the ticks until the timer's interrupt, 0 when it is off: how far a machine may skip while the CPU is idle"
  (declare (type loongarch cpu))
  (if (= (loongarch-timer-on cpu) 1)
      (max 1 (la-timer-value cpu))
      0))

;;; ---- access ----------------------------------------------------------------------------

(defun la-csr-read (cpu idx)
  "CSR IDX as CSRRD gives it"
  (declare (type loongarch cpu) (type (unsigned-byte 32) idx))
  (cond ((= (la-csr-kind idx) 0) 0)
        ((= idx +csr-pgd+)
         ;; the half of the address space of the bad address chooses the table ([LAREF] 7.5.7)
         (if (logbitp 63 (if (la-in-refill) (la-csr tlbrbadv) (la-csr badv)))
             (la-csr pgdh)
             (la-csr pgdl)))
        ((= idx +csr-tval+) (la-timer-value cpu))
        ((= idx +csr-ticlr+) 0)
        ((= idx +csr-msgir+) #x80000000)              ; no message interrupt: the model has no MSGINT
        ((= idx +csr-llbctl+)
         (logior (logand (la-csr llbctl) 4) (loongarch-ll-valid cpu)))
        (t (aref (loongarch-csr cpu) idx))))

(defun la-csr-write (cpu idx v)
  "CSR IDX written with V, by CSRWR and CSRXCHG"
  (declare (type loongarch cpu) (type (unsigned-byte 32) idx) (type (unsigned-byte 64) v))
  (cond ((/= (la-csr-kind idx) 1) nil)
        ((= idx +csr-estat+)                          ; only the software interrupts
         (set-la-csr-bits estat 0 2 v))
        ((= idx +csr-asid+)                           ; ASIDBITS is read-only
         (set-la-csr-bits asid 0 10 v)
         (la-flush-translations cpu))
        ((= idx +csr-pwcl+)                           ; only 64-bit entries: PTEWidth stays 0
         (setf (la-csr pwcl) (logand v #xFFFFFFFF3FFFFFFF)))
        ((= idx +csr-pwch+)                           ; reserved bits, and HPTW_En with no hardware walker
         (setf (la-csr pwch) (logand v #x0000000000FFFFFF)))
        ((= idx +csr-stlbps+)
         (when (la-page-size-p (wrap 32 (logand v 63)))
           (setf (la-csr stlbps) (logand v 63))
           (la-flush-translations cpu)))
        ((= idx +csr-tcfg+) (la-timer-config cpu v))
        ((= idx +csr-ticlr+)
         (when (/= (logand v 1) 0) (la-set-irq cpu +la-timer-irq+ 0)))
        ((= idx +csr-llbctl+)                         ; WCLLB clears LLbit, KLO keeps it over one ERTN
         (when (/= (logand v 2) 0) (setf (loongarch-ll-valid cpu) 0))
         (setf (la-csr llbctl) (logand v 4)))
        ;; the machine error's ([LAREF] 7.7): storage, since nothing here raises one, so IsMERR stays 0
        ((= idx +csr-merrctl+) (setf (la-csr merrctl) (logand v #x1FCE)))
        ((= idx +csr-merrentry+) (setf (la-csr merrentry) (logand v #x0000FFFFFFFFF000)))
        (t (setf (aref (loongarch-csr cpu) idx) v)
           (when (and (>= idx +csr-dmw+) (< idx (+ +csr-dmw+ 4)))
             (la-flush-translations cpu))))
  nil)

;;; ---- reset ([LAREF] 6.3; [QEMU] cpu.c loongarch_cpu_reset_hold and the la464's PRCFG) ----

(defun la-reset (cpu)
  "the state after a hardware reset: direct address mode at PLV0, everything off, the TLB empty"
  (declare (type loongarch cpu))
  (dotimes (i 32) (setf (aref (loongarch-r cpu) i) 0 (aref (loongarch-f cpu) i) 0
                        (aref (loongarch-vh cpu) i) 0 (aref (loongarch-xh cpu) i) 0))
  (dotimes (i 8) (setf (aref (loongarch-fcc cpu) i) 0))
  (dotimes (i 4) (setf (aref (loongarch-scr cpu) i) 0))
  (dotimes (i 4096) (setf (aref (loongarch-csr cpu) i) 0))
  (dotimes (i 2112) (setf (aref (loongarch-tlb-misc cpu) i) 0
                          (aref (loongarch-tlb-lo0 cpu) i) 0
                          (aref (loongarch-tlb-lo1 cpu) i) 0))
  (setf (loongarch-fcsr cpu) 0
        (loongarch-eflags cpu) 0
        (loongarch-ftop cpu) 0
        (loongarch-ll-valid cpu) 0
        (loongarch-ll-addr cpu) 0
        (loongarch-timer cpu) 0
        (loongarch-timer-on cpu) 0
        (loongarch-halted cpu) 0
        (loongarch-insn cpu) 0
        (loongarch-exc cpu) +exc-none+
        (loongarch-tlb-pick cpu) 0
        (la-csr crmd) 8                               ; DA
        (la-csr asid) (ash 10 16)                     ; ASIDBITS
        (la-csr prcfg1) #x72F8                        ; SAVENum 8, TimerBits 47, VSMax 7
        (la-csr prcfg2) #x3FFFF000                    ; pages of 2^12 to 2^29 bytes
        (la-csr prcfg3) #x8073F2                     ; an MTLB of 64 and an STLB of 8 ways, 256 sets
        (la-csr stlbps) 12
        (la-csr pwcl) 12
        (loongarch-pc cpu) #x1C000000
        (loongarch-npc cpu) #x1C000000)
  (la-flush-translations cpu)
  nil)
