;;;; cpu.lisp - Tri-core / 6-thread Xenon CPU over PowerISA 2.02 Book III :oea64, bus bridge and run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Runs all 6 Xenon hardware threads (3 cores x 2 SMT threads, PIR 0..5) over src/isa/ppc
;;;; with :oea64 (MSR, 64-entry SLB, hashed page table walk, tlbie/slbmte/rfid/hrfid,
;;;; synchronous exceptions and asynchronous DEC/HDEC/EXT interrupts) ([PPCISA-B3], [FREE60]).
;;;;
;;;; Note: src/isa/ppc currently provides :oea64 on model cellhv; Xenon LLE uses cellhv until
;;;; a dedicated xenonhv model with Xenon's PVR (0x00710500) and VMX128 is added to src/isa/ppc.
;;;;
;;;; Per-core SMT coupling: threads (2*c) and (2*c + 1) share core c's CTRL, LPCR shared bits,
;;;; SDR1, RMOR, HRMOR, HDEC and TLB; timebase (TBL/TBU) is synchronized across all 6 threads.

(in-package :sys.x360.hw)

(defconstant +cpu-go+   0)
(defconstant +cpu-stop+ 1)
(defconstant +cpu-exit+ 2)
(defconstant +no-pa+    #xFFFFFFFFFFFFFFFF)

(declaim (type (simple-array ppu (6)) *threads*)
         (type (simple-array u8 (6)) *running*)
         (type u32 *now* *faults* *intrs*)
         (type u64 *slice-i* *next-vsync*))
(defparameter *threads*
  (make-array 6 :element-type 'ppu
              :initial-contents (list (make-ppu) (make-ppu) (make-ppu)
                                      (make-ppu) (make-ppu) (make-ppu))))
(defparameter *running*    (make-array 6 :element-type 'u8 :initial-element 0))
(defparameter *now*        0)
(defparameter *faults*     0)
(defparameter *intrs*      0)
(defparameter *slice-i*    0)
(defparameter *next-vsync* +frame-ticks+)

;;; ---- Timebase (49.875 MHz from 3.2 GHz Xenon ticks) ---------------------------------------

(defun ppu-timebase ()
  "Global Xenon 49.875 MHz timebase (redefines ISA.PPC:PPU-TIMEBASE)."
  (if (= *soc-tb-enabled* 1)
      (floor (+ *ticks* *slice-i*) +tb-ratio+)
      0))

;;; ---- OEA64 MMU/SLB -> physical bus hooks (redefines ISA.PPC:PPC-BUS-*) --------------------

(defun data-pa (ea store)
  (declare (type u64 ea) (type u32 store))
  (let ((pa (ppc64-translate (aref *threads* *now*) ea (if (= store 1) +acc-store+ +acc-load+))))
    (declare (type u64 pa))
    (if (= pa +ppc64-fault+) +no-pa+ pa)))

(defun bus-read-cross (a sz)
  (declare (type u64 a) (type u32 sz))
  (let ((pa0 (data-pa a 0)))
    (declare (type u64 pa0))
    (if (= pa0 +no-pa+)
        0
        (let ((pa1 (data-pa (wrap 64 (+ a (- sz 1))) 0)))
          (declare (type u64 pa1))
          (if (= pa1 +no-pa+)
              0
              (let* ((n0 (- 4096 (logand a #xFFF)))
                     (n1 (- sz n0))
                     (p1 (logand pa1 #xFFFFFFFFFFFFF000))
                     (v 0))
                (declare (type u32 n0 n1) (type u64 p1 v))
                (dotimes (i n0) (setq v (logior (ash v 8) (phys-read (+ pa0 i) 1))))
                (dotimes (j n1) (setq v (logior (ash v 8) (phys-read (+ p1 j) 1))))
                v))))))

(defun bus-write-cross (a sz v)
  (declare (type u64 a v) (type u32 sz))
  (let ((pa0 (data-pa a 1)))
    (declare (type u64 pa0))
    (unless (= pa0 +no-pa+)
      (let ((pa1 (data-pa (wrap 64 (+ a (- sz 1))) 1)))
        (declare (type u64 pa1))
        (unless (= pa1 +no-pa+)
          (let* ((n0 (- 4096 (logand a #xFFF)))
                 (n1 (- sz n0))
                 (p1 (logand pa1 #xFFFFFFFFFFFFF000)))
            (declare (type u32 n0 n1) (type u64 p1))
            (dotimes (i n0) (phys-write (+ pa0 i) 1 (ldb (byte 8 (* 8 (- sz 1 i))) v)))
            (dotimes (j n1) (phys-write (+ p1 j) 1 (ldb (byte 8 (* 8 (- n1 1 j))) v))))))))
  nil)

(defun ppc-bus-read8 (a)
  (declare (type u64 a))
  (let ((pa (data-pa a 0))) (if (= pa +no-pa+) 0 (phys-read pa 1))))

(defun ppc-bus-read16 (a)
  (declare (type u64 a))
  (if (<= (logand a #xFFF) #xFFE)
      (let ((pa (data-pa a 0))) (if (= pa +no-pa+) 0 (phys-read pa 2)))
      (bus-read-cross a 2)))

(defun ppc-bus-read32 (a)
  (declare (type u64 a))
  (if (<= (logand a #xFFF) #xFFC)
      (let ((pa (data-pa a 0))) (if (= pa +no-pa+) 0 (phys-read pa 4)))
      (bus-read-cross a 4)))

(defun ppc-bus-read64 (a)
  (declare (type u64 a))
  (if (<= (logand a #xFFF) #xFF8)
      (let ((pa (data-pa a 0))) (if (= pa +no-pa+) 0 (phys-read pa 8)))
      (bus-read-cross a 8)))

(defun ppc-bus-write8 (a v)
  (declare (type u64 a) (type u8 v))
  (let ((pa (data-pa a 1))) (unless (= pa +no-pa+) (phys-write pa 1 v)))
  nil)

(defun ppc-bus-write16 (a v)
  (declare (type u64 a) (type u16 v))
  (if (<= (logand a #xFFF) #xFFE)
      (let ((pa (data-pa a 1))) (unless (= pa +no-pa+) (phys-write pa 2 v)))
      (bus-write-cross a 2 v))
  nil)

(defun ppc-bus-write32 (a v)
  (declare (type u64 a) (type u32 v))
  (if (<= (logand a #xFFF) #xFFC)
      (let ((pa (data-pa a 1))) (unless (= pa +no-pa+) (phys-write pa 4 v)))
      (bus-write-cross a 4 v))
  nil)

(defun ppc-bus-write64 (a v)
  (declare (type u64 a v))
  (if (<= (logand a #xFFF) #xFF8)
      (let ((pa (data-pa a 1))) (unless (= pa +no-pa+) (phys-write pa 8 v)))
      (bus-write-cross a 8 v))
  nil)

(defun ppc-bus-read128 (a)
  (declare (type u64 a))
  (if (<= (logand a #xFFF) #xFF0)
      (let ((pa (data-pa a 0)))
        (declare (type u64 pa))
        (if (= pa +no-pa+) 0
            (logior (wrap 128 (ash (wrap 64 (phys-read pa 8)) 64))
                    (wrap 64 (phys-read (+ pa 8) 8)))))
      (let ((hi (wrap 64 (ppc-bus-read64 a))))
        (declare (type u64 hi))
        (if (/= (ppu-exc (aref *threads* *now*)) 0) 0
            (logior (wrap 128 (ash hi 64))
                    (wrap 64 (ppc-bus-read64 (wrap 64 (+ a 8)))))))))

(defun ppc-bus-write128 (a v)
  (declare (type u64 a) (type (unsigned-byte 128) v))
  (if (<= (logand a #xFFF) #xFF0)
      (let ((pa (data-pa a 1)))
        (unless (= pa +no-pa+)
          (phys-write pa 8 (ldb (byte 64 64) v))
          (phys-write (+ pa 8) 8 (ldb (byte 64 0) v))))
      (when (and (/= (data-pa a 1) +no-pa+) (/= (data-pa (wrap 64 (+ a 15)) 1) +no-pa+))
        (ppc-bus-write64 a (ldb (byte 64 64) v))
        (ppc-bus-write64 (wrap 64 (+ a 8)) (ldb (byte 64 0) v))))
  nil)

(defun ppc-bus-fetch32 (a)
  (declare (type u64 a))
  (let ((pa (ppc64-translate (aref *threads* *now*) a +acc-fetch+)))
    (declare (type u64 pa))
    (if (= pa +ppc64-fault+) 0 (phys-read pa 4))))

(defun ppc-bus-cas32 (a old new)
  (declare (type u64 a) (type u32 old new))
  (let ((pa (data-pa a 1)))
    (declare (type u64 pa))
    (if (= pa +no-pa+)
        0
        (if (= (wrap 32 (phys-read pa 4)) old)
            (progn (phys-write pa 4 new) 1)
            0))))

(defun ppc-bus-cas64 (a old new)
  (declare (type u64 a old new))
  (let ((pa (data-pa a 1)))
    (declare (type u64 pa))
    (if (= pa +no-pa+)
        0
        (if (= (phys-read pa 8) old)
            (progn (phys-write pa 8 new) 1)
            0))))

(defun ppc64-phys-read64 (pa) (declare (type u64 pa)) (phys-read pa 8))
(defun ppc64-phys-write64 (pa v) (declare (type u64 pa v)) (phys-write pa 8 v) nil)
(defun ppc64-phys-cas64 (pa old new)
  (declare (type u64 pa old new) (ignore old))
  (phys-write pa 8 new)
  nil)

;;; ---- Tri-core / 2-SMT-per-core SPR synchronization ----------------------------------------

(defun sibling-tid (cpu)
  "Return hardware thread index of CPU's SMT sibling on the same physical Xenon core."
  (declare (type ppu cpu))
  (let ((pir (wrap 32 (logand (aref (ppu-spr cpu) +spr-pir+) 7))))
    (declare (type u32 pir))
    (if (< pir 6) (logxor pir 1) 0)))

(defun thread-resume (tid reason)
  (declare (type u32 tid reason))
  (let ((c (aref *threads* tid)))
    (isa.ppc::ppc64-deliver c #x100 (ppu-pc c) (ash reason 19) isa.ppc::+msr-intr-clear+ 1 0)
    (setf (aref *running* tid) 1))
  nil)

(defun ppu-ctrl-written (cpu v)
  (declare (type ppu cpu) (type u32 v))
  (let* ((pir (wrap 32 (logand (aref (ppu-spr cpu) +spr-pir+) 7)))
         (base (logand pir 6)))
    (declare (type u32 pir base))
    (dotimes (slot 2)
      (let* ((tid (+ base slot))
             (c (aref *threads* tid))
             (on (ldb (byte 1 (- 23 slot)) v)))
        (declare (type u32 tid on))
        (setf (aref (ppu-spr c) 152) v)
        (if (and (= on 1) (= (aref *running* tid) 0))
            (thread-resume tid 5)
            (setf (aref *running* tid) (wrap 8 on))))))
  nil)

(defun ppu-shared-spr-written (cpu n v)
  (declare (type ppu cpu) (type (unsigned-byte 10) n) (type u64 v))
  (if (or (= n isa.ppc::+spr-tbl-w+) (= n isa.ppc::+spr-tbu-w+))
      ;; Timebase offset is shared across all 3 cores (all 6 hardware threads)
      (dotimes (k +threads+)
        (setf (ppu-tbo (aref *threads* k)) (ppu-tbo cpu)))
      ;; Core-local shared SPRs replicate to the SMT sibling on the same physical core
      (let* ((sib (aref *threads* (sibling-tid cpu))))
        (cond
          ((= n isa.ppc::+spr-lpcr+)
           (setf (aref (ppu-spr sib) n)
                 (logior (logand (aref (ppu-spr sib) n) isa.ppc::+lpcr-thread+)
                         (logand v isa.ppc::+lpcr-shared+))
                 (ppu-mmu-gen sib) (wrap 64 (+ (ppu-mmu-gen sib) 1))
                 (ppu-kern-gen sib) (wrap 64 (+ (ppu-kern-gen sib) 1))))
          ((= n isa.ppc::+spr-hdec+)
           (setf (aref (ppu-spr sib) n) v
                 (ppu-hdec-tb sib) (ppu-hdec-tb cpu)
                 (ppu-hdec-due sib) (ppu-hdec-due cpu)))
          (t
           (setf (aref (ppu-spr sib) n) v)
           (when (= n isa.ppc::+spr-sdr1+) (isa.ppc::ppc64-tlb-flush sib))
           (when (or (= n isa.ppc::+spr-rmor+) (= n isa.ppc::+spr-hrmor+))
             (setf (ppu-mmu-gen sib) (wrap 64 (+ (ppu-mmu-gen sib) 1))
                   (ppu-kern-gen sib) (wrap 64 (+ (ppu-kern-gen sib) 1))))))))
  nil)

(defun ppu-tlb-invalidated (cpu)
  "Flush TLB across all 6 hardware threads on tlbie/tlbiel."
  (declare (type ppu cpu) (ignore cpu))
  (dotimes (k +threads+) (isa.ppc::ppc64-tlb-flush (aref *threads* k)))
  nil)

(defun ppu-other-spr (cpu n)
  (declare (type ppu cpu) (type (unsigned-byte 10) n))
  (aref (ppu-spr (aref *threads* (sibling-tid cpu))) n))

;;; ---- Reset & 6-thread round-robin execution loop ------------------------------------------

(defun thread-reset (cpu pir hrmor start-pc)
  (declare (type ppu cpu) (type u32 pir) (type u64 hrmor start-pc))
  (dotimes (i 32)
    (setf (aref (ppu-gpr cpu) i) 0
          (aref (ppu-fpr cpu) i) 0
          (aref (ppu-vr cpu) i) 0))
  (dotimes (i 1024) (setf (aref (ppu-spr cpu) i) 0))
  (dotimes (i 64) (setf (aref (ppu-slb-e cpu) i) 0 (aref (ppu-slb-v cpu) i) 0))
  (isa.ppc::ppc64-tlb-flush cpu)
  (setf (ppu-cr cpu) 0 (ppu-lr cpu) 0 (ppu-ctr cpu) 0 (ppu-xer cpu) 0
        (ppu-fpscr cpu) 0 (ppu-vscr cpu) 0 (ppu-vrsave cpu) 0 (ppu-exc cpu) 0
        (ppu-msr cpu) #x9000000000000000 ; SF | HV: 64-bit hypervisor real mode
        (aref (ppu-spr cpu) isa.ppc::+spr-hrmor+) hrmor
        (aref (ppu-spr cpu) +spr-pir+) pir
        (aref (ppu-spr cpu) 152) (if (= (logand pir 1) 0) #x00800000 0)
        (ppu-pc cpu) start-pc
        (ppu-npc cpu) (wrap 64 (+ start-pc 4))
        (ppu-tbo cpu) 0
        (ppu-dec-tb cpu) 0 (ppu-hdec-tb cpu) 0
        (ppu-dec-due cpu) 1 (ppu-hdec-due cpu) 1)
  nil)

(defun cpu-reset (hrmor start-pc active-mask)
  "Reset all 6 Xenon hardware threads; threads in ACTIVE-MASK begin executing at START-PC."
  (declare (type u64 hrmor start-pc) (type u32 active-mask))
  (dotimes (k +threads+)
    (thread-reset (aref *threads* k) k hrmor start-pc)
    (setf (aref *running* k) (if (logbitp k active-mask) 1 0)))
  (setq *now* 0 *faults* 0 *intrs* 0 *slice-i* 0 *next-vsync* +frame-ticks+)
  nil)

(defun cpu-check-wake (tid)
  "Wake suspended thread TID if IIC external interrupt or decrementer is pending."
  (declare (type u32 tid))
  (let* ((c (aref *threads* tid))
         (tscr (aref (ppu-spr c) isa.ppc::+spr-tscr+)))
    (declare (type u64 tscr))
    (cond
      ((and (logbitp 20 tscr) (= (iic-signal tid) 1)) (thread-resume tid 4))
      ((and (logbitp (- 22 (logand tid 1)) tscr) (= (ppc64-dec-pending c) 1)) (thread-resume tid 3))))
  nil)

(defun cpu-step-thread (tid max-steps)
  "Run up to MAX-STEPS instructions on Xenon hardware thread TID -> steps executed."
  (declare (type u32 tid max-steps))
  (let ((c (aref *threads* tid))
        (done 0))
    (declare (type ppu c) (type u32 done))
    (setq *now* tid)
    (loop while (and (< done max-steps) (= *hw-stop* 0) (= (aref *running* tid) 1)) do
      (setq *slice-i* done
            *pc-now* (ppu-pc c))
      ;; Asynchronous interrupts: IIC external (#x500), HDEC (#x980), DEC (#x900)
      (cond
        ((and (= (iic-signal tid) 1) (= (ppc-interrupt c #x500) 1))
         (setq *intrs* (+ *intrs* 1)))
        ((= (ppc-interrupt c #x980) 1)
         (setq *intrs* (+ *intrs* 1)))
        ((= (ppc-interrupt c #x900) 1)
         (setq *intrs* (+ *intrs* 1))))
      (ppu-step c)
      (when (/= (ppu-exc c) 0)
        (let ((code (ppu-exc c)))
          (declare (type u8 code))
          (setq *faults* (+ *faults* 1))
          (if (= code isa.ppc::+exc-undescribed+)
              (progn
                (say 0 "x360: undescribed PowerPC exception on thread " (udec tid)
                     " at pc " (hex (ppu-pc c) 16))
                (setq *hw-stop* 1)
                (return))
              (ppc-take-exception c))))
      (setq done (+ done 1)))
    (setq *slice-i* 0)
    done))

(defun cpu-run (until-ticks)
  "Run all active Xenon threads and system timers until *ticks* reaches UNTIL-TICKS or *hw-stop* /= 0."
  (declare (type u64 until-ticks))
  (loop while (and (< *ticks* until-ticks) (= *hw-stop* 0)) do
    (let ((rem (- until-ticks *ticks*))
          (stepped-any 0))
      (declare (type u64 rem) (type u8 stepped-any))
      (let ((slice (wrap 32 (min rem +slice+))))
        (declare (type u32 slice))
        (dotimes (tid +threads+)
          (when (= *hw-stop* 0)
            (when (= (aref *running* tid) 0) (cpu-check-wake tid))
            (when (= (aref *running* tid) 1)
              (let ((n (cpu-step-thread tid slice)))
                (declare (type u32 n))
                (setq *insns* (wrap 64 (+ *insns* n))
                      stepped-any 1)))))
        (setq *ticks* (wrap 64 (+ *ticks* (if (= stepped-any 1) slice (max 1 slice)))))
        (smc-tick)
        (usb-tick)
        (when (>= *ticks* *next-vsync*)
          (setq *next-vsync* (wrap 64 (+ *next-vsync* +frame-ticks+)))
          (xgpu-vsync)))))
  (cond
    ((= *hw-stop* 2) +cpu-exit+)
    ((= *hw-stop* 1) +cpu-stop+)
    (t +cpu-go+)))

(defun say-cpu ()
  (dotimes (k +threads+)
    (let ((c (aref *threads* k)))
      (when (or (= k 0) (= (aref *running* k) 1))
        (say 0 "x360: thr" (udec k) " run=" (udec (aref *running* k))
             " pc=" (hex (ppu-pc c) 16) " msr=" (hex (ppu-msr c) 16)
             " lr=" (hex (ppu-lr c) 16) " r1=" (hex (aref (ppu-gpr c) 1) 16)))))
  nil)
