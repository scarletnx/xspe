;;;; ccplex_rate.lisp - tests of the Cortex-A57 instruction rate (*CCPLEX-RATE*): all execution paths against single steps at K = 1, 4 and 8, plus O(1) sleeper cost.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-ccplex-rate
  (:use :cl :core :lib :dev :dev.irq.gic :isa.a32 :isa.a64 :sys.nx.soc :sys.nx.ccplex :sys.nx.adsp :sys.nx.bpmp))
(in-package :test-nx-ccplex-rate)

(defconstant +all+         #xFFFFFFFF)
(defconstant +iram-entry+  #x40010000)
(defconstant +iram-irq+    #x40010080)
(defconstant +tzram+       #x7C010000)
(defconstant +dram-mbox+   #x80002000)
(defconstant +adsp-code+   #x80100000)
(defconstant +gicd+        #x50041000)
(defconstant +gicc+        #x50042000)
(defconstant +lic0+        #x60004000)
(defconstant +tmr+         #x60005000)
(defconstant +tmrus+       #x60005010)
(defconstant +car+         #x60006000)
(defconstant +flow+        #x60007000)
(defconstant +sb+          #x6000C000)
(defconstant +evp-cop-irq+ #x6000F218)
(defconstant +pmc+         #x7000E400)
(defconstant +sysctr+      #x700F0000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))
(defun words (at list) (loop for w in list for i from 0 do (w32 (+ at (* 4 i)) w)))

(defun check (label got want)
  (if (equal got want)
      (progn (host-write-string "ok ") (host-write-string label) (host-newline))
      (error "FAIL ~A: got ~S, want ~S" label got want)))

;;; ---- call counters wrapping a64-step and ccplex-step ----------------------------------------------

(defparameter *a64-calls* 0)
(defparameter *ccplex-calls* 0)

(defun orig-a64-step (cpu) (declare (type a64 cpu) (ignore cpu)) nil)
(defun orig-ccplex-step () nil)

(setf (fdefinition 'orig-a64-step) (fdefinition 'a64-step))
(setf (fdefinition 'a64-step)
      (lambda (cpu)
        (setq *a64-calls* (+ *a64-calls* 1))
        (orig-a64-step cpu)))

(setf (fdefinition 'orig-ccplex-step) (fdefinition 'ccplex-step))
(setf (fdefinition 'ccplex-step)
      (lambda ()
        (setq *ccplex-calls* (+ *ccplex-calls* 1))
        (orig-ccplex-step)))

(defun reset-counts () (setq *a64-calls* 0 *ccplex-calls* 0))

;;; ---- state snapshot and single-step reference runner ----------------------------------------------

(defun snap ()
  (let ((b *bpmp*) (d *adsp*))
    (list (loop for i below 15 collect (aref (arm-r b) i))
          (list (arm-pc b) (arm-cpsr b) (arm-exc b) (arm-irq-line b) (arm-fiq-line b)
                *bpmp-insns* *bpmp-stop* *soc-us* (soc-counter)
                *flow-cop-halted* *soc-pmc-reset-req*
                (lic-cop-irq-pending-p) (lic-cop-fiq-pending-p)
                (gic-irq-out *gic*) (gic-fiq-out *gic*)
                (r32 (+ +tmr+ #x04)) (r32 (+ +pmc+ #x1B4)) (r32 +dram-mbox+))
          (loop for n below 4
                for c = (aref *ccplex* n)
                collect (list (a64-pc c) (a64-el c) (a64-wait c) (a64-event c) (a64-excl-on c)
                              (a64-irq c) (a64-fiq c) (aref *ccplex-insns* n)
                              (loop for i below 5 collect (aref (a64-x c) i))))
          (list (loop for i below 15 collect (aref (arm-r d) i))
                (arm-pc d) (arm-npc d) (arm-cpsr d) (arm-halted d) *adsp-insns*
                (dev-reg *adsp-scu* #x604) (dev-reg *adsp-scu* #x60C)))))

(defun ref-run-frame (limit)
  (loop while (and (= *bpmp-stop* 0) (< *soc-us* sys.nx.bpmp::*bpmp-next-frame*)) do
    (bpmp-step-one limit))
  (if (>= *soc-us* sys.nx.bpmp::*bpmp-next-frame*)
      (progn (setq sys.nx.bpmp::*bpmp-next-frame* (+ sys.nx.bpmp::*bpmp-next-frame* sys.nx.bpmp::+frame-us+)) 1)
      0))

(defun run-limits (rate setup-fn limits fast-p)
  (setq *ccplex-rate* rate)
  (funcall setup-fn)
  (setq *adsp-waited* 0)
  (reset-counts)
  (let ((out nil))
    (dolist (lim limits)
      (setq *bpmp-stop* 0)
      (if fast-p (bpmp-run-frame lim) (ref-run-frame lim))
      (push (snap) out))
    (nreverse out)))

(defun compare-rate (label rate setup-fn total &key (stride 37))
  "verify fast bpmp-run-frame agrees with pure single-stepping at RATE both chunked (every STRIDE ticks) and in one call"
  (let ((limits (loop for k from stride to total by stride collect k)))
    (when (or (null limits) (< (car (last limits)) total))
      (setq limits (append limits (list total))))
    (let ((fast (run-limits rate setup-fn limits t))
          (slow (run-limits rate setup-fn limits nil)))
      (loop for f in fast for s in slow for lim in limits do
        (unless (equal f s)
          (error "FAIL ~A (K=~D chunk ~D):~%  fast: ~S~%  slow: ~S" label rate lim f s)))
      (check (format nil "~A K=~D (chunk-~D)" label rate stride) t t)))
  (let ((fast (run-limits rate setup-fn (list total) t))
        (slow (run-limits rate setup-fn (list total) nil)))
    (check (format nil "~A K=~D (one-call)" label rate) fast slow)))

;;; ---- A64 & board setup helpers --------------------------------------------------------------------

(defun a64-movz-x (rd imm16) (logior #xD2800000 (ash imm16 5) rd))
(defun a64-movk-x16 (rd imm16) (logior #xF2A00000 (ash imm16 5) rd))
(defun a64-movz-w (rd imm16) (logior #x52800000 (ash imm16 5) rd))
(defun a64-movk-w16 (rd imm16) (logior #x72A00000 (ash imm16 5) rd))
(defun a64-str-w (rt rn off) (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))

(defun start-cores (mask)
  "power on and release the CCPLEX cores in bitmask MASK at +TZRAM+"
  (dolist (p '(0 15)) (w32 (+ +pmc+ #x30) (logior #x100 p)))
  (dotimes (n 4)
    (when (logbitp n mask)
      (w32 (+ +pmc+ #x30) (logior #x100 (case n (0 14) (1 9) (2 10) (t 11))))))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior mask (ash mask 16) (ash 1 29))))

(defun setup-base (&key (halt t))
  "reset SoC/BPMP/CCPLEX/ADSP, install BPMP loop & IRQ handler, and optionally FLOW-halt BPMP"
  (soc-reset)
  (bpmp-reset +iram-entry+)
  (dotimes (i 15) (setf (aref (arm-r *bpmp*) i) 0 (aref (arm-r *adsp*) i) 0))
  (dotimes (n 4)
    (let ((c (aref *ccplex* n)))
      (setf (a64-pc c) 0 (a64-wait c) 0 (a64-event c) 0 (a64-excl-on c) 0)
      (dotimes (i 31) (setf (aref (a64-x c) i) 0))))
  (w32 +dram-mbox+ 0)
  ;; BPMP main: ADD R0, R0, #1; B .-4
  (words +iram-entry+ '(#xE2800001 #xEAFFFFFD))
  ;; BPMP IRQ: MOV R3, #0x33; B .
  (words +iram-irq+ '(#xE3A03033 #xEAFFFFFE))
  (w32 +evp-cop-irq+ +iram-irq+)
  (arm-write-cpsr *bpmp* #x13)
  (when halt (w32 (+ +flow+ #x04) #x40000000)))

(defun gic-init-core (n ppi-mask)
  (w32 (+ +gicd+ #x000) 1)
  (let ((old *soc-cpu*))
    (setq *soc-cpu* n)
    (when (/= ppi-mask 0) (w32 (+ +gicd+ #x100) ppi-mask))
    (w32 (+ +gicc+ #x04) #xF0)
    (w32 (+ +gicc+ #x00) 1)
    (setq *soc-cpu* old)))

;;; ---- 1. Timer interrupt (CNTP + WFI), both all-quiet multi-us and with a busy sibling --------------

(defun setup-timer-solo ()
  "core 0 arms CNTP tval=200 (~10.4 us, fires at us 11), waits in WFI, then increments X0"
  (setup-base :halt t)
  (w32 +sysctr+ 1)
  (gic-init-core 0 (ash 1 30))
  (words +tzram+ '(#xD2800020   ; mov x0, #1
                   #xD2801901   ; mov x1, #200
                   #xD51BE201   ; msr cntp_tval_el0, x1
                   #xD51BE220   ; msr cntp_ctl_el0, x0
                   #xD503207F   ; wfi
                   #x91000400   ; add x0, x0, #1
                   #x17FFFFFF)) ; b -4
  (start-cores 1))

(defun setup-timer-with-worker ()
  "core 0 arms CNTP tval=200 and enters WFI; core 1 runs an active counter loop (exercises CCPLEX-STRETCH)"
  (setup-base :halt t)
  (w32 +sysctr+ 1)
  (gic-init-core 0 (ash 1 30))
  ;; 0: mrs x4, mpidr_el1; 4: and w4, w4, #3; 8: cbnz w4, +32 (core 1 -> 40)
  ;; 12..36: core 0 timer + wfi + loop; 40..44: core 1 add x2, x2, #1; b -4
  (words +tzram+ '(#xD53800A4   ; mrs x4, mpidr_el1
                   #x12000484   ; and w4, w4, #3
                   #x35000104   ; cbnz w4, +32
                   #xD2800020   ; mov x0, #1
                   #xD2801901   ; mov x1, #200
                   #xD51BE201   ; msr cntp_tval_el0, x1
                   #xD51BE220   ; msr cntp_ctl_el0, x0
                   #xD503207F   ; wfi
                   #x91000400   ; add x0, x0, #1
                   #x17FFFFFF   ; b -4
                   #x91000442   ; add x2, x2, #1
                   #x17FFFFFF)) ; b -4
  (start-cores 3))

(defun find-timer-wake-us (rate setup-fn)
  "step 1 us at a time via bpmp-run-frame until core 0 wakes from WFI -> *soc-us*"
  (setq *ccplex-rate* rate)
  (funcall setup-fn)
  (loop for u from 1 to 20 do
    (setq *bpmp-stop* 0)
    (bpmp-run-frame (* u 32))
    (when (> (aref (a64-x (aref *ccplex* 0)) 0) 1)
      (return u))))

(defun test-timer ()
  (dolist (k '(1 4 8))
    (compare-rate "CNTP timer solo WFI" k #'setup-timer-solo 512 :stride 37)
    (compare-rate "CNTP timer + active core 1" k #'setup-timer-with-worker 512 :stride 37))
  ;; Timer must wake core 0 at the exact same machine time (*soc-us* = 11 -> observed by end of us 12) for K = 1, 4, 8
  (check "CNTP timer wakes at same machine time across K=1,4,8 (solo)"
         (list (find-timer-wake-us 1 #'setup-timer-solo)
               (find-timer-wake-us 4 #'setup-timer-solo)
               (find-timer-wake-us 8 #'setup-timer-solo))
         '(12 12 12))
  (check "CNTP timer wakes at same machine time across K=1,4,8 (with worker)"
         (list (find-timer-wake-us 1 #'setup-timer-with-worker)
               (find-timer-wake-us 4 #'setup-timer-with-worker)
               (find-timer-wake-us 8 #'setup-timer-with-worker))
         '(12 12 12))
  ;; K=1 exact baseline check (matches pre-change behaviour: 512 ticks = 16 us, 512 ccplex insns)
  (run-limits 1 #'setup-timer-solo '(512) t)
  (check "K=1 timer solo exact baseline (bpmp=512, us=16, c0-insns=512, x0=81)"
         (list *bpmp-insns* *soc-us* (aref *ccplex-insns* 0) (aref (a64-x (aref *ccplex* 0)) 0))
         '(512 16 512 81))
  ;; Higher K scales core 0 insns by K while BPMP insns and *soc-us* stay fixed
  (let ((x1 (aref (a64-x (aref *ccplex* 0)) 0)))
    (run-limits 4 #'setup-timer-solo '(512) t)
    (let ((c4 (aref *ccplex-insns* 0)) (x4 (aref (a64-x (aref *ccplex* 0)) 0)))
      (run-limits 8 #'setup-timer-solo '(512) t)
      (check "K=4 and K=8 scale A57 insns and work after wake while keeping BPMP/us fixed"
             (list *bpmp-insns* *soc-us* c4 (aref *ccplex-insns* 0) (> x4 x1) (> (aref (a64-x (aref *ccplex* 0)) 0) x4))
             '(512 16 2048 4096 t t)))))

;;; ---- 2. IPI (GIC SGI) between cores ---------------------------------------------------------------

(defun setup-ipi ()
  "core 0 counts 19 iterations then sends SGI 5 to core 1 (waiting in WFI); core 1 writes DRAM mbox and loops; core 2 sleeps"
  (setup-base :halt t)
  (gic-init-core 1 (ash 1 5))
  ;; 0: mrs x0, mpidr_el1; 4: and w1, w0, #3; 8: cbnz w1, +44 (other -> 52)
  ;; Core 0 (12..48):
  ;;   12: movz x2, #19
  ;;   16: subs x2, x2, #1
  ;;   20: b.ne -4
  ;;   24: movz x1, #0x1000
  ;;   28: movk x1, #0x5004, lsl #16
  ;;   32: movz x2, #5
  ;;   36: movk x2, #2, lsl #16         (targetList=bit1 -> core 1, SGI 5)
  ;;   40: str w2, [x1, #0xF00]         (GICD_SGIR)
  ;;   44: add x3, x3, #1
  ;;   48: b -4
  ;; Other (52..):
  ;;   52: cmp w1, #1
  ;;   56: b.eq +8 (core 1 -> 64)
  ;;   60: wfi; 64-4? Wait: put core 2 at 60..64 and core 1 at 68!
  ;; Let's lay out exact offsets:
  ;;   0: mrs x0, mpidr_el1
  ;;   4: and w1, w0, #3
  ;;   8: cbnz w1, +44 (-> 52)
  ;;  12: movz x2, #19
  ;;  16: subs x2, x2, #1
  ;;  20: b.ne -4 (-> 16)
  ;;  24: movz x1, #0x1000
  ;;  28: movk x1, #0x5004, lsl #16
  ;;  32: movz x2, #5
  ;;  36: movk x2, #2, lsl #16
  ;;  40: str w2, [x1, #0xF00]
  ;;  44: add x3, x3, #1
  ;;  48: b -4 (-> 44)
  ;;  52: cmp w1, #1
  ;;  56: b.eq +12 (-> 68)
  ;;  60: wfi
  ;;  64: b .
  ;;  68: wfi                           (core 1 waits for SGI 5)
  ;;  72: movz x1, #0x2000
  ;;  76: movk x1, #0x8000, lsl #16
  ;;  80: movz w2, #0x5A5A
  ;;  84: str w2, [x1]                  (DRAM mbox = #x5A5A)
  ;;  88: add x3, x3, #1
  ;;  92: b -4
  (words +tzram+ (list #xD53800A0 #x12000401 #x35000161
                       #xD2800262 #xF1000442 #x54FFFFE1
                       #xD2820001 #xF2AA0081 #xD28000A2 #xF2A00042 #xB90F0022
                       #x91000463 #x17FFFFFF
                       #x7100043F #x54000060
                       #xD503207F #x14000000
                       #xD503207F
                       (a64-movz-x 1 #x2000) (a64-movk-x16 1 #x8000)
                       (a64-movz-w 2 #x5A5A) (a64-str-w 2 1 0)
                       #x91000463 #x17FFFFFF))
  (start-cores 7))

(defun test-ipi ()
  (dolist (k '(1 4 8))
    (compare-rate "IPI (GIC SGI) between cores" k #'setup-ipi 160 :stride 19)
    (check (format nil "IPI K=~D woke core 1 and left core 2 asleep" k)
           (list (r32 +dram-mbox+) (a64-wait (aref *ccplex* 1)) (a64-wait (aref *ccplex* 2))
                 (> (aref (a64-x (aref *ccplex* 1)) 3) 0))
           '(#x5A5A 0 1 t))))

;;; ---- 3. WFE / SEV pair between cores --------------------------------------------------------------

(defun setup-wfe-sev ()
  "core 0 sends two SEVs separated by a short loop; cores 1..3 wait in WFE, count wakes in X3, and loop back to WFE"
  (setup-base :halt t)
  ;;  0: mrs x0, mpidr_el1
  ;;  4: and w1, w0, #3
  ;;  8: cbnz w1, +48 (-> 56)
  ;; 12: movz x2, #9
  ;; 16: subs x2, x2, #1
  ;; 20: b.ne -4
  ;; 24: sev
  ;; 28: movz x2, #11
  ;; 32: subs x2, x2, #1
  ;; 36: b.ne -4
  ;; 40: sev
  ;; 44: add x3, x3, #1
  ;; 48: b -4
  ;; 52: nop
  ;; 56: wfe
  ;; 60: add x3, x3, #1
  ;; 64: b -8 (-> 56)
  (words +tzram+ '(#xD53800A0 #x12000401 #x35000181
                   #xD2800122 #xF1000442 #x54FFFFE1
                   #xD503209F
                   #xD2800162 #xF1000442 #x54FFFFE1
                   #xD503209F
                   #x91000463 #x17FFFFFF #xD503201F
                   #xD503205F #x91000463 #x17FFFFFE))
  (start-cores #xF))

(defun test-wfe-sev ()
  (dolist (k '(1 4 8))
    (compare-rate "WFE/SEV pair across 4 cores" k #'setup-wfe-sev 160 :stride 19)
    (check (format nil "WFE/SEV K=~D woke cores 1..3 twice and returned to WFE" k)
           (loop for n from 1 to 3 collect (list (aref (a64-x (aref *ccplex* n)) 3) (a64-wait (aref *ccplex* n))))
           '((2 2) (2 2) (2 2)))))

;;; ---- 4. Device event (TMR0), mid-tick LIC COP IRQ, and mid-tick PMC MAIN_RST ----------------------

(defun setup-tmr0-both ()
  "TMR0 expires at us 10, waking both halted BPMP (LIC IRQ 0) and sleeping core 0 (GIC SPI 32)"
  (setup-base :halt t)
  (gic-init-core 0 0)
  (w32 (+ +gicd+ #x104) 1)                  ; enable SPI 32 (TMR0)
  (w32 (+ +gicd+ #x820) 1)                  ; target CPU 0
  (w32 (+ +lic0+ #x34) 1)                   ; enable LIC0 bit 0 for COP
  (w32 (+ +tmr+ #x00) (logior #x80000000 9)); one-shot, PTV=9 -> fires at us 10
  (words +tzram+ '(#xD503207F #x91000400 #x17FFFFFF))
  (start-cores 1))

(defun setup-midtick-lic-irq ()
  "core 0 executes 9 NOPs (not divisible by 4 or 8) then raises LIC COP IRQ mid-tick"
  (setup-base :halt t)
  (words +tzram+ (append (loop repeat 9 collect #xD503201F)
                         (list (a64-movz-x 1 #x4000) (a64-movk-x16 1 #x6000)
                               (a64-movz-w 2 #x0080) (a64-str-w 2 1 #x18) (a64-str-w 2 1 #x34)
                               #x91000400 #x17FFFFFF)))
  (start-cores 1))

(defun setup-midtick-pmc-rst ()
  "core 0 executes 9 NOPs then triggers PMC MAIN_RST mid-tick"
  (setup-base :halt t)
  (words +tzram+ (append (loop repeat 9 collect #xD503201F)
                         (list (a64-movz-x 1 #xE400) (a64-movk-x16 1 #x7000)
                               (a64-movz-w 2 #x0010) (a64-str-w 2 1 #x00)
                               #x91000400 #x17FFFFFF)))
  (start-cores 1))

(defun test-device-and-midtick ()
  (dolist (k '(1 4 8))
    (compare-rate "TMR0 IRQ wakes halted BPMP and WFI core 0" k #'setup-tmr0-both 480 :stride 37)
    (check (format nil "TMR0 K=~D woke both BPMP and core 0" k)
           (list (aref (arm-r *bpmp*) 3) (> (aref (a64-x (aref *ccplex* 0)) 0) 0))
           '(#x33 t))
    (compare-rate "mid-tick LIC COP IRQ from core 0" k #'setup-midtick-lic-irq 96 :stride 13)
    (check (format nil "mid-tick LIC IRQ K=~D ran BPMP handler" k) (aref (arm-r *bpmp*) 3) #x33)
    (compare-rate "mid-tick PMC MAIN_RST from core 0" k #'setup-midtick-pmc-rst 48 :stride 13)
    (check (format nil "mid-tick PMC MAIN_RST K=~D set RST_STATUS=3" k) (r32 (+ +pmc+ #x1B4)) 3)))

;;; ---- 5. Counted BPMP wait + active handoff to CCPLEX ----------------------------------------------

(defun setup-bpmp-wait-handoff ()
  "BPMP polls TIMERUS_CNTR_1US for 20 us (counted wait), releases core 0, then halts; BPMP rate stays 32/us"
  (setup-base :halt nil)
  ;; Pre-power core 0 partitions & set reset vector; only CAR CLR releases core 0
  (dolist (p '(0 15 14)) (w32 (+ +pmc+ #x30) (logior #x100 p)))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (words +tzram+ '(#x91000400 #x17FFFFFF)) ; core 0: add x0, x0, #1; b -4
  (let ((b *bpmp*))
    (setf (aref (arm-r b) 0) +tmrus+
          (aref (arm-r b) 2) 0
          (aref (arm-r b) 3) 20
          (aref (arm-r b) 4) (+ +car+ #x454)
          (aref (arm-r b) 5) (logior 1 (ash 1 16) (ash 1 29))
          (aref (arm-r b) 6) (+ +flow+ #x04)
          (aref (arm-r b) 7) #x40000000))
  ;; 0: ldr r1,[r0]; 4: sub r1,r1,r2; 8: cmp r1,r3; 12: blo 0; 16: str r5,[r4]; 20: str r7,[r6]; 24: b .
  (words +iram-entry+ '(#xE5901000 #xE0411002 #xE1510003 #x3AFFFFFB #xE5845000 #xE5867000 #xEAFFFFFE)))

(defun test-bpmp-wait ()
  (let ((wait-ticks nil))
    (dolist (k '(1 4 8))
      (compare-rate "counted BPMP wait + CCPLEX handoff" k #'setup-bpmp-wait-handoff 768 :stride 53)
      (run-limits k #'setup-bpmp-wait-handoff '(768) t)
      (check (format nil "BPMP wait K=~D counted turns and ran core 0" k)
             (list (> *bpmp-wait-insns* 0) (= *flow-cop-halted* 1) (> (aref (a64-x (aref *ccplex* 0)) 0) 0))
             '(t t t))
      (push (list *bpmp-insns* *soc-us*) wait-ticks))
    (check "BPMP rate unchanged across K=1,4,8" wait-ticks '((768 24) (768 24) (768 24)))))

;;; ---- 6. Counted ADSP wait beside active and sleeping A57 cores ------------------------------------

(defun periph (off v) (sys.nx.adsp::adsp-periph-write off v +all+))

(defun setup-adsp-base ()
  "BPMP halted, ADSP running its DRAM idle loop with private timer armed; ADSP rate stays 32/us"
  (setup-base :halt t)
  (w32 (+ +car+ #x2A8) #x80) (adsp-step)
  (w32 (+ +car+ #x29C) #x80) (w32 (+ +car+ #x2AC) #x80) (adsp-step)
  (let ((d *adsp*))
    (dotimes (i 15) (setf (aref (arm-r d) i) 0))
    (dotimes (i 22) (setf (aref (arm-bank d) i) 0))
    (dotimes (i 6) (setf (aref (arm-spsr d) i) 0))
    (setf (arm-vbase d) (+ +adsp-code+ #x100) (arm-pc d) +adsp-code+ (arm-npc d) +adsp-code+
          (aref (arm-r d) 9) 1 (aref (arm-r d) 10) #x00C00200 (aref (arm-r d) 12) #x00C00100)
    (arm-write-cpsr d #x13))
  ;; ADSP loop: bl +10h; b 0; nop; nop; wfe; bx lr
  (words +adsp-code+ '(#xEB000002 #xEAFFFFFD #xE320F000 #xE320F000 #xE320F002 #xE12FFF1E))
  ;; ADSP IRQ: add r8,r8,#1; clear timers; ack+eoi; subs pc,lr,#4
  (words (+ +adsp-code+ #x118) '(#xE2888001 #xE58A900C #xE58A940C #xE59CB00C #xE58CB010 #xE25EF004))
  (periph #x1000 1) (periph #x1100 (ash 1 29)) (periph #x104 #xF0) (periph #x100 1)
  (periph #x600 150) (periph #x608 7))

(defun setup-adsp-active-core0 (k)
  "ADSP waiting with private timer + core 0 modifying ADSP loop code mid-tick at ~100 ticks (100*K+7 CCPLEX steps)"
  (setup-adsp-base)
  (words +tzram+ (list (a64-movz-x 2 (* 50 k))
                       #xF1000442             ; subs x2, x2, #1
                       #x54FFFFE1             ; b.ne -4
                       #xD503201F             ; nop (forces store onto non-multiple-of-K sub-step: 100*K+7)
                       (a64-movz-x 1 (logand (+ +adsp-code+ #x10) #xFFFF))
                       (a64-movk-x16 1 (ash (+ +adsp-code+ #x10) -16))
                       (a64-movz-w 2 #x5001) (a64-movk-w16 2 #xE285) ; add r5, r5, #1
                       (a64-str-w 2 1 0)
                       #x91000400 #x17FFFFFF))
  (start-cores 1))

(defun setup-adsp-wfi-core0 ()
  "ADSP waiting with private timer + core 0 sleeping in WFI"
  (setup-adsp-base)
  (words +tzram+ '(#xD503207F #x14000000))
  (start-cores 1))

(defun test-adsp-wait ()
  (dolist (k '(1 4 8))
    (let ((setup (lambda () (setup-adsp-active-core0 k))))
      (compare-rate "counted ADSP wait + active core 0 store" k setup 400 :stride 37)
      (run-limits k setup '(400) t)
      (check (format nil "ADSP active K=~D waited, ran patched code, rate unchanged" k)
             (list (> *adsp-waited* 0) (> (aref (arm-r *adsp*) 5) 0) (= *adsp-insns* 401))
             '(t t t)))
    (compare-rate "counted ADSP wait + WFI core 0" k #'setup-adsp-wfi-core0 400 :stride 37)
    (run-limits k #'setup-adsp-wfi-core0 '(400) t)
    (check (format nil "ADSP WFI K=~D waited, took timer IRQ, rate unchanged" k)
           (list (> *adsp-waited* 0) (> (aref (arm-r *adsp*) 8) 0) (= *adsp-insns* 401))
           '(t t t))))

;;; ---- 7. O(1) cost of sleeping cores at high rate --------------------------------------------------

(defun test-sleeper-cost ()
  ;; 7a: All 4 cores in WFI (halted BPMP) for 50 us (1600 BPMP ticks): O(1) calls at K = 1, 4, 8, 64
  (let ((calls nil))
    (dolist (k '(1 4 8 64))
      (setq *ccplex-rate* k)
      (setup-base :halt t)
      (words +tzram+ '(#xD503207F #x14000000))
      (start-cores #xF)
      (bpmp-run-frame 4) ; settle all 4 cores into WFI
      (setq *bpmp-stop* 0)
      (reset-counts)
      (bpmp-run-frame 1604) ; 50 us idle
      (check (format nil "all-WFI 50us K=~D insns match 1604*K" k)
             (list *bpmp-insns* *soc-us* (aref *ccplex-insns* 0))
             (list 1604 50 (* 1604 k)))
      (push (list *a64-calls* *ccplex-calls*) calls))
    ;; Multi-us skip does 1 partial-us confirm + 1 multi-us confirm + 1 final partial-us confirm -> O(1) independent of K
    (check "all-WFI 50us call counts are identical and O(1) across K=1,4,8,64"
           (list (every (lambda (c) (equal c (first calls))) calls)
                 (<= (first (first calls)) 16)
                 (<= (second (first calls)) 8))
           '(t t t)))

  ;; 7b: 1 active core + 3 WFI cores (halted BPMP) for 10 us: sleepers add 0 a64-step calls as K grows
  (let ((overhead nil))
    (dolist (k '(1 4 8))
      (setq *ccplex-rate* k)
      (setup-base :halt t)
      (words +tzram+ '(#xD53800A0 #x12000401 #x35000061 #x91000442 #x17FFFFFF #xD503207F #x14000000))
      (start-cores #xF)
      (bpmp-run-frame 8) ; settle cores 1..3 into WFI
      (setq *bpmp-stop* 0)
      (reset-counts)
      (bpmp-run-frame 328) ; 10 us
      ;; Active core 0 steps 320*k times; extra calls come only from the 1 per-us timer sync on sleepers
      (push (- *a64-calls* (* 320 k)) overhead))
    (check "3 WFI sleepers add same bounded overhead at K=1,4,8 (independent of K)"
           (list (every (lambda (o) (= o (first overhead))) overhead)
                 (<= (first overhead) 40))
           '(t t)))

  ;; 7c: All 4 cores in WFI while BPMP is active (not halted) for 5 us: O(1) a64-step calls across K=1,4,8,64
  (let ((calls nil))
    (dolist (k '(1 4 8 64))
      (setq *ccplex-rate* k)
      (setup-base :halt nil)
      (words +tzram+ '(#xD503207F #x14000000))
      (start-cores #xF)
      (bpmp-run-frame 4) ; settle all 4 cores into WFI
      (setq *bpmp-stop* 0)
      (reset-counts)
      (bpmp-run-frame 164) ; 5 us with active BPMP
      (check (format nil "active-BPMP all-WFI 5us K=~D insns match 164*K" k)
             (list *bpmp-insns* *soc-us* (aref *ccplex-insns* 0))
             (list 164 5 (* 164 k)))
      (push *a64-calls* calls))
    (check "active-BPMP all-WFI a64-step calls identical across K=1,4,8,64"
           (list (every (lambda (c) (= c (first calls))) calls)
                 (<= (first calls) 32))
           '(t t))))

(setq *ccplex-quantum* 1)                      ; the order of single steps
(test-timer)
(test-ipi)
(test-wfe-sev)
(test-device-and-midtick)
(test-bpmp-wait)
(test-adsp-wait)
(test-sleeper-cost)

(setq *ccplex-rate* 1)
(setf (fdefinition 'a64-step) (fdefinition 'orig-a64-step)
      (fdefinition 'ccplex-step) (fdefinition 'orig-ccplex-step))
(host-write-string "nx_ccplex_rate: all passed")
(host-newline)
