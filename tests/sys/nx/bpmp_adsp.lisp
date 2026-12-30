;;;; bpmp_adsp.lisp - tests of an ADSP that waits beside the main cores: counted steps against single ones, for all that ends a wait.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-bpmp-adsp
  (:use :cl :core :lib :dev :dev.irq.gic :isa.a32 :isa.a64 :sys.nx.soc :sys.nx.ccplex :sys.nx.adsp :sys.nx.bpmp))
(in-package :test-nx-bpmp-adsp)

(defconstant +all+  #xFFFFFFFF)
(defconstant +tzram+ #x7C010000)
(defconstant +car+  #x60006000)
(defconstant +flow+ #x60007000)
(defconstant +sb+   #x6000C000)
(defconstant +pmc+  #x7000E400)
(defconstant +code+ #x80100000)           ; the ADSP's program, its vectors at +100h, its data at +2000h
(defconstant +flag+ #x80102000)

(defun w32 (pa v) (soc-write32 pa v +all+))

(defun check (label got want)
  (if (equal got want)
      (progn (host-write-string "ok ") (host-write-string label) (host-newline))
      (error "FAIL ~A: ~{~S~%~}" label
             (if (and (consp got) (consp want))
                 (loop for g in got for w in want unless (equal g w) return (list g w))
                 (list got want)))))

;;; ---- the state compared, the reference runner -----------------------------------------------------

(defun snap ()
  (let ((c *adsp*))
    (list (loop for i below 15 collect (aref (arm-r c) i))
          (list (arm-pc c) (arm-npc c) (arm-cpsr c) (arm-halted c) (arm-irq-line c) (arm-fiq-line c) *adsp-insns*)
          (loop for off in '(#x200 #x204 #x20C #x210 #x214 #x604 #x608 #x60C #x624 #x62C)
                collect (dev-reg *adsp-scu* off))
          (list sys.nx.adsp::*adsp-ptmr-div* sys.nx.adsp::*adsp-gtmr-div* sys.nx.adsp::*adsp-wdog-div*
                sys.nx.adsp::*adsp-in* sys.nx.adsp::*adsp-out* sys.nx.adsp::*adsp-run*)
          (list *bpmp-insns* *soc-us* sys.nx.soc::*soc-last-read* (gic-irq-out *gic*)
                (gic-irq *agic* 0) (gic-irq *agic* 1))
          (loop for n below 4
                for a = (aref *ccplex* n)
                collect (list (a64-pc a) (a64-wait a) (aref *ccplex-insns* n) (aref (a64-x a) 0))))))

(defun run (setup limits fast)
  "SETUP, then the machine up to each of LIMITS, by BPMP-RUN-FRAME (FAST) or by single steps -> what it was at each"
  (funcall setup)
  (setq *adsp-waited* 0)
  (let ((out nil))
    (dolist (lim limits)
      (setq *bpmp-stop* 0)
      (if fast (bpmp-run-frame lim) (loop while (= *bpmp-stop* 0) do (bpmp-step-one lim)))
      (push (snap) out))
    (nreverse out)))

(defun compare (label setup most &key (waits t) (step 37))
  "the fast run and the single steps give the same after each STEP steps and in one call; WAITS: that steps were counted"
  (let ((limits (loop for k from step to most by step collect k)))
    (check (format nil "~A, each ~D steps" label step) (run setup limits t) (run setup limits nil))
    (let ((fast (run setup (list most) t)) (waited (> *adsp-waited* 0)))
      (check (format nil "~A, one call" label) fast (run setup (list most) nil))
      (check (format nil "~A: ~:[none~;some~] counted" label waits) waited waits))))

;;; ---- the programs ---------------------------------------------------------------------------------

(defun a64-movz-x (rd imm16) (logior #xD2800000 (ash imm16 5) rd))
(defun a64-movk-x16 (rd imm16) (logior #xF2A00000 (ash imm16 5) rd))
(defun a64-movz-w (rd imm16) (logior #x52800000 (ash imm16 5) rd))
(defun a64-movk-w16 (rd imm16) (logior #x72A00000 (ash imm16 5) rd))
(defun a64-str-w (rt rn off) (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))

(defun emit-a64-prog (words)
  (loop for w in words for i from 0 do (w32 (+ +tzram+ (* i 4)) w)))

(defun start-ccplex-core0 ()
  (dolist (p '(0 15 14)) (w32 (+ +pmc+ #x30) (logior #x100 p)))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29))))

(defun core0-store (nops addr v)
  "core 0: NOPS steps of nothing, then V stored at ADDR (32 bits), then a loop"
  (emit-a64-prog (append (loop repeat nops collect #xD503201F)
                         (list (a64-movz-x 1 (logand addr #xFFFF)) (a64-movk-x16 1 (ash addr -16))
                               (a64-movz-w 2 (logand v #xFFFF)) (a64-movk-w16 2 (ash v -16))
                               (a64-str-w 2 1 0)
                               #x91000400 #x17FFFFFF)))
  (start-ccplex-core0))

(defun words (at list) (loop for w in list for i from 0 do (w32 (+ at (* 4 i)) w)))

(defun adsp-idle-program (&optional (idle #xE320F002))
  "a loop that calls a function of one instruction, IDLE (WFE, which does nothing here)"
  (words +code+ (list #xEB000002        ; bl +10h
                      #xEAFFFFFD        ; b +0
                      #xE320F000 #xE320F000
                      idle
                      #xE12FFF1E)))     ; bx lr

(defun setup-base ()
  "the BPMP halted, the main cores off, the ADSP out of its reset at +CODE+ in Supervisor mode, interrupts taken"
  (soc-reset)
  (bpmp-reset #x40010000)
  (dotimes (n 4)
    (let ((x (a64-x (aref *ccplex* n)))) (dotimes (i 31) (setf (aref x i) 0))))
  (w32 (+ +flow+ #x04) #x40000000)
  (w32 (+ +car+ #x2A8) #x80) (adsp-step)
  (w32 (+ +car+ #x29C) #x80) (w32 (+ +car+ #x2AC) #x80) (adsp-step)
  (let ((c *adsp*))
    (dotimes (i 15) (setf (aref (arm-r c) i) 0))
    (dotimes (i 22) (setf (aref (arm-bank c) i) 0))
    (dotimes (i 6) (setf (aref (arm-spsr c) i) 0))
    (setf (arm-vbase c) (+ +code+ #x100) (arm-pc c) +code+ (arm-npc c) +code+
          (aref (arm-r c) 9) 1
          (aref (arm-r c) 10) #x00C00200     ; the timers
          (aref (arm-r c) 12) #x00C00100)    ; the CPU interface
    (arm-write-cpsr c #x13))
  (adsp-idle-program)
  ;; the interrupt: counted (R8), the timers' flags cleared, acknowledged, back
  (words (+ +code+ #x118) (list #xE2888001 #xE58A900C #xE58A940C #xE59CB00C #xE58CB010 #xE25EF004)))

(defun periph (off v) (sys.nx.adsp::adsp-periph-write off v +all+))
(defun adsp-gic-on ()
  (periph #x1000 1) (periph #x1100 (logior (ash 1 27) (ash 1 29))) (periph #x104 #xF0) (periph #x100 1))

(defun core0-counts () (emit-a64-prog '(#x91000400 #x17FFFFFF)) (start-ccplex-core0))
(defun core0-sleeps () (emit-a64-prog '(#xD503207F #x17FFFFFF)) (start-ccplex-core0))

;;; ---- 1. nothing happens ---------------------------------------------------------------------------

(compare "a loop, the cores off" #'setup-base 1500)
(compare "a loop, core 0 at work" (lambda () (setup-base) (core0-counts)) 1500)
(compare "a loop, core 0 asleep" (lambda () (setup-base) (core0-sleeps)) 1500)
(compare "WFI" (lambda () (setup-base) (adsp-idle-program #xE320F003) (core0-counts)) 1500)
(run (lambda () (setup-base) (core0-counts)) '(3200) t)
(check "most of a wait is counted" (> *adsp-waited* 3000) t)

;;; ---- 2. the ADSP's own timers ----------------------------------------------------------------------

(dolist (idle '(#xE320F002 #xE320F003))
  (dolist (core0 '(core0-counts core0-sleeps))
    (dolist (case (if (eq core0 'core0-counts) '((150 #x7) (151 #x107) (99 #x5) (153 #x3)) '((47 #x307))))
      (destructuring-bind (load ctl) case
        (compare (format nil "the private timer, ~D, control ~X, ~:[a loop~;WFI~]" load ctl (= idle #xE320F003))
                 (lambda () (setup-base) (adsp-idle-program idle) (adsp-gic-on) (funcall core0)
                   (periph #x600 load) (periph #x608 ctl))
                 700)))
    (check "its interrupts came"
           (progn (run (lambda () (setup-base) (adsp-idle-program idle) (adsp-gic-on) (funcall core0)
                         (periph #x600 150) (periph #x608 7))
                       '(1100) t)
                  (aref (arm-bank *adsp*) 0)
                  (aref (arm-r *adsp*) 8))
           7)
    (dolist (case (if (eq core0 'core0-counts) '((170 90 #xF) (172 0 #x7) (173 77 #xB)) '((171 91 #x10F))))
      (destructuring-bind (at inc ctl) case
        (compare (format nil "the global timer, ~D, ~D, control ~X, ~:[a loop~;WFI~]" at inc ctl (= idle #xE320F003))
                 (lambda () (setup-base) (adsp-idle-program idle) (adsp-gic-on) (funcall core0)
                   (periph #x210 at) (periph #x218 inc) (periph #x208 ctl))
                 700)))))
(compare "the watchdog as a timer" (lambda () (setup-base) (core0-counts) (periph #x620 140) (periph #x628 #x103)) 1100)

;;; ---- 3. a core's store ------------------------------------------------------------------------------

(dotimes (k 4)
  (compare (format nil "the loop's code changed after ~D" (+ 200 k))
           (lambda () (setup-base) (core0-store (+ 200 k) (+ +code+ #x10) #xE2855001))        ; add r5, r5, #1
           700)
  (check "it runs the new code" (> (aref (arm-r *adsp*) 5) 0) t)
  (compare (format nil "memory polled, changed after ~D" (+ 200 k))
           (lambda ()
             (setup-base) (w32 +flag+ 0)
             (setf (aref (arm-r *adsp*) 1) +flag+)
             (words +code+ (list #xE5910000 #xE3500000 #x0AFFFFFC #xE2855001 #xEAFFFFFA))     ; ldr, cmp, beq, add, b
             (core0-store (+ 200 k) +flag+ 1))
           700)
  (check "the change is seen" (> (aref (arm-r *adsp*) 5) 0) t))

;; the same with core 0's MMU on: its first store puts the page among those it stores to without the bus, before
;; the ADSP's wait is proven
(defun core0-store-mapped (nops addr v)
  "core 0 at EL3: its MMU on (1 GiB blocks, VA = PA), V stored 800h after ADDR, NOPS steps of nothing, V stored
   at ADDR and loaded, then a loop"
  (words #x80310000 (list 0 0 #x40000701 0 #x80000701 0 0 0))
  (emit-a64-prog (append (list (a64-movz-x 3 0) (a64-movk-x16 3 #x8031) #xD51E2003         ; TTBR0_EL3
                               (a64-movz-x 3 #x20) (a64-movk-x16 3 #x8080) #xD51E2043      ; TCR_EL3: T0SZ 32
                               (a64-movz-x 3 #xFF) #xD51EA203                              ; MAIR_EL3: normal memory
                               (a64-movz-x 3 #x0831) (a64-movk-x16 3 #x30C5) #xD51E1003    ; SCTLR_EL3.M
                               #xD5033FDF                                                  ; isb
                               (a64-movz-x 1 (logand addr #xFFFF)) (a64-movk-x16 1 (ash addr -16))
                               (a64-movz-w 2 (logand v #xFFFF)) (a64-movk-w16 2 (ash v -16))
                               (a64-str-w 2 1 #x800))
                         (loop repeat nops collect #xD503201F)
                         (list (a64-str-w 2 1 0) #xB9400024 #x91000400 #x17FFFFFF)))      ; the load: a page kept
  (start-ccplex-core0))
(dotimes (k 4)
  (compare (format nil "the loop's code changed after ~D, core 0's MMU on" (+ 300 k))
           (lambda () (setup-base) (core0-store-mapped (+ 300 k) (+ +code+ #x10) #xE2855001))
           700)
  (check "it runs the new code" (> (aref (arm-r *adsp*) 5) 0) t)
  (check "core 0 kept its pages" (some #'plusp isa.a64::*a64-dr-tag*) t))

;; between two microseconds, as a device writes it (a channel that SOC-ADVANCE moves)
(let ((both (loop for fast in '(t nil)
                  collect (let ((a (run (lambda () (setup-base) (core0-counts)) '(320) fast)))
                            (w32 (+ +code+ #x10) #xE2855001)
                            (append a (run (lambda ()) '(700) fast))))))
  (check "the loop's code changed between two calls" (first both) (second both))
  (check "it runs the new code" (> (aref (arm-r *adsp*) 5) 0) t))
;; an interrupt that is masked stays up, and the wait goes on
(compare "the private timer's interrupt masked"
         (lambda () (setup-base) (adsp-gic-on) (core0-counts) (arm-write-cpsr *adsp* #x93) (periph #x600 150) (periph #x608 7))
         700)

;;; ---- 4. the AGIC, the reset, the SMMU ---------------------------------------------------------------

(defun agic-on ()
  "the AGIC's interrupt 60 to the ADSP (interface 1), straight to the core (its own controller off)"
  (w32 #x702F9000 1) (w32 #x702F9104 (ash 1 28)) (w32 #x702F983C 2)
  (setq *ape-master* 1)
  (ape-write32 #x702FA004 #xF0 +all+) (ape-write32 #x702FA000 1 +all+)
  (setq *ape-master* 0)
  (setf (aref (arm-r *adsp*) 12) #x702FA000))
(dolist (idle '(#xE320F002 #xE320F003))
  (dotimes (k (if (= idle #xE320F003) 2 4))
    (compare (format nil "an AGIC interrupt after ~D, ~:[a loop~;WFI~]" (+ 200 k) (= idle #xE320F003))
             (lambda () (setup-base) (adsp-idle-program idle) (agic-on) (core0-store (+ 200 k) #x702F9204 (ash 1 28)))
             700)
    (check "it is taken" (aref (arm-r *adsp*) 8) 1)
    (compare (format nil "its reset asserted after ~D, ~:[a loop~;WFI~]" (+ 200 k) (= idle #xE320F003))
             (lambda () (setup-base) (adsp-idle-program idle) (core0-store (+ 200 k) (+ +car+ #x2A8) #x80))
             700)
    (check "it is held" (adsp-live-p) 0)))

(defconstant +l1+ #x80200000)
(defconstant +l2+ #x80204000)
(defun other-code ()
  "the loop once more at 8030_0000h, R5 counting in it"
  (words #x80300000 (list #xEB000002 #xEAFFFFFD #xE320F000 #xE320F000 #xE2855001 #xE12FFF1E)))
(defun mmu-on ()
  "a table of small pages over the section of +CODE+, everyone may do everything"
  (w32 (+ +l1+ (* 4 #x801)) (logior +l2+ 1))
  (w32 +l2+ (logior +code+ #x32))
  (setf (aref (arm-cp15 *adsp*) +cp15-ttbr0+) +l1+
        (aref (arm-cp15 *adsp*) +cp15-dacr+) 1
        (aref (arm-cp15 *adsp*) +cp15-control+) (logior 1 (aref (arm-cp15 *adsp*) +cp15-control+))))
(dotimes (k 4)
  (compare (format nil "its MMU's table changed after ~D" (+ 200 k))
           (lambda () (setup-base) (other-code) (mmu-on)
             (core0-store (+ 200 k) +l2+ (logior #x80300000 #x32)))
           700)
  ;; another core's store is no invalidation: the A9's TLB has the page that was there
  (check "it runs what its TLB has" (aref (arm-r *adsp*) 5) 0)
  (compare (format nil "the SMMU's table changed, its TLB flushed after ~D" (+ 200 k))
           (lambda () (setup-base) (other-code)
             ;; the APE's address space 1: its directory at 8021_0000h, one table at 8021_1000h
             (setf (aref (dev.soc.tegra:tmc-ptb *mc*) 1) (logior #xE0000000 #x80210))
             (w32 (+ #x80210000 (* 4 (ash +code+ -22))) (logior #xF0000000 #x80211))
             (w32 (+ #x80211000 (* 4 #x100)) (logior #xE0000000 (ash +code+ -12)))
             (setf (dev-reg *mc* #xAB8) #x80000001 (dev-reg *mc* #x10) 1)
             (sys.nx.adsp::adsp-phys-read +code+ 4)      ; the old page is in the SMMU's TLB, and stays until the flush
             (w32 (+ #x80211000 (* 4 #x100)) (logior #xE0000000 #x80300))
             (core0-store (+ 200 k) #x70019030 0))
           700)
  (check "it runs what is there now" (> (aref (arm-r *adsp*) 5) 0) t))

;; state load while a wait is proven: SOC-STATE-FORGET + ADSP-WAIT-DROP drop the proof even when memory changes past SOC-WRITE32
(let ((both (loop for fast in '(t nil)
                  collect (let ((a (run (lambda () (setup-base) (core0-counts)) '(320) fast)))
                            (soc-state-forget)
                            (adsp-wait-drop)
                            (dev-dma-write32 (+ +code+ #x10) #xE2855001)
                            (append a (run (lambda ()) '(700) fast))))))
  (check "state load while waiting" (first both) (second both))
  (check "it runs the loaded code" (> (aref (arm-r *adsp*) 5) 0) t))

;; a byte load from the instruction's own PC must not overwrite *ADSP-LOOK-INSN*
(compare "a loop that loads a byte from its own PC"
         (lambda ()
           (setup-base)
           (setf (aref (arm-r *adsp*) 1) (+ +code+ #x10))
           (adsp-idle-program #xE5D10000) ; ldrb r0, [r1]
           (core0-counts))
         700)

;;; ---- 5. what is no wait ------------------------------------------------------------------------------

(compare "a loop that counts"
         (lambda () (setup-base) (adsp-idle-program #xE2855001) (core0-counts)) 700 :waits nil)
(compare "a loop that stores"
         (lambda () (setup-base) (setf (aref (arm-r *adsp*) 1) +flag+) (adsp-idle-program #xE5810000) (core0-counts))
         700 :waits nil)
(compare "a loop that reads a timer"
         (lambda () (setup-base) (setf (aref (arm-r *adsp*) 1) #x00C00200) (adsp-idle-program #xE5910000)
           (core0-counts) (periph #x208 1))
         700 :waits nil)
(compare "a loop that asks a timer's flag"
         (lambda () (setup-base) (setf (aref (arm-r *adsp*) 1) #x00C0020C) (adsp-idle-program #xE5910000)
           (core0-counts) (periph #x210 300) (periph #x208 3))
         700 :waits nil)

(host-write-string "nx_bpmp_adsp: all passed")
(host-newline)
