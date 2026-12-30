;;;; ccplex_run.lisp - tests of CCPLEX-RUN: the same state as CCPLEX-STEP step by step, wherever a stretch starts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A program has one event (a write, a wait, an interrupt taken). It is run the slow way up to each of its
;;;; first steps, then a stretch is let run, so that the event falls on the stretch's first step, on the one
;;;; after it, and so on; the states and the steps done must be those of single steps. That holds with turns of
;;;; one step; longer ones are tested at the end.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +gicd+ #x50041000)
(defconstant +gicc+ #x50042000)
(defconstant +sysctr+ #x700F0000)
(defconstant +tzram+ #x7C010000)
(defconstant +car+ #x60006000)
(defconstant +sb+ #x6000C000)
(defconstant +flow+ #x60007000)
(defconstant +pmc+ #x7000E400)

(setq *ccplex-quantum* 1)
(setq *fmt-verbose* 0)                        ; not each core's start
;; nor the state at each refusal
(setf (fdefinition 'ccplex-say-core) (lambda (n) n nil))

(defun w32 (pa v) (soc-write32 pa v #xFFFFFFFF))

(defparameter *run-a64-calls* 0)
(defun run-orig-a64-step (cpu) (declare (type a64 cpu) (ignore cpu)) nil)
(setf (fdefinition 'run-orig-a64-step) (fdefinition 'a64-step))
(setf (fdefinition 'a64-step)
      (lambda (cpu)
        (setq *run-a64-calls* (+ *run-a64-calls* 1))
        (run-orig-a64-step cpu)))
(defparameter *run-turns* 0)
(defun run-orig-turn (n) (declare (type u32 n) (ignore n)) 0)
(setf (fdefinition 'run-orig-turn) (fdefinition 'ccplex-turn))
(setf (fdefinition 'ccplex-turn)
      (lambda (n)
        (setq *run-turns* (+ *run-turns* 1))
        (run-orig-turn n)))

(defun setup (prog cores)
  "the CORES (a bit each) released at PROG; the counter runs, timer PPI 30 and SPI 34 go to core 0"
  (sys.nx.soc::soc-reset-core)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0 *soc-us* 0)
  (dotimes (n 4)
    (let ((c (aref *ccplex* n)))
      (setf (a64-event c) 0 (a64-excl-on c) 0)
      (dotimes (i 31) (setf (aref (a64-x c) i) 0))))
  (loop for insn in prog for i from 0 do (w32 (+ +tzram+ (* i 4)) insn))
  (w32 #x80200000 0)                          ; *PROG-STORE*'s word
  (w32 +sysctr+ 1)
  (w32 (+ +gicd+ #x000) 1)
  (w32 (+ +gicd+ #x100) (ash 1 30))
  (w32 (+ +gicd+ #x104) 4)
  (w32 (+ +gicd+ #x820) (ash 1 16))
  (w32 (+ +gicc+ #x00) 1)
  (w32 (+ +gicc+ #x04) #xF0)
  (dolist (p '(0 15 14 9 10 11)) (w32 (+ +pmc+ #x30) (logior #x100 p)))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior cores (ash cores 16) (ash 1 29)))
  nil)

(defun snapshot ()
  (list (loop for n below 4
              collect (let ((c (aref *ccplex* n)))
                        (list (a64-pc c) (a64-wait c) (aref *ccplex-insns* n) (a64-event c) (a64-irq c) (a64-fiq c)
                              (a64-excl-on c) (a64-exc c) (loop for i below 6 collect (aref (a64-x c) i)))))
        (gic-irq-out *gic*) (gic-fiq-out *gic*) *ccplex-on* *ccplex-stopped* *soc-cpu*
        *flow-cpu-halted* *flow-cpu-pwrgated* (dev-reg *flow* #x08) (dev-reg *pmc* #x38)))

(defun slow-run (most)
  "CCPLEX-RUN as it is defined, a CCPLEX-STEP at a time"
  (let ((hgen *soc-halt-gen*) (ran 0))
    (loop while (and (< ran most) (= *soc-halt-gen* hgen)) do
      (ccplex-step)
      (setq ran (+ ran 1)))
    ran))

(defconstant +most+ 20)

(defun trace-of (prog cores prepare starts us fast)
  "from each of the first STARTS steps, US microseconds later: the steps done and the state after a stretch, and again after a second"
  (loop for start below starts
        collect (progn
                  (setup prog cores)
                  (funcall prepare)
                  (dotimes (i start) (ccplex-step))
                  (when (> us 0) (soc-advance us))
                  (let* ((r1 (if fast (ccplex-run +most+) (slow-run +most+))) (s1 (snapshot))
                         (r2 (if fast (ccplex-run +most+) (slow-run +most+))) (s2 (snapshot)))
                    (list r1 s1 r2 s2)))))

(defun first-difference (a b)
  "-1 when A and B are the same, else the start whose stretch differs"
  (loop for x in a for y in b for i from 0
        do (unless (equal x y) (return i))
        finally (return -1)))

(defun compare (label prog cores starts &key (us 0) (prepare (lambda () nil)))
  (check (format nil "~A: as single steps from every start" label)
         (first-difference (trace-of prog cores prepare starts us t) (trace-of prog cores prepare starts us nil))
         -1))

;; every program: MRS X0, MPIDR_EL1; AND W1, W0, #3, then core 0 and the others part (one core: no such head)

;; core 0: ADD, ADD, SEV, a loop of ADD; the others: WFE, ADD, again
(defparameter *prog-sev*
  '(#xD53800A0 #x12000401 #x350000C1 #x91000442 #x91000442 #xD503209F #x91000442 #x17FFFFFF
    #xD503205F #x91000463 #x17FFFFFE))
;; the same with core 3 as the sender
(defparameter *prog-sev3*
  '(#xD53800A0 #x92400401 #xF1000C3F #x540000C1 #x91000442 #x91000442 #xD503209F #x91000442 #x17FFFFFF
    #xD503205F #x91000463 #x17FFFFFE))
;; CNTP_TVAL_EL0 0, ADD, CNTP_CTL_EL0 1: its output rises at once
(defparameter *prog-timer*
  '(#xD2800020 #xD51BE21F #x91000442 #xD51BE220 #x91000442 #x17FFFFFF))
;; GICC_IAR read: the interrupt acknowledged, the core's line falls with no register written
(defparameter *prog-iar*
  '(#x52840001 #x72AA0081 #x91000442 #xB9400C23 #x91000442 #x17FFFFFF))
;; core 0: 0 to RST_CPUG_CMPLX_CLR, which releases none, but is a write of CAR; all in a loop of ADD
(defparameter *prog-car*
  '(#xD53800A0 #x12000401 #x35000081 #x528C0004 #x72AC0004 #xB9045481 #x91000442 #x17FFFFFF))
;; core 0: ADD, WFI; the others a loop of ADD
(defparameter *prog-wfi*
  '(#xD53800A0 #x12000401 #x35000061 #x91000442 #xD503207F #x91000442 #x17FFFFFF))
;; core 0: SPSR_EL3 10h, ERET to AArch32, which is refused; the others a loop of ADD
(defparameter *prog-refused*
  '(#xD53800A0 #x12000401 #x35000081 #xD2800203 #xD51E4003 #xD69F03E0 #x91000442 #x17FFFFFF))
;; core 1: core 0 into reset (RST_CPUG_CMPLX_SET), ADD, out of it (_CLR); core 0 a loop of ADD
(defparameter *prog-release*
  '(#xD53800A0 #x12000401 #x340000E1 #x528C0004 #x72AC0004 #x320083E5 #xB9045085 #x91000442 #xB9045485
    #x91000442 #x17FFFFFF))
;; core 0: CNTP armed for 10 counts, a loop of ADD; core 1: HALT_CPU0_EVENTS mode 1, ADD, ADD, 0
(defparameter *prog-halt*
  '(#xD53800A0 #x12000401 #x34000161 #x528E0004 #x72AC0004 #x52A40005 #x91000442 #xB9000085 #x91000442
    #x91000442 #xB900009F #x91000442 #x17FFFFFF #xD2800145 #xD51BE205 #xD2800025 #xD51BE225 #x17FFFFFA))
;; ADD three times, SEVL, a loop of ADD
(defparameter *prog-sevl*
  '(#x91000442 #x91000442 #x91000442 #xD50320BF #x91000442 #x17FFFFFF))
;; core 0: LDXR, WFE; the others: ADD, ADD, a store to the address it marks
(defparameter *prog-store*
  '(#xD53800A0 #x12000401 #x52B00404 #x340000C1 #x91000442 #x91000442 #xB9000081 #x91000442 #x17FFFFFF
    #x885F7C83 #xD503205F #x17FFFFFC))

;; core 0: stores to DRAM again and again; the others: WFI
(defparameter *prog-stores*
  '(#xD53800A0 #x12000401 #x35000081 #x52B00404 #xB9000081 #x17FFFFFF #xD503207F #x17FFFFFF))

(compare "stores to DRAM, three asleep" *prog-stores* #xF 8)
(compare "SEV of core 0 to three in WFE" *prog-sev* #xF 7)
(compare "SEV of core 3 to three in WFE" *prog-sev3* #xF 8)
(compare "a timer that the core itself starts" *prog-timer* 1 5)
(compare "an IRQ acknowledged" *prog-iar* 1 5 :prepare (lambda () (gic-spi *gic* 34 1)))
(compare "an FIQ acknowledged" *prog-iar* 1 5 :prepare (lambda () (w32 (+ +gicc+ #x00) 9) (gic-spi *gic* 34 1)))
(compare "WFI of one core, three at work" *prog-wfi* #xF 6)
(compare "a core refused, three at work" *prog-refused* #xF 7)
(compare "a core reset and released by another" *prog-release* 3 10)
;; core 0's timer runs out in the microsecond between, while it is halted
(compare "a core halted and let go by another" *prog-halt* 3 12 :us 1)
(compare "a write of CAR, all four at work" *prog-car* #xF 7)
(compare "a store to a core's exclusive" *prog-store* 3 8)
;; the power gate's bit left set on a core that runs, its CSR with EVENT_ENABLE: FLOW-CPU-SYNC asks its event
(compare "SEVL with the power gate's bit set" *prog-sevl* 1 5
         :prepare (lambda ()
                    (ccplex-step)
                    (setf (dev-reg *flow* #x08) 2)
                    (setq *flow-cpu-pwrgated* 1)))

(defun test-work ()
  "what a stretch leaves out, counted"
  (setup *prog-wfi* #xE)
  (dotimes (i 8) (ccplex-step))
  (setq *run-turns* 0 *run-a64-calls* 0)
  (check "32 steps of three cores at work, one held" (ccplex-run 32) 32)
  (check "the first step asks all four cores, the others none" *run-turns* 4)
  (check "each core at work steps each time" *run-a64-calls* 96)
  ;; core 0 reaches its WFI in the stretch's 5th step: it steps no more after its first quiet turn
  (setup *prog-wfi* #x3)
  (setq *run-turns* 0 *run-a64-calls* 0)
  (check "32 steps with a core that goes to sleep" (ccplex-run 32) 32)
  (check "the sleeper steps 6 times, the other 32" *run-a64-calls* 38)
  ;; what may start a stretch: a core at work, started, and its timers' outputs told
  (setup *prog-wfi* #xF)
  (check "none before the cores are started" (ccplex-awake) 0)
  (dotimes (i 2) (ccplex-step))               ; each reset in the first moves the timers' number
  (check "all four after two steps" (ccplex-awake) #xF)
  (soc-advance 1)
  (check "none once the counter moved" (ccplex-awake) 0)
  (setup *prog-wfi* 1)
  (dotimes (i 3) (ccplex-step))
  (setq *ccplex-on* 0)
  (check "none while a core at work is not started" (ccplex-awake) 0)
  ;; a store to memory is no change of a register: the sleepers stay out of it
  (setup *prog-stores* #xF)
  (dotimes (i 8) (ccplex-step))
  (setq *run-turns* 0)
  (check "32 steps of a core that stores to DRAM, three asleep" (ccplex-run 32) 32)
  (check "only the first asks the sleepers" *run-turns* 4)
  (check "stores that change the touch number: boot ROM, IRAM, a device, below, in and above TZRAM, a device, DRAM"
         (loop for pa in '(#x0 #x4003FFFC #x50000000 #x7C00FFFC #x7C010000 #x7C01FFFC #x7C020000 #x7FFFFFFC #x80000000)
               collect (let ((touch *soc-touch-gen*)) (w32 pa 0) (- *soc-touch-gen* touch)))
         '(0 0 1 1 0 0 1 1 0))
  (let ((touch *soc-touch-gen*))
    (soc-halt-bump)
    (check "a bump of the halt number is one of the touch number" (- *soc-touch-gen* touch) 1)))
(test-work)

(defparameter *run-lines* 0)
(setf (fdefinition 'ccplex-device-line)
      (lambda (pa v w digits) pa v w digits (setq *run-lines* (+ *run-lines* 1)) nil))

(defun test-notes ()
  "what the bus notes of a read and a write: of memory nothing, of TZRAM that it was the last read"
  (setup *prog-wfi* 0)
  (check "reads: the last one kept, in the ring, a hint of a wait: IRAM's end, a device, TZRAM, a device, a counter, DRAM"
         (loop for pa in '(#x4003FFFC #x4FFFFFFC #x50000000 #x7C00FFFC #x7C010000 #x7C01FFFC #x7C020000 #x7FFFFFFC
                           #x60005010 #x80000000)
               collect (let ((n sys.nx.soc::*soc-ring-n*))
                         (setq sys.nx.soc::*soc-last-read* 0 *soc-wait-hint* 0)
                         (soc-read32 pa)
                         (list (if (= sys.nx.soc::*soc-last-read* pa) 1 0) (- sys.nx.soc::*soc-ring-n* n)
                               *soc-wait-hint*)))
         '((0 0 0) (0 0 0) (1 1 0) (1 1 0) (1 0 0) (1 0 0) (1 1 0) (1 1 0) (1 0 1) (0 0 0)))
  (check "writes in the ring: IRAM, a device, TZRAM, a device, DRAM"
         (loop for pa in '(#x4003FFFC #x50000000 #x7C010000 #x7FFFFFFC #x80000000)
               collect (let ((n sys.nx.soc::*soc-ring-n*)) (w32 pa 1) (- sys.nx.soc::*soc-ring-n* n)))
         '(0 1 0 1 0))
  (a64-bus-read32 #x50000000 0)
  (a64-bus-write32 #x50000000 0 0)
  (check "a core's accesses give no line" *run-lines* 0)
  (setq *fmt-verbose* 3)
  (a64-bus-read32 #x50000000 0)
  (a64-bus-write32 #x50000000 0 0)
  (setq *fmt-verbose* 0)
  (check "with --log 3 they do" *run-lines* 2))
(test-notes)

(defun test-quantum ()
  "turns of more steps than one: a core alone is as before, cores together lose and win no step"
  (setq *ccplex-quantum* 7)
  (compare "turns of 7: a timer that the core itself starts" *prog-timer* 1 5)
  (compare "turns of 7: an IRQ acknowledged" *prog-iar* 1 5 :prepare (lambda () (gic-spi *gic* 34 1)))
  (compare "turns of 7: stores to DRAM" *prog-stores* 1 8)
  (setup *prog-wfi* #xE)
  (dotimes (i 8) (ccplex-step))
  (setq *run-turns* 0 *run-a64-calls* 0)
  (let ((before (loop for n below 4 collect (aref *ccplex-insns* n))))
    (check "turns of 7: 32 steps of three cores at work" (ccplex-run 32) 32)
    (check "each did 32" (loop for n below 4 for b in before collect (- (aref *ccplex-insns* n) b)) '(0 32 32 32))
    (check "and no more" *run-a64-calls* 96))
  ;; core 0 waits in its 5th step of the stretch, the others go on
  (setup *prog-wfi* #xF)
  (setq *run-a64-calls* 0)
  (check "turns of 7: a core that goes to sleep" (ccplex-run 32) 32)
  (check "it waits" (a64-wait (aref *ccplex* 0)) 1)
  (check "each core has had its 32 steps" (loop for n below 4 collect (aref *ccplex-insns* n)) '(32 32 32 32))
  ;; core 0 writes a device register every third step: the others keep its pace
  (setup *prog-car* #xF)
  (let ((ran 0))
    (loop while (< ran 70) do (setq ran (+ ran (ccplex-run (- 70 ran))))) ; a write of CAR ends each
    (check "turns of 7: beside a core that writes a device register again and again the others keep its pace"
           (list ran (loop for n below 4 collect (aref *ccplex-insns* n))) '(70 (70 70 70 70))))
  ;; core 0 sends its event: the three that wait go on, core 3 too, whose turn comes last
  (setup *prog-sev* #xF)
  (ccplex-run 64)
  (check "turns of 7: an event reaches all that wait"
         (loop for n from 1 below 4 collect (> (aref (a64-x (aref *ccplex* n)) 3) 0)) '(t t t))
  (check "the same twice"
         (first-difference (trace-of *prog-store* 3 (lambda () nil) 8 0 t) (trace-of *prog-store* 3 (lambda () nil) 8 0 t))
         -1))
(test-quantum)

(defun test-blocks ()
  "blocks of 5 instructions, a turn 7: each runs to its end, and the core's next turn is shorter by what it is ahead"
  (setup *prog-wfi* #xE)
  (dotimes (i 8) (ccplex-step))
  (setf (fdefinition 'a64-rec-burst)
        (lambda (cpu most) (if (< most 5) 0 (progn (dotimes (i 5) (a64-step cpu)) 5))))
  (setq *run-a64-calls* 0)
  (let ((before (loop for n below 4 collect (aref *ccplex-insns* n))) (ahead 0) (ok t))
    (dotimes (i 40)
      (ccplex-run 8)
      (setq ahead (loop for n below 4 collect (aref *ccplex-ahead* n)))
      (unless (and (= *run-a64-calls* (+ (* 3 8 (+ i 1)) (reduce #'+ ahead))) (every (lambda (a) (< a 5)) ahead)) (setq ok nil)))
    (check "blocks: 320 steps of three cores, and what each is ahead of them, less than a block" ok t)
    (check "each did 320" (loop for n below 4 for b in before collect (- (aref *ccplex-insns* n) b)) '(0 320 320 320)))
  ;; the others have their steps whatever a core that waits was ahead
  (setup *prog-wfi* #xF)
  (ccplex-run 64)
  (check "blocks: a core that waits is ahead of nothing" (list (a64-wait (aref *ccplex* 0)) (aref *ccplex-ahead* 0)) '(1 0))
  (check "each core has had its 64 steps" (loop for n below 4 collect (aref *ccplex-insns* n)) '(64 64 64 64))
  (setf (aref *ccplex-ahead* 1) 3)
  (ccplex-start 1)
  (check "a core at its reset is ahead of nothing" (aref *ccplex-ahead* 1) 0)
  (setq *ccplex-quantum* 1)
  (setup *prog-wfi* #xE)
  (setq *run-a64-calls* 0)
  (ccplex-run 9)
  (check "turns of one step have no block" (list *run-a64-calls* (loop for n below 4 collect (aref *ccplex-ahead* n))) '(27 (0 0 0 0))))
(test-blocks)

(format t "nx_ccplex_run: all passed~%")
