;;;; flow_ccplex.lisp - tests of T210 FLOW_CTLR CCPLEX per-core halt, powergate, and wakeup.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +flow+ #x60007000)
(defconstant +car+ #x60006000)
(defconstant +sb+ #x6000C000)
(defconstant +pmc+ #x7000E400)
(defconstant +gicd+ #x50041000)
(defconstant +gicc+ #x50042000)
(defconstant +tzram+ #x7C010000)

(defun r32 (pa) (soc-read32 pa))
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun power-on-cores (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

(defun test-halt-irq-and-event-wake ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-ns* 0)
  (w32 +tzram+ #x14000000)                    ; b . (stay in TZRAM across steps)
  (power-on-cores '(0 15 14 9 10 11))
  (w32 (+ +flow+ #x040) 1)                    ; FLOW_CTLR_RAM_REPAIR
  (w32 (+ +sb+ #x230) +tzram+)                ; SB_AA64_RESET_LOW
  (w32 (+ +sb+ #x234) 0)                      ; SB_AA64_RESET_HIGH
  ;; Release cores 0..3
  (w32 (+ +car+ #x454) (logior #xF (ash #xF 16) (ash 1 29)))
  (ccplex-step)
  (check "all 4 cores released and executed one instruction"
         (loop for n below 4 collect (aref *ccplex-insns* n))
         '(1 1 1 1))
  ;; (1) HALT_CPU1_EVENTS (014h) mode 4 (STOP_UNTIL_IRQ) halts core 1 while core 0 keeps stepping
  (w32 (+ +flow+ #x014) #x80000000)
  (check "HALT_CPU1_EVENTS halts core 1 only"
         (list (flow-cpu-halted-p 1) (soc-cpu-running 1) (soc-cpu-running 0))
         '(1 0 1))
  (ccplex-step)
  (check "core 0 keeps stepping while core 1 is halted"
         (list (aref *ccplex-insns* 0) (aref *ccplex-insns* 1))
         '(2 1))
  ;; (2) GIC SPI 34 targeted at core 1 wakes core 1 and latches CPU1_CSR.INTR_FLAG (bit 15)
  (setq *soc-cpu* 1)
  (w32 (+ +gicd+ #x000) 1)
  (w32 (+ +gicc+ #x00) 1)
  (w32 (+ +gicc+ #x04) #xF0)
  (w32 (+ +gicd+ #x104) 4)                    ; enable SPI 34
  (soc-write32 (+ +gicd+ #x820) (ash 2 16) #x00FF0000) ; target CPU 1
  (w32 (+ +gicd+ #x204) 4)                    ; pend SPI 34
  (setq *soc-cpu* 0)
  (check "GIC SPI 34 asserts IRQ on core 1" (gic-irq *gic* 1) 1)
  (ccplex-step)
  (check "SPI wakes core 1, latches INTR_FLAG, clears halt mode"
         (list (flow-cpu-halted-p 1)
               (logand (r32 (+ +flow+ #x018)) #x8000)
               (ash (r32 (+ +flow+ #x014)) -29)
               (aref *ccplex-insns* 1))
         '(0 #x8000 0 2))
  ;; W1C clear CPU1_CSR.INTR_FLAG
  (w32 (+ +flow+ #x018) #x8000)
  (check "CPU1_CSR.INTR_FLAG clears via W1C" (r32 (+ +flow+ #x018)) 0)
  ;; (3) HALT_CPU2_EVENTS (01Ch, WAITEVENT mode 2) + CPU2_CSR.EVENT_ENABLE wakes on SEV from core 0
  (w32 (+ +flow+ #x020) 2)                    ; CPU2_CSR.EVENT_ENABLE
  (w32 (+ +flow+ #x01C) #x40000000)           ; HALT_CPU2_EVENTS mode 2
  (check "HALT_CPU2_EVENTS halts core 2"
         (list (flow-cpu-halted-p 2) (soc-cpu-running 2))
         '(1 0))
  (let ((before (aref *ccplex-insns* 2)))
    (ccplex-step)
    (check "core 2 stays halted before SEV" (aref *ccplex-insns* 2) before)
    (a64-send-event (aref *ccplex* 0))
    (check "SEV from core 0 sets core 2 event register"
           (a64-event (aref *ccplex* 2)) 1)
    (ccplex-step)
    (check "SEV wakes core 2, latches EVENT_FLAG, clears halt mode"
           (list (flow-cpu-halted-p 2)
                 (r32 (+ +flow+ #x020))
                 (ash (r32 (+ +flow+ #x01C)) -29)
                 (aref *ccplex-insns* 2))
           (list 0 #x4002 0 (+ before 1))))
  ;; W1C clear CPU2_CSR.EVENT_FLAG while keeping EVENT_ENABLE
  (w32 (+ +flow+ #x020) #x4002)
  (check "CPU2_CSR.EVENT_FLAG clears via W1C preserving EVENT_ENABLE"
         (r32 (+ +flow+ #x020)) 2)
  (check "no unmapped SoC accesses in halt/wake test" *soc-unmapped* 0))

(defun test-wfi-powergate-and-sgi-wake ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-ns* 0)
  (let ((vec1 (+ +tzram+ #x080))
        (vec2 (+ +tzram+ #x100)))
    (w32 vec1 #xD503207F)                     ; wfi
    (w32 vec2 #xD503201F)                     ; nop
    ;; CPU3_CSR: ENABLE (bit 0) + WAIT_WFI_BITMAP bit 3 (bit 11)
    (w32 (+ +flow+ #x028) #x00000801)
    (power-on-cores '(0 15 11))               ; CRAIL, C0NC, CE3
    (w32 (+ +flow+ #x040) 1)                  ; RAM_REPAIR
    ;; Verify non-CSR/non-HALT FLOW_CTLR write takes the sentinel (>= 4) fallthrough path
    (unless (and (= (r32 (+ +flow+ #x040)) 3) (= *flow-cpu-halted* 0))
      (error "FAIL RAM_REPAIR fallthrough: reg=~X halted=~X"
             (r32 (+ +flow+ #x040)) *flow-cpu-halted*))
    (w32 (+ +sb+ #x230) vec1)
    (w32 (+ +sb+ #x234) 0)
    ;; Release core 3 only
    (w32 (+ +car+ #x454) (logior (ash 1 3) (ash 1 19) (ash 1 29)))
    (ccplex-step)
    (check "core 3 WFI clears PMC_PWRGATE_STATUS.CE3 and enters powergate"
           (list (if (logbitp 3 *flow-cpu-pwrgated*) 1 0)
                 (if (logbitp 11 (r32 (+ +pmc+ #x38))) 1 0)
                 (soc-cpu-running 3))
           '(1 0 0))
    ;; Update SB_AA64_RESET_LOW to vec2 and wake core 3 with GIC SGI 5
    (w32 (+ +sb+ #x230) vec2)
    (setq *soc-cpu* 3)
    (w32 (+ +gicd+ #x000) 1)
    (w32 (+ +gicc+ #x00) 1)
    (w32 (+ +gicc+ #x04) #xF0)
    (w32 (+ +gicd+ #x100) (ash 1 5))          ; enable SGI 5
    (setq *soc-cpu* 0)
    (w32 (+ +gicd+ #xF00) (logior (ash (ash 1 3) 16) 5)) ; SGI 5 -> core 3
    (check "GIC SGI 5 asserts IRQ on core 3" (gic-irq *gic* 3) 1)
    (ccplex-step)
    (check "SGI wakes core 3 from powergate to updated reset vector"
           (list (if (logbitp 3 *flow-cpu-pwrgated*) 1 0)
                 (if (logbitp 11 (r32 (+ +pmc+ #x38))) 1 0)
                 (logand (r32 (+ +flow+ #x028)) #x8000)
                 (a64-pc (aref *ccplex* 3)))
           (list 0 1 #x8000 (+ vec2 4)))
    ;; (5) Clean reset and zero unmapped accesses
    (check "no unmapped SoC accesses in powergate test" *soc-unmapped* 0)
    (soc-reset)
    (ccplex-reset)
    (check "reset clears FLOW_CTLR per-core halt and powergate masks"
           (list *flow-cpu-halted* *flow-cpu-pwrgated* *soc-unmapped*)
           '(0 0 0))))

;;; ---- the interrupts HALT_CPU<n>_EVENTS names: GIC_FIQN (8), GIC_IRQN (9), LIC_FIQN (10), LIC_IRQN (11) --------

(defun wakes-p (bit irq fiq)
  "1 when core 1, halted in the mode WAITEVENT (2) with BIT of its events set, wakes with IRQ and FIQ on its lines"
  (w32 (+ +flow+ #x014) (logior #x40000000 (ash 1 bit)))
  (flow-cpu-sync 1 irq fiq 0 0)
  (- 1 (flow-cpu-halted-p 1)))

(defun test-halt-names-its-interrupts ()
  (soc-reset)
  (ccplex-reset)
  ;; the lines: the GIC's FIQ, its IRQ, the LIC's FIQ, its IRQ, each alone against each bit
  (check "each interrupt ends the halt that names it, and no other"
         (loop for bit from 8 to 11
               collect (loop for (irq fiq) in '((0 1) (1 0) (0 2) (2 0)) collect (wakes-p bit irq fiq)))
         '((1 0 0 0) (0 1 0 0) (0 0 1 0) (0 0 0 1))))

(defun halt-both-and-skip (events)
  "core 0 halted with no event but SEV's, core 1 by EVENTS, stepped until the CCPLEX skips all four cores"
  (soc-reset)
  (ccplex-reset)
  (setq *soc-ns* 0 *soc-cpu* 1)
  (w32 (+ +gicd+ #x000) 1)
  (w32 (+ +gicc+ #x00) 1)
  (w32 (+ +gicc+ #x04) #xF0)
  (w32 (+ +gicd+ #x104) 4)                    ; enable SPI 34, to CPU 1
  (soc-write32 (+ +gicd+ #x820) (ash 2 16) #x00FF0000)
  (setq *soc-cpu* 0)
  (w32 #x60004024 4)                          ; the LIC's CPU_IER_SET: interrupt 2 (SPI 34)
  (w32 +tzram+ #x14000000)                    ; b .
  (power-on-cores '(0 15 14 9))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 3 (ash 3 16) (ash 1 29)))
  (ccplex-step)
  (w32 (+ +flow+ #x000) #x40000000)
  (w32 (+ +flow+ #x014) (logior #x40000000 events))
  (dotimes (i 4) (ccplex-step))
  (list *ccplex-cache-valid* (flow-cpu-halted-p 1) (aref *ccplex-insns* 1)))

(defun core1-after-step ()
  "after one more step: core 1 halted, its count, INTR_FLAG, and core 0 still halted"
  (ccplex-step)
  (list (flow-cpu-halted-p 1) (aref *ccplex-insns* 1) (logand (r32 (+ +flow+ #x018)) #x8000) (flow-cpu-halted-p 0)))

(defun test-halt-wake-from-skipped-steps ()
  (check "LIC_IRQN: cores halted and skipped" (halt-both-and-skip (ash 1 11)) '(1 1 1))
  (sys.nx.soc::lic-set-irq 2 1)               ; the line alone: no register is written
  (check "the LIC's line wakes the skipped core 1 in the next step" (core1-after-step) '(0 2 #x8000 1))
  (check "LIC_IRQN, to be masked: cores halted and skipped" (halt-both-and-skip (ash 1 11)) '(1 1 1))
  (w32 #x60004028 4)                          ; CPU_IER_CLR: interrupt 2 no longer reaches VIRQ_CPU
  (sys.nx.soc::lic-set-irq 2 1)
  (check "an interrupt masked in CPU_IER does not end the halt" (core1-after-step) '(1 1 0 1))
  (dotimes (i 4) (ccplex-step))
  (w32 #x60004024 4)                          ; CPU_IER_SET: it is still pending
  (check "it wakes core 1 in the next step once CPU_IER lets it through" (core1-after-step) '(0 2 #x8000 1))
  (check "GIC_IRQN: cores halted and skipped" (halt-both-and-skip (ash 1 9)) '(1 1 1))
  (sys.nx.soc::lic-set-irq 2 1)
  (check "the LIC's line does not end a halt that names the GIC's" (core1-after-step) '(1 1 0 1))
  (dotimes (i 4) (ccplex-step))
  (gic-spi *gic* 34 1)
  (check "the GIC's line wakes the skipped core 1 in the next step" (core1-after-step) '(0 2 #x8000 1)))

;;; ---- which wait a core loses its power in -----------------------------------------------------------------

(defun test-wait-bitmaps ()
  (soc-reset)
  (ccplex-reset)
  ;; CPU1_CSR: ENABLE alone, with WFE's bit (5), with WFI's (9), with both, and with core 0's of each
  (check "ENABLE and the bitmaps: a core that waits by WFI, by WFE"
         (loop for csr in '(#x001 #x021 #x201 #x221 #x111 #x220)
               collect (progn (w32 (+ +flow+ #x018) csr) (list (flow-cpu-gates-p 1 1) (flow-cpu-gates-p 1 2))))
         '((1 1) (0 1) (1 0) (1 1) (0 0) (0 0))))

;;; ---- a halted core's own timer ------------------------------------------------------------------------------

(defun test-halted-core-timer ()
  "core 0, halted by HALT_CPU0_EVENTS with its power on, has CNTP set to go off in 100 ticks: its PPI ends the halt"
  (soc-reset)
  (ccplex-reset)
  (setq *soc-ns* 0 *soc-cpu* 0)
  (w32 #x700F0000 1)                          ; the system counter runs
  (w32 (+ +gicd+ #x000) 1)
  (w32 (+ +gicc+ #x00) 1)
  (w32 (+ +gicc+ #x04) #xF0)
  (w32 (+ +gicd+ #x100) (ash 1 30))           ; PPI 30, the physical timer's
  (loop for insn in '(#xD2800020              ; mov x0, #1
                      #xD2800C82              ; mov x2, #100
                      #xD51BE202              ; msr cntp_tval_el0, x2
                      #xD51BE220              ; msr cntp_ctl_el0, x0
                      #x14000000)             ; b .
        for i from 0 do (w32 (+ +tzram+ (* 4 i)) insn))
  (power-on-cores '(0 15 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  (dotimes (i 5) (ccplex-step))
  (w32 (+ +flow+ #x000) (logior #x40000000 (ash 1 9))) ; HALT_CPU0_EVENTS: WAITEVENT, GIC_IRQN
  (dotimes (i 4) (ccplex-step))
  (check "core 0 is halted before its timer goes off" (list (flow-cpu-halted-p 0) (aref *ccplex-insns* 0)) '(1 5))
  (check "the time that may pass at once ends before the halted core's timer goes off" (if (<= 1 (ccplex-next-timer-us 1000) 6) 1 0) 1)
  (soc-advance 6)                             ; 115 ticks
  (ccplex-step)
  (check "its timer ends the halt" (list (flow-cpu-halted-p 0) (gic-irq *gic* 0) (logand (r32 (+ +flow+ #x008)) #x8000)) '(0 1 #x8000)))

(test-halt-irq-and-event-wake)
(test-wfi-powergate-and-sgi-wake)
(test-halt-names-its-interrupts)
(test-halt-wake-from-skipped-steps)
(test-halted-core-timer)
(test-wait-bitmaps)
