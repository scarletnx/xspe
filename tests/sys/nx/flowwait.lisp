;;;; flowwait.lisp - the flow controller's real lines at WFE/WFI and the warm reset at a WFI that does not wait.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Two faults of #6639 (H3b) on the T210 CCPLEX:
;;;; 1. CCPLEX-ON-WAIT told FLOW-CPU-SYNC no interrupt, fiq or event line (hard-coded 0 0 0), so a WFE/WFI whose
;;;;    wake line was already asserted could power gate the core; the next turn starts a gated core again, which
;;;;    is a destructive reset. The lines are the GIC's and the LIC's to the core and its event register, as the
;;;;    turn already passed them. FLOW-CPU-SYNC now enters a gate only when no wake line is already up.
;;;; 2. RMR_EL3.RR asks for a warm reset, done at the following WFI/WFE boundary (the loader stub sequence of
;;;;    [AMS] exosphere/loader_stub/source/start.s: mov x0,#3; msr rmr_el3,x0; isb; dsb sy; 1: wfi; b 1b). A WFI
;;;;    with a pending interrupt, masked or not, completes at once and sets no wait state (Arm ARM, "Wait for
;;;;    Interrupt mechanism": WFI wake events are never masked by PSTATE.{A,I,F}; a masked interrupt wakes but is
;;;;    not taken). A one-shot A64-WFX latch names the WFI/WFE that ran, so the boundary is still seen and the
;;;;    warm reset happens. The reset is at that WFx, not after an earlier barrier or an unrelated branch.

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
(defconstant +lic+ #x60004000)
(defconstant +tzram+ #x7C010000)

(defun r32 (pa) (soc-read32 pa))
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun reset-machine ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-ns* 0 *soc-cpu* 0))

(defun power-core0 ()
  (dolist (p '(0 15 14)) (w32 (+ +pmc+ #x30) (logior #x100 p))) ; CRAIL, C0NC, CE0
  (w32 (+ +flow+ #x040) 1))                                      ; RAM_REPAIR

(defun release-core0 (vec)
  (w32 (+ +sb+ #x230) vec)                                       ; SB_AA64_RESET_LOW
  (w32 (+ +sb+ #x234) 0)                                         ; SB_AA64_RESET_HIGH
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29))))        ; release core 0

(defun pend-spi34-core0 ()
  "enable and pend GIC SPI 34 targeting core 0; the PE keeps PSTATE.I set, so it is pending but not taken"
  (setq *soc-cpu* 0)
  (w32 (+ +gicd+ #x000) 1)                                       ; GICD_CTLR
  (w32 (+ +gicc+ #x000) 1)                                       ; GICC_CTLR
  (w32 (+ +gicc+ #x004) #xF0)                                    ; GICC_PMR
  (w32 (+ +gicd+ #x104) 4)                                       ; GICD_ISENABLER1: SPI 34
  (soc-write32 (+ +gicd+ #x820) (ash 1 16) #x00FF0000)           ; GICD_ITARGETSR: CPU 0
  (w32 (+ +gicd+ #x204) 4))                                      ; GICD_ISPENDR1: pend SPI 34

(defun ce0-powered-p ()
  "1 while PMC_PWRGATE_STATUS bit for CE0 (14) reads powered"
  (if (logbitp 14 (r32 (+ +pmc+ #x38))) 1 0))

;;; ---- H3b part 1: WFE with a pending (masked) IRQ must not power gate or reset the core ----

(defun test-wfe-pending-irq ()
  (reset-machine)
  (let ((entry +tzram+))
    (w32 (+ entry 0)  #xD2824685)                                ; mov x5, #0x1234
    (w32 (+ entry 4)  #xD503205F)                                ; wfe
    (w32 (+ entry 8)  #x910004A5)                                ; add x5, x5, #1
    (w32 (+ entry 12) #x14000000)                                ; b .
    ;; CPU0_CSR: ENABLE (bit 0) + WAIT_WFE_BITMAP core 0 (bit 4)
    (w32 (+ +flow+ #x008) #x00000011)
    (power-core0)
    (pend-spi34-core0)
    (check "SPI 34 IRQ line is asserted on core 0" (gic-irq *gic* 0) 1)
    (release-core0 entry)
    (ccplex-step)                                                ; mov
    (ccplex-step)                                                ; wfe, with the IRQ already pending
    (check "WFE with a pending IRQ does not gate, halt or latch a wake flag"
           (list (if (logbitp 0 *flow-cpu-pwrgated*) 1 0)
                 (if (logbitp 0 *flow-cpu-halted*) 1 0)
                 (ce0-powered-p)
                 (if (logbitp 15 (r32 (+ +flow+ #x008))) 1 0))
           '(0 0 1 0))
    (ccplex-step)                                                ; wake and run add
    (let ((c (aref *ccplex* 0)))
      (check "core 0 continues past WFE with its register intact"
             (list (a64-pc c) (aref (a64-x c) 5) (if (logbitp 0 *flow-cpu-pwrgated*) 1 0))
             (list (+ entry 12) #x1235 0)))))

;;; ---- H3b part 1: a sleeping WFI sees the LIC line the HALT_EVENTS register names ----

(defun test-wfi-pending-lic ()
  (reset-machine)
  (let ((entry +tzram+))
    (w32 (+ entry 0) #xD503207F)                                 ; wfi
    (w32 (+ entry 4) #x14000000)                                 ; b .
    ;; CPU0_CSR: ENABLE + WAIT_WFI_BITMAP core 0 (bit 8)
    (w32 (+ +flow+ #x008) #x00000101)
    ;; HALT_CPU0_EVENTS: LIC_IRQN (bit 11), mode 0
    (w32 (+ +flow+ #x000) (ash 1 11))
    (w32 (+ +lic+ #x024) 4)                                      ; LIC CPU_IER_SET: IRQ 2
    (sys.nx.soc::lic-set-irq 2 1)
    (power-core0)
    (release-core0 entry)
    (ccplex-step)                                                ; wfi sleeps; the LIC line is high
    (check "WFI with its enabled LIC line high does not gate core 0"
           (list (if (logbitp 0 *flow-cpu-pwrgated*) 1 0) (ce0-powered-p))
           '(0 1))
    (sys.nx.soc::lic-set-irq 2 0)
    (ccplex-step)                                                ; line fell: the waiting core now gates
    (check "the WFI core gates once the LIC line clears"
           (list (if (logbitp 0 *flow-cpu-pwrgated*) 1 0) (ce0-powered-p))
           '(1 0))))

;;; ---- H3b part 2: the warm reset is at the WFI, even when that WFI does not wait ----

(defun test-warm-reset-at-nonwaiting-wfi ()
  (reset-machine)
  (let ((entry +tzram+)
        (warm (+ +tzram+ #x400)))
    (w32 (+ entry 0)  #xD2800060)                                ; mov x0, #3 (AA64=1, RR=1)
    (w32 (+ entry 4)  #xD51EC040)                                ; msr rmr_el3, x0
    (w32 (+ entry 8)  #xD5033FDF)                                ; isb
    (w32 (+ entry 12) #xD5033F9F)                                ; dsb sy
    (w32 (+ entry 16) #xD503207F)                                ; wfi
    (w32 (+ entry 20) #x14000000)                                ; b .
    (w32 (+ warm 0) #xD28ACF06)                                  ; mov x6, #0x5678
    (w32 (+ warm 4) #x14000000)                                  ; b .
    (power-core0)
    (pend-spi34-core0)
    (release-core0 entry)
    (ccplex-step)                                                ; mov x0
    (w32 (+ +sb+ #x230) warm)                                    ; the SoC holds the warm vector
    (ccplex-step)                                                ; msr rmr_el3
    (let ((c (aref *ccplex* 0)))
      (check "RMR_EL3.RR sets the request after the MSR" (list (a64-warm-req c) (a64-pc c)) (list 1 (+ entry 8)))
      (ccplex-step)                                              ; isb
      (check "no reset at ISB: the request stays for the WFI"
             (list (a64-warm-req c) (a64-pc c)) (list 1 (+ entry 12)))
      (ccplex-step)                                              ; dsb sy
      (check "no reset at DSB: the request stays for the WFI"
             (list (a64-warm-req c) (a64-pc c)) (list 1 (+ entry 16)))
      (ccplex-step)                                              ; wfi: completes at once (IRQ pending), resets
      (check "the WFI that does not wait still does the warm reset to the new vector"
             (list (a64-warm-req c) (a64-wait c) (a64-pc c)) (list 0 0 warm))
      (dotimes (i 3) (ccplex-step))                              ; mov x6; then b .
      (check "the core runs the warm vector's code"
             (list (a64-pc c) (aref (a64-x c) 6)) (list (+ warm 4) #x5678)))))

;;; ---- the same boundary for WFE: an event already set completes it at once and still resets ----

(defun test-warm-reset-at-nonwaiting-wfe ()
  (reset-machine)
  (let ((entry +tzram+)
        (warm (+ +tzram+ #x500)))
    (w32 (+ entry 0) #xD2800060)                                 ; mov x0, #3
    (w32 (+ entry 4) #xD51EC040)                                 ; msr rmr_el3, x0
    (w32 (+ entry 8) #xD503205F)                                 ; wfe
    (w32 (+ entry 12) #x14000000)                                ; b .
    (w32 (+ warm 0) #xD503201F)                                  ; nop
    (w32 (+ warm 4) #x14000000)                                  ; b .
    (power-core0)
    (release-core0 entry)
    (ccplex-step)                                                ; mov
    (w32 (+ +sb+ #x230) warm)
    (ccplex-step)                                                ; msr
    (setf (a64-event (aref *ccplex* 0)) 1)                       ; event already pending
    (ccplex-step)                                                ; wfe consumes it, then the reset
    (let ((c (aref *ccplex* 0)))
      (check "a WFE that consumes a pending event does the warm reset"
             (list (a64-warm-req c) (a64-wait c) (a64-pc c)) (list 0 0 warm)))))

(test-wfe-pending-irq)
(test-wfi-pending-lic)
(test-warm-reset-at-nonwaiting-wfi)
(test-warm-reset-at-nonwaiting-wfe)
