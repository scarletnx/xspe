;;;; loop.lisp - Saturn reset, scanline/VBlank scheduling and dual SH-2 run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

(defun scanline-event ()
  (setq *scanline* (+ *scanline* 1))
  (cdb-tick)
  (scsp-scanline)
  ;; SCU Timer 0 scanline compare & Timer 1 [MAME src/mame/sega/saturn.cpp]
  (when (logbitp 0 *scu-t1md*)
    (when (= *scanline* *scu-t0c*)
      (scu-raise-irq +scu-irq-timer0+)
      (when (logbitp 8 *scu-t1md*)
        (scu-raise-irq +scu-irq-timer1+)))
    (when (and (not (logbitp 8 *scu-t1md*)) (< *scanline* +vblank-start+))
      (scu-raise-irq +scu-irq-timer1+)))
  (cond ((= *scanline* +vblank-start+)
         (smpc-vblank)
         (vdp2-render-frame)
         (vdp1-vblank-in)
         (setq *frames* (+ *frames* 1)
               *frame-done* 1)
         (saturn-frame)
         (scu-raise-irq +scu-irq-vbl-in+))
        ((>= *scanline* (machine-model-value saturnhw :lines))
         (setq *scanline* 0)
         (vdp1-vblank-out)
         (scu-raise-irq +scu-irq-vbl-out+))
        (t
         (scu-raise-irq +scu-irq-hbl-in+)))
  (sched-in ev-scanline +line-cycles+)
  nil)

(defun run-event (slot)
  (declare (type u8 slot) (ignore slot))
  (scanline-event)
  nil)

(defun saturn-reset ()
  (setq *now* 0 *insns* 0 *sh2-insns* 0 *frames* 0 *scanline* 0 *saturn-stop* 0 *frame-done* 0
        *active-sh2* 0 *ssh2-on* 0 *bios-loaded* 0
        *code-ndirty* 0 *code-overflow* 0)
  (dotimes (i 262144) (setf (aref *code-lines* i) 0))
  (sched-reset)
  (bus-reset)
  (scu-reset)
  (scsp-reset)
  (cdb-reset)
  (vdp-reset)
  (bios-install-hle)
  (isa.sh::sh2-start *msh2* +default-load+ +default-sp+)
  (isa.sh::sh2-start *ssh2* +default-load+ #x060FC000)
  (setf (sh-vbr *msh2*) #x06000000
        (sh-vbr *ssh2*) #x06000400)
  (sched-in ev-scanline +line-cycles+)
  nil)

(defun saturn-sh2-step-one (cpu)
  "step one SH-2 instruction on CPU, intercepting HLE BIOS calls on Master SH-2"
  (declare (type sh cpu))
  (when (and (= *active-sh2* 0) (= *bios-loaded* 0))
    (let ((pc (sh-pc cpu)))
      (declare (type u32 pc))
      ;; Run HLE BIOS service in the RTS delay slot (stub + 2) where sh-taken=1 prevents IRQ preemption
      (when (and (= (logand pc 3) 2) (> pc +bios-stub-base+) (< pc +bios-stub-end+)
                 (/= (- pc 2) +bios-empty-rts+))
        (saturn-bios-call (- pc 2)))))
  (isa.sh::sh2-step cpu)
  nil)

(defun saturn-sh2-run-interp (cpu limit max)
  "interpret up to MAX instructions on CPU (stopping early on fault/refusal)"
  (declare (type sh cpu) (type u32 limit max) (ignore limit))
  (let ((n 0))
    (declare (type u32 n))
    (loop
      (when (or (>= n max) (>= (sh-stop cpu) 2)) (return n))
      (saturn-sh2-step-one cpu)
      (setq n (+ n 1)))))

(declaim (notinline saturn-sh2-slice))
(defun saturn-sh2-slice (cpu max)
  "run up to MAX SH-2 instructions through recompiled blocks (when src/rec is loaded) or interpreter"
  (declare (type sh cpu) (type u32 max))
  (saturn-sh2-run-interp cpu #xFFFFFFFF max))

(defun saturn-step (cpi)
  "step Master SH-2 (and Slave SH-2 when enabled), advance the clock, and run due events"
  (declare (type u32 cpi))
  (setq *active-sh2* 0)
  (saturn-sh2-step-one *msh2*)
  (when (>= (sh-stop *msh2*) 2)
    (return-from saturn-step nil))
  (when (= *ssh2-on* 1)
    (setq *active-sh2* 1)
    (isa.sh::sh2-step *ssh2*)
    (setq *active-sh2* 0
          *sh2-insns* (wrap 64 (+ *sh2-insns* 1))))
  (when (and (= *dsp-ex* 1) (= *dsp-ep* 0))
    (scudsp-step))
  (setq *insns* (wrap 64 (+ *insns* 1))
        *sh2-insns* (wrap 64 (+ *sh2-insns* 1))
        *now* (+ *now* cpi))
  (when (>= *now* *next-event*)
    (run-events))
  nil)

(defun saturn-step-block (cpi)
  "run Master SH-2 (and Slave SH-2 when enabled) in recompiled blocks up to the next scanline event"
  (declare (type u32 cpi))
  (when (and (= *dsp-ex* 1) (= *dsp-ep* 0))
    (saturn-step cpi)
    (return-from saturn-step-block nil))
  (let* ((rem (if (> *next-event* *now*) (floor (- *next-event* *now*) cpi) 1))
         (cap (if (= *insn-limit* 0)
                  rem
                  (if (> *insn-limit* *insns*) (min rem (- *insn-limit* *insns*)) 0)))
         (budget (wrap 32 (max 1 (min #xFFFFFFFF cap)))))
    (declare (type u64 rem cap) (type u32 budget))
    (when (= cap 0)
      (return-from saturn-step-block nil))
    (if (= *ssh2-on* 0)
        (progn
          (setq *active-sh2* 0)
          (let ((ran (saturn-sh2-slice *msh2* budget)))
            (declare (type u32 ran))
            (setq *insns* (wrap 64 (+ *insns* ran))
                  *sh2-insns* (wrap 64 (+ *sh2-insns* ran))
                  *now* (+ *now* (* (the u64 ran) (the u64 cpi))))))
        (let ((slice (min budget 64)))
          (declare (type u32 slice))
          (setq *active-sh2* 0)
          (let ((ran (saturn-sh2-slice *msh2* slice))
                (sran 0))
            (declare (type u32 ran sran))
            (when (and (< (sh-stop *msh2*) 2) (= *ssh2-on* 1) (> ran 0))
              (setq *active-sh2* 1
                    sran (saturn-sh2-slice *ssh2* ran)
                    *active-sh2* 0))
            (setq *insns* (wrap 64 (+ *insns* ran))
                  *sh2-insns* (wrap 64 (+ *sh2-insns* ran sran))
                  *now* (+ *now* (* (the u64 ran) (the u64 cpi)))))))
    (when (>= *now* *next-event*)
      (run-events)))
  nil)

(defun saturn-run-frame ()
  "run dual SH-2 until a frame ends, a limit is reached, or Master SH-2 faults"
  (saturn-pad-set (host-hid-sample 0))
  (let ((cpi *cpi*))
    (declare (type u32 cpi))
    (run-until-frame-end (*saturn-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (sh-step-or-fault *msh2* (saturn-step-block cpi) *saturn-stop* :report nil))))

(defun saturn-run ()
  "run dual SH-2 until a limit (*FRAME-LIMIT*, *INSN-LIMIT*) or Master SH-2 fault stops it"
  (run-frames (*saturn-stop* *frames* *frame-limit*) (saturn-run-frame))
  nil)
