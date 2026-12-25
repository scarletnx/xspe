;;;; loop.lisp - Philips CD-i scanline scheduler, VDSC/CDIC/SCC ticking and CPU run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cdi)

(defun scanline-event ()
  (with-machine-model (cdi)
    (let ((total-lines (model-value :lines-per-frame)))
      (declare (type u32 total-lines))
      (when (= *scanline* 0)
        (mcd212-vblank-start))
      (mcd212-render-line *scanline*)
      (scc-tick-line)
      (cdic-tick-line)
      (setq *scanline* (+ *scanline* 1))
      (when (>= *scanline* total-lines)
        (setq *scanline* 0
              *frames* (wrap 64 (+ *frames* 1))
              *frame-done* 1)
        (slave-tick-frame)
        (cdi-frame))
      (sched-in ev-scanline +line-cycles+)))
  nil)

(defun run-event (slot)
  (declare (type u8 slot) (ignore slot))
  (scanline-event)
  nil)

(defun cdi-reset ()
  (setq *now* 0 *insns* 0 *frames* 0 *scanline* 0 *cdi-stop* 0 *frame-done* 0
        *rom-loaded* 0 *cdi-entry* 0)
  (sched-reset)
  (cdi-bus-reset)
  (scc-reset)
  (mcd212-reset)
  (cdic-reset)
  (slave-reset)
  (guest-zero +ram-a-base+ +ram-bank-sz+)
  (guest-zero +ram-b-base+ +ram-bank-sz+)
  (sched-in ev-scanline +line-cycles+)
  nil)

(defun cdi-boot ()
  "Start the SCC68070 from the ROM reset vectors (or raw binary entry)."
  (if (= *rom-loaded* 1)
      (isa.m68k::scc68070-reset *cpu*)
      (m68k-reset *cpu* *cdi-entry* #x0007F000))
  nil)

(defun cdi-step (cpu)
  (declare (type m68k cpu))
  (isa.m68k::scc68070-step cpu)
  (setq *insns* (wrap 64 (+ *insns* 1)))
  (when (= (m68k-stop cpu) 1)
    (cdi-cycles (max +bus-clocks+ (wrap 32 (- *next-event* *now*)))))
  nil)

(defun cdi-run ()
  "Run until a frame ends, a limit is reached, or the SCC68070 halts/refuses."
  (let ((cpu *cpu*))
    (declare (type m68k cpu))
    (run-until-frame-end (*cdi-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (m68k-step-or-fault cpu (cdi-step cpu) cdi-peek16 *cdi-stop* #xFFFFFFFF 8)))
  nil)
