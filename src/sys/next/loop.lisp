;;;; loop.lisp - NeXTcube / NeXTstation scanline loop & MC68040/MC68030 run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.next)

(defun scanline-event ()
  (next-tick-line)
  (setq *scanline* (+ *scanline* 1))
  (when (>= *scanline* +lines-per-frame+)
    (setq *scanline* 0
          *frames* (wrap 64 (+ *frames* 1))
          *frame-done* 1)
    (next-tick-frame)
    (next-frame))
  (sched-in ev-scanline +line-cycles+)
  nil)

(defun run-event (slot)
  (declare (type u8 slot) (ignore slot))
  (scanline-event)
  nil)

(defun next-reset ()
  (setq *now* 0 *insns* 0 *frames* 0 *scanline* 0 *next-stop* 0 *frame-done* 0
        *rom-loaded* 0 *next-entry* #x04000000)
  (sched-reset)
  (next-bus-reset)
  (dma-reset)
  (dsp-reset)
  (next-io-reset)
  (video-reset)
  (let ((ram-sz (with-machine-model (next) (model-value :ram-size))))
    (declare (type u32 ram-sz))
    (guest-zero +ram-backing+ ram-sz))
  (with-machine-model (next)
    (feature-case
      (:color (guest-zero +color-vram-backing+ #x00200000))
      (t      (guest-zero +mono-vram-backing+  #x00040000))))
  (sched-in ev-scanline +line-cycles+)
  nil)

(defun next-boot ()
  "Reset MC68040 or MC68030 from Boot ROM vectors (00000000h) or loaded entry."
  (let ((ram-sz (with-machine-model (next) (model-value :ram-size))))
    (declare (type u32 ram-sz))
    (if (= *rom-loaded* 1)
        (with-machine-model (next)
          (feature-case
            (:m68030 (isa.m68k::m68030-reset *cpu*))
            (t       (isa.m68k::m68040-reset *cpu*))))
        (m68k-reset *cpu* *next-entry* (wrap 32 (+ #x04000000 (- ram-sz #x1000))))))
  nil)

(defun next-step (cpu)
  (declare (type m68k cpu))
  (with-machine-model (next)
    (feature-case
      (:m68030 (isa.m68k::m68030-step cpu))
      (t       (isa.m68k::m68040-step cpu))))
  (setq *insns* (wrap 64 (+ *insns* 1)))
  (when (= (m68k-stop cpu) 1)
    (next-cycles (max +bus-clocks+ (wrap 32 (- *next-event* *now*)))))
  nil)

(defun next-run ()
  "Run until a frame ends, a limit is reached, or the 680x0 halts/refuses."
  (let ((cpu *cpu*))
    (declare (type m68k cpu))
    (run-until-frame-end (*next-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (m68k-step-or-fault cpu (next-step cpu) next-peek16 *next-stop* #xFFFFFFFF 8)))
  nil)
