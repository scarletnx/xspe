;;;; loop.lisp - Atari Lynx power-on reset, cycle-accurate Mikey/Suzy tick, and 65SC02 run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.lynx)

(defun lynx-tick-cycle ()
  "Advance Atari Lynx clock, Mikey timers & 4-ch LFSR audio, and 60 Hz LCD DMA frame."
  (setq *cycles* (wrap 64 (+ *cycles* 1))
        *frame-cyc* (+ *frame-cyc* 1))
  (mikey-tick-cycle)
  (when (>= *frame-cyc* +frame-cycles+)
    (setq *frame-cyc* (- *frame-cyc* +frame-cycles+)
          *frames* (wrap 64 (+ *frames* 1))
          *frame-done* 1)
    (mikey-render-frame)
    (lynx-frame))
  nil)

(defun lynx-power-on (&optional (clear-ram 1))
  "Reset 65SC02 (g65sc02), Suzy, Mikey, MAPCTL, and boot from Boot ROM or .o entry."
  (declare (type u8 clear-ram))
  (setq *cycles* 0 *insns* 0 *frames* 0 *frame-cyc* 0 *lynx-stop* 0 *frame-done* 0)
  (when (and (= clear-ram 1) (= *bll-loaded* 0))
    (dotimes (i #x10000) (mem-write 8 (+ +ram+ i) 0)))
  (when (= *bootrom-loaded* 0)
    (bios-install-stub))
  (cart-bus-reset)
  (suzy-reset)
  (mikey-reset)
  (let ((cpu *cpu*))
    (declare (type m6502 cpu))
    (m6502-init-cpu cpu)
    (if (= *bll-loaded* 1)
        (progn
          (setq *mapctl* #x0C)          ; RAM at FE00h-FFFFh, Suzy & Mikey active
          (setf (m6502-pc cpu) *bll-entry*
                (m6502-npc cpu) *bll-entry*))
        (isa.m6502::g65sc02-reset cpu)))
  nil)

(defun lynx-step (cpu)
  (declare (type m6502 cpu))
  (isa.m6502::g65sc02-step cpu)
  (setq *insns* (wrap 64 (+ *insns* 1)))
  nil)

(defun lynx-run ()
  (let ((cpu *cpu*))
    (declare (type m6502 cpu))
    (lynx-pad-set (logand (host-pad-state 0) #xFFFF))
    (run-until-frame-end (*lynx-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
      (m6502-step-or-fault cpu (lynx-step cpu) *lynx-stop*)))
  nil)
