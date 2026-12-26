;;;; loop.lisp - Atari 7800 power-on reset, master-clock fast/slow bus, MARIA scanline/DMA/DLI loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.a7800)

(defun a78-advance-master (mcyc)
  "advance Atari 7800 master 7.16/7.09 MHz clock by MCYC ticks: audio, RIOT 1.19 MHz timer,
   MARIA scanline rendering, DMA cycle stealing, DLI NMI, WSYNC release, and VBlank"
  (declare (type u32 mcyc))
  (setq *master-cycles* (wrap 64 (+ *master-cycles* mcyc))
        *line-mcycles* (+ *line-mcycles* mcyc)
        *riot-mcyc-acc* (+ *riot-mcyc-acc* mcyc))
  (a78-audio-advance mcyc)
  ;; Clock RIOT 6532 timer once per 6 master clocks (1.19 MHz)
  (loop while (>= *riot-mcyc-acc* 6) do
    (setq *riot-mcyc-acc* (- *riot-mcyc-acc* 6))
    (riot-tick-119))
  (a78-update-irq)
  ;; Release 1-cycle NMI pulse
  (when (= *nmi-pulse* 1)
    (setf (m6502-nmi *cpu*) 0)
    (setq *nmi-pulse* 0))
  ;; End-of-scanline processing (454 master clocks/line)
  (loop while (>= *line-mcycles* +mcycles-per-line+) do
    (setq *line-mcycles* (- *line-mcycles* +mcycles-per-line+)
          *scanline* (+ *scanline* 1))
    ;; Release MARIA/TIA WSYNC at end of scanline
    (when (= *maria-wsync* 1)
      (setq *maria-wsync* 0)
      (setf (m6502-rdy *cpu*) 1))
    (let ((vb-end (a78-vblank-end))
          (vb-start (a78-vblank-start)))
      (declare (type u32 vb-end vb-start))
      (when (= *scanline* vb-end)
        (maria-set-vblank 0)
        (maria-frame-start))
      (when (and (>= *scanline* vb-end) (< *scanline* vb-start))
        (let ((dma-mcyc (maria-step-scanline (- *scanline* vb-end) (a78-pal-p))))
          (declare (type u16 dma-mcyc))
          ;; MARIA DMA steals master cycles from SALLY on each active scanline
          (when (> dma-mcyc 0)
            (setq *master-cycles* (wrap 64 (+ *master-cycles* dma-mcyc))
                  *line-mcycles* (+ *line-mcycles* dma-mcyc)
                  *riot-mcyc-acc* (+ *riot-mcyc-acc* dma-mcyc))
            (a78-audio-advance dma-mcyc))
          (when (= *maria-dli-nmi* 1)
            (setf (m6502-nmi *cpu*) 1)
            (setq *nmi-pulse* 1))))
      (when (= *scanline* vb-start)
        (maria-set-vblank 1))
      (when (>= *scanline* (a78-lines-per-frame))
        (setq *scanline* 0
              *frames* (wrap 64 (+ *frames* 1))
              *frame-done* 1)
        (a78-poll-pads)
        (a78-frame))))
  nil)

(defun a78-tick-fast ()
  "one fast 1.79 MHz SALLY cycle (4 master clocks)"
  (setq *cycles* (wrap 64 (+ *cycles* 1)))
  (a78-advance-master 4)
  nil)

(defun a78-tick-slow-extra ()
  "extra +2 master clocks for slow 1.19 MHz TIA/RIOT bus accesses (total 6 master clocks)"
  (a78-advance-master 2)
  nil)

(defun a78-power-on (&optional (clear-ram 1))
  (declare (type u8 clear-ram))
  (setq *master-cycles* 0 *cycles* 0 *insns* 0 *frames* 0
        *a78-stop* 0 *frame-done* 0 *scanline* 0 *line-mcycles* 0
        *riot-mcyc-acc* 0 *nmi-pulse* 0 *compat-warned* 0)
  (when (= clear-ram 1)
    (dotimes (i #x1000) (mem-write 8 (+ +ram+ i) 0)))
  (maria-reset)
  (riot-reset)
  (cart-reset)
  (a78-audio-power-on)
  ;; Without BIOS (HLE mode), lock INPTCTRL into 7800 MARIA mode with BIOS disabled (#x07)
  (when (= *bios-size* 0)
    (maria-inptctrl-write #x07))
  (let ((cpu *cpu*))
    (declare (type m6502 cpu))
    (m6502-init-cpu cpu)
    (setf (m6502-rdy cpu) 1)
    (let ((vec (logior (a78-peek8 #xFFFC) (ash (a78-peek8 #xFFFD) 8))))
      (declare (type u16 vec))
      (setf (m6502-pc cpu) vec (m6502-npc cpu) vec)))
  nil)

(defun a78-step (cpu)
  (declare (type m6502 cpu))
  (isa.m6502::mos6502-step cpu)
  (setq *insns* (wrap 64 (+ *insns* 1)))
  nil)

(defun a78-run ()
  (let ((cpu *cpu*))
    (declare (type m6502 cpu))
    (run-until-frame-end (*a78-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
      (m6502-step-or-fault cpu (a78-step cpu) *a78-stop*)))
  nil)
