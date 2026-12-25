;;;; loop.lisp - Mattel Intellivision power-on reset, STIC VBlank INTRM scheduler and frame loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.intv)

(defun intv-power-on (&optional (clear-ram 1))
  "reset CP1610, STIC, AY-3-8914, Intellivoice, controllers, RAM, and EXEC/GROM"
  (declare (type u8 clear-ram))
  (setq *cycles* 0 *insns* 0 *frames* 0 *intv-stop* 0 *frame-done* 0
        *scanline* 0 *line-cycles* 0)
  (dotimes (i 16) (setf (aref *page-bank* i) 0))
  (when (= clear-ram 1)
    (dotimes (i 240) (setf (aref *scratch-ram* i) 0))
    (dotimes (i 352) (setf (aref *sys-ram* i) 0))
    (dotimes (i 512) (setf (aref *gram* i) 0))
    (dotimes (i 2048) (setf (aref *ecs-ram* i) 0)))
  (when (= *grom-loaded* 0)
    (stic-init-builtin-grom))
  (when (= *exec-loaded* 0)
    (build-case
      (:hle (intv-install-stub-exec))
      (t (say 0 "intv: lle mode without --exec ROM; installing minimal reset trampoline")
         (intv-install-stub-exec))))
  (stic-reset)
  (intv-audio-power-on)
  (intv-io-power-on)
  (ivoice-reset)
  (cp1610-reset *cpu* #x1000)
  nil)

(defun intv-advance-line ()
  "advance one scanline: enter VBlank at line 192 (render STIC, open bus, pulse INTRM), wrap frame"
  (let ((vbl (intv-vblank-line))
        (irq-end (+ (intv-vblank-line) (intv-vblank-irq-lines)))
        (total (intv-lines-per-frame)))
    (declare (type u16 vbl irq-end total))
    (setq *scanline* (+ *scanline* 1))
    (when (= *scanline* vbl)
      ;; Active display ended: render STIC frame + collisions, open VBlank bus window,
      ;; clear display-enable latch (CPU must write 0020h during VBlank), assert INTRM
      (stic-render-frame)
      (setq *stic-bus-open* 1
            *stic-disp-en* 0)
      (setf (cp1610-irq *cpu*) 1))
    (when (= *scanline* irq-end)
      ;; End of VBlank INTRM pulse
      (setf (cp1610-irq *cpu*) 0))
    (when (>= *scanline* total)
      ;; End of VBlank: start new active frame; lock STIC/GRAM bus if CPU wrote 0020h
      (setq *scanline* 0
            *stic-bus-open* (if (= *stic-disp-en* 1) 0 1)
            *frames* (wrap 64 (+ *frames* 1))
            *frame-done* 1)
      (intv-frame)))
  nil)

(defun intv-step (cpu)
  "execute one CP1610 instruction and advance AY-3-8914 audio, Intellivoice and STIC scanlines"
  (declare (type cp1610 cpu))
  (let ((dt (cp1610-step cpu))
        (cpl (intv-cycles-per-line)))
    (declare (type u32 dt) (type u16 cpl))
    (setq *insns* (wrap 64 (+ *insns* 1))
          *cycles* (wrap 64 (+ *cycles* dt))
          *line-cycles* (wrap 16 (+ *line-cycles* dt)))
    (intv-audio-advance dt)
    (ivoice-tick dt)
    (loop while (>= *line-cycles* cpl) do
      (setq *line-cycles* (- *line-cycles* cpl))
      (intv-advance-line)))
  nil)

(defun intv-run ()
  "run until a frame completes or a limit is reached"
  (let ((cpu *cpu*))
    (declare (type cp1610 cpu))
    (intv-pad-set 0 (logand (host-pad-state 0) #xFFFF))
    (intv-pad-set 1 (logand (host-pad-state 1) #xFFFF))
    (run-until-frame-end (*intv-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (progn
          (intv-step cpu)
          (when (/= (cp1610-exc cpu) 0)
            (say 0 "run: the CP1610 stopped at $" (hex (cp1610-pc cpu) 4)
                 ": opcode $" (hex (cp1610-refused cpu) 3))
            (setq *intv-stop* 2)
            (return)))))
  nil)
