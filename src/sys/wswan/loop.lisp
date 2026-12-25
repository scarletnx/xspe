;;;; loop.lisp - Bandai WonderSwan reset, V30MZ stepping, scanline timers/IRQs, and frame loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wswan)

(defun wswan-power-on (&optional (clear-ram 1))
  "Reset V30MZ (real mode at FFFF:0000), internal RAM, ASWAN/SPHINX PPU, sound, and cart mapper."
  (declare (type u8 clear-ram))
  (setq *cycles* 0 *insns* 0 *frames* 0 *scanline* 0 *line-cyc* 0 *ws-stop* 0 *frame-done* 0)
  (when (= clear-ram 1)
    (dotimes (i #x10000) (mem-write 8 (+ +iram+ i) 0)))
  (bus-reset)
  (ppu-reset)
  (sound-reset)
  (cart-reset)
  (let ((cpu *cpu*))
    (declare (type i386 cpu))
    (i386-reset cpu)
    (i386-cache-flush)
    ;; V30MZ resets to FFFF:0000 (physical FFFF0h) with SP=2000h in real-address mode [MAME]
    (setf (aref (i386-sel cpu) 1) #xFFFF
          (aref (i386-sbase cpu) 1) #xFFFF0
          (i386-eip cpu) 0
          (i386-neip cpu) 0
          (aref (i386-gprs cpu) 4) #x2000))
  nil)

(defun wswan-advance-line ()
  "Advance one scanline (256 CPU cycles): render active line, tick HBlank/VBlank timers & IRQs."
  (when (< *scanline* +ws-h+)
    (ppu-render-line *scanline*))
  ;; Line compare IRQ (bit 4)
  (when (= *scanline* *line-cmp*)
    (wswan-raise-irq 4))
  ;; HBlank timer (TMR_CTRL bit 0 enable, bit 1 auto-reload -> IRQ 7; counter 0 does not fire [MESEN])
  (when (and (logbitp 0 *tmr-ctrl*) (> *hbl-cnt* 0))
    (setq *hbl-cnt* (- *hbl-cnt* 1))
    (when (= *hbl-cnt* 0)
      (wswan-raise-irq 7)
      (if (logbitp 1 *tmr-ctrl*)
          (setq *hbl-cnt* *hbl-pre*)
          (setq *tmr-ctrl* (logandc2 *tmr-ctrl* #x01)))))
  ;; VBlank entry at scanline 144
  (when (= *scanline* +ws-h+)
    (wswan-raise-irq 6)                 ; VBlank IRQ
    (when (and (logbitp 2 *tmr-ctrl*) (> *vbl-cnt* 0)) ; VBlank timer (IRQ 5) [MESEN]
      (setq *vbl-cnt* (- *vbl-cnt* 1))
      (when (= *vbl-cnt* 0)
        (wswan-raise-irq 5)
        (if (logbitp 3 *tmr-ctrl*)
            (setq *vbl-cnt* *vbl-pre*)
            (setq *tmr-ctrl* (logandc2 *tmr-ctrl* #x04))))))
  (rtc-advance +cycles-per-line+)
  (setq *scanline* (+ *scanline* 1))
  (when (> *scanline* *lcd-vtotal*)
    (setq *scanline* 0
          *frames* (wrap 64 (+ *frames* 1))
          *frame-done* 1)
    (wswan-frame))
  nil)

(defun wswan-step (cpu)
  (declare (type i386 cpu))
  ;; Deliver pending WonderSwan IRQ if IF=1
  (let ((vec (wswan-pending-irq-vec)))
    (declare (type u16 vec))
    (when (and (/= vec #xFFFF) (i386-intr-ready-p cpu))
      (setf (i386-halted cpu) 0)
      (i386-intr cpu (wrap 8 vec))))
  (let ((dt 4))
    (declare (type u32 dt))
    (if (/= (i386-halted cpu) 0)
        (setq dt 8)
        (let ((st (i386-step cpu)))
          (declare (type u8 st))
          (setq *insns* (wrap 64 (+ *insns* 1)))
          (unless (= st +i386-ok+)
            (setq *ws-stop* 2))))
    (setq *cycles* (wrap 64 (+ *cycles* dt))
          *line-cyc* (+ *line-cyc* dt))
    (wswan-sdma-advance dt)
    (sound-advance dt)
    (loop while (>= *line-cyc* +cycles-per-line+) do
      (setq *line-cyc* (- *line-cyc* +cycles-per-line+))
      (wswan-advance-line)))
  nil)

(defun wswan-run ()
  (let ((cpu *cpu*))
    (declare (type i386 cpu))
    (wswan-pad-set (logand (host-pad-state 0) #xFFFF))
    (run-until-frame-end (*ws-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
      (wswan-step cpu)
      (when (/= *ws-stop* 0) (return))))
  nil)
