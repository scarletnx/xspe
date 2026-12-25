;;;; mem.lisp - Vectrex memory map, MOS 6522 VIA -> DAC/integrator & AY-3-8912 PSG bus hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.vectrex)

(declaim (type (simple-array s8 (4)) *joy-axis*)
         (type s8 *dac-zero-ref* *dac-audio*))
(defparameter *joy-axis* (make-array 4 :element-type 's8 :initial-element 0)) ; P1X, P1Y, P2X, P2Y (-128..127)
(defparameter *dac-zero-ref* 0)
(defparameter *dac-audio* 0)

(defun vec-s8 (b)
  (declare (type u8 b))
  (if (logbitp 7 b) (- b 256) b))

(defun vec-update-irq ()
  (setf (m6809-irq *cpu*) (via-irq-p *via*))
  nil)

(defun vec-via-sync ()
  "propagate MOS 6522 VIA outputs to DAC/integrators, ZERO/BLANK, analog comparator PB5, and AY-3-8912 PSG
   [MAME src/mame/gce/vectrex.cpp]"
  (let* ((pa (via-out-a *via*))
         (pb (via-out-b *via*))
         (pcr (via-pcr *via*))
         (bc1 (if (logbitp 4 pb) 1 0))
         (bdir (if (logbitp 3 pb) 1 0))
         (mux-en (= (logand pb 1) 0))
         (sel (logand (ash pb -1) 3)))
    (declare (type u8 pa pb pcr bc1 bdir sel))
    ;; AY-3-8912 PSG bus on Port A + PB4(BC1)/PB3(BDIR)
    (cond
      ((and (= bdir 1) (= bc1 1)) (ay-write-addr pa))
      ((and (= bdir 1) (= bc1 0)) (ay-write-data pa))
      ((and (= bdir 0) (= bc1 1)) (via-set-in-a *via* (ay-read-data)))
      (t nil))
    ;; DAC X is always Port A; MUX=0 routes Port A to Y(0), ZERO-REF(1), Z(2), Audio(3)
    (setq *dac-x* (vec-s8 pa))
    (when mux-en
      (case sel
        (0 (setq *dac-y* (vec-s8 pa)))
        (1 (setq *dac-zero-ref* (vec-s8 pa)))
        (2 (setq *dac-z* (logand pa #x7F)))
        (t (setq *dac-audio* (vec-s8 pa)))))
    ;; Analog joystick comparator on VIA PB5: 1 when selected axis > DAC X voltage [MAME vectrex.cpp]
    (let ((cmp (if (> (aref *joy-axis* sel) *dac-x*) #x20 0)))
      (declare (type u8 cmp))
      (via-set-in-b *via* (logior (logand pb #xDF) cmp)))
    ;; RAMP = Port B bit 7 (0 = integrating, 1 = hold)
    (setq *beam-ramp* (if (logbitp 7 pb) 1 0))
    ;; ZERO = CA2 (PCR bits 3:1: 110 = low/zeroed, 111 = high/active)
    (let ((ca2-mode (logand (ash pcr -1) 7)))
      (declare (type u8 ca2-mode))
      (cond
        ((= ca2-mode 6) (setq *beam-zero* 0 *beam-x* 0 *beam-y* 0))
        ((= ca2-mode 7) (setq *beam-zero* 1))
        (t nil)))
    ;; BLANK = CB2 (PCR bits 7:5: 110 = low/blanked, 111 = high/unblanked) or SR bit 7
    (let ((cb2-mode (logand (ash pcr -5) 7)))
      (declare (type u8 cb2-mode))
      (cond
        ((= cb2-mode 6) (setq *beam-blank* 0))
        ((= cb2-mode 7) (setq *beam-blank* 1))
        (t (setq *beam-blank* (if (logbitp 7 (via-sr *via*)) 1 0))))))
  nil)

;; 6809 space. The 6522 answers in 16 bytes, again and again; reading or writing it moves the interrupt
;; line, a write also reaches the DAC, the beam and the PSG
(defbusmap vec-bus (:bits 16 :sizes (8) :open #xFF :peek ((8 vec-peek8)) :for ((isa.m6809::m6809-bus)))
  (cart #x0000 #x8000 :rom +cart+)
  (ram  #xC800 #x0800 :ram +ram+ :mirror #x400)
  (via  #xD000 #x0800 :mirror #x10 :read (via-read *via* off) :write (via-write *via* off v)
                      :after-write (vec-via-sync) :after (vec-update-irq))
  (bios #xE000 #x2000 :rom +bios+))
