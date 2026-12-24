;;;; mem.lisp - TRS-80 Color Computer memory map: dual MC6821 PIAs, MC6883 SAM, and 6809 bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.coco)

(defun coco-update-irqs ()
  (setf (m6809-irq *cpu*) (pia-irq-p *pia0*)
        (m6809-firq *cpu*) (pia-irq-p *pia1*))
  nil)

;;; BY HAND (#1259): the SAM's registers, set and cleared by the address's low bit. Wanted: DEFDEVICE.
(defun sam-write (addr)
  "update MC6883 SAM control bits from write to FFC0h-FFDFh (even clears bit, odd sets bit)"
  (declare (type u16 addr))
  (let* ((idx (logand (- addr #xFFC0) #x1F))
         (bit-num (ash idx -1))
         (set-p (= (logand idx 1) 1)))
    (declare (type u8 idx bit-num))
    (cond
      ((< bit-num 3) ; V0..V2
       (if set-p
           (setq *sam-vmode* (logior *sam-vmode* (ash 1 bit-num)))
           (setq *sam-vmode* (logand *sam-vmode* (logxor #xFF (ash 1 bit-num))))))
      ((and (>= bit-num 3) (< bit-num 10)) ; F0..F6 (video base = F * 512)
       (let ((fbit (- bit-num 3)))
         (declare (type u8 fbit))
         (if set-p
             (setq *sam-vbase* (logior *sam-vbase* (ash 1 (+ fbit 9))))
             (setq *sam-vbase* (logand *sam-vbase* (logxor #xFFFF (ash 1 (+ fbit 9))))))))
      ((= bit-num 15) ; TY (all-RAM mode)
       (setq *sam-allram* (if set-p 1 0)))
      (t nil)))
  nil)

;;; ---- 6809 bus (src/isa/m6809) ------------------------------------------------------------------

(defun coco-pia1-write (reg v)
  "PIA1's register REG takes V: its port B is the VDG's mode, its port A and CB2 the DAC"
  (declare (type u8 reg v))
  (pia-write *pia1* reg v)
  (setq *vdg-ctrl* (logand (pia-out-b *pia1*) #xF8))
  (coco-dac-update)
  nil)

;; A peek of a PIA's window reads the RAM under it. The vectors (FFF2h-FFFFh) read the RAM, ROM or not.
(defbusmap coco-bus (:bits 16 :sizes (8) :open #xFF :peek ((8 coco-peek8)) :for ((isa.m6809::m6809-bus)))
  (pia0  #xFF00 #x20 :mirror 4 :read (pia-read *pia0* off) :write (pia-write *pia0* off v) :after (coco-update-irqs)
         :peek (mem-read 8 (+ +ram+ a)))
  (pia1  #xFF20 #x20 :mirror 4 :read (pia-read *pia1* off) :write (coco-pia1-write off v) :after (coco-update-irqs)
         :peek (mem-read 8 (+ +ram+ a)))
  (sam   #xFFC0 #x20 :write (sam-write a))
  ;; what reaches the RAM marks the picture's page first
  (marks #x0000 #x10000 :write (mark-picture-page *ram-marks* 512 a) :also t)
  (rom   #xC000 #x3F00 :rom +rom+ :wraps *rom-size* :when (and (= *sam-allram* 0) (> *rom-size* 0)))
  (ram   #x0000 #x10000 :ram +ram+))
