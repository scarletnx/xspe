;;;; dsp56k.lisp - Motorola DSP56001 Host Interface (02008000h..0200800Fh).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Described from [NEXTHW] and [MAME] (src/mame/next/next.cpp, dsp56k) *(unverified)*:
;;;;   02008000h  ICR  Interrupt Control Register (RREQ, TREQ, HF0, HF1, HM0/1, INIT)
;;;;   02008001h  CVR  Command Vector Register (HC bit 7 + 5-bit host vector HV)
;;;;   02008002h  ISR  Interrupt Status Register (RXDF, TXDE, TRDY, HF2, HF3, DMA, HREQ)
;;;;   02008003h  IVR  Interrupt Vector Register (default 0Fh)
;;;;   02008004h  Unused
;;;;   02008005h  TXH / RXH (bits 23..16 of 24-bit DSP word)
;;;;   02008006h  TXM / RXM (bits 15..8)
;;;;   02008007h  TXL / RXL (bits 7..0)
;;;;
;;;; Full DSP56001 ISA execution is not described in src/isa/ yet; bootstrap and
;;;; Host Command (CVR.HC) execution attempts are counted and logged once.

(in-package :sys.next)

(declaim (type u8 *dsp-icr* *dsp-cvr* *dsp-isr* *dsp-ivr* *dsp-refused-once*)
         (type u32 *dsp-tx* *dsp-rx* *dsp-refusals* *dsp-tx-words*))

(defparameter *dsp-icr* 0)
(defparameter *dsp-cvr* #x12)           ; Default vector 12h, HC=0
(defparameter *dsp-isr* #x06)           ; TXDE (bit 1) | TRDY (bit 2) ready
(defparameter *dsp-ivr* #x0F)
(defparameter *dsp-tx* 0)
(defparameter *dsp-rx* 0)
(defparameter *dsp-tx-words* 0)
(defparameter *dsp-refusals* 0)
(defparameter *dsp-refused-once* 0)

(defun dsp-reset ()
  (setq *dsp-icr* 0 *dsp-cvr* #x12 *dsp-isr* #x06 *dsp-ivr* #x0F
        *dsp-tx* 0 *dsp-rx* 0 *dsp-tx-words* 0 *dsp-refusals* 0 *dsp-refused-once* 0)
  (next-irq-clear +irq-dsp3+)
  (next-irq-clear +irq-dsp4+)
  nil)

(defun dsp-sync-irq ()
  "Reflect DSP HREQ (ISR bit 7) onto NeXT INT_STATUS DSP4 when TREQ/RREQ match."
  (let ((hreq (or (and (logbitp 0 *dsp-icr*) (logbitp 0 *dsp-isr*))
                  (and (logbitp 1 *dsp-icr*) (logbitp 1 *dsp-isr*)))))
    (if hreq
        (progn
          (setq *dsp-isr* (logior *dsp-isr* #x80))
          (next-irq-raise +irq-dsp4+))
        (progn
          (setq *dsp-isr* (logandc2 *dsp-isr* #x80))
          (next-irq-clear +irq-dsp4+))))
  nil)

(defun dsp-note-refusal ()
  (setq *dsp-refusals* (wrap 32 (+ *dsp-refusals* 1)))
  (when (= *dsp-refused-once* 0)
    (setq *dsp-refused-once* 1)
    (say 0 "next: DSP56001 host command / program execution requested; DSP56001 ISA not described yet"))
  nil)

(defun dsp-read (off)
  (declare (type u32 off))
  (case (logand off #x07)
    (0 *dsp-icr*)
    (1 *dsp-cvr*)
    (2 *dsp-isr*)
    (3 *dsp-ivr*)
    (5 (ldb (byte 8 16) *dsp-rx*))
    (6 (ldb (byte 8 8) *dsp-rx*))
    (7 (prog1 (ldb (byte 8 0) *dsp-rx*)
         (setq *dsp-isr* (logandc2 *dsp-isr* #x01)) ; Clear RXDF
         (dsp-sync-irq)))
    (t 0)))

(defun dsp-write (off val)
  (declare (type u32 off) (type u8 val))
  (case (logand off #x07)
    (0 (setq *dsp-icr* val)
       (when (logbitp 7 val) ; INIT
         (setq *dsp-isr* #x06))
       (dsp-sync-irq))
    (1 (setq *dsp-cvr* (logandc2 val #x80))
       (when (logbitp 7 val) ; HC (Host Command)
         (dsp-note-refusal)))
    (3 (setq *dsp-ivr* val))
    (5 (setq *dsp-tx* (dpb val (byte 8 16) *dsp-tx*)))
    (6 (setq *dsp-tx* (dpb val (byte 8 8) *dsp-tx*)))
    (7 (setq *dsp-tx* (dpb val (byte 8 0) *dsp-tx*)
             *dsp-tx-words* (wrap 32 (+ *dsp-tx-words* 1))
             *dsp-isr* (logior *dsp-isr* #x06)) ; Keep TXDE/TRDY ready
       (when (= *dsp-tx-words* 512)
         ;; 512-word bootstrap upload completed
         (dsp-note-refusal))
       (dsp-sync-irq))
    (t nil))
  nil)
