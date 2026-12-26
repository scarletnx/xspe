;;;; swim.lisp - Apple SWIM2 / SWIM / IWM floppy disk controller ($50F1E000 / $DFE1FF).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (swim2.cpp, iwm.cpp, macquadra800.cpp) and [QEMU]
;;;; (hw/block/swim.c, hw/m68k/q800.c facts, no code copied):
;;;;   - 16 registers at 512-byte stride (reg = (off >> 9) & 15).
;;;;   - Powers on in IWM mode: 8 state latches (CA0, CA1, CA2, LSTRB, ENABLE,
;;;;     SELECT, Q6, Q7) toggled by even/odd register reads/writes.
;;;;   - Writing the 4-byte unlock sequence (#x57, #x17, #x57, #x57) to IWM mode
;;;;     switches SWIM/SWIM2 into ISM mode (bit 6 of ISM mode returns to IWM).
;;;;   - ISM mode: 8 write regs (WDATA, WMARK, WCRC, WPARAM, WPHASE, WSETUP,
;;;;     WZEROES, WONES) and 8 read regs (RDATA, RMARK, RERROR, RPARAM, RPHASE,
;;;;     RSETUP, RSTATUS, RHANDSHAKE) plus 16-byte parameter RAM.

(in-package :sys.mac)

(declaim (type (simple-array u8 (16)) *swim-param*)
         (type u8 *swim-mode* *swim-iwm-mode* *swim-lines* *swim-q6* *swim-q7*
               *swim-unlock* *swim-pidx* *swim-phase* *swim-setup* *swim-ism-mode*
               *swim-error*))

(defparameter *swim-param* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *swim-mode* 0)      ; 0 = IWM mode, 1 = ISM/SWIM2 mode
(defparameter *swim-iwm-mode* 0)
(defparameter *swim-lines* 0)     ; bits 0..5: CA0, CA1, CA2, LSTRB, ENABLE, SELECT
(defparameter *swim-q6* 0)
(defparameter *swim-q7* 0)
(defparameter *swim-unlock* 0)
(defparameter *swim-pidx* 0)
(defparameter *swim-phase* 0)
(defparameter *swim-setup* 0)
(defparameter *swim-ism-mode* 0)
(defparameter *swim-error* 0)

(defun swim-power-on ()
  (dotimes (i 16) (setf (aref *swim-param* i) 0))
  (setq *swim-mode* 0 *swim-iwm-mode* 0 *swim-lines* 0 *swim-q6* 0 *swim-q7* 0
        *swim-unlock* 0 *swim-pidx* 0 *swim-phase* 0 *swim-setup* 0
        *swim-ism-mode* 0 *swim-error* 0)
  nil)

(defun swim-iwm-switch (reg)
  (declare (type u8 reg))
  (let ((bit (ash reg -1))
        (on (logand reg 1)))
    (declare (type u8 bit on))
    (cond
      ((< bit 6)
       (if (= on 1)
           (setq *swim-lines* (logior *swim-lines* (ash 1 bit)))
           (setq *swim-lines* (logandc2 *swim-lines* (ash 1 bit)))))
      ((= bit 6) (setq *swim-q6* on))
      (t (setq *swim-q7* on))))
  nil)

(defun swim-read8 (off)
  (declare (type u32 off))
  (let ((reg (logand (ash off -9) #x0F)))
    (declare (type u8 reg))
    (if (= *swim-mode* 0)
        ;; IWM compatibility mode
        (progn
          (swim-iwm-switch reg)
          (cond
            ((and (= *swim-q7* 0) (= *swim-q6* 1))
             ;; IWM status register: bit 7 sense (1=no disk/high), bit 5 motor, bits 4:0 mode
             (logior #x80 (logand (ash *swim-lines* 1) #x20) (logand *swim-iwm-mode* #x1F)))
            ((and (= *swim-q7* 1) (= *swim-q6* 0))
             #xC0) ; IWM write handshake: ready, no underrun
            (t #xFF)))
        ;; SWIM / SWIM2 ISM mode (reads are registers 8..15)
        (case (logand reg 7)
          (0 0) ; RDATA
          (1 0) ; RMARK
          (2 (prog1 *swim-error* (setq *swim-error* 0))) ; RERROR (read clears)
          (3 (let ((v (aref *swim-param* (logand *swim-pidx* #x0F))))
               (declare (type u8 v))
               (setq *swim-pidx* (logand (+ *swim-pidx* 1) #x0F))
               v)) ; RPARAM
          (4 *swim-phase*) ; RPHASE
          (5 *swim-setup*) ; RSETUP
          (6 *swim-ism-mode*) ; RSTATUS
          (t #xC0))))) ; RHANDSHAKE

(defun swim-write8 (off v)
  (declare (type u32 off) (type u8 v))
  (let ((reg (logand (ash off -9) #x0F)))
    (declare (type u8 reg))
    (if (= *swim-mode* 0)
        ;; IWM mode
        (progn
          (swim-iwm-switch reg)
          (when (and (= *swim-q7* 1) (= *swim-q6* 1) (= (logand *swim-lines* #x10) 0))
            (setq *swim-iwm-mode* (logand v #x1F))
            ;; SWIM / SWIM2 unlock sequence: $57, $17, $57, $57 ([MAME] swim2.cpp, [QEMU] swim.c)
            (with-machine-model (mac)
              (feature-case
                ((:swim :swim2)
                 (cond
                   ((and (= *swim-unlock* 0) (= v #x57)) (setq *swim-unlock* 1))
                   ((and (= *swim-unlock* 1) (= v #x17)) (setq *swim-unlock* 2))
                   ((and (= *swim-unlock* 2) (= v #x57)) (setq *swim-unlock* 3))
                   ((and (= *swim-unlock* 3) (= v #x57))
                    (setq *swim-mode* 1 *swim-ism-mode* #x40 *swim-unlock* 0))
                   (t (setq *swim-unlock* 0))))
                (t nil)))))
        ;; ISM mode (writes are registers 0..7)
        (case (logand reg 7)
          (3 (setf (aref *swim-param* (logand *swim-pidx* #x0F)) v)
             (setq *swim-pidx* (logand (+ *swim-pidx* 1) #x0F))) ; WPARAM
          (4 (setq *swim-phase* v)) ; WPHASE
          (5 (setq *swim-setup* v)) ; WSETUP
          (6 (setq *swim-ism-mode* (logandc2 *swim-ism-mode* v)) ; WZEROES
             (when (/= (logand v #x40) 0) ; clearing bit 6 returns to IWM mode
               (setq *swim-mode* 0 *swim-unlock* 0))
             (when (/= (logand v #x04) 0) ; clear parameter index
               (setq *swim-pidx* 0)))
          (7 (setq *swim-ism-mode* (logior *swim-ism-mode* v))) ; WONES
          (t nil))))
  nil)
