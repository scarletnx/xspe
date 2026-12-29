;;;; pchpic.lisp - the LS7A bridge's interrupt controller: 32 inputs, each sent on as a vector of the extended controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [QEMU] (hw/intc/loongarch_pch_pic.c, loongarch_pic_common.c and their headers; [LS7A1000] 5.2 is the chip's own
;;;; description, of 64 inputs). 64-bit registers, a bit an input, written in any lanes:
;;;;
;;;;   000h  ID        07h in bits 31:24, the version 1 in 39:32, the inputs less one in 55:48
;;;;   020h  MASK      1 at reset: an input whose bit is 1 is not sent on
;;;;   040h  HTMSI_EN  stored
;;;;   060h  EDGE      1: the input is latched as it rises, 0: it is taken as it stands
;;;;   080h  CLEAR     a 1 written forgets a latched edge
;;;;   0C0h, 0E0h      the automatic routing: taken and not kept
;;;;   100h  ROUTE     a byte an input (1 at reset), stored
;;;;   200h  HTMSI     a byte an input: the vector that it is sent on as
;;;;   380h  REQUEST   the inputs that ask (the chip's; QEMU reads 0)
;;;;   3A0h  STATUS    the inputs sent on and not masked
;;;;   3E0h  POLARITY  stored: the inputs of a board are given as they are asserted
;;;;
;;;; What happens to a vector is an event that the machine takes to the extended controller: PCHPIC-TAKE-RAISED and
;;;; PCHPIC-TAKE-LOWERED, a bit a vector. A vector of 32 and more is not connected. QEMU sends on the lowest input of a
;;;; mask write that opens several; here all go.

(in-package :dev.irq.pchpic)

(defconstant +pchpic-irqs+ 32)

(defstruct (pchpic (:include dev) (:conc-name pic-))
  (mask 0 :type u64) (msi-en 0 :type u64) (edge 0 :type u64) (polarity 0 :type u64)
  (route (make-array 8 :element-type 'u64 :initial-element 0) :type (simple-array u64 (8)))
  (vector (make-array 8 :element-type 'u64 :initial-element 0) :type (simple-array u64 (8)))
  (line 0 :type u64)                     ; the inputs' levels
  (request 0 :type u64)                  ; IRR: what an input asks for, latched when it is an edge
  (service 0 :type u64)                  ; ISR: sent on
  (raised 0 :type u32) (lowered 0 :type u32))

(defun send-on (p inputs level)
  "the INPUTS' vectors raised or lowered"
  (declare (type pchpic p) (type u64 inputs) (type u32 level))
  (dotimes (i +pchpic-irqs+)
    (when (logbitp i inputs)
      (let ((v (ldb (byte 8 (* 8 (logand i 7))) (aref (pic-vector p) (ash i -3)))))
        (declare (type u32 v))
        (when (< v 32)
          (let ((bit (wrap 32 (ash 1 v))))
            (declare (type u32 bit))
            (if (= level 1)
                (setf (pic-raised p) (logior (pic-raised p) bit))
                (setf (pic-lowered p) (logior (pic-lowered p) bit))))))))
  nil)

(defun raise-inputs (p inputs)
  "those of INPUTS that ask and are not masked, sent on"
  (declare (type pchpic p) (type u64 inputs))
  (let ((v (logandc2 (logand inputs (pic-request p)) (pic-mask p))))
    (declare (type u64 v))
    (setf (pic-service p) (logior (pic-service p) v))
    (send-on p v 1)))

(defun lower-inputs (p inputs)
  "those of INPUTS that were sent on and ask no longer, taken back"
  (declare (type pchpic p) (type u64 inputs))
  (let ((v (logandc2 (logand inputs (pic-service p)) (pic-request p))))
    (declare (type u64 v))
    (setf (pic-service p) (logandc2 (pic-service p) v))
    (send-on p v 0)))

(defun clear-edges (p bits)
  (declare (type pchpic p) (type u64 bits))
  (let ((v (logand bits (pic-edge p))))
    (declare (type u64 v))
    (setf (pic-request p) (logandc2 (pic-request p) v))
    (lower-inputs p v)))

(defdevice pchpic :size #x400 :width 64 :order :le :lanes t :state (pchpic p :declared t))
(defdevreg pchpic id       #x000 :access :ro :read (logior (ash 7 24) (ash 1 32) (ash (- +pchpic-irqs+ 1) 48)))
(defdevreg pchpic mask     #x020 :place (pic-mask p) :reset #xFFFFFFFFFFFFFFFF
  :write ((raise-inputs p (logandc2 old v)) (lower-inputs p (logandc2 v old))))
(defdevreg pchpic msi-en   #x040 :place (pic-msi-en p) :reset 0)
(defdevreg pchpic edge     #x060 :place (pic-edge p) :reset 0)
(defdevreg pchpic clear    #x080 :access :wo :keep 0 :write ((clear-edges p written)))
(defdevreg pchpic route    (#x100 :count 8 :stride 8) :place (aref (pic-route p) i) :reset #x0101010101010101)
(defdevreg pchpic vector   (#x200 :count 8 :stride 8) :place (aref (pic-vector p) i) :reset 0)
(defdevreg pchpic request  #x380 :access :ro :read (pic-request p))
(defdevreg pchpic status   #x3A0 :access :ro :read (logandc2 (pic-service p) (pic-mask p)))
(defdevreg pchpic polarity #x3E0 :place (pic-polarity p) :reset 0)
(define-device-access pchpic)

(defun pchpic-reset (p)
  (declare (type pchpic p))
  (dev-reset p)
  (pchpic-registers-reset p)
  (setf (pic-line p) 0 (pic-request p) 0 (pic-service p) 0 (pic-raised p) 0 (pic-lowered p) 0)
  nil)

(defun pchpic-set-irq (p irq level)
  "input IRQ (0 to 31) driven to LEVEL"
  (declare (type pchpic p) (type u32 irq level))
  (when (< irq +pchpic-irqs+)
    (let ((bit (wrap 64 (ash 1 irq))))
      (declare (type u64 bit))
      (cond ((/= level 0)
             (when (or (not (logtest bit (pic-edge p))) (not (logtest bit (pic-line p))))
               (setf (pic-request p) (logior (pic-request p) bit)))
             (setf (pic-line p) (logior (pic-line p) bit))
             (raise-inputs p bit))
            (t
             (unless (logtest bit (pic-edge p))
               (setf (pic-request p) (logandc2 (pic-request p) bit)))
             (setf (pic-line p) (logandc2 (pic-line p) bit))
             (lower-inputs p bit)))))
  nil)

(defun pchpic-take-raised (p)
  "the vectors raised since the last call, a bit each"
  (declare (type pchpic p))
  (prog1 (pic-raised p) (setf (pic-raised p) 0)))

(defun pchpic-take-lowered (p)
  "the vectors lowered since the last call; a machine takes these first"
  (declare (type pchpic p))
  (prog1 (pic-lowered p) (setf (pic-lowered p) 0)))
