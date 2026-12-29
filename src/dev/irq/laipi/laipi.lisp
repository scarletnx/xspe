;;;; laipi.lisp - a Loongson core's interprocessor interrupts: 32 requests, their enables, 4 mailboxes of 64 bits.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [QEMU] (hw/intc/loongson_ipi_common.c; [LS3A5000] ch. 10 describes the same registers). The offsets are from
;;;; IOCSR 1000h, 32-bit words:
;;;;
;;;;   00h  STATUS  the requests that wait (read only)
;;;;   04h  EN      DEV-IRQ bit 0 is up while a request is taken that EN enables
;;;;   08h  SET     a 1 written makes the request
;;;;   0Ch  CLEAR   a 1 written ends it
;;;;   20h..3Fh     the mailboxes, plain storage
;;;;
;;;; The words that a core sends to another (IPI_SEND 1040h, MAIL_SEND 1048h, ANY_SEND 1158h) name a core in bits 25:16.
;;;; Which cores there are is the machine's: LAIPI-SEND-CORE and LAIPI-SEND-VECTOR take the word apart, and
;;;; LAIPI-SEND-MERGE gives the 32-bit word that a mail leaves, bits 30:27 naming the bytes that stay as they were.

(in-package :dev.irq.laipi)

(defstruct (laipi (:include dev) (:conc-name ipi-))
  (status 0 :type u32)
  (en 0 :type u32)
  (mail (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8))))

(defun laipi-raise (c bits)
  "the requests BITS made"
  (declare (type laipi c) (type u32 bits))
  (setf (ipi-status c) (logior (ipi-status c) bits))
  (when (logtest (ipi-status c) (ipi-en c)) (setf (dev-irq c) 1))
  nil)

(defun laipi-end (c bits)
  "the requests BITS ended: the line falls with the last one"
  (declare (type laipi c) (type u32 bits))
  (setf (ipi-status c) (logandc2 (ipi-status c) bits))
  (when (= (ipi-status c) 0) (setf (dev-irq c) 0))
  nil)

(defdevice laipi :size #x40 :width 32 :order :le :lanes t :state (laipi c :declared t))
(defdevreg laipi status #x00 :access :ro :place (ipi-status c) :reset 0)
(defdevreg laipi en     #x04 :place (ipi-en c) :reset 0)
(defdevreg laipi set    #x08 :access :wo :keep 0 :write ((laipi-raise c written)))
(defdevreg laipi clear  #x0C :access :wo :keep 0 :write ((laipi-end c written)))
(defdevreg laipi mail   (#x20 :count 8) :place (aref (ipi-mail c) i) :reset 0)
(define-device-access laipi)

(defun laipi-reset (c)
  (declare (type laipi c))
  (dev-reset c)
  (laipi-registers-reset c)
  nil)

(defun laipi-send-core (v) "the core that a word sent names" (declare (type u64 v)) (ldb (byte 10 16) v))
(defun laipi-send-vector (v) "the request that a word to IPI_SEND makes" (declare (type u64 v)) (ldb (byte 5 0) v))

(defun laipi-send-merge (old v)
  "the word OLD after the mail V: its data are V's bits 63:32, and bit 27 + K of V keeps byte K"
  (declare (type u32 old) (type u64 v))
  (let ((r 0))
    (declare (type u32 r))
    (dotimes (k 4)
      (setq r (logior r (ash (if (logbitp (+ 27 k) v)
                                 (ldb (byte 8 (* 8 k)) old)
                                 (ldb (byte 8 (+ 32 (* 8 k))) v))
                             (* 8 k)))))
    r))
