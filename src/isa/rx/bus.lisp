;;;; bus.lisp - a machine's memory map under Renesas RX loads, stores and fetches (XSPE_RX_BUS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after state.lisp when a machine sets XSPE_RX_BUS
;;;; (src/isa/rx/files.cmake). Routes physical reads, writes and fetches
;;;; through rx-bus-read{8,16,32} / rx-bus-write{8,16,32}.

(in-package :isa.rx)

(defbus rx-bus rx :order :le :addr-width 32 :sizes (8 16 32))

(defun rx-fetch8 (cpu)
  (declare (type rx cpu))
  (let* ((a (rx-npc cpu))
         (v (rx-bus-read8 a)))
    (declare (type u32 a) (type u8 v))
    (setf (rx-npc cpu) (wrap 32 (+ a 1)))
    v))

(defun rx-fetch16 (cpu)
  (declare (type rx cpu))
  (let* ((a (rx-npc cpu))
         (v (rx-bus-read16 a)))
    (declare (type u32 a) (type u16 v))
    (setf (rx-npc cpu) (wrap 32 (+ a 2)))
    v))

(defun rx-fetch32 (cpu)
  (declare (type rx cpu))
  (let* ((a (rx-npc cpu))
         (v (rx-bus-read32 a)))
    (declare (type u32 a v))
    (setf (rx-npc cpu) (wrap 32 (+ a 4)))
    v))

(defun rx-mem-ld-s (sz addr)
  (declare (type u8 sz) (type u32 addr))
  (case sz
    (0 (wrap 32 (sext 8 (rx-bus-read8 addr))))
    (1 (wrap 32 (sext 16 (rx-bus-read16 addr))))
    (t (rx-bus-read32 addr))))

(defun rx-mem-ld-u (sz addr)
  (declare (type u8 sz) (type u32 addr))
  (case sz
    (0 (rx-bus-read8 addr))
    (1 (rx-bus-read16 addr))
    (t (rx-bus-read32 addr))))

(defun rx-mem-st (sz addr val)
  (declare (type u8 sz) (type u32 addr val))
  (case sz
    (0 (rx-bus-write8 addr (logand val #xFF)))
    (1 (rx-bus-write16 addr (logand val #xFFFF)))
    (t (rx-bus-write32 addr val)))
  0)
