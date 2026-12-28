;;;; lower.lisp - a Joy-Con on the rail behind Tegra's UART lowered to C (lower_dev_joycon): the handshake, a report.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The device's, the line's and the UART's code as the kit has it, lowered
;;;; by ctil and run. Expected values as in joycon.lisp: [JOYCONRE]'s
;;;; captured handshake, the report's layout, the CRC-8 of polynomial 8Dh.

(in-package :dev.soc.tegra)

(declaim (type tegra-uart *u*) (type dev.input.joycon:joycon *j*) (type u32 *fails*) (type u64 *sum*))
(defparameter *u* (make-tegra-uart))
(defparameter *j* (dev.input.joycon:make-joycon))
(defparameter *fails* 0)
(defparameter *sum* 0)

(defun chk (what got want)
  (declare (type u64 got want))
  (host-write-string (if (= got want) "ok " "FAIL ")) (host-write-string what) (host-write-string ": ")
  (host-write-hex got 2)
  (unless (= got want)
    (host-write-string " want ") (host-write-hex want 2)
    (setq *fails* (+ *fails* 1)))
  (host-newline))

(defun wr (off v)
  (declare (type u32 off v))
  (tuart-write *u* off v #xFFFFFFFF))

(defun mv ()
  (dev.input.joycon:jc-service *j* (tuart-link *u*))
  (tuart-pump *u*))

(defun wr8 (v)
  "8 bytes to THR, the first in bits 7:0"
  (declare (type u64 v))
  (dotimes (k 8) (wr 0 (ldb (byte 8 (* 8 k)) v)))
  (mv))

(defun answer (skip)
  "1 ms, then the bytes that come back: their count; *SUM* the 8 after the first SKIP, the first in bits 7:0"
  (declare (type u32 skip))
  (let ((n 0))
    (declare (type u32 n))
    (setq *sum* 0)
    (dev.input.joycon:jc-tick *j* (tuart-link *u*) 1000)
    (mv)
    (loop while (logbitp 0 (tuart-read *u* #x14)) do
      (let ((b (tuart-read *u* 0)))
        (when (and (>= n skip) (< n (+ skip 8))) (setq *sum* (logior *sum* (ash b (* 8 (- n skip))))))
        (setq n (+ n 1))
        (mv)))
    n))

(define-entry main "main" ()
  (tuart-reset *u*)
  (dev.input.joycon:jc-setup *j* dev.input.joycon:+jc-right+)
  (dev.input.joycon:jc-plug *j* (tuart-link *u*))
  (wr #x0C #x80) (wr #x00 1) (wr #x04 0) (wr #x0C 3) (wr #x10 #x60) (wr #x08 #x4F) (wr #x20 #x0A)
  (mv)
  ;; A1 A2 A3 A4 19 01 03 07 | 00 A5 02 01 7E 00 00 00
  (wr8 #x07030119A4A3A2A1) (wr8 #x0000007E0102A500)
  (chk "the handshake: 12 bytes" (answer 4) 12)
  (chk "00 A5 02 02 7D 00 00 64" *sum* #x6400007D0202A500)
  ;; Inquiry: 19 01 03 07 00 91 01 00 | 00 00 00 24
  (wr8 #x0001910007030119) (wr 0 0) (wr 0 0) (wr 0 0) (wr 0 #x24) (mv)
  (chk "Inquiry: 20 bytes" (answer 12) 20)
  (chk "the right one, its address" *sum* #x0098B6E900001202)
  ;; CreateHidConnection: 19 01 03 07 00 91 10 00 | 00 00 00 3D
  (wr8 #x0010910007030119) (wr 0 0) (wr 0 0) (wr 0 0) (wr 0 #x3D) (mv)
  (chk "CreateHidConnection" (answer 4) 12)
  (chk "00 94 10 00 00 00 00 D6" *sum* #xD600000000109400)
  (dev.input.joycon:jc-input *j* #xC20288 0 32767)
  ;; the state: 19 01 03 08 00 92 00 01 | 00 00 69 2D 1F
  (wr8 #x0100920008030119) (wr 0 0) (wr 0 0) (wr 0 #x69) (wr 0 #x2D) (wr 0 #x1F) (mv)
  (chk "the state: 61 bytes" (answer 15) 61)
  (chk "A, ZR and Plus, the left's stick 0" (logand *sum* #xFFFFFFFFFFFF) #x000000000288)
  (host-write-string "failures: ") (host-write-udec *fails*)
  (host-newline))
