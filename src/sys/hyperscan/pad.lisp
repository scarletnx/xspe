;;;; pad.lisp - Mattel HyperScan dual 14-button + joystick HID controller polling.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Samples host HID slots 0 and 1 (`src/lib/hid.lisp`) and maps the standard
;;;; gamepad buttons and left stick onto the HyperScan's 14 digital buttons
;;;; (D-pad, Green/Yellow/Red/Blue, L1/L2/R1/R2, Start, Select) and 8-bit X/Y
;;;; joystick axes inside the SPG290 GPIO/controller block.

(in-package :sys.hyperscan)

(defun hs-axis-u8 (slot axis)
  "Map signed 16-bit HID axis (-32768..32767) to unsigned 8-bit HyperScan joystick (0..255, 128=centre)."
  (declare (type u32 slot axis))
  (let* ((raw (host-hid-axis slot axis))
         (v (+ (ash raw -8) 128)))
    (declare (type s32 raw v))
    (cond ((< v 0) 0)
          ((> v 255) 255)
          (t (logand v #xFF)))))

(defun hs-poll-one-pad (port)
  (declare (type u32 port))
  (let* ((sample (host-hid-sample port))
         (b (logand sample #xFFFFFFFF))
         (out 0)
         (ax (hs-axis-u8 port hid-lx))
         (ay (hs-axis-u8 port hid-ly)))
    (declare (type u64 sample) (type u32 b out ax ay))
    ;; Standard xspe HID bit positions (src/lib/hid.lisp):
    ;; 0=select, 3=start, 4=up, 5=right, 6=down, 7=left,
    ;; 8=L2, 9=R2, 10=L1, 11=R1, 12=north(Blue), 13=east(Red), 14=south(Green), 15=west(Yellow)
    (when (logbitp 4 b)  (setq out (logior out +hs-btn-up+)))
    (when (logbitp 6 b)  (setq out (logior out +hs-btn-down+)))
    (when (logbitp 7 b)  (setq out (logior out +hs-btn-left+)))
    (when (logbitp 5 b)  (setq out (logior out +hs-btn-right+)))
    (when (logbitp 14 b) (setq out (logior out +hs-btn-green+)))
    (when (logbitp 15 b) (setq out (logior out +hs-btn-yellow+)))
    (when (logbitp 13 b) (setq out (logior out +hs-btn-red+)))
    (when (logbitp 12 b) (setq out (logior out +hs-btn-blue+)))
    (when (logbitp 10 b) (setq out (logior out +hs-btn-l1+)))
    (when (logbitp 8 b)  (setq out (logior out +hs-btn-l2+)))
    (when (logbitp 11 b) (setq out (logior out +hs-btn-r1+)))
    (when (logbitp 9 b)  (setq out (logior out +hs-btn-r2+)))
    (when (logbitp 3 b)  (setq out (logior out +hs-btn-start+)))
    (when (logbitp 0 b)  (setq out (logior out +hs-btn-select+)))
    (sgpio-set-pad (spg-gpio-dev *soc*) port out ax ay))
  nil)

(defun hs-poll-pads ()
  "Sample both HyperScan controller ports from host HID slots 0 and 1."
  (hs-poll-one-pad 0)
  (hs-poll-one-pad 1)
  nil)
