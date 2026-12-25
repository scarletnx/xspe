;;;; present.lisp - Mattel HyperScan display size, pixel readback, frame hash, and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.hyperscan)

(defun hs-size ()
  "Packed (width | (height << 16)) for lib picture helpers."
  (let ((p (spg-ppu-dev *soc*)))
    (declare (type spg-ppu p))
    (+ (sppu-width p) (ash (sppu-height p) 16))))

(defun hs-pixel (x y)
  "RGB888 (#x00RRGGBB) pixel at (X, Y) from the rendered SPG290 PPU buffer."
  (declare (type u32 x y))
  (sppu-pixel (spg-ppu-dev *soc*) x y))

(define-picture-hash hs-frame-hash (hs-size) (x y) (hs-pixel x y))

(declaim (notinline hs-show))
(defun hs-show () nil)

(defun hs-present-frame ()
  (setq *frame-presented* 1)
  (hs-render-frame)
  (picture-frame-end *frames* 1 hs-show *hash-every* hs-frame-hash (hs-size))
  nil)
