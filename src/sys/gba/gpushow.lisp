;;;; gpushow.lisp - the GBA's screen through the presenter: one picture of 240 x 160.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded by the binary only, after the presenter (as src/sys/nds/gpushow.lisp
;;;; is). The frame is the display's own (gpu.lisp), 6 bits a channel, widened
;;;; to 8 as c << 2 | c >> 4 (a 5-bit colour c5 doubled gives c5 << 3 | c5 >> 2,
;;;; the usual widening). The colours are shown as the game writes them: the
;;;; console's unlit screen is not described.

(in-package :sys.gba)

;; the 2D engine's own DEFINSN pixel rules (src/isa/nds2d/pixel.lisp), run on the GPU over GBA-PIC-ROWS
(present:define-pixel-picture gba-pic-card :nodes core::nds2d-p2-nodes :rows gba-pic-rows)

(defun gba-pic-active-p ()
  "1 when the presenter's compute rasterizer is open and draws GBA frames via core::nds2d-p2-nodes"
  (if (and (= (present:pr-open present:*present*) 1) (present:pixel-raster-open)) 1 0))

(defun frame-rgba (c)
  "the frame's colour C (6 bits in each of its three low bytes) at 8 bits a channel, opaque: each channel's two top
   bits again under it, the three together"
  (declare (type u32 c))
  (logior #xFF000000 (ash (logand c #x3F3F3F) 2) (logand (ash c -4) #x030303)))

(defun rgb-to-rgba (rgb)
  "8-bit #x00RRGGBB -> #xFFBBGGRR for PRESENT-PICTURE-PUT"
  (declare (type u32 rgb))
  (logior #xFF000000 (bit-field rgb 16 8) (ash (bit-field rgb 8 8) 8) (ash (bit-field rgb 0 8) 16)))

(defun gba-gpu-show ()
  (when (= *gba-pic-recorded* 1)
    (when (= (gba-pic-card) 1)
      (return-from gba-gpu-show nil))
    ;; GPU refused (e.g. >16 draws or page pool overflow): show processor picture from GBA-PIC-ROWS
    (if (/= (present:present-picture 240 160) 1)
        (present:present-show-black)
        (progn
          (dotimes (y 160)
            (let ((row (* y 240)))
              (declare (type u32 row))
              (dotimes (x 240)
                (present:present-picture-put (+ row x) (rgb-to-rgba (gba-pic-rows-pixel x y))))))
          (present:present-show)))
    (return-from gba-gpu-show nil))
  (if (/= (present:present-picture 240 160) 1)
      (present:present-show-black)
      (progn
        (dotimes (i 38400)
          (present:present-picture-put i (frame-rgba (aref *gba-frame* i))))
        (present:present-show)))
  nil)
