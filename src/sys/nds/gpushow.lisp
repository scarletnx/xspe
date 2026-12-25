;;;; gpushow.lisp - the DS's two screens through the presenter: one picture of 256 x 384, the upper screen above.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded by the binary only, after the presenter (as src/sys/ps1/show.lisp
;;;; is). The frame is the display's own (gpu.lisp: the 2D engines' lines,
;;;; the 3D picture as the processor draws it), 6 bits a channel, widened
;;;; to 8 as the console's LCD has no such step: c << 2 | c >> 4, as
;;;; [SCARLETNX-NDSGPU]'s compose.comp does. The 3D engine's polygons are
;;;; not drawn by the presenter on the GPU: the abstract state's draws with
;;;; rules nds-spans, the toon texture functions, fog source depth-table
;;;; and the polygon IDs have no presenter path yet (a gap, said here once).

(in-package :sys.nds)

;; the two 2D engines' own DEFINSN pixel rules (src/isa/nds2d/pixel.lisp), run on the GPU over NDS-EA/EB-ROWS
(present:define-pixel-picture nds-ea-card :nodes core::nds2d-p2-nodes :rows nds-ea-rows)
(present:define-pixel-picture nds-eb-card :nodes core::nds2d-p2-nodes :rows nds-eb-rows)

(declaim (type u8 *gx-raster-said*))
(defvar *gx-raster-said* 0)

(defun nds-pic-active-p ()
  "1 when the presenter's compute rasterizer is open and --check-bands is off"
  (if (and (= (present:pr-open present:*present*) 1) (present:pixel-raster-open) (= *opt-bands* 0)) 1 0))

(defun c6to8 (c) (declare (type u32 c)) (logior (ash c 2) (ash c -4)))

(defun nds-rgb-to-rgba (rgb)
  "8-bit #x00RRGGBB -> #xFFBBGGRR for PRESENT-PICTURE-PUT"
  (declare (type u32 rgb))
  (logior #xFF000000 (bit-field rgb 16 8) (ash (bit-field rgb 8 8) 8) (ash (bit-field rgb 0 8) 16)))

(defun nds-gpu-show ()
  (when (= *gx-raster-said* 0)
    (setq *gx-raster-said* 1)
    (host-write-string "nds: the 3D engine's draws are not described for the presenter (rules nds-spans); the processor draws the 3D picture")
    (host-newline))
  (when (= *nds-pic-recorded* 1)
    (when (= *nds-pic-top-same* 1)
      (let ((need-a (nds-ea-card-prepare))
            (need-b (nds-eb-card-prepare)))
        (declare (type u32 need-a need-b))
        (when (and (> need-a 0) (> need-b 0)
                   (= (present:pixel-picture-room (+ need-a need-b)) 1))
          (let* ((top-a (aref *nds-pic-top* 0))
                 (ya (if (= top-a 1) 0 192))
                 (yb (if (= top-a 1) 192 0))
                 (image (present:pixel-picture-output 256 384)))
            (declare (type u32 top-a ya yb image))
            (when (and (/= image 0)
                       (/= (nds-ea-card-draw image ya) 0)
                       (/= (nds-eb-card-draw image yb) 0))
              (present:pixel-picture-show image 256 384)
              (return-from nds-gpu-show nil))))))
    ;; GPU refused or mid-frame POWCNT1 screen swap: show processor picture from NDS-EA/EB-ROWS
    (if (/= (present:present-picture 256 384) 1)
        (present:present-show-black)
        (progn
          (dotimes (y 192)
            (let* ((top-a (aref *nds-pic-top* y))
                   (ra (* (if (= top-a 1) y (+ y 192)) 256))
                   (rb (* (if (= top-a 1) (+ y 192) y) 256)))
              (declare (type u32 top-a ra rb))
              (dotimes (x 256)
                (present:present-picture-put (+ ra x) (nds-rgb-to-rgba (nds-ea-rows-pixel x y)))
                (present:present-picture-put (+ rb x) (nds-rgb-to-rgba (nds-eb-rows-pixel x y))))))
          (present:present-show)))
    (return-from nds-gpu-show nil))
  (if (/= (present:present-picture 256 384) 1)
      (present:present-show-black)
      (progn
        (dotimes (i 98304)
          (let ((c (aref *nds-frame* i)))
            (declare (type u32 c))
            (present:present-picture-put i (logior #xFF000000 (c6to8 (bit-field c 0 8)) (ash (c6to8 (bit-field c 8 8)) 8)
                                                   (ash (c6to8 (bit-field c 16 8)) 16)))))
        (present:present-show)))
  nil)
