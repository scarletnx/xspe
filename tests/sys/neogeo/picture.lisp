;;;; picture.lisp - random states of the Neo Geo's picture (tests/grv/picstates.lisp), written through the video's own
;;;; writes of VRAM and palette, which mark what the graph's side copies again.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; given: (< x +screen-w+): a pixel outside the picture is not asked for (NEOGEO-SIZE)
;; given: (< y +screen-h+): nor is one below it, and LSPC-LINE-EVENT makes no line there

(in-package :sys.neogeo)

;; a sweep against a text that has no PICTURE-ROMS-CHANGED is told: --was picture-roms-changed=progn
(defvar *picture-filled* 0)

(defun picture-word () (wrap 16 (random-bits)))

(defun picture-code () "a tile's number: often one of the first" (random-of (random-below 64) (random-below 4096) (picture-word)))

(defun picture-attr () "the second word of a strip's cell: palette, high bits of the tile (mostly 0) and turns"
  (logior (logand (picture-word) #xFF00) (ash (random-of 0 0 0 (random-below 2) (random-below 16)) 4) (random-below 16)))

(defun picture-crom-size (k)
  (declare (type u32 k))
  (case (logand k 3) (0 (random-below 20000)) (1 0) (2 (random-below (+ +crom-max+ 1))) (t +crom-max+)))

(defun picture-srom-size (k)
  (declare (type u32 k))
  (case (logand k 3) (0 (random-below 3000)) (1 0) (2 (random-below (+ +srom-max+ 1))) (t +srom-max+)))

(defun picture-fill ()
  "the whole ROMs, once: every state reads the same"
  (dotimes (i (ash +crom-max+ -2))
    (mem-write 32 (+ +crom+ (* 4 i)) (random-bits) :le))
  (dotimes (i (ash +srom-max+ -2))
    (mem-write 32 (+ +srom+ (* 4 i)) (random-bits) :le))
  (picture-roms-changed)
  (setq *picture-filled* 1))

(define-picture-states neogeo-picture
  :size (320 224) :states 4
  :state ((k)
          (when (= *picture-filled* 0)
            (neogeo-power-on)
            (picture-fill))
          (setq *crom-size* (picture-crom-size k) *srom-size* (picture-srom-size k))
          (setq *pal-bank* 0)
          (dotimes (i #x1000) (pal-write16 i (picture-word)))
          (setq *pal-bank* 1)
          (dotimes (i #x1000) (pal-write16 i (picture-word)))
          (setq *pal-bank* (random-below 2) *shadow-mode* (random-below 2))
          (dotimes (i #x7000)   ; the strips' cells
            (vram-write16 i (if (= (logand i 1) 0) (picture-code) (picture-attr))))
          (dotimes (i #x1000)   ; the fixed layer, and what lies behind it
            (vram-write16 (+ #x7000 i) (logior (logand (picture-word) #xF000) (random-of (random-below 32) (random-below 4096)))))
          (let ((about (random-below 224)))   ; the line most strips are near
            (declare (type u32 about))
            (dotimes (s 512)
              (let ((top (logand (- (+ about 16) (random-of (random-below 8) (random-below 64) (random-below 512))) 511)))
                (declare (type u32 top))
                (vram-write16 (+ #x8000 s) (picture-word))
                (vram-write16 (+ #x8200 s) (logior (ash (logand (- 496 top) 511) 7)
                                                   (if (= (random-below 4) 0) #x40 0)
                                                   (random-of (random-below 4) 32 33 63 (random-below 64))))
                (vram-write16 (+ #x8400 s) (ash (random-of (random-below 320) (random-near 320) (+ 496 (random-below 16)) (random-below 512)) 7))
                (vram-write16 (+ #x8600 s) (picture-word))))))
  :line ((y) (lspc-render-line y))
  :pixel ((x y) (screen-pixel x y)))
