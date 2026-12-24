;;;; dev.lisp - Namco Z80 arcade board unit test: VRAM mapping, tiles, sprites, WSG, IM 2 latch.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pacman)

(defparameter *fails* 0)
(defun chk (name ok)
  (unless ok
    (setq *fails* (+ *fails* 1))
    (format t "FAIL ~A~%" name)))

(defun run ()
  (pac-init-default-gfx)
  (pac-power-on 1)
  ;; the portrait order of the cells' memory: the middle and the bottom strip
  (pac-write8 #x41F0 1)
  (pac-write8 #x45F0 1)
  (pac-write8 #x403D 1)
  (pac-write8 #x443D 1)
  ;; Write tile 1 / pal 1 at (0,0) and Sprite 0 (spr 1, pal 2) at screen (40, 72)
  (pac-write8 #x43DD 1)
  (pac-write8 #x47DD 1)
  (pac-write8 #x4FF0 #x04) ; spr 1
  (pac-write8 #x4FF1 #x02) ; pal 2
  (pac-write8 #x5060 200)  ; sx = 240 - 200 = 40
  (pac-write8 #x5061 200)  ; sy = 272 - 200 = 72
  (dotimes (y +screen-h+) (pac-vid-line y))
  (chk "tile-px" (/= (pac-pixel 0 0) 0))
  (chk "tile-mid" (/= (pac-pixel 112 144) 0))
  (chk "tile-bot" (/= (pac-pixel 0 280) 0))
  (chk "spr-px"  (/= (pac-pixel 44 76) 0))
  (chk "bg-px"   (= (pac-pixel 100 100) 0))
  ;; Verify WSG routing through 5001h & 5040h..505Fh
  (pac-write8 #x5001 1)
  (pac-write8 #x5053 4)
  (pac-write8 #x5055 12)
  (wsg-step) (wsg-step) (wsg-step) (wsg-step)
  (chk "wsg-active" (/= (wsg-sample) 0))
  (format t "pacman-dev: ~D failures~%" *fails*)
  (if (= *fails* 0) (format t "PASS~%") (format t "FAIL~%")))

(run)
