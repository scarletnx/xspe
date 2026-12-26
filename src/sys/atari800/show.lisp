;;;; show.lisp - Atari 800 screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.atari800)

;; Use GPU ISA.ANTIC:PICTURE path for simple Mode 2/D/E/F frames, and full CPU framebuffer
;; blit when extended ANTIC modes (3..C), PMG, scrolling, or GTIA 9/10/11 are active.
(define-picture-show a8-show-fast (a8-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF)
  :nodes core::antic-picture-nodes :rows antic-rows)

(define-picture-show a8-show-full (a8-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF))

(defun a8-show ()
  (if (= *antic-any-ext* 0)
      (a8-show-fast)
      (a8-show-full))
  nil)
