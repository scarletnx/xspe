;;;; picture.lisp - random states of the Dreamcast's shown picture (tests/grv/picstates.lisp), written where the bus writes them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dreamcast)

;; given: (max 1 (floor (* xwords 4) bpp)): XWORDS is a field and 1, so that 4 bytes over at most 4 are 1 or more
;; given: (max 1 lines): LINES is a field and 1

(defvar *picture-filled* 0)
(declaim (type u32 *picture-filled*))
(defun picture-memory ()
  "video memory is random numbers, once"
  (when (= *picture-filled* 0)
    (setq *picture-filled* 1)
    (dotimes (i 1048576)
      (let ((v (wrap 64 (* (+ (the u64 i) 1) #x9E3779B97F4A7C15))))
        (declare (type u64 v))
        (mem-write 64 (+ +vram+ (* 8 i)) (logxor v (ash v -29)) :le))))
  nil)

(define-picture-states dreamcast-picture
  :size (640 480) :states 10
  :state ((k)
          (picture-memory)
          (let ((form (mod k 5)) (words (random-of 320 (+ 1 (random-below 320)) (+ 1 (random-below 1024)))))
            (declare (type u32 form words))
            ;; FB_R_CTRL: shown but in every fifth, in the four packings; FB_R_SIZE: words a line, lines, and the words up to the next line
            (dc-write32 #xA05F8044 (logior (logand (random-bits) #xFFFFFFF2) (if (= form 4) 0 (logior 1 (ash form 2)))))
            (dc-write32 #xA05F805C (logior (logand (random-bits) #xC0000000) (- words 1) (ash (random-of 479 239 (random-below 1024)) 10)
                                           (ash (if (= (mod k 4) 2) 0 (random-of 1 1 (+ words 1) (random-below 1024))) 20))))
          ;; FB_R_SOF1 anywhere, and near the memory's middle and end; VO_BORDER_COL
          (dc-write32 #xA05F8050 (random-of (random-bits) (random-bits) (logior (logand (random-bits) #xFF80FFFF) #x3F0000) (logior (random-bits) #x7F0000)))
          (dc-write32 #xA05F8040 (random-bits)))
  :line ((y) (when (= y 0) (pvr-scanout)))
  :pixel ((x y) (if (and (< x *screen-w*) (< y *screen-h*)) (screen-pixel x y) 0)))
