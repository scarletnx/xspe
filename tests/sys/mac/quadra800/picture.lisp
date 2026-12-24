;;;; picture.lisp - random states of the Quadra 800's picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.mac)

(defun picture-reg (at v) (declare (type u32 at v)) (q8-write32 (+ #xF9800000 at) v) nil)
(defun picture-colour (i)
  (declare (type u32 i))
  (picture-reg #x200 i)
  (dotimes (c 3) (picture-reg #x204 (random-bits)))
  nil)
(defun picture-words (from n)
  "N random words of VRAM from byte FROM on, as far as VRAM goes"
  (declare (type u32 from n))
  (dotimes (i n)
    (let ((at (+ from (* 4 i))))
      (declare (type u32 at))
      (when (< at +vram-size+) (q8-write32 (+ #xF9000000 at) (random-bits)))))
  nil)

(define-picture-states quadra-picture-state
  :size (640 480) :states 8
  :state ((k)
          (dafb-power-on)
          (let ((depth (random-below 4)))
            (declare (type u32 depth))
            (setq depth (logand k 3))
            (let ((stride (random-of 0 0 (+ (ash 80 (* 2 depth)) (random-below 9)) (random-below 2600) (- #x10000 (random-below 80))))
                  ;; the start of VRAM, or so near its end that the picture runs past it
                  (base (random-of 0 (* 4 (random-below 4096)) (- +vram-size+ (* 4 (+ 1 (random-below 4000)))))))
              (declare (type u32 stride base))
              (picture-reg #x008 depth)
              (picture-reg #x004 stride)
              (picture-reg #x000 (logior base (logand (random-bits) #xFFF00003)))
              (picture-reg #x00C (random-of 1 3 3 (if (= k 7) 2 1)))
              (dotimes (i 256) (picture-colour i))
              (let ((pitch (if (= stride 0) (ash 80 (if (= depth 0) 0 (+ depth 2))) stride)))
                (declare (type u32 pitch))
                (dotimes (y 480)
                  (lib::random-from k y)
                  (picture-words (+ base (logand (* y pitch) #xFFFFFFFC)) (+ 2 (ash (if (= depth 0) 80 (ash 640 (- depth 1))) -2)))))
              (picture-words (- +vram-size+ 4096) 1024))))
  :line ((y)
         (when (= y 479) (dafb-render-frame)))
  :pixel ((x y) (screen-pixel x y)))
