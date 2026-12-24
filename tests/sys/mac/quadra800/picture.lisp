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

;; given: *dafb-ctrl* FC: the register has two bits (src/sys/mac/quadra800/dafb.lisp, DAFB-REG-WRITE)
;; given: *dafb-depth* FC: the register has two bits
;; given: *dafb-base* FFF00003: the register has bits 2 to 19
(define-picture-states quadra-picture-state
  :size (640 480) :states 9
  :state ((k)
          (dafb-power-on)
          (let ((depth (random-below 4)))
            (declare (type u32 depth))
            (setq depth (logand k 3))
            ;; state 8 has the display off
            ;; states 0 to 3 have the stride of their depth; 4 to 7 have one of their own, and 4 and 6 end a read exactly
            ;; at VRAM's last byte (VRAM8, and VRAM16 by an odd stride); 7 runs past it
            (let ((stride (case k
                            (4 (+ 80 (random-below 9)))
                            (5 (- #x10000 (random-below 80)))
                            (6 999)
                            (7 2561)
                            (t 0)))
                  (base (case k
                          (0 0)
                          (1 (+ #x410 (* 4 (random-below 4096))))
                          (2 (* 4 (random-below 4096)))
                          (3 (+ #x800 (* 4 (random-below 512))))
                          ((4 6 7) (- +vram-size+ 4000))
                          (t (- +vram-size+ (* 4 (+ 1 (random-below 4000))))))))
              (declare (type u32 stride base))
              (picture-reg #x008 depth)
              (picture-reg #x004 stride)
              (picture-reg #x000 (logior base (logand (random-bits) #xFFF00003)))
              (picture-reg #x00C (if (= k 8) 2 (random-of 1 3)))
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
