;;;; present.lisp - Wii U TV framebuffer scan-out, hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wiiu)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun wiiu-size ()
  (+ *tv-fb-w* (ash *tv-fb-h* 16)))

(defun rgb565-to-rgb888 (p)
  (declare (type u16 p))
  (let* ((r5 (ldb (byte 5 11) p))
         (g6 (ldb (byte 6 5) p))
         (b5 (ldb (byte 5 0) p))
         (r (logior (ash r5 3) (ash r5 -2)))
         (g (logior (ash g6 2) (ash g6 -4)))
         (b (logior (ash b5 3) (ash b5 -2))))
    (declare (type u8 r5 g6 b5 r g b))
    (logior (ash r 16) (ash g 8) b)))

(defun tv-pixel (x y)
  "Active TV framebuffer pixel at (X, Y) as #x00RRGGBB."
  (declare (type u32 x y))
  (if (or (= *tv-enabled* 0) (= *tv-fb-addr* 0))
      0
      (let* ((ba (ram-backing-addr *tv-fb-addr*))
             (idx (+ x (* y *tv-fb-stride*))))
        (declare (type u32 ba idx))
        (if (= ba #xFFFFFFFF)
            0
            (case *tv-fb-fmt*
              (0 (ash (mem-read 32 (wrap 32 (+ ba (* idx 4)))) -8))
              (1 (logand (mem-read 32 (wrap 32 (+ ba (* idx 4)))) #xFFFFFF))
              (2 (rgb565-to-rgb888 (mem-read 16 (wrap 32 (+ ba (* idx 2))))))
              (t 0))))))

(define-picture-hash wiiu-frame-hash (wiiu-size) (x y) (tv-pixel x y))

(declaim (notinline wiiu-show))
(defun wiiu-show ()
  "Show the TV picture: no-op without a presenter."
  nil)

(defun wiiu-frame ()
  "Complete one TV frame: present and hash when requested."
  (picture-frame-end *frames* 1 wiiu-show *hash-every* wiiu-frame-hash (wiiu-size))
  nil)
