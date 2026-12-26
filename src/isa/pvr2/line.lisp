;;;; line.lisp - a PowerVR2 triangle's pixels in lines of 64, through the pixel's rules as loops (loops.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; PV-PIXELS (prim.lisp) again, for a machine whose build wrote the loops. The pixels of a line do not see what the others of
;;;; it store, so what matters is where they read and store:
;;;;
;;;;   - Each pixel has a depth of its own.
;;;;   - The pixels of a row have places of their own in the frame buffer. Those of the triangle's rows have where a row has as many
;;;;     bytes as the picture is wide and all rows together do not go once around video memory: then a line goes on from
;;;;     one row to the next. Else it ends with the row.
;;;;   - A texture that may lie where the frame buffer does is read a pixel at a time, as is whatever the loops refuse. The
;;;;     frame buffer is in the 32-bit bus's order: its bytes A to B, all in one half of that, lie among the bytes 2A to 2B of
;;;;     video memory, in every other 4 bytes. PV-TEXTURE-APART-P looks at the whole of 2A to 2B.

(in-package :isa.pvr2)

(defun pv-texture-apart-p (p)
  "does no byte of the triangle's texture lie where the triangle may store? No is said when it may"
  (declare (type pv p))
  (if (/= (pv-textured p) 1)
      t
      (let* ((tcw (pv-tcw p)) (rows (and (logbitp 26 tcw) (not (logbitp 30 tcw)) (/= (ldb (byte 3 27) tcw) 5) (/= (ldb (byte 3 27) tcw) 6)))
             ;; the texture from its code book on to the end of its largest level, at 16 bits a texel, the most that there is
             (from (* 8 (ldb (byte 21 0) tcw)))
             (end (+ (pv-base p) (* 2 (if rows (* (pv-pitch p) (ash 1 (pv-lv p))) (ash 1 (+ (pv-lu p) (pv-lv p)))))))
             ;; the frame buffer's rows of the triangle, by the 32-bit bus
             (pack (ldb (byte 3 0) (pv-fb-w-ctrl p)))
             (pixel (if (<= pack 3) 2 (if (= pack 4) 3 4)))
             (first (+ (pv-sof p) (* (pv-y0 p) (pv-stride p)) (* (pv-x0 p) pixel)))
             (last (+ (pv-sof p) (* (- (pv-y1 p) 1) (pv-stride p)) (* (pv-x1 p) pixel))))
        (declare (type u32 tcw from end pack pixel first last))
        ;; whatever goes around the end of video memory, or over the middle of the 32-bit bus's order, is taken for one that meets
        (and (<= end 8388608) (<= last 8388608) (= (ash first -22) (ash (- last 1) -22))
             (let ((low (* 2 (logand first #x3FFFF8))) (high (+ (* 2 (logand (- last 1) #x3FFFF8)) 16)))
               (declare (type u32 low high))
               (or (<= end low) (<= high from)))))))

(defun pv-rows-apart-p (p)
  "has each pixel of the triangle's rows a place of its own in the frame buffer?"
  (declare (type pv p))
  (let* ((pack (ldb (byte 3 0) (pv-fb-w-ctrl p)))
         (pixel (if (<= pack 3) 2 (if (= pack 4) 3 4))))
    (declare (type u32 pack pixel))
    (and (<= (* (- (pv-x1 p) (pv-x0 p)) pixel) (pv-stride p))
         (<= (+ (* (- (pv-y1 p) (pv-y0 p)) (pv-stride p)) (* pixel (- (pv-x1 p) (pv-x0 p)))) 8388608))))

(defun pv-pixels (p rows n)
  (declare (type pv p) (type u32 rows n))
  ;; 24-bit packed RGB888 (pack = 4) shares 16-bit halfwords across adjacent pixels, so run pixel-by-pixel
  (if (or (= (ldb (byte 3 0) (pv-fb-w-ctrl p)) 4) (not (pv-texture-apart-p p)) (= (pv-loops-load p *pv-pixel* n) 0))
      (pv-one-by-one p rows n)
      (let ((held 0) (on (if (pv-rows-apart-p p) 1 0)))
        (declare (type (integer 0 64) held) (type (unsigned-byte 1) on))
        (do-pv-rows (p rows y)
          (let ((x (pv-first p)) (past (pv-past p)))
            (declare (type u32 x past))
            (loop while (< x past) do
              (let ((to (min 64 (+ held (- past x)))))
                (declare (type (integer 0 64) to))
                (loop for i from held below to do
                  (setf (pv-loops-at i x) x (pv-loops-at i y) y (pv-loops-at i ry 0) (aref (pv-ry p) 0) (pv-loops-at i ry 1) (aref (pv-ry p) 1))
                  (setq x (+ x 1)))
                (setq held to)
                (when (= held 64) (pv-loops-run p 64) (setq held 0)))))
          (when (and (= on 0) (> held 0)) (pv-loops-run p held) (setq held 0)))
        (when (> held 0) (pv-loops-run p held))))
  nil)
