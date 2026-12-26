;;;; line.lisp - a triangle's rows in runs of 64 pixels, through the pixel's rules as loops (loops.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; VD-DRAW-ROWS (prim.lisp) again, for a machine whose build wrote the loops. The iterated values stay a pixel at a time.
;;;; Two programs are no line's: the stipple register turning, which each pixel hands to the next, and a colour and an
;;;; auxiliary buffer less than a run apart, where one pixel reads what another stores.

(in-package :isa.voodoo)

;; pixel.lisp's rotation writes the stipple register, so the loops hold it as a line of the pixels, as every register that
;; an instruction writes; the pattern reads it there
(defmacro vd-stipple-line (i)
  (list 'vdpx-loops-at i 'fbi (vd-reg-index "stipple")))

(defmacro vd-set-taddr1 (i vd)
  (when (> +vd-tmus+ 1) `(setf (vdpx-loops-at ,i taddr1) (vd-qtaddr1 ,vd))))

(defun vd-lines-can (vd)
  "1 when a run of pixels may be drawn at once"
  (declare (type vd vd))
  (let* ((fbz (vd-r vd "fbzMode"))
         (apart (- (vd-qcbase vd) (vd-qzbase vd))))
    (declare (type u32 fbz) (type s64 apart))
    (cond ((and (= (vd-field fbzMode stipple fbz) 1) (= (vd-field fbzMode stipple-pattern fbz) 0)) 0)
          ((and (/= apart 0) (< (abs apart) 64)) 0)
          (t 1))))

(defun vd-draw-rows (vd iter pixel rows)
  (declare (type vd vd) (type u32 iter pixel rows))
  (let ((span (logior (vd-row-span) (vd-r vd "fbzMode")))
        (lines (vd-lines-can vd)))
    (declare (type (unsigned-byte 64) span) (type u32 lines))
    (when (and (= lines 1) (= (vdpx-loops-load vd *vd-pixel-program* pixel) 0))
      (host-write-string "voodoo: the loops refuse the pixel's program of fbzMode ") (host-write-hex (vd-r vd "fbzMode") 8)
      (host-newline)
      (setq lines 0))
    (loop for y from (sext 32 (vd-qy0 vd)) below (sext 32 (vd-qy1 vd)) do
      (setf (vd-qy vd) (wrap 32 y))
      (when (= rows 1) (vd-run vd-row-step vd span))
      (if (= lines 0)
          (vd-draw-row vd iter pixel)
          (let ((x (sext 32 (vd-qfirst vd))) (past (sext 32 (vd-qpast vd))) (pxa (sext 32 (vd-qpxa vd))))
            (declare (type s32 x past pxa))
            (loop while (< x past) do
              (let ((n (min 64 (- past x))))
                (declare (type s32 n))
                (dotimes (i n)
                  (setf (vd-qx vd) (wrap 32 (+ x i)) (vd-qdx vd) (wrap 32 (- (+ x i) pxa)))
                  (dotimes (k iter) (vd-run vd-iter-step vd (aref *vd-iter-program* k)))
                  (setf (vdpx-loops-at i x) (vd-qx vd) (vdpx-loops-at i sy) (vd-qsy vd)
                        (vdpx-loops-at i ir) (vd-qir vd) (vdpx-loops-at i ig) (vd-qig vd)
                        (vdpx-loops-at i ib) (vd-qib vd) (vdpx-loops-at i ia) (vd-qia vd)
                        (vdpx-loops-at i zi) (vd-qzi vd) (vdpx-loops-at i depth) (vd-qdepth vd)
                        (vdpx-loops-at i wf) (vd-qwf vd)
                        (vdpx-loops-at i taddr0) (vd-qtaddr0 vd)
                        (vd-stipple-line i) (vd-r vd "stipple"))
                  (vd-set-taddr1 i vd))
                (vdpx-loops-run vd n)
                (dotimes (i n) (vd-tally vd (vdpx-loops-at i fate)))
                (setq *vd-line-pixels* (wrap 32 (+ *vd-line-pixels* n)) x (+ x n))))))))
  nil)
