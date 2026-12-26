;;;; gpuline.lisp - a display transfer's pixels in lines of 64, through the rules as loops (src/isa/ctrxfer/loops.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; XFER-ROWS (gpu.lisp) again, for a machine whose build wrote the loops.  A line reads all its source pixels before it
;;;; writes the first of its own: the same as a pixel at a time only where no write is read, so only when the source and
;;;; the output lie apart, each in the linear heap or in VRAM (one memory to each address there), every page mapped.
;;;; Else a pixel at a time, in the text's order.

(in-package :sys.ctr)

(defun xfer-plain-p (va size)
  "is [VA, VA + SIZE) all in the linear heap's window or all in VRAM's, and mapped?"
  (declare (type u32 va size))
  (let ((last (wrap 32 (+ va (- size 1)))))
    (declare (type u32 last))
    (and (>= last va)
         (or (and (linear-p va) (linear-p last))
             (and (>= va +vram-base+) (< last (+ +vram-base+ +vram-size+))))
         (ctr-range-mapped-p va size))))

(defun xfer-apart-p (in out)
  "may the loaded transfer read a line's pixels before it writes them?  The extents are upper bounds: whole tiles"
  (declare (type u32 in out))
  (let* ((p *xfer-at*)
         (in-w (isa.ctrxfer:at-in-w p)) (w (isa.ctrxfer:at-out-w p)) (h (isa.ctrxfer:at-out-h p)))
    (declare (type u32 in-w w h))
    (and (<= in-w 2048) (<= w 2048) (<= h 2048)
         (let* ((ix (+ (ash w (isa.ctrxfer:at-hs p)) 8)) (iy (+ (ash h (isa.ctrxfer:at-vs p)) 8))
                (in-size (* (+ (* iy in-w) (* 8 ix) 4) (isa.ctrxfer:at-bpp-in p)))
                (out-size (+ (isa.ctrxfer:at-skew p)
                             (* (+ (* (+ h 8) w) (* 8 (+ w 8))) (isa.ctrxfer:at-bpp-out p)))))
           (declare (type u32 ix iy in-size out-size))
           (and (< (isa.ctrxfer:at-skew p) #x1000000)
                (xfer-plain-p in in-size) (xfer-plain-p out out-size)
                (or (<= (+ in in-size) out) (<= (+ out out-size) in)))))))

(defun xfer-rows (in out n rows)
  (declare (type u32 in out n rows))
  (if (or (not (xfer-apart-p in out))
          (= (isa.ctrxfer:xfer-at-loops-load *xfer-at* *xfer-places* 2) 0)
          (= (isa.ctrxfer:xfer-loops-load *xfer* *xfer-words* *xfer-n*) 0))
      (dotimes (y rows) (xfer-one-by-one in out y n))
      (let ((bpp-in (isa.ctrxfer:at-bpp-in *xfer-at*)) (bpp-out (isa.ctrxfer:at-bpp-out *xfer-at*)))
        (declare (type u32 bpp-in bpp-out))
        (setq *xfer-line-hits* (wrap 32 (+ *xfer-line-hits* 1)))
        (dotimes (y rows)
          (let ((x 0))
            (declare (type u32 x))
            (loop while (< x n) do
              (let ((held (min 64 (- n x))))
                (declare (type (integer 0 64) held))
                (dotimes (i held)
                  (setf (isa.ctrxfer:xfer-at-loops-at i isa.ctrxfer:x) (+ x i)
                        (isa.ctrxfer:xfer-at-loops-at i isa.ctrxfer:y) y))
                (isa.ctrxfer:xfer-at-loops-run *xfer-at* held)
                (dotimes (i held)
                  (xfer-read (wrap 32 (+ in (isa.ctrxfer:xfer-at-loops-at i isa.ctrxfer:src))) bpp-in
                             (isa.ctrxfer:xfer-loops-at i isa.ctrxfer:raw0) (isa.ctrxfer:xfer-loops-at i isa.ctrxfer:raw1)
                             (isa.ctrxfer:xfer-loops-at i isa.ctrxfer:raw2) (isa.ctrxfer:xfer-loops-at i isa.ctrxfer:raw3)))
                (isa.ctrxfer:xfer-loops-run *xfer* held)
                (dotimes (i held)
                  (va-write (wrap 32 (+ out (isa.ctrxfer:xfer-at-loops-at i isa.ctrxfer:dst))) bpp-out
                            (isa.ctrxfer:xfer-loops-at i isa.ctrxfer:value)))
                (setq x (+ x held))))))))
  nil)
