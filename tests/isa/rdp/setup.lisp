;;;; setup.lisp - a primitive's set-up as instructions (src/isa/rdp/prim.lisp) against how it was written by hand, on random
;;;; commands: every edge and attribute of the context.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rdp)

;;; ---- the old text ---------------------------------------------------------------------------------------

(defun old-clear-edges (px)
  (declare (type rpx px))
  (dotimes (k 8)
    (setf (aref (px-e-v px) k) 0 (aref (px-e-dx px) k) 0 (aref (px-e-de px) k) 0 (aref (px-e-dy px) k) 0))
  (setf (px-e-dxhdy px) 0 (px-e-dxmdy px) 0 (px-e-dxldy px) 0 (px-e-dxneg px) 0)
  nil)

(defun old-parse-attr (rdp index base lane same)
  "lane LANE of an attribute block of eight words from BASE of the command (or, SAME, all eight
   the command's first): words 0/2 the integer/fraction of the value, 1/3 of d/dx, 4/6 d/de,
   5/7 d/dy"
  (declare (type rdp rdp) (type u8 index base lane same))
  (let* ((px (rdp-px rdp)) (cmd (rdp-cmd rdp)) (sh (- 48 (* 16 lane))))
    (macrolet ((half (i) `(ldb (byte 16 sh) (aref cmd (if (on same) 0 (+ base ,i))))))
      (setf (aref (px-e-v px) index) (sext 32 (logior (ash (half 0) 16) (half 2)))
            (aref (px-e-dx px) index) (sext 32 (logior (ash (half 1) 16) (half 3)))
            (aref (px-e-de px) index) (sext 32 (logior (ash (half 4) 16) (half 6)))
            (aref (px-e-dy px) index) (sext 32 (logior (ash (half 5) 16) (half 7)))))
    nil))

(defun old-triangle-setup (rdp op)
  "the edges and attributes of a triangle command (OP 08h-0Fh: shade, texture, Z) in the
   command buffer into the primitive's context (PX-E-...); a host pair reads them there"
  (declare (type rdp rdp) (type u8 op))
  (let* ((px (rdp-px rdp)) (cmd (rdp-cmd rdp))
         (w0 (aref cmd 0)) (w1 (aref cmd 1)) (w2 (aref cmd 2)) (w3 (aref cmd 3))
         (yh (sext 14 (ldb (byte 14 0) w0))))
    (old-clear-edges px)
    (setf (px-flip px) (ldb (byte 1 55) w0)
          (px-e-yl px) (sext 14 (ldb (byte 14 32) w0)) (px-e-ym px) (sext 14 (ldb (byte 14 16) w0))
          (px-e-yh px) yh (px-e-ystart px) (logand yh (lognot 3))
          (px-e-xl px) (sext 28 (ldb (byte 32 32) w1)) (px-e-xh px) (sext 28 (ldb (byte 32 32) w2))
          (px-e-xm px) (sext 28 (ldb (byte 32 32) w3))
          (px-e-dxldy px) (sext 30 w1) (px-e-dxhdy px) (sext 30 w2) (px-e-dxmdy px) (sext 30 w3)
          (px-e-dxneg px) (ldb (byte 1 31) w2))
    (let ((q 4))
      (declare (type u8 q))
      (if (logbitp 2 op)
          (progn (dotimes (k 4) (old-parse-attr rdp k q k 0)) (setq q (+ q 8)))
          ;; no shade: if the combiner asks for it, every shade word reads as the command's
          ;; first (a console's, snapper64 "Undefined Shade"; [AETHER64])
          (dotimes (k 4) (old-parse-attr rdp k 0 k 1)))
      (when (logbitp 1 op)
        (dotimes (k 3) (old-parse-attr rdp (+ 4 k) q k 0))
        (setq q (+ q 8)))
      (when (logbitp 0 op)
        (let ((z0 (aref cmd q)) (z1 (aref cmd (+ q 1))))
          (setf (aref (px-e-v px) 7) (sext 32 (ash z0 -32)) (aref (px-e-dx px) 7) (sext 32 z0)
                (aref (px-e-de px) 7) (sext 32 (ash z1 -32)) (aref (px-e-dy px) 7) (sext 32 z1)))))
    nil))

(defun old-rect-edges (rdp w)
  "a rectangle (W its first word) as a primitive with two vertical edges, the left one major;
   in fill and copy mode the bottom row is drawn whole"
  (declare (type rdp rdp) (type u64 w))
  (let* ((px (rdp-px rdp)) (yl (ldb (byte 12 32) w)) (yh (ldb (byte 12 0) w)))
    (old-clear-edges px)
    (when (>= (px-cycle px) +cycle-copy+) (setq yl (logior yl 3)))
    (setf (px-flip px) 1 (px-e-yl px) yl (px-e-ym px) yl (px-e-yh px) yh (px-e-ystart px) (logand yh (lognot 3))
          (px-e-xl px) (ash (ldb (byte 12 44) w) 14) (px-e-xm px) (ash (ldb (byte 12 44) w) 14)
          (px-e-xh px) (ash (ldb (byte 12 12) w) 14))
    nil))

(defun old-tex-rect-setup (rdp flip)
  "Texture Rectangle (FLIP: S and T swapped) in the command buffer into the primitive's
   context: S and T s10.5, the steps s5.10; as span values texels carry 21 fraction bits"
  (declare (type rdp rdp) (type u8 flip))
  (let* ((px (rdp-px rdp)) (w1 (aref (rdp-cmd rdp) 1))
         (s (sext 16 (ldb (byte 16 48) w1))) (tt (sext 16 (ldb (byte 16 32) w1)))
         (ds (ash (sext 16 (ldb (byte 16 16) w1)) 11)) (dt (ash (sext 16 (ldb (byte 16 0) w1)) 11)))
    (old-rect-edges rdp (aref (rdp-cmd rdp) 0))
    (setf (aref (px-e-v px) 4) (sext 32 (ash s 16)) (aref (px-e-v px) 5) (sext 32 (ash tt 16)))
    (if (on flip)
        (setf (aref (px-e-dx px) 5) dt (aref (px-e-de px) 4) ds (aref (px-e-dy px) 4) ds)
        (setf (aref (px-e-dx px) 4) ds (aref (px-e-de px) 5) dt (aref (px-e-dy px) 5) dt))
    nil))

;;; ---- the random commands --------------------------------------------------------------------------------

(defvar *seed* #x9E3779B97F4A7C15)
(declaim (type u64 *seed*))
(defun any64 ()
  (setq *seed* (logxor *seed* (wrap 64 (ash *seed* 13))))
  (setq *seed* (logxor *seed* (ash *seed* -7)))
  (setq *seed* (logxor *seed* (wrap 64 (ash *seed* 17)))))

(defun edges-hash (rdp)
  "all that a set-up writes, mixed"
  (declare (type rdp rdp))
  (let ((px (rdp-px rdp)) (h 0))
    (declare (type u64 h))
    (macrolet ((mix (v) `(setq h (wrap 64 (+ (wrap 64 (* h #x100000001B3)) (wrap 64 ,v))))))
      (mix (px-flip px)) (mix (px-e-dxneg px))
      (mix (px-e-yl px)) (mix (px-e-ym px)) (mix (px-e-yh px)) (mix (px-e-ystart px))
      (mix (px-e-xl px)) (mix (px-e-xh px)) (mix (px-e-xm px))
      (mix (px-e-dxldy px)) (mix (px-e-dxhdy px)) (mix (px-e-dxmdy px))
      (dotimes (k 8)
        (mix (aref (px-e-v px) k)) (mix (aref (px-e-dx px) k)) (mix (aref (px-e-de px) k)) (mix (aref (px-e-dy px) k))))
    h))

(defvar *a* (make-rdp))
(defvar *b* (make-rdp))
(declaim (type rdp *a* *b*))

(define-entry main "main" ()
  "random triangles of all eight kinds, rectangles in every cycle and texture rectangles -> how many differ"
  (let ((a *a*) (b *b*) (bad 0) (sum 0))
    (declare (type u32 bad) (type u64 sum))
    (dotimes (n 600)
      (dotimes (k 22)
        (let ((w (any64)))
          (setf (aref (rdp-cmd a) k) w (aref (rdp-cmd b) k) w)))
      (let ((cycle (logand (any64) 3)) (what (logand n 3)) (w (any64)))
        (setf (px-cycle (rdp-px a)) cycle (px-cycle (rdp-px b)) cycle)
        (case what
          (2 (old-rect-edges a w) (rect-edges b w))
          (3 (old-tex-rect-setup a (logand w 1)) (tex-rect-setup b (logand w 1)))
          (t (old-triangle-setup a (logand w 15)) (triangle-setup b (logand w 15))))
        (let ((x (edges-hash a)) (y (edges-hash b)))
          (unless (= x y) (setq bad (+ bad 1)))
          (setq sum (logxor sum (wrap 64 (+ x n)))))))
    (host-write-string "rdp setup: 600 primitives, sum ") (host-write-hex sum 16)
    (host-write-string ", differ ") (host-write-udec bad) (host-newline)
    bad))
