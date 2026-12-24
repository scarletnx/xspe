;;;; gpu_before.lisp - the 3DS's fill and transfer engines as src/sys/ctr/gpu.lisp had them written out, before the rules of
;;;; src/isa/ctrxfer: what gpu_random.lisp judges the new ones against.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr)

;;; ---- the engines --------------------------------------------------------------------------------

(defun old-gpu-fill (start end value control)
  "MemoryFill of [START, END) (virtual, rounded down to 8 bytes) with VALUE: 16-bit, 24-bit (CONTROL bit 8) or
   32-bit (bit 9) units; nothing without the trigger bit 0 [SCARLETNX] (gx_fill_region)"
  (declare (type u32 start end value control))
  (let ((a (logand start (lognot 7))) (b (logand end (lognot 7)))
        (n (cond ((logbitp 9 control) 4) ((logbitp 8 control) 3) (t 2))))
    (declare (type u32 a b n))
    (when (and (logbitp 0 control) (> b a))
      (ctr-gpu-sync a (- b a))
      (setq *gx-fills* (wrap 32 (+ *gx-fills* 1)))
      (loop
        (when (> (+ a n) b) (return))
        (va-write a n value)
        (setq a (+ a n)))))
  nil)

(defun old-gpu-display-transfer (in out insize outsize flags)
  "DisplayTransfer from IN to OUT (virtual): tiled to linear (or the other way with LINEAR, bit 1; tiled to tiled
   with NO_SWIZZLE, bit 5), the format converted (bits 8-10 to 12-14), FLIP (bit 0), a 2x1 or 2x2 box filter
   (bits 24-25) [SCARLETNX] (transfer.c, display_setup and display_offsets) -> 1, or 0 when not described"
  (declare (type u32 in out insize outsize flags))
  (let* ((in-w (ldb (byte 16 0) insize)) (in-h (ldb (byte 16 16) insize))
         (ow (ldb (byte 16 0) outsize)) (oh (ldb (byte 16 16) outsize))
         (in-fmt (ldb (byte 3 8) flags)) (out-fmt (ldb (byte 3 12) flags))
         (in-bpp (isa.pica:pica-pixel-bytes in-fmt)) (out-bpp (isa.pica:pica-pixel-bytes out-fmt))
         (scaling (ldb (byte 2 24) flags)) (flip (ldb (byte 1 0) flags)) (linear (ldb (byte 1 1) flags))
         (no-swizzle (ldb (byte 1 5) flags))
         (hs (if (/= scaling 0) 1 0)) (vs (if (= scaling 2) 1 0))
         (skew (if (and (= flip 1) (logbitp 2 flags) (>= in-w ow) (> oh 0)) (* (- in-w ow) (- oh 1) out-bpp) 0))
         (out-w (ash ow (- hs))) (out-h (ash oh (- vs))))
    (declare (type u32 in-w in-h ow oh in-bpp out-bpp scaling out-w out-h skew))
    (when (or (= in-w 0) (= in-h 0) (= out-w 0) (= out-h 0)) (return-from old-gpu-display-transfer 1))
    (when (or (> scaling 2) (and (= linear 1) (/= scaling 0)) (= in-bpp 0) (= out-bpp 0))
      (setq *gx-refused* (wrap 32 (+ *gx-refused* 1)))
      (return-from old-gpu-display-transfer 0))
    (ctr-gpu-sync in (* in-w in-h in-bpp))
    (ctr-gpu-sync out (* ow oh out-bpp))
    (setq *gx-transfers* (wrap 32 (+ *gx-transfers* 1)))
    (dotimes (y out-h)
      (dotimes (x out-w)
        (let* ((ix (ash x hs)) (iy (ash y vs)) (oy (if (= flip 1) (- out-h y 1) y))
               (tiled-in (isa.pica:pica-tile8-offset ix iy in-w in-bpp))
               (linear-in (* (+ ix (* iy in-w)) in-bpp))
               (tiled-out (isa.pica:pica-tile8-offset x oy out-w out-bpp))
               (linear-out (* (+ x (* oy out-w)) out-bpp))
               (src (if (= linear 1) linear-in tiled-in))
               (dst (+ skew (if (= linear 1)
                                (if (= no-swizzle 1) linear-out tiled-out)
                                (if (= no-swizzle 1) tiled-out linear-out))))
               (c (isa.pica:pica-pixel-decode in-fmt (va-read (wrap 32 (+ in src)) in-bpp))))
          (declare (type u32 src dst c))
          (when (/= scaling 0)
            ;; the box filter: the next 1 or 3 source pixels, channel by channel
            (let ((r (ldb (byte 8 0) c)) (g (ldb (byte 8 8) c)) (b (ldb (byte 8 16) c)) (a (ldb (byte 8 24) c))
                  (k (if (= scaling 2) 4 2)))
              (declare (type u32 r g b a k))
              (loop for i from 1 below k
                    do (let ((d (isa.pica:pica-pixel-decode in-fmt (va-read (wrap 32 (+ in src (* i in-bpp))) in-bpp))))
                         (declare (type u32 d))
                         (setq r (+ r (ldb (byte 8 0) d)) g (+ g (ldb (byte 8 8) d))
                               b (+ b (ldb (byte 8 16) d)) a (+ a (ldb (byte 8 24) d)))))
              (setq c (isa.pica:pica-rgba (floor r k) (floor g k) (floor b k) (floor a k)))))
          (va-write (wrap 32 (+ out dst)) out-bpp (isa.pica:pica-pixel-encode out-fmt c))))))
  1)

(defun old-gpu-texture-copy (in out size in-line out-line)
  "TextureCopy of SIZE bytes (a multiple of 16) from IN to OUT (virtual): lines of a width, then a gap, each side
   in 16-byte units (a gap of 0: contiguous) [SCARLETNX] (transfer.c, copy_setup and copy_walk)"
  (declare (type u32 in out size in-line out-line))
  (let* ((remaining (logand size (lognot 15)))
         (in-gap (* 16 (ldb (byte 16 16) in-line))) (out-gap (* 16 (ldb (byte 16 16) out-line)))
         (in-width (if (/= in-gap 0) (* 16 (ldb (byte 16 0) in-line)) remaining))
         (out-width (if (/= out-gap 0) (* 16 (ldb (byte 16 0) out-line)) remaining))
         (src in) (dst out) (left-in in-width) (left-out out-width))
    (declare (type u32 remaining in-gap out-gap in-width out-width src dst left-in left-out))
    (when (or (= remaining 0) (= in-width 0) (= out-width 0)) (return-from old-gpu-texture-copy nil))
    (ctr-gpu-sync in remaining)
    (ctr-gpu-sync out remaining)
    (setq *gx-copies* (wrap 32 (+ *gx-copies* 1)))
    (loop
      (when (= remaining 0) (return))
      (let ((n (min left-in left-out remaining)))
        (declare (type u32 n))
        (dotimes (i (floor n 4))
          (mem-write 32 (wrap 32 (+ dst (* 4 i))) (mem-read 32 (wrap 32 (+ src (* 4 i))) :le) :le))
        (setq src (wrap 32 (+ src n)) dst (wrap 32 (+ dst n))
              left-in (- left-in n) left-out (- left-out n) remaining (- remaining n))
        (when (= left-in 0) (setq left-in in-width src (wrap 32 (+ src in-gap))))
        (when (= left-out 0) (setq left-out out-width dst (wrap 32 (+ dst out-gap)))))))
  nil)

