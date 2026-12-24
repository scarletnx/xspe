;;;; bytestep.lisp - steps on bytes that lie side by side (core/step.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What a decompressor does with a match that is nearer than a copy is wide: its bytes over and over (LZ4, DEFLATE,
;;;; Zstandard). x86's PSHUFB and A64's TBL pick each result byte by an index.

(in-package :core)

;; byte I of the 16 bytes X, which lie the lowest first, for each I of 16 indices
(define-step bytes-pick (8 (x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15)
                           (4 i0 i1 i2 i3 i4 i5 i6 i7 i8 i9 i10 i11 i12 i13 i14 i15))
  (let ((lo (logior x0 (ash x1 8) (ash x2 16) (ash x3 24) (ash x4 32) (ash x5 40) (ash x6 48) (ash x7 56)))
        (hi (logior x8 (ash x9 8) (ash x10 16) (ash x11 24) (ash x12 32) (ash x13 40) (ash x14 48) (ash x15 56))))
    (macrolet ((p (i) `(logand (ash (if (< ,i 8) lo hi) (- (* 8 (logand ,i 7)))) #xFF)))
      (values (p i0) (p i1) (p i2) (p i3) (p i4) (p i5) (p i6) (p i7)
              (p i8) (p i9) (p i10) (p i11) (p i12) (p i13) (p i14) (p i15)))))
