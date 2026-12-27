;;;; departures.lisp - what an M5 GPU computes where it differs from AIR's description (flt.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; air.fmin and air.fmax select an operand: B where neither is less, so on equal zeros of any signs and on two
;;;; NaNs, whose bits it keeps, a signaling one's too. A subnormal is compared as a zero, and returned as it is.
;;;; minNum and maxNum order the zeros and the subnormals and quiet a NaN. The test air_minmax runs both on the
;;;; device against these bodies.

(in-package :isa.air)

(defdeparture isa.air "air.fmin" (a b)
  :chip apple-m5
  :gives (cond ((fnan-p :f32 a) b) ((fnan-p :f32 b) a) ((= (flt :f32 (fdaz :f32 a) (fdaz :f32 b)) 1) a) (t b))
  :seen "M5, macOS 27.2.1, 2026-12-24 (air_minmax)")

(defdeparture isa.air "air.fmax" (a b)
  :chip apple-m5
  :gives (cond ((fnan-p :f32 a) b) ((fnan-p :f32 b) a) ((= (flt :f32 (fdaz :f32 b) (fdaz :f32 a)) 1) a) (t b))
  :seen "M5, macOS 27.2.1, 2026-12-24 (air_minmax)")
