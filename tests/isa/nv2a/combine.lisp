;;;; combine.lisp - the register combiners on hand-made combiner words, through the Kelvin methods.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The words are written with the Kelvin methods (kelvin.lisp derives the
;;;; RC-STAGE and RC-FINAL state), then NV2A-COMBINE runs on fixed register
;;;; values: t0 = (0.5, 1, 0.25, 0.5), v0 = (0.5, 0.5, 1, 1), v1 = (0, 0.25, 0.5, 0).
;;;; Each line gives the value the arithmetic of [XEMU] psh.c (read for facts)
;;;; gives, in parentheses, then the computed f32 bits.

(in-package :isa.nv2a)

(declaim (type nv2a *g*))
(defvar *g* (make-nv2a))
(declaim (type shade *sh*))
(defvar *sh* (make-shade))

(defun show (what v)
  (declare (type string what) (type u64 v))
  (host-write-string what) (host-write-string ": ") (host-write-hex v 8) (host-newline))

(defun km (method value) (declare (type u32 method value)) (kelvin-method *g* method value))

(defun regs ()
  (let ((sh *sh*))
    (shade-reset sh)
    (shade-set-temp sh 8 (vec4 0.5 1.0 0.25 0.5))
    (shade-set-temp sh 4 (vec4 0.5 0.5 1.0 1.0))
    (shade-set-temp sh 5 (vec4 0.0 0.25 0.5 0.0))))

(defun out4 (what v)
  (declare (type string what) (type vec4 v))
  (host-write-string what) (host-newline)
  (show "  r" (vec4-ref v 0)) (show "  g" (vec4-ref v 1)) (show "  b" (vec4-ref v 2)) (show "  a" (vec4-ref v 3)))

(defun stage0 (cin cout ain aout)
  (declare (type u32 cin cout ain aout))
  (km #x0AC0 cin) (km #x1E40 cout) (km #x0260 ain) (km #x0AA0 aout))

(defun final (in0 in1)
  (declare (type u32 in0 in1))
  (km #x0288 in0) (km #x028C in1))

(defun run-combine ()
  (let ((g *g*))
    (nv2a-reset g)
    (km #x1E70 1)                                        ; texture stage 0 on: r0.a starts as t0.a
    (km #x1E60 1)                                        ; one stage, mux on the LSB, shared constants
    ;; modulate: r0 = t0 * v0 (RGB and alpha); final: D = r0, G = r0.a
    (stage0 #x08040000 #x000000C0 #x18140000 #x000000C0)
    (final #x0000000C #x00001C00)
    (regs)
    (out4 "modulate t0 * v0 (3E800000 3F000000 3E800000 3F000000)" (nv2a-combine g *sh*))
    ;; the final combiner's mix: rgb = v1 (1 - t0.a) + v0 t0.a; alpha G = v0.a
    (final #x18040500 #x00001400)
    (regs)
    (out4 "final mix(v1, v0, t0.a) (3E800000 3EC00000 3F400000 3F800000)" (nv2a-combine g *sh*))
    ;; a dot product: expand-normal v0 (2x - 1) . expand-negate t0 (1 - 2x) = (0, 0, 1) . (0, -1, 0.5) = 0.5
    (stage0 #x44680000 #x000020C0 #x00000000 #x00000000)
    (final #x0000000C #x00001C00)
    (regs)
    (out4 "dot3 in every RGB component, alpha t0.a kept (3F000000 3F000000 3F000000 3F000000)" (nv2a-combine g *sh*))
    ;; the sum mapped by shift left 1 and clamped: (t0 * 1 + v0 * 1) * 2; 1 = zero with unsigned invert
    (stage0 #x08200420 #x00010C00 #x00000000 #x00000000)
    (regs)
    (out4 "(t0 + v0) * 2 clamped to 1 (3F800000 3F800000 3F800000 3F000000)" (nv2a-combine g *sh*))
    ;; the mux: r0.a = t0.a = 0.5; 0.5 * 255 = 127.5 -> 127, its low bit 1: CD (v1); MSB mode: 0.5 >= 0.5, CD too
    (stage0 #x08200520 #x00004C00 #x00000000 #x00000000)
    (regs)
    (out4 "mux on the LSB of r0.a: CD = v1 (0 3E800000 3F000000 3F000000)" (nv2a-combine g *sh*))
    ;; blue to alpha: AB's blue to r0.a; the constant c0 = factor0 of stage 0, ARGB 80FF4000
    (km #x0A60 #x80FF4000)
    (stage0 #x01200000 #x000800C0 #x00000000 #x00000000)
    (regs)
    (out4 "c0 * 1, blue to alpha (3F800000 3E808081 0 0)" (nv2a-combine g *sh*))
    ;; final combiner V1+R0 (reg 14) and E*F (reg 15):
    ;; stage 0 puts v0 (0.5, 0.5, 1, 1) into r0; v1 is (0, 0.25, 0.5, 0)
    ;; CW0: A=0, B=0, C=0x0F (E*F = t0 * v0 = 0.25, 0.5, 0.25), D=0x0E (V1+R0 clamped = 0.5, 0.75, 1.0)
    ;; CW1: E=0x08 (t0), F=0x04 (v0), G=0x1C (r0.a=0.5), flags=0x80 (clamp sum)
    ;; result RGB = D + C = (0.75, 1.25, 1.25), alpha = 0.5
    (stage0 #x04200000 #x000000C0 #x00000000 #x00000000)
    (final #x00000F0E #x08041C80)
    (regs)
    (out4 "final V1+R0 (clamped) + E*F (3F400000 3FA00000 3FA00000 3F000000)" (nv2a-combine g *sh*))
    ;; no final combiner: refused, the colour is 0
    (final 0 0)
    (regs)
    (show "no final combiner: 0 (0)" (nv2a-combine g *sh*))
    (show "refused (1)" (nv2a-refused g))
    ;; smooth flags, edge flag, wait-for-idle, state DMA
    (km #x031C 1) (km #x0320 0) (km #x0324 1) (km #x16BC 0) (km #x0110 0) (km #x0190 #x120)
    (show "smooth flags point+poly (5)" (nv2a-smooth-flags g))
    (show "edge flag (0)" (nv2a-edge-flag g))
    (show "state dma (120)" (nv2a-state-dma g))
    ;; polygon stipple: row 1 has bit 2 set
    (km #x147C 1) (km #x1484 4)
    (show "stipple (2,1) pass (1)" (nv2a-polygon-stipple-pass g 2 1))
    (show "stipple (1,1) fail (0)" (nv2a-polygon-stipple-pass g 1 1))
    ;; bump-env matrix & luminance on unit 1 (base #x1B28 + 64 = #x1B68)
    (km #x1B68 (f32-bits 2.0)) (km #x1B6C (f32-bits 0.5))
    (km #x1B70 (f32-bits -1.0)) (km #x1B74 (f32-bits 3.0))
    (km #x1B78 (f32-bits 0.5)) (km #x1B7C (f32-bits 0.25))
    (let ((uv (nv2a-bump-env-uv g 1 (f32-bits 0.5) (f32-bits 1.0))))
      (show "bump-env ds' (3FC00000)" (vec4-ref uv 0))
      (show "bump-env dt' (40200000)" (vec4-ref uv 1)))
    (show "bump-env lum (3F000000)" (nv2a-bump-env-lum g 1 (f32-bits 0.5)))
    ;; color key on unit 0: ARGB FF804000
    (km #x0AE0 #xFF804000)
    (show "color-key match (1)" (nv2a-color-key-match-p g 0 (vec4 (/ 128.0 255.0) (/ 64.0 255.0) 0.0 1.0) #xFFFFFFFF))
    (show "color-key miss (0)" (nv2a-color-key-match-p g 0 (vec4 1.0 0.0 0.0 1.0) #xFFFFFFFF))
    ;; clip plane kill on unit 0: bit 0 = 1 (>= 0 kills x), bits 1-3 = 0 (< 0 kills y,z,w)
    (km #x17F8 1)
    (show "clip-plane kill x>=0 (1)" (nv2a-clip-plane-kill-p g 0 (vec4 0.5 0.5 0.5 0.5)))
    (show "clip-plane pass x<0 (0)" (nv2a-clip-plane-kill-p g 0 (vec4 -0.5 0.5 0.5 0.5)))
    ;; dot-reflect with SET_EYE_VECTOR = (0, 1, 0) and normal = (0, 1, 0) -> (0, 1, 0)
    (km #x181C (f32-bits 0.0)) (km #x1820 (f32-bits 1.0)) (km #x1824 (f32-bits 0.0))
    (let ((rf (nv2a-dot-reflect g (vec4 0.0 1.0 0.0 0.0))))
      (show "dot-reflect y (3F800000)" (vec4-ref rf 1)))
    ;; shadow compare: func LESS (1), zslope threshold 2.0
    (km #x1E6C 1) (km #x1E68 (f32-bits 2.0))
    (show "shadow pass (1)" (nv2a-shadow-compare g (f32-bits 0.25) (f32-bits 0.5) (f32-bits 1.0)))
    (show "shadow fail slope (0)" (nv2a-shadow-compare g (f32-bits 0.25) (f32-bits 0.5) (f32-bits 3.0)))))

(define-entry main "main" ()
  (run-combine))
