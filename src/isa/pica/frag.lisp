;;;; frag.lisp - the PICA200's fragment pipeline: the TEV stages, fog, the tests, blending and logic ops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What the fixed-function fragment units compute on a fragment's 8-bit
;;;; channels [SCARLETNX] (raster.c, its port of Azahar's sw_texturing.cpp
;;;; and sw_framebuffer.cpp) [AZAHAR]. Each equation is declared once, as an
;;;; integer expression of its inputs, and the functions are made from it:
;;;; the reference's instructions (frag-rules.lisp) hold them, and the PICA host's
;;;; matcher (src/isel/pica.lisp) proves a guest's combination equal to them
;;;; by the same expressions.
;;;;
;;;;   *PICA-TEV-OP-EXPR*     one channel of a TEV stage's operation OP on the
;;;;                          operands A B C (0-255): replace, modulate, add,
;;;;                          add-signed, interpolate, subtract, multiply-add,
;;;;                          add-multiply (dot3, 6 and 7, reads the three
;;;;                          channels: TEV-COMBINE, frag-rules.lisp)
;;;;   *PICA-TEV-SCALE-EXPR*  the result R times SCALE (1, 2, 4), clamped
;;;;   *PICA-BLEND-EXPR*      one channel of the blend: the equation EQ (add,
;;;;                          subtract, reverse subtract, min, max) on the
;;;;                          source S and destination D times their factors
;;;;                          SF and DF, divided by 255, clamped
;;;;   *PICA-BLEND-FACTOR-EXPR* a factor's value from its 4-bit code
;;;;
;;;; The operand modifiers, the sources, the buffer, the comparisons, the
;;;; stencil actions and the logic ops are instructions of frag-rules.lisp.

(in-package :isa.pica)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *pica-tev-op-expr*
    '(if (= op 0) a
         (if (= op 1) (floor (* a b) 255)
             (if (= op 2) (min (+ a b) 255)
                 (if (= op 3) (min (max (- (+ a b) 128) 0) 255)
                     (if (= op 4) (floor (+ (* a c) (* b (- 255 c))) 255)
                         (if (= op 5) (max (- a b) 0)
                             (if (= op 8) (min (floor (+ (* a b) (* 255 c)) 255) 255)
                                 (if (= op 9) (floor (* (min (+ a b) 255) c) 255)
                                     0))))))))
    "one channel of a TEV operation OP (0-15) on the operands A B C, 0-255 [SCARLETNX] (raster.c color_combine,
     alpha_combine); the dot products 6 and 7 are not channel-wise (PICA-TEV-DOT3), the codes 10-15 give 0")
  (defparameter *pica-tev-scale-expr* '(min (* r scale) 255)
    "a stage's result R scaled by SCALE (1, 2 or 4) and clamped [SCARLETNX] (raster.c tev)")
  (defparameter *pica-blend-expr*
    '(min (max (if (= eq 0) (floor (+ (* s sf) (* d df)) 255)
                   (if (= eq 1) (truncate (- (* s sf) (* d df)) 255)
                       (if (= eq 2) (truncate (- (* d df) (* s sf)) 255)
                           (if (= eq 3) (floor (min (* s sf) (* d df)) 255)
                               (if (= eq 4) (floor (max (* s sf) (* d df)) 255) 0)))))
               0)
          255)
    "one channel of the blend: equation EQ (0 add, 1 subtract, 2 reverse subtract, 3 min, 4 max, others 0) of
     the source S times its factor SF and the destination D times DF, all 0-255, divided by 255 toward zero,
     clamped [SCARLETNX] (raster.c blend_equation, pixel_color)")
  (defparameter *pica-blend-factor-expr*
    '(if (= f 0) 0
         (if (= f 1) 255
             (if (= f 2) s
                 (if (= f 3) (- 255 s)
                     (if (= f 4) d
                         (if (= f 5) (- 255 d)
                             (if (= f 6) sa
                                 (if (= f 7) (- 255 sa)
                                     (if (= f 8) da
                                         (if (= f 9) (- 255 da)
                                             (if (= f 10) kc
                                                 (if (= f 11) (- 255 kc)
                                                     (if (= f 12) ka
                                                         (if (= f 13) (- 255 ka)
                                                             (if (= f 14) (if (= alpha 1) 255 (min sa (- 255 da)))
                                                                 s)))))))))))))))
    "a blend factor F (4 bits) of one channel: S and D the channel's source and destination, SA and DA their
     alphas, KC the constant's channel, KA its alpha, ALPHA 1 on the alpha channel; 14 source alpha
     saturate; an unknown code the source [SCARLETNX] (raster.c blend_factor)"))

(defun pica-blend-form (eq sf df s d sa da kc ka alpha)
  "the blend of one channel as an expression of the forms S D SA DA KC KA (the channel's source and
   destination, their alphas, the constant's channel and alpha), the equation EQ and factors SF DF (integers),
   ALPHA 1 on the alpha channel: *PICA-BLEND-EXPR* with *PICA-BLEND-FACTOR-EXPR*'s factors; the matcher
   (src/isel/pica.lisp, PICA-BLEND-MATCH) proves a guest's blend equal to it"
  `(let* ((s ,s) (d ,d) (sa ,sa) (da ,da) (kc ,kc) (ka ,ka) (alpha ,alpha)
          (sf (let ((f ,sf)) ,*pica-blend-factor-expr*))
          (df (let ((f ,df)) ,*pica-blend-factor-expr*))
          (eq ,eq))
     ,*pica-blend-expr*))

(defmacro define-pica-frag-fns ()
  `(progn
     (defun pica-tev-op (op a b c)
       "one channel of TEV operation OP: *PICA-TEV-OP-EXPR*"
       (declare (type u32 op a b c))
       (let ((v ,*pica-tev-op-expr*)) (declare (type s32 v)) (ldb (byte 8 0) v)))
     (defun pica-tev-scale (r scale)
       "*PICA-TEV-SCALE-EXPR*"
       (declare (type u32 r scale))
       ,*pica-tev-scale-expr*)
     (defun pica-blend-channel (eq s d sf df)
       "*PICA-BLEND-EXPR*"
       (declare (type u32 eq s d sf df))
       (let ((v ,*pica-blend-expr*)) (declare (type s32 v)) v))
     (defun pica-blend-factor-channel (f s d sa da kc ka alpha)
       "*PICA-BLEND-FACTOR-EXPR*"
       (declare (type u32 f s d sa da kc ka alpha))
       (let ((v ,*pica-blend-factor-expr*)) (declare (type s32 v)) v))))
(define-pica-frag-fns)
