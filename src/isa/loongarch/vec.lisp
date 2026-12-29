;;;; vec.lisp - how the LoongArch LSX and LASX vector instructions are defined: DEF-LA-VEC and its lane words.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An LSX instruction works on the 128 bits of VR n. Its LASX twin (the
;;;; same name after an X) does the same on each 128-bit half of XR n, apart
;;;; from the few that move elements between the halves. So a family is one
;;;; function of 128-bit operands for each element width, and both
;;;; instructions call it: the one on `vr`, the other on `vr` (the low half)
;;;; and on `xrh` (the high half).
;;;;
;;;; Bits above the written width: an LSX instruction leaves bits 255:128 of
;;;; XR n as they were, a scalar FP one bits 255:64. The architecture calls
;;;; both undefined; [QEMU] keeps, clears or copies them, depending on the
;;;; instruction.
;;;;
;;;; Elements are numbered from the least significant (LANE-LE). The
;;;; meanings are those of [QEMU] target/loongarch/tcg/vec_helper.c and
;;;; insn_trans/trans_vec.c.inc (GPL-2.0-or-later); [LAREF] Vol. 1 covers the
;;;; scalar instructions only. EUEN's enable checks are not here: exec.lisp's
;;;; matter.

(in-package :isa.loongarch)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *la-lane-sets*
    '((:bhwd (".B" 8) (".H" 16) (".W" 32) (".D" 64))
      (:bhwdu (".BU" 8) (".HU" 16) (".WU" 32) (".DU" 64))
      (:bh (".B" 8) (".H" 16))
      (:bhw (".B" 8) (".H" 16) (".W" 32))
      (:b (".B" 8)) (:w (".W" 32)) (:d (".D" 64)) (:v (".V" 128)) (:q (".Q" 128))
      ;; a wide element from narrow ones: the width is the narrow one's
      (:widen (".H.B" 8) (".W.H" 16) (".D.W" 32) (".Q.D" 64))
      (:widenu (".H.BU" 8) (".W.HU" 16) (".D.WU" 32) (".Q.DU" 64))
      (:widenus (".H.BU.B" 8) (".W.HU.H" 16) (".D.WU.W" 32) (".Q.DU.D" 64))
      (:widenuu (".HU.BU" 8) (".WU.HU" 16) (".DU.WU" 32) (".QU.DU" 64))
      (:widen3 (".H.B" 8) (".W.H" 16) (".D.W" 32))
      (:widenuu3 (".HU.BU" 8) (".WU.HU" 16) (".DU.WU" 32))
      ;; a narrow element from a wide one: again the narrow one's width
      (:narrow (".B.H" 8) (".H.W" 16) (".W.D" 32) (".D.Q" 64))
      (:narrowu (".BU.H" 8) (".HU.W" 16) (".WU.D" 32) (".DU.Q" 64))
      (:narrow3 (".B.H" 8) (".H.W" 16) (".W.D" 32))
      (:narrowu3 (".BU.H" 8) (".HU.W" 16) (".WU.D" 32)))
    "((set (suffix element-bits) ...) ...): the element types of the vector families")

  (defun la-lane-set (set)
    (or (rest (assoc set *la-lane-sets*)) (error "no LoongArch element set ~S" set)))

  (defun la-vec-symbol (&rest parts)
    (intern (format nil "~{~A~}" parts) :isa.loongarch))

  (defun la-vec-words (w)
    "what a family's body calls the sizes that follow from its element width W"
    `((w . ,w) (ww . ,(* 2 w)) (n . ,(floor 128 w)) (nn . ,(floor 64 w)) (top . ,(1- w))
      (full . ,(ones w))))

  (defun la-vec-args (params half)
    "the operands of a family's function: the 128-bit HALF (VR or XRH) of the vector registers"
    (loop for p in params
          collect (ecase p
                    (d `(reg ,half vd)) (j `(reg ,half vj)) (k `(reg ,half vk)) (a `(reg ,half va))
                    (rj '(reg gpr rj)) (rk '(reg gpr rk)) (imm 'imm))))

  (defun la-vec-type (p)
    (case p ((d j k a) '(unsigned-byte 128)) (imm '(signed-byte 16)) (t '(unsigned-byte 64)))))

(defmacro def-la-vec (stem set params doc expr &key (lasx t))
  "The family STEM: an LSX instruction for each element type of SET and, with LASX, its twin on each half
   of the 256-bit registers. EXPR is the 128-bit result, of PARAMS: the old destination D, the sources J,
   K and A, the general registers RJ and RK, the immediate IMM. In it W is the element's width, WW twice
   that, N the number of elements, NN of those twice as wide, TOP the number of the element's
   top bit, FULL an element of ones."
  `(progn
     ,@(loop for (suffix w) in (la-lane-set set)
             for name = (la-vec-symbol stem suffix)
             for fn = (la-vec-symbol "LV-" name)
             for text = (format nil "~A (~A)" doc suffix)
             collect `(defsemantics loongarch ,fn ,(loop for p in params collect (list p (la-vec-type p)))
                        ,text
                        ,(sublis (la-vec-words w) expr))
             collect `(defla ,name (:doc ,text)
                        (set-reg vr vd (,fn cpu ,@(la-vec-args params 'vr))))
             when lasx
               collect `(defla ,(la-vec-symbol "X" name) (:doc ,text)
                          (let ((lo (,fn cpu ,@(la-vec-args params 'vr)))
                                (hi (,fn cpu ,@(la-vec-args params 'xrh))))
                            (set-reg vr vd lo)
                            (set-reg xrh vd hi))))))

(defmacro def-la-vec+i (stem set params doc expr)
  "The family STEM and STEMI, whose second source K is an immediate in every element"
  `(progn
     (def-la-vec ,stem ,set ,params ,doc ,expr)
     (def-la-vec ,(la-vec-symbol stem "I") ,set ,(substitute 'imm 'k params)
       ,(format nil "~A, immediate" doc)
       (let ((k (vsplat w (wrap w imm)))) ,expr))))

;;; ---- Words of the bodies --------------------------------------------------

(defmacro la-u (w v i) "element I of V, unsigned" `(lane-le ,w ,v ,i))
(defmacro la-s (w v i) "element I of V, signed" `(sext ,w (lane-le ,w ,v ,i)))

(defmacro la-flip (v) "V with every bit of its 128 inverted" `(logxor ,v ,(ones 128)))
