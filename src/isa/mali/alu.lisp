;;;; alu.lisp - the Mali ALU semantics (Valhall and Bifrost): what the arithmetic, logic, compare, select and conversion instructions compute.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;;   (defmalisem "FADD.f32" (:f32 :f32) (:round :clamp :dest) "fadd; ..."
;;;;     (mali-fres :f32 (mali-mod :clamp) (mali-ftz) (fadd :f32 (mali-rm (mali-mod :round)) ...)))
;;;;
;;;; An instruction is named as Mesa's compiler names it in its IR (bi_opcodes, from Bifrost's ISA.xml and
;;;; Valhall's: [MESABI]); Mesa's IR is the layer both ISAs share, so one semantics serves both, and
;;;; *MALI-ALU-ENCODINGS* says which word of each ISA it is (Valhall's name in Arm's XML, gen/valhall.lisp;
;;;; Bifrost's FMA (*) and ADD (+) instructions, gen/bifrost.lisp). Sources are in Mesa's IR order (LSHIFT_OR
;;;; is A, B, shift on both ISAs, whatever order Valhall's word has them in).
;;;;
;;;; Its value is written in the core's vocabulary (docs/norm.md; the IEEE primitives of docs/float.md on bit
;;;; patterns) and these forms, which the form builder replaces (MALI-SEM-FORM):
;;;;
;;;;   mali-w, mali-fmt   a lane's width (8, 16, 32 or 64) and its float format (:f32 or :f16)
;;;;   (mali-s i)         source i as the instruction reads it: the lane its swizzle names, its modifiers applied
;;;;   (mali-mod :round)  an instruction modifier, a keyword (below); a constant when the word is known
;;;;   (mali-ftz)         the shader's flush-to-zero mode (genxml's "Flush to zero mode": 0 preserve, 1 DX11, 2
;;;;                      always, 3 abrupt; Bifrost's clause header has the same four, bifrost.h's bifrost_ftz)
;;;;
;;;; The modifiers, by Mesa's IR names (compiler.h's bi_instr; va_pack.c packs them on Valhall):
;;;;   :round   :none (nearest even) :rtp :rtn :rtz       :clamp   :none :clamp-0-inf :clamp-m1-1 :clamp-0-1
;;;;   :cmpf    :eq :gt :ge :ne :lt :le                   :result-type   :i1 (1) :f1 (1.0) :m1 (all ones)
;;;;   :saturate  0 or 1    :mux  :int-zero :neg :fp-zero :bit    :not-result 0 or 1
;;;;   :dest    :none, or :h0 / :h1: a 32-bit float result written to a half, rounded once to f16 (Valhall's
;;;;            dest_width_narrow; bi_f32_to_f16_to's "FADD with -0 and force conversion to F16")
;;;;   :ftz     FLUSH's flag
;;;; and the source modifiers, by the source's kind:
;;;;   :f32     :abs :neg; :h0 :h1 (widen: that half read as an f16, made a 32-bit float, exact)
;;;;   :f16     a lane of a v2f16: :abs :neg; :h00 :h10 :h01 :h11 (the swizzle: lane 0's half, then lane 1's)
;;;;   :i32 :s32 :u32   :not; :h0 :h1 :b0 :b1 :b2 :b3 (widen: that part, extended by the type's sign)
;;;;   :i16 :s16 :u16   a lane of a v2i16: :not; :h00 :h10 :h01 :h11
;;;;   :sh      a shift amount: :b0 (Mesa's bi_byte(s, 0), the default) to :b3
;;;; A modifier the source's kind does not take is refused, naming it and the ones it takes.
;;;;
;;;; Arm documents none of this. The facts are Mesa's ([MESABI], MIT): its compiler (bifrost_compile.c's
;;;; bi_emit_alu, bi_lower_opt_instruction_helper in bi_opt_mod_props.c, valhall/va_lower_isel.c) writes each
;;;; NIR operation ([MESAFD]'s nir_opcodes.py) as these instructions, so an instruction's value on those
;;;; operands is the NIR operation's, and the fourth argument of DEFMALISEM names it. The judge is NIR's
;;;; constant folding (tests/isa/alujudge.lisp, REGEN mode). What Mesa's code does not settle is marked
;;;; *unverified* where it is written: which NaN a NaN result is, the flush of a denormal (inputs and outputs
;;;; as NIR folds them under the mode; the order of the flush and the clamp; abrupt), a float converted out of
;;;; an integer's range (poison to NIR: (undefined w)).
;;;;
;;;;   (find-mali-sem "FADD.f32")    the semantics (a MALI-SEM), or nil       (mali-sem-list)  every one
;;;;   (mali-sem-form sem &key srcs mods ins-mods ftz)   its value form: SRCS the sources' forms (32-bit
;;;;                                 registers), MODS each source's modifier list, INS-MODS a plist of the
;;;;                                 instruction's modifiers, FTZ the mode's form; a v2 instruction's two lanes
;;;;   (mali-alu-encoding "FADD.f32")   (:va "FADD.f32" :bi ("*FADD.f32" "+FADD.f32"))
;;;;   (mali-alu-on-model "FADD.f32")   the model's instruction names for it (nil: none on this architecture)
;;;;   (mali-alu-check)              the encodings' names and modifier fields against the model's tables: the
;;;;                                 problems, nil when none

(in-package :isa.mali)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defstruct (mali-sem (:conc-name msem-)) name lanes srcs mods fact body)
  (defvar *mali-sems* (make-hash-table :test 'equal) "name -> MALI-SEM")
  (defvar *mali-sem-order* nil "the names, the last defined first")

  (defparameter *mali-src-mods*
    '((:f32 :abs :neg :h0 :h1) (:f16 :abs :neg :h00 :h10 :h01 :h11)
      (:i32 :not :h0 :h1 :b0 :b1 :b2 :b3) (:s32 :not :h0 :h1 :b0 :b1 :b2 :b3) (:u32 :not :h0 :h1 :b0 :b1 :b2 :b3)
      (:i16 :not :h00 :h10 :h01 :h11) (:s16 :not :h00 :h10 :h01 :h11) (:u16 :not :h00 :h10 :h01 :h11)
      (:byte :b0 :b1 :b2 :b3) (:half :h0 :h1)
      (:bytes :b00 :b10 :b20 :b30 :b01 :b11 :b21 :b31 :b02 :b12 :b22 :b32 :b03 :b13 :b23 :b33)
      (:i64 :not) (:i8 :not :b0 :b1 :b2 :b3 :b0123 :b0000 :b1111 :b2222 :b3333
                                      :b0011 :b2233 :b1032 :b3210 :b0101 :b2323 :b2301)
      (:sh16 :b0 :b1 :b2 :b3 :b00 :b11 :b22 :b33 :b01 :b23 :b02)
      (:sh8 :b0 :b1 :b2 :b3 :b0123 :b0000 :b1111 :b2222 :b3333
            :b0011 :b2233 :b1032 :b3210 :b0101 :b2323 :b2301)
      (:sh :b0 :b1 :b2 :b3))
    "each source kind and the modifiers it takes")

  (defparameter *mali-ins-mods*
    '((:round :none :rtp :rtn :rtz) (:clamp :none :clamp-0-inf :clamp-m1-1 :clamp-0-1)
      (:cmpf :eq :gt :ge :ne :lt :le) (:result-type :i1 :f1 :m1) (:saturate 0 1)
      (:mux :int-zero :neg :fp-zero :bit) (:not-result 0 1) (:dest :none :h0 :h1) (:ftz 0 1))
    "each instruction modifier and its values, the default first")

  (defun register-mali-sem (name srcs mods fact body)
    (dolist (k srcs)
      (unless (assoc k *mali-src-mods*)
        (error "defmalisem ~A: source kind ~S (the kinds: ~{~(~S~)~^ ~})" name k (mapcar #'first *mali-src-mods*))))
    (dolist (m mods)
      (unless (assoc m *mali-ins-mods*)
        (error "defmalisem ~A: modifier ~S (the modifiers: ~{~(~S~)~^ ~})" name m (mapcar #'first *mali-ins-mods*))))
    (let ((lanes (cond ((member :i8 srcs) 4)
                       ((some (lambda (k) (member k '(:bytes :f16 :i16 :s16 :u16))) srcs) 2)
                       (t 1))))
      (unless (gethash name *mali-sems*) (push name *mali-sem-order*))
      (setf (gethash name *mali-sems*)
            (make-mali-sem :name name :lanes lanes :srcs srcs :mods mods :fact fact :body body))
      name))

  (defun find-mali-sem (name) (gethash name *mali-sems*))
  (defun mali-sem-list () (mapcar #'find-mali-sem (reverse *mali-sem-order*)))

  (defun mali-src-form (sem kind mods x lane)
    "the form of source X (a 32-bit register) of kind KIND under MODS, as LANE of the instruction reads it"
    (let ((allowed (cdr (assoc kind *mali-src-mods*))))
      (dolist (m mods)
        (unless (member m allowed)
          (error "~A: a source of kind ~(~S~) takes ~{~(~S~)~^, ~}; it was given ~(~S~)" (msem-name sem) kind allowed m)))
      (flet ((part () (find-if (lambda (m) (member m '(:h0 :h1 :b0 :b1 :b2 :b3 :h00 :h10 :h01 :h11))) mods)))
        (let ((v (ecase kind
                   (:f32 (case (part)
                           (:h0 `(fcvt :f32 :f16 :rne (ldb (byte 16 0) ,x)))
                           (:h1 `(fcvt :f32 :f16 :rne (ldb (byte 16 16) ,x)))
                           (t x)))
                   ((:f16 :i16 :s16 :u16)
                    ;; hNM: lane 0 reads half N, lane 1 half M; h01, the default, each lane its own
                    (let* ((s (string (or (part) :h01))) (half (digit-char-p (char s (1+ lane)))))
                      `(ldb (byte 16 ,(* 16 half)) ,x)))
                   ((:i32 :s32 :u32)
                    (let ((p (part)) (signed (eq kind :s32)))
                      (if (null p)
                          x
                          (let* ((half (member p '(:h0 :h1)))
                                 (w (if half 16 8))
                                 (pos (* w (position p (if half '(:h0 :h1) '(:b0 :b1 :b2 :b3))))))
                            (if signed `(wrap 32 (sext ,w (ldb (byte ,w ,pos) ,x))) `(ldb (byte ,w ,pos) ,x))))))
                   (:byte `(ldb (byte 8 ,(* 8 (or (position (part) '(:b0 :b1 :b2 :b3)) 0))) ,x))
                   (:half `(ldb (byte 16 ,(if (eq (part) :h1) 16 0)) ,x))
                   (:i64 x)
                   ((:bytes :i8 :sh8 :sh16)
                    ;; [MESAPAN] lanes_int_m, shift_bitwise_i16_lanes_m.
                    ;; [MESABI] swz0 defaults to b01 for byte pairs.
                    (let* ((swz (or (find-if (lambda (m) (not (eq m :not))) mods)
                                    (case kind (:bytes (if (bi-model-p) :b01 :b02))
                                          (:sh16 :b02) (t :b0123))))
                           (digits (string swz))
                           (index (digit-char-p (char digits (if (= (length digits) 2) 1 (1+ lane))))))
                      `(ldb (byte 8 ,(* 8 index)) ,x)))
                   (:sh `(ldb (byte 8 ,(* 8 (or (position (part) '(:b0 :b1 :b2 :b3)) 0))) ,x))))
              (w (case kind (:i64 64) (:i8 8) ((:f16 :i16 :s16 :u16) 16) (t 32))))
          ;; abs before neg (bi_index's order: the absolute value, then its negation); not on the bits
          (when (member :abs mods) (setq v `(logand ,v ,(1- (ash 1 (1- w))))))
          (when (member :neg mods) (setq v `(logxor ,v ,(ash 1 (1- w)))))
          (when (member :not mods) (setq v `(wrap ,w (lognot ,v))))
          v))))

  (defun mali-subst (body alist)
    (labels ((walk (x)
               (cond ((atom x) (let ((c (assoc x alist))) (if c (cdr c) x)))
                     ((assoc x alist :test #'equal) (cdr (assoc x alist :test #'equal)))
                     (t (cons (walk (car x)) (walk (cdr x)))))))
      (walk body)))

  (defun mali-sem-form (sem &key (srcs '(s0 s1 s2 s3)) mods ins-mods (ftz 0))
    "SEM's value as a form over SRCS (words or joined i64 pairs), lane 0 in the low bits"
    (dolist (k (loop for (k nil) on ins-mods by #'cddr collect k))
      (unless (member k (msem-mods sem))
        (error "~A takes the modifiers ~{~(~S~)~^ ~}, not ~(~S~)" (msem-name sem) (msem-mods sem) k)))
    (unless (<= (length srcs) 4) (error "mali-sem-form: four sources at most"))
    (flet ((lane-form (lane w)
             (mali-subst
              (msem-body sem)
              (append (list (cons 'mali-w w) (cons 'mali-fmt (if (= w 32) :f32 :f16)) (cons '(mali-ftz) ftz))
                      (loop for k in (msem-srcs sem) for i from 0
                            collect (cons `(mali-s ,i) (mali-src-form sem k (nth i mods) (nth i srcs) lane)))
                      (loop for (m . vals) in *mali-ins-mods*
                            collect (cons `(mali-mod ,m)
                                          (let ((v (getf ins-mods m (first vals))))
                                            (unless (member v vals)
                                              (error "~A: ~(~S~) is one of ~{~(~S~)~^ ~}, not ~(~S~)" (msem-name sem) m vals v))
                                            v)))))))
      (ecase (msem-lanes sem)
        (1 (lane-form 0 (if (member :i64 (msem-srcs sem)) 64 32)))
        (2 `(logior ,(lane-form 0 16) (ash ,(lane-form 1 16) 16)))
        (4 `(logior ,(lane-form 0 8) (ash ,(lane-form 1 8) 8)
                    (ash ,(lane-form 2 8) 16) (ash ,(lane-form 3 8) 24)))))))

(defparameter *mali-bit-encodings* nil)

(defmacro mali-bit-sem (name type shift logic &optional bi)
  "A shift, a Boolean operation or both. BI lists the Bifrost words."
  (let* ((amount (case type (:i8 :sh8) (:i16 :sh16) (t :sh)))
         (unary (eq logic 'lognot))
         (reserved (and (eq shift :ar) (null logic)))
         (middle (or reserved (and logic (not unary))))
         (args (append (list type) (when middle (list type)) (when shift (list amount))))
         (row (append (list name name bi) (when (and bi reserved) '(:bi-lacks (:not-result))))))
    `(progn
       (push ',row *mali-bit-encodings*)
       (defmalisem ,name ,args ,(unless unary '(:not-result)) "[MESAPAN] shift and logic"
         ,(if unary '(wrap mali-w (lognot (mali-s 0)))
              `(mali-shift-logic mali-w ,(or shift :l) ,(or logic 'logior) (mali-s 0)
                 ,(if logic '(mali-s 1) 0)
                 ,(if shift (if middle '(mali-s 2) '(mali-s 1)) 0)
                 (mali-mod :not-result)))))))

;; Evaluated shader operations have explicit operands and may change state.
(defvar *mali-shader-ops* (make-hash-table :test 'equal))

(defmacro defmalisem (name srcs mods &body forms)
  "Define an ALU value with source kinds, modifiers and a reference,
   a :bits family member, or a :shader operation with its argument list."
  (case srcs
    (:shader
     (unless (and (consp mods) forms) (error "defmalisem ~A: missing state or body" name))
     `(setf (gethash ,name *mali-shader-ops*)
            (lambda ,mods (declare (ignorable ,(first mods))) ,@forms)))
    (:bits `(mali-bit-sem ,name ,mods ,@forms))
    (t
     (unless (= (length forms) 2) (error "defmalisem ~A: expected a reference and one value" name))
     `(eval-when (:compile-toplevel :load-toplevel :execute)
        (register-mali-sem ,name ',srcs ',mods ,(first forms) ',(second forms))))))

;;; ---- floats: the flush, the clamp, the rounding modes ----------------------------------------------------
;;; The mode is the shader's (pan_compiler.c: ftz_fp16, ftz_fp32 from the float controls; panvk_vX_shader.c's
;;; shader_ftz_mode: both flushed is ALWAYS, 32-bit alone DX11, none PRESERVE_SUBNORMALS; Valhall has no "flush
;;; FP16, preserve FP32"). *unverified*: what a mode flushes is written as NIR folds under it, an operand read
;;; as a zero of its sign and a result written as one; abrupt (3), which Mesa never sets, is (undefined w).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mali-flush-of (fmt mode)
    "whether the mode MODE (a number) flushes FMT's denormals: 1, 0, or :abrupt"
    (ecase mode (0 0) (1 (if (eq fmt :f32) 1 0)) (2 1) (3 :abrupt))))

(defmacro mali-flushes (fmt ftz)
  "a form: 1 when the mode FTZ flushes FMT's denormals, 0 when not, (undefined 1) for abrupt"
  (flet ((f (m) (let ((v (mali-flush-of fmt m))) (if (eq v :abrupt) '(undefined 1) v))))
    (if (integerp ftz) (f ftz) `(case ,ftz (0 0) (1 ,(f 1)) (2 1) (t (undefined 1))))))

(defmacro mali-fin (fmt ftz x)
  "the float operand X as a float instruction reads it under the mode FTZ"
  (let ((v (gensym "V")))
    (if (and (integerp ftz) (eql (mali-flush-of fmt ftz) 0))
        x
        `(let ((,v ,x)) (if (= (mali-flushes ,fmt ,ftz) 1) (fdaz ,fmt ,v) ,v)))))

;; NIR's fmin and fmax (the C library's: a NaN gives the other operand; -0 below +0), and what Valhall's FMIN
;; and FMAX do with the sem modifier Mesa leaves at 0, nan_suppress (Mesa's Valhall ISA.xml has no sem)
(defmacro mali-fmin (fmt a b)
  (let ((x (gensym "X")) (y (gensym "Y")))
    `(let ((,x ,a) (,y ,b)) (cond ((fnan-p ,fmt ,x) ,y) ((fnan-p ,fmt ,y) ,x) (t (fmin ,fmt ,x ,y))))))
(defmacro mali-fmax (fmt a b)
  (let ((x (gensym "X")) (y (gensym "Y")))
    `(let ((,x ,a) (,y ,b)) (cond ((fnan-p ,fmt ,x) ,y) ((fnan-p ,fmt ,y) ,x) (t (fmax ,fmt ,x ,y))))))

(defmacro mali-clamp (fmt clamp x)
  "X under the clamp modifier: NIR's fsat (fmin(fmax(x, 0), 1)), fsat_signed (-1, 1) and fclamp_pos (fmax(x,
   0)), which Mesa writes as it (bi_emit_alu); a NaN gives the bound below"
  (let ((one (ecase fmt (:f32 #x3F800000) (:f16 #x3C00))) (mone (ecase fmt (:f32 #xBF800000) (:f16 #xBC00))))
    (ecase clamp
      (:none x)
      (:clamp-0-inf `(mali-fmax ,fmt ,x 0))
      (:clamp-0-1 `(mali-fmin ,fmt (mali-fmax ,fmt ,x 0) ,one))
      (:clamp-m1-1 `(mali-fmin ,fmt (mali-fmax ,fmt ,x ,mone) ,one)))))

(defmacro mali-fres (fmt clamp ftz x)
  "the float result X written: flushed under the mode, then clamped (*unverified*: the order; a denormal flushed
   and clamped is a zero either way, the clamp's bounds being no denormals)"
  (let ((r (gensym "R")))
    `(let ((,r ,x))
       (mali-clamp ,fmt ,clamp (if (= (mali-flushes ,fmt ,ftz) 1) (fftz ,fmt ,r) ,r)))))

(defmacro mali-rm (round)
  "the core's rounding mode code (docs/float.md: 0 rne, 2 rtz, 3 rup, 4 rdn) of Mesa's round modifier (BI_ROUND_NONE is nearest even)"
  (ecase round (:none 0) (:rtz 2) (:rtp 3) (:rtn 4)))

;; a compare's 1 or 0 as the result type writes it: i1 the integer 1, f1 the float 1.0 of the width, m1 every
;; bit (NIR's *_pan compares: "? -1 : 0", bi_emit_alu's BI_RESULT_TYPE_M1)
(defmacro mali-cmp-result (rtype w bit)
  (ecase rtype
    (:i1 bit)
    (:f1 `(* ,bit ,(ecase w (32 #x3F800000) (16 #x3C00))))
    (:m1 `(* ,bit ,(1- (ash 1 w))))))

(defmacro mali-cmpf (cmpf lt eq ordered)
  "the condition CMPF on X < Y, X = Y and \"neither is a NaN\", each 0 or 1: with a NaN only ne holds (NIR's
   flt, fge, feq, fneu; gt and le read the same way)"
  (ecase cmpf
    (:eq eq)
    (:ne `(logxor 1 ,eq))
    (:lt lt)
    (:le `(logior ,lt ,eq))
    (:gt `(logand ,ordered (logxor 1 (logior ,lt ,eq))))
    (:ge `(logand ,ordered (logxor 1 ,lt)))))

;;; ---- floats ----------------------------------------------------------------------------------------------

(defmalisem "FADD.f32" (:f32 :f32) (:round :clamp :dest)
    "fadd; fneg, fabs, fsat, fsat_signed, fclamp_pos as FADD.f32 x, -0 (bi_lower_opt_instruction_helper); f2f16 with a half destination (bi_f32_to_f16_to)"
  ;; to a half: the sum rounded once to f16. Two f32 widened to f64 sum exactly into 53 bits or round there,
  ;; and rounding f64 then f16 is the single rounding ([FIGUEROA95]: 53 >= 2 * 11 + 2)
  (let ((x (mali-fin :f32 (mali-ftz) (mali-s 0))) (y (mali-fin :f32 (mali-ftz) (mali-s 1))))
    (mali-fadd-dest (mali-mod :dest) (mali-mod :round) (mali-mod :clamp) (mali-ftz) x y)))

(defmacro mali-fadd-dest (dest round clamp ftz x y)
  (if (eq dest :none)
      `(mali-fres :f32 ,clamp ,ftz (fadd :f32 (mali-rm ,round) ,x ,y))
      `(mali-fres :f16 ,clamp ,ftz
                  (fcvt :f16 :f64 (mali-rm ,round)
                        (fadd :f64 :rne (fcvt :f64 :f32 :rne ,x) (fcvt :f64 :f32 :rne ,y))))))

(defmalisem "FADD.v2f16" (:f16 :f16) (:round :clamp) "fadd at 16 bits; fneg, fabs, fsat ... as FADD.v2f16 x, -0"
  (mali-fres :f16 (mali-mod :clamp) (mali-ftz)
             (fadd :f16 (mali-rm (mali-mod :round)) (mali-fin :f16 (mali-ftz) (mali-s 0)) (mali-fin :f16 (mali-ftz) (mali-s 1)))))

;; fused: NIR's ffma is one rounding, and bi_emit_alu writes it as FMA; fmul as FMA x, y, -0 (the product, its
;; sign kept: +0 + -0 is +0, -0 + -0 is -0)
(defmalisem "FMA.f32" (:f32 :f32 :f32) (:round :clamp) "ffma; fmul as FMA.f32 x, y, -0"
  (mali-fres :f32 (mali-mod :clamp) (mali-ftz)
             (ffma :f32 (mali-rm (mali-mod :round)) (mali-fin :f32 (mali-ftz) (mali-s 0)) (mali-fin :f32 (mali-ftz) (mali-s 1))
                   (mali-fin :f32 (mali-ftz) (mali-s 2)))))
(defmalisem "FMA.v2f16" (:f16 :f16 :f16) (:round :clamp) "ffma and fmul at 16 bits"
  (mali-fres :f16 (mali-mod :clamp) (mali-ftz)
             (ffma :f16 (mali-rm (mali-mod :round)) (mali-fin :f16 (mali-ftz) (mali-s 0)) (mali-fin :f16 (mali-ftz) (mali-s 1))
                   (mali-fin :f16 (mali-ftz) (mali-s 2)))))

(defmalisem "FMIN.f32" (:f32 :f32) (:clamp) "fmin"
  (mali-fres :f32 (mali-mod :clamp) (mali-ftz) (mali-fmin :f32 (mali-fin :f32 (mali-ftz) (mali-s 0)) (mali-fin :f32 (mali-ftz) (mali-s 1)))))
(defmalisem "FMIN.v2f16" (:f16 :f16) (:clamp) "fmin at 16 bits"
  (mali-fres :f16 (mali-mod :clamp) (mali-ftz) (mali-fmin :f16 (mali-fin :f16 (mali-ftz) (mali-s 0)) (mali-fin :f16 (mali-ftz) (mali-s 1)))))
(defmalisem "FMAX.f32" (:f32 :f32) (:clamp) "fmax"
  (mali-fres :f32 (mali-mod :clamp) (mali-ftz) (mali-fmax :f32 (mali-fin :f32 (mali-ftz) (mali-s 0)) (mali-fin :f32 (mali-ftz) (mali-s 1)))))
(defmalisem "FMAX.v2f16" (:f16 :f16) (:clamp) "fmax at 16 bits"
  (mali-fres :f16 (mali-mod :clamp) (mali-ftz) (mali-fmax :f16 (mali-fin :f16 (mali-ftz) (mali-s 0)) (mali-fin :f16 (mali-ftz) (mali-s 1)))))

;; FCMP (Bifrost) and FCMP_OR (Valhall: va_lower_isel writes every FCMP as FCMP_OR with a zero third source).
;; *unverified*: the third source ORed as a boolean (Mesa writes only zero)
(defmalisem "FCMP.f32" (:f32 :f32) (:cmpf :result-type) "feq_pan, fneu_pan, flt_pan, fge_pan (result type m1)"
  (let ((x (mali-fin :f32 (mali-ftz) (mali-s 0))) (y (mali-fin :f32 (mali-ftz) (mali-s 1))))
    (mali-cmp-result (mali-mod :result-type) 32
                     (mali-cmpf (mali-mod :cmpf) (flt :f32 x y) (feq :f32 x y) (logxor 1 (funord :f32 x y))))))
(defmalisem "FCMP.v2f16" (:f16 :f16) (:cmpf :result-type) "the compares at 16 bits"
  (let ((x (mali-fin :f16 (mali-ftz) (mali-s 0))) (y (mali-fin :f16 (mali-ftz) (mali-s 1))))
    (mali-cmp-result (mali-mod :result-type) 16
                     (mali-cmpf (mali-mod :cmpf) (flt :f16 x y) (feq :f16 x y) (logxor 1 (funord :f16 x y))))))
(defmalisem "FCMP_OR.f32" (:f32 :f32 :i32) (:cmpf :result-type) "the compares on Valhall (va_lower_isel)"
  (let ((x (mali-fin :f32 (mali-ftz) (mali-s 0))) (y (mali-fin :f32 (mali-ftz) (mali-s 1))))
    (mali-cmp-result (mali-mod :result-type) 32
                     (logior (mali-cmpf (mali-mod :cmpf) (flt :f32 x y) (feq :f32 x y) (logxor 1 (funord :f32 x y)))
                             (b2i (/= (mali-s 2) 0))))))
(defmalisem "FCMP_OR.v2f16" (:f16 :f16 :i16) (:cmpf :result-type) "the compares at 16 bits on Valhall"
  (let ((x (mali-fin :f16 (mali-ftz) (mali-s 0))) (y (mali-fin :f16 (mali-ftz) (mali-s 1))))
    (mali-cmp-result (mali-mod :result-type) 16
                     (logior (mali-cmpf (mali-mod :cmpf) (flt :f16 x y) (feq :f16 x y) (logxor 1 (funord :f16 x y)))
                             (b2i (/= (mali-s 2) 0))))))

;; round to an integral value in the modifier's mode (bi_nir_round: fround_even none, ftrunc rtz, fceil rtp,
;; ffloor rtn). "On v11+, FROUND does not flush subnormals to zero even when configured in the shader program
;; header" (bi_emit_alu, which writes a FLUSH before it there): from v11 the operand is read as it is
(defmalisem "FROUND.f32" (:f32) (:round) "fround_even, ftrunc, fceil, ffloor"
  (mali-fres :f32 :none (mali-ftz)
             (fround-int :f32 (mali-rm (mali-mod :round))
                         (mali-fround-in :f32 (mali-ftz) (mali-s 0)))))
(defmalisem "FROUND.v2f16" (:f16) (:round) "the roundings at 16 bits (before v11)"
  (mali-fres :f16 :none (mali-ftz) (fround-int :f16 (mali-rm (mali-mod :round)) (mali-fround-in :f16 (mali-ftz) (mali-s 0)))))

(defmacro mali-fround-in (fmt ftz x)
  (if (>= (mali-arch) 11) x `(mali-fin ,fmt ,ftz ,x)))

;; FLUSH with ftz (bi_flush_to: fquantize2f16 on Valhall, and FROUND's operand from v11 under a flushing
;; mode): a denormal becomes a zero of its sign, whatever the mode. *unverified*: its nan_mode (Mesa's 0)
(defmalisem "FLUSH.f32" (:f32) (:ftz) "the flush before FROUND from v11 (bi_emit_alu)"
  (if (= (mali-mod :ftz) 1) (fdaz :f32 (mali-s 0)) (mali-s 0)))

;;; ---- integers --------------------------------------------------------------------------------------------
;;; IADD.s32 and IADD.u32 (ISUB too) differ under saturate alone: the signed or the unsigned range
;;; (bi_emit_alu: iadd and isub as .s32, iadd_sat/isub_sat as .s32 saturated, uadd_sat/usub_sat as .u32).

(defmacro mali-int-arith (w signed sat op a b)
  (if signed
      `(if (= ,sat 1) (wrap ,w (sats ,w (,op (sext ,w ,a) (sext ,w ,b)))) (wrap ,w (,op ,a ,b)))
      `(if (= ,sat 1) (satu ,w (,op ,a ,b)) (wrap ,w (,op ,a ,b)))))

(defmalisem "IADD.s32" (:s32 :s32) (:saturate) "iadd; iadd_sat saturated"
  (mali-int-arith 32 t (mali-mod :saturate) + (mali-s 0) (mali-s 1)))
(defmalisem "IADD.u32" (:u32 :u32) (:saturate) "uadd_sat saturated"
  (mali-int-arith 32 nil (mali-mod :saturate) + (mali-s 0) (mali-s 1)))
(defmalisem "IADD.v2s16" (:s16 :s16) (:saturate) "iadd and iadd_sat at 16 bits"
  (mali-int-arith 16 t (mali-mod :saturate) + (mali-s 0) (mali-s 1)))
(defmalisem "IADD.v2u16" (:u16 :u16) (:saturate) "uadd_sat at 16 bits"
  (mali-int-arith 16 nil (mali-mod :saturate) + (mali-s 0) (mali-s 1)))
(defmalisem "ISUB.s32" (:s32 :s32) (:saturate) "isub; isub_sat saturated; ineg as ISUB.s32 0, x"
  (mali-int-arith 32 t (mali-mod :saturate) - (mali-s 0) (mali-s 1)))
(defmalisem "ISUB.u32" (:u32 :u32) (:saturate) "usub_sat saturated"
  (mali-int-arith 32 nil (mali-mod :saturate) - (mali-s 0) (mali-s 1)))
(defmalisem "ISUB.v2s16" (:s16 :s16) (:saturate) "isub, isub_sat, ineg at 16 bits"
  (mali-int-arith 16 t (mali-mod :saturate) - (mali-s 0) (mali-s 1)))
(defmalisem "ISUB.v2u16" (:u16 :u16) (:saturate) "usub_sat at 16 bits"
  (mali-int-arith 16 nil (mali-mod :saturate) - (mali-s 0) (mali-s 1)))
;; the product's low bits (Valhall's word is Arm's IMUL.u32, its datatype u32 with saturate clear)
(defmalisem "IADD.v4s8" (:i8 :i8) (:saturate) "[MESAPAN] IADD with optional saturation"
  (mali-int-arith 8 t (mali-mod :saturate) + (mali-s 0) (mali-s 1)))
(defmalisem "IADD.v4u8" (:i8 :i8) (:saturate) "[MESAPAN] IADD with optional saturation"
  (mali-int-arith 8 nil (mali-mod :saturate) + (mali-s 0) (mali-s 1)))
(defmalisem "ISUB.v4s8" (:i8 :i8) (:saturate) "[MESAPAN] ISUB with optional saturation"
  (mali-int-arith 8 t (mali-mod :saturate) - (mali-s 0) (mali-s 1)))
(defmalisem "ISUB.v4u8" (:i8 :i8) (:saturate) "[MESAPAN] ISUB with optional saturation"
  (mali-int-arith 8 nil (mali-mod :saturate) - (mali-s 0) (mali-s 1)))
(defmalisem "IMUL.v4s8" (:i8 :i8) (:saturate) "[MESAPAN] IMUL with optional saturation"
  (mali-int-arith 8 t (mali-mod :saturate) * (mali-s 0) (mali-s 1)))
(defmalisem "IMUL.v4u8" (:i8 :i8) (:saturate) "[MESAPAN] IMUL with optional saturation"
  (mali-int-arith 8 nil (mali-mod :saturate) * (mali-s 0) (mali-s 1)))
(defmalisem "IMUL.v2s16" (:s16 :s16) (:saturate) "[MESAPAN] IMUL with optional saturation"
  (mali-int-arith 16 t (mali-mod :saturate) * (mali-s 0) (mali-s 1)))
(defmalisem "IMUL.v2u16" (:u16 :u16) (:saturate) "[MESAPAN] IMUL with optional saturation"
  (mali-int-arith 16 nil (mali-mod :saturate) * (mali-s 0) (mali-s 1)))
(defmalisem "IMUL.s32" (:s32 :s32) (:saturate) "[MESAPAN] IMUL with optional saturation"
  (mali-int-arith 32 t (mali-mod :saturate) * (mali-s 0) (mali-s 1)))
(defmalisem "IMUL.u32" (:u32 :u32) (:saturate) "[MESAPAN] IMUL with optional saturation"
  (mali-int-arith 32 nil (mali-mod :saturate) * (mali-s 0) (mali-s 1)))
(defmalisem "IMUL.v4i8" (:i8 :i8) () "imul at 8 bits" (wrap 8 (* (mali-s 0) (mali-s 1))))
(defmalisem "IABS.v4s8" (:i8) () "iabs at 8 bits" (wrap 8 (abs (sext 8 (mali-s 0)))))

(defmalisem "IMUL.i32" (:i32 :i32) () "imul" (wrap 32 (* (mali-s 0) (mali-s 1))))
(defmalisem "IMUL.v2i16" (:i16 :i16) () "imul at 16 bits" (wrap 16 (* (mali-s 0) (mali-s 1))))
;; the magnitude, wrapped: the most negative value is itself (NIR's iabs)
(defmalisem "IABS.s32" (:s32) () "iabs" (wrap 32 (abs (sext 32 (mali-s 0)))))
(defmalisem "IABS.v2s16" (:s16) () "iabs at 16 bits" (wrap 16 (abs (sext 16 (mali-s 0)))))
;; [MESABI] bi_emit_alu: ihadd/uhadd round down, irhadd/urhadd up.
(defmacro mali-hadd (w signed round a b)
  (let ((bias (ecase round ((:none :rtn) 0) (:rtp 1))))
    `(wrap ,w (ash (+ ,(if signed `(sext ,w ,a) a)
                      ,(if signed `(sext ,w ,b) b) ,bias) -1))))

(defmalisem "HADD.s32" (:s32 :s32) (:round) "halving add"
  (mali-hadd 32 t (mali-mod :round) (mali-s 0) (mali-s 1)))
(defmalisem "HADD.u32" (:u32 :u32) (:round) "halving add"
  (mali-hadd 32 nil (mali-mod :round) (mali-s 0) (mali-s 1)))
(defmalisem "HADD.v2s16" (:s16 :s16) (:round) "halving add"
  (mali-hadd 16 t (mali-mod :round) (mali-s 0) (mali-s 1)))
(defmalisem "HADD.v2u16" (:u16 :u16) (:round) "halving add"
  (mali-hadd 16 nil (mali-mod :round) (mali-s 0) (mali-s 1)))
(defmalisem "HADD.v4s8" (:i8 :i8) (:round) "halving add"
  (mali-hadd 8 t (mali-mod :round) (mali-s 0) (mali-s 1)))
(defmalisem "HADD.v4u8" (:i8 :i8) (:round) "halving add"
  (mali-hadd 8 nil (mali-mod :round) (mali-s 0) (mali-s 1)))

;; [MESABI] bi_emit_alu: saturate only after the four products and the add.
(defmacro mali-dot-add (signed sat a b c)
  (flet ((element (x pos)
           (let ((v `(ldb (byte 8 ,pos) ,x))) (if signed `(sext 8 ,v) v))))
    `(let ((sum (+ ,(if signed `(sext 32 ,c) c)
                   ,@(loop for pos in '(0 8 16 24)
                           collect `(* ,(element a pos) ,(element b pos))))))
       (wrap 32 ,(if (= sat 1) `(,(if signed 'sats 'satu) 32 sum) 'sum)))))

(defmalisem "IDPADD.v4s8" (:i32 :i32 :s32) (:saturate) "sdot_4x8_iadd"
  (mali-dot-add t (mali-mod :saturate) (mali-s 0) (mali-s 1) (mali-s 2)))
(defmalisem "IDPADD.v4u8" (:i32 :i32 :u32) (:saturate) "udot_4x8_uadd"
  (mali-dot-add nil (mali-mod :saturate) (mali-s 0) (mali-s 1) (mali-s 2)))

;; [MESABI] bi_emit_alu uses CLZ with mask clear for nir_op_uclz.
(defmalisem "CLZ.u32" (:u32) () "uclz, mask clear" (clz 32 (mali-s 0)))
(defmalisem "CLZ.v2u16" (:u16) () "uclz, mask clear" (clz 16 (mali-s 0)))
(defmalisem "CLZ.v4u8" (:i8) () "uclz, mask clear" (clz 8 (mali-s 0)))
(defmalisem "BITREV.i32" (:i32) () "bitfield_reverse" (bitrev 32 (mali-s 0)))
(defmalisem "POPCOUNT.i32" (:i32) () "bit_count" (popcnt 32 (mali-s 0)))

;; [MESABI] MKVEC takes one element from each source, SWZ from one.
(defmalisem "MKVEC.v2i16" (:half :half) () "two selected halves"
  (logior (mali-s 0) (ash (mali-s 1) 16)))
(defmalisem "MKVEC.v4i8" (:byte :byte :byte :byte) () "four selected bytes"
  (logior (mali-s 0) (ash (mali-s 1) 8) (ash (mali-s 2) 16) (ash (mali-s 3) 24)))
(defmalisem "SWZ.v2i16" (:i16) () "half permutation" (mali-s 0))
(defmalisem "SWZ.v4i8" (:i8) () "byte permutation" (mali-s 0))

;; [MESAPAN] imm1w is the full immediate word, in the last source slot.
(defmalisem "MOV_IMM.i32" (:i32) () "[MESAPAN] MOV immediate" (mali-s 0))
(defmalisem "IADD_IMM.i32" (:i32 :i32) () "[MESAPAN] IADD immediate" (wrap 32 (+ (mali-s 0) (mali-s 1))))
(defmalisem "AND_IMM.i32" (:i32 :i32) () "[MESAPAN] AND immediate" (logand (mali-s 0) (mali-s 1)))
(defmalisem "OR_IMM.i32" (:i32 :i32) () "[MESAPAN] OR immediate" (logior (mali-s 0) (mali-s 1)))
(defmalisem "XOR_IMM.i32" (:i32 :i32) () "[MESAPAN] XOR immediate" (logxor (mali-s 0) (mali-s 1)))
(defmalisem "MOV_IMM.v2i16" (:i16) () "[MESAPAN] MOV immediate" (mali-s 0))
(defmalisem "IADD_IMM.v2i16" (:i16 :i16) () "[MESAPAN] IADD immediate" (wrap 16 (+ (mali-s 0) (mali-s 1))))
(defmalisem "MOV_IMM.v4i8" (:i8) () "[MESAPAN] MOV immediate" (mali-s 0))
(defmalisem "IADD_IMM.v4i8" (:i8 :i8) () "[MESAPAN] IADD immediate" (wrap 8 (+ (mali-s 0) (mali-s 1))))
(defmalisem "FABS.f32" (:f32) (:clamp :dest) "[MESAPAN] FABS as addition"
  (let ((x (mali-fin :f32 (mali-ftz) (logand (mali-s 0) 2147483647))) (y (mali-fin :f32 (mali-ftz) 2147483648)))
    (mali-fadd-dest (mali-mod :dest) :none (mali-mod :clamp) (mali-ftz) x y)))
(defmalisem "FNEG.f32" (:f32) (:clamp :dest) "[MESAPAN] FNEG as addition"
  (let ((x (mali-fin :f32 (mali-ftz) (logxor (mali-s 0) 2147483648))) (y (mali-fin :f32 (mali-ftz) 2147483648)))
    (mali-fadd-dest (mali-mod :dest) :none (mali-mod :clamp) (mali-ftz) x y)))
(defmalisem "FADD_IMM.f32" (:f32 :f32) () "[MESAPAN] FADD_IMM as addition"
  (let ((x (mali-fin :f32 (mali-ftz) (mali-s 0))) (y (mali-fin :f32 (mali-ftz) (mali-s 1))))
    (mali-fadd-dest (mali-mod :dest) :none (mali-mod :clamp) (mali-ftz) x y)))
(defmalisem "FABS.v2f16" (:f16) (:clamp) "[MESAPAN] FABS as addition"
  (let ((x (mali-fin :f16 (mali-ftz) (logand (mali-s 0) 32767))) (y (mali-fin :f16 (mali-ftz) 32768)))
    (mali-fres :f16 (mali-mod :clamp) (mali-ftz) (fadd :f16 :rne x y))))
(defmalisem "FNEG.v2f16" (:f16) (:clamp) "[MESAPAN] FNEG as addition"
  (let ((x (mali-fin :f16 (mali-ftz) (logxor (mali-s 0) 32768))) (y (mali-fin :f16 (mali-ftz) 32768)))
    (mali-fres :f16 (mali-mod :clamp) (mali-ftz) (fadd :f16 :rne x y))))
(defmalisem "FADD_IMM.v2f16" (:f16 :f16) () "[MESAPAN] FADD_IMM as addition"
  (let ((x (mali-fin :f16 (mali-ftz) (mali-s 0))) (y (mali-fin :f16 (mali-ftz) (mali-s 1))))
    (mali-fres :f16 (mali-mod :clamp) (mali-ftz) (fadd :f16 :rne x y))))

(defmalisem "MOV.i32" (:i32) () "mov; i2i16 and u2u16 of 32 bits (the low half read)" (mali-s 0))

;; CSEL: (A cmpf B) ? C : D, A and B compared as the type's integers (bi_emit_alu: imin, umin with lt, imax,
;; umax with gt; va_lower_isel: a MUX that can be one)
(defmacro mali-icmp (cmpf w signed a b)
  (let ((x (gensym "X")) (y (gensym "Y")))
    `(let ((,x ,(if signed `(sext ,w ,a) a)) (,y ,(if signed `(sext ,w ,b) b)))
       (mali-cmpf ,cmpf (b2i (< ,x ,y)) (b2i (= ,x ,y)) 1))))
(defmalisem "CSEL.s32" (:s32 :s32 :i32 :i32) (:cmpf) "imin (lt), imax (gt)"
  (if (= (mali-icmp (mali-mod :cmpf) 32 t (mali-s 0) (mali-s 1)) 1) (mali-s 2) (mali-s 3)))
(defmalisem "CSEL.u32" (:u32 :u32 :i32 :i32) (:cmpf) "umin (lt), umax (gt); bcsel_pan as CSEL.u32 c, 0, b, a (eq)"
  (if (= (mali-icmp (mali-mod :cmpf) 32 nil (mali-s 0) (mali-s 1)) 1) (mali-s 2) (mali-s 3)))
(defmalisem "CSEL.v2s16" (:s16 :s16 :i16 :i16) (:cmpf) "imin, imax at 16 bits"
  (if (= (mali-icmp (mali-mod :cmpf) 16 t (mali-s 0) (mali-s 1)) 1) (mali-s 2) (mali-s 3)))
(defmalisem "CSEL.v2u16" (:u16 :u16 :i16 :i16) (:cmpf) "umin, umax at 16 bits"
  (if (= (mali-icmp (mali-mod :cmpf) 16 nil (mali-s 0) (mali-s 1)) 1) (mali-s 2) (mali-s 3)))

;; ICMP (Bifrost) and ICMP_OR (Valhall: va_lower_isel, a zero third source; *unverified* past that)
(defmalisem "ICMP.s32" (:s32 :s32) (:cmpf :result-type) "ieq_pan, ine_pan, ilt_pan, ige_pan"
  (mali-cmp-result (mali-mod :result-type) 32 (mali-icmp (mali-mod :cmpf) 32 t (mali-s 0) (mali-s 1))))
(defmalisem "ICMP.u32" (:u32 :u32) (:cmpf :result-type) "ult_pan, uge_pan"
  (mali-cmp-result (mali-mod :result-type) 32 (mali-icmp (mali-mod :cmpf) 32 nil (mali-s 0) (mali-s 1))))
(defmalisem "ICMP.v2s16" (:s16 :s16) (:cmpf :result-type) "the signed compares at 16 bits"
  (mali-cmp-result (mali-mod :result-type) 16 (mali-icmp (mali-mod :cmpf) 16 t (mali-s 0) (mali-s 1))))
(defmalisem "ICMP.v2u16" (:u16 :u16) (:cmpf :result-type) "the unsigned compares at 16 bits"
  (mali-cmp-result (mali-mod :result-type) 16 (mali-icmp (mali-mod :cmpf) 16 nil (mali-s 0) (mali-s 1))))
(defmalisem "ICMP_OR.s32" (:s32 :s32 :i32) (:cmpf :result-type) "the signed compares on Valhall"
  (mali-cmp-result (mali-mod :result-type) 32
                   (logior (mali-icmp (mali-mod :cmpf) 32 t (mali-s 0) (mali-s 1)) (b2i (/= (mali-s 2) 0)))))
(defmalisem "ICMP_OR.u32" (:u32 :u32 :i32) (:cmpf :result-type) "the unsigned compares on Valhall"
  (mali-cmp-result (mali-mod :result-type) 32
                   (logior (mali-icmp (mali-mod :cmpf) 32 nil (mali-s 0) (mali-s 1)) (b2i (/= (mali-s 2) 0)))))
(defmalisem "ICMP_OR.v2s16" (:s16 :s16 :i16) (:cmpf :result-type) "the signed compares at 16 bits on Valhall"
  (mali-cmp-result (mali-mod :result-type) 16
                   (logior (mali-icmp (mali-mod :cmpf) 16 t (mali-s 0) (mali-s 1)) (b2i (/= (mali-s 2) 0)))))
(defmalisem "ICMP_OR.v2u16" (:u16 :u16 :i16) (:cmpf :result-type) "the unsigned compares at 16 bits on Valhall"
  (mali-cmp-result (mali-mod :result-type) 16
                   (logior (mali-icmp (mali-mod :cmpf) 16 nil (mali-s 0) (mali-s 1)) (b2i (/= (mali-s 2) 0)))))

;; MUX A, B, S: int_zero takes A where S is 0, else B (bi_emit_alu's bcsel_pan, MUX c, b, a; b2i32 as MUX 0, 1,
;; b); neg where S is negative... *unverified*: the other muxes are written from their names only (Mesa's
;; bitfield_select uses bit: each bit of S chooses)
(defmacro mali-mux (mux w a b s)
  (ecase mux
    (:int-zero `(if (= ,s 0) ,a ,b))
    (:neg `(if (logbitp ,(1- w) ,s) ,b ,a))
    (:fp-zero `(if (= (logand ,s ,(1- (ash 1 (1- w)))) 0) ,a ,b))
    (:bit `(logior (logand ,s ,b) (logand (wrap ,w (lognot ,s)) ,a)))))
(defmalisem "MUX.i32" (:i32 :i32 :i32) (:mux) "bcsel_pan, b2i32" (mali-mux (mali-mod :mux) 32 (mali-s 0) (mali-s 1) (mali-s 2)))
(defmalisem "MUX.v2i16" (:i16 :i16 :i16) (:mux) "bcsel_pan, b2i16 at 16 bits"
  (mali-mux (mali-mod :mux) 16 (mali-s 0) (mali-s 1) (mali-s 2)))

;; shift and logic in one: (A shifted by the amount's byte) op B, the result inverted with not_result. The
;; amount is the byte's low bits, as many as index the width: Mesa writes NIR's ishl, ishr and ushr (whose
;; amount is src1 & (bit_size - 1)) as these with bi_byte(src1, 0) and nothing else (bi_emit_alu); iand, ior,
;; ixor with a zero amount, inot as LSHIFT_OR 0, ~x, 0
(defmacro mali-shift-logic (w kind logic a b sh not-result)
  (let ((n `(logand ,sh ,(1- w))) (r (gensym "R")))
    `(let ((,r (,logic (wrap ,w ,(ecase kind
                                    (:l `(ash ,a ,n))
                                    (:r `(ash ,a (- ,n)))
                                    (:rol `(logior (ash ,a ,n) (ash ,a (- (logand (- ,n) ,(1- w))))))
                                    (:ror `(logior (ash ,a (- ,n)) (ash ,a (logand (- ,n) ,(1- w)))))
                                    (:ar `(ash (sext ,w ,a) (- ,n)))))
                       ,b)))
       (if (= ,not-result 1) (wrap ,w (lognot ,r)) ,r))))
;; [MESAPAN] shift_operation and bitwise_operation. Aliases fix the amount
;; or the other input to zero. [MESABI] ARSHIFT has a reserved middle
;; operand. Keep this slot in IR order for both architectures.

(defmalisem "LSHIFT_AND.i32" :bits :i32 :l logand ("*LSHIFT_AND.i32"))
(defmalisem "LSHIFT_OR.i32" :bits :i32 :l logior ("*LSHIFT_OR.i32"))
(defmalisem "LSHIFT_XOR.i32" :bits :i32 :l logxor ("*LSHIFT_XOR.i32"))
(defmalisem "LSHIFT.i32" :bits :i32 :l nil)
(defmalisem "RSHIFT_AND.i32" :bits :i32 :r logand ("*RSHIFT_AND.i32"))
(defmalisem "RSHIFT_OR.i32" :bits :i32 :r logior ("*RSHIFT_OR.i32"))
(defmalisem "RSHIFT_XOR.i32" :bits :i32 :r logxor ("*RSHIFT_XOR.i32"))
(defmalisem "RSHIFT.i32" :bits :i32 :r nil)
(defmalisem "ARSHIFT_AND.i32" :bits :i32 :ar logand)
(defmalisem "ARSHIFT_OR.i32" :bits :i32 :ar logior)
(defmalisem "ARSHIFT_XOR.i32" :bits :i32 :ar logxor)
(defmalisem "ARSHIFT.i32" :bits :i32 :ar nil ("*ARSHIFT.i32"))
(defmalisem "LROT_AND.i32" :bits :i32 :rol logand)
(defmalisem "LROT_OR.i32" :bits :i32 :rol logior)
(defmalisem "LROT_XOR.i32" :bits :i32 :rol logxor)
(defmalisem "LROT.i32" :bits :i32 :rol nil)
(defmalisem "RROT_AND.i32" :bits :i32 :ror logand)
(defmalisem "RROT_OR.i32" :bits :i32 :ror logior)
(defmalisem "RROT_XOR.i32" :bits :i32 :ror logxor)
(defmalisem "RROT.i32" :bits :i32 :ror nil)
(defmalisem "AND.i32" :bits :i32 nil logand)
(defmalisem "OR.i32" :bits :i32 nil logior)
(defmalisem "XOR.i32" :bits :i32 nil logxor)
(defmalisem "NOT.i32" :bits :i32 nil lognot)
(defmalisem "LSHIFT_AND.v2i16" :bits :i16 :l logand ("*LSHIFT_AND.v2i16"))
(defmalisem "LSHIFT_OR.v2i16" :bits :i16 :l logior ("*LSHIFT_OR.v2i16"))
(defmalisem "LSHIFT_XOR.v2i16" :bits :i16 :l logxor ("*LSHIFT_XOR.v2i16"))
(defmalisem "LSHIFT.v2i16" :bits :i16 :l nil)
(defmalisem "RSHIFT_AND.v2i16" :bits :i16 :r logand ("*RSHIFT_AND.v2i16"))
(defmalisem "RSHIFT_OR.v2i16" :bits :i16 :r logior ("*RSHIFT_OR.v2i16"))
(defmalisem "RSHIFT_XOR.v2i16" :bits :i16 :r logxor ("*RSHIFT_XOR.v2i16"))
(defmalisem "RSHIFT.v2i16" :bits :i16 :r nil)
(defmalisem "ARSHIFT_AND.v2i16" :bits :i16 :ar logand)
(defmalisem "ARSHIFT_OR.v2i16" :bits :i16 :ar logior)
(defmalisem "ARSHIFT_XOR.v2i16" :bits :i16 :ar logxor)
(defmalisem "ARSHIFT.v2i16" :bits :i16 :ar nil ("*ARSHIFT.v2i16"))
(defmalisem "LROT_AND.v2i16" :bits :i16 :rol logand)
(defmalisem "LROT_OR.v2i16" :bits :i16 :rol logior)
(defmalisem "LROT_XOR.v2i16" :bits :i16 :rol logxor)
(defmalisem "LROT.v2i16" :bits :i16 :rol nil)
(defmalisem "RROT_AND.v2i16" :bits :i16 :ror logand)
(defmalisem "RROT_OR.v2i16" :bits :i16 :ror logior)
(defmalisem "RROT_XOR.v2i16" :bits :i16 :ror logxor)
(defmalisem "RROT.v2i16" :bits :i16 :ror nil)
(defmalisem "AND.v2i16" :bits :i16 nil logand)
(defmalisem "OR.v2i16" :bits :i16 nil logior)
(defmalisem "XOR.v2i16" :bits :i16 nil logxor)
(defmalisem "NOT.v2i16" :bits :i16 nil lognot)
(defmalisem "LSHIFT_AND.v4i8" :bits :i8 :l logand ("*LSHIFT_AND.v4i8"))
(defmalisem "LSHIFT_OR.v4i8" :bits :i8 :l logior ("*LSHIFT_OR.v4i8"))
(defmalisem "LSHIFT_XOR.v4i8" :bits :i8 :l logxor ("*LSHIFT_XOR.v4i8"))
(defmalisem "LSHIFT.v4i8" :bits :i8 :l nil)
(defmalisem "RSHIFT_AND.v4i8" :bits :i8 :r logand ("*RSHIFT_AND.v4i8"))
(defmalisem "RSHIFT_OR.v4i8" :bits :i8 :r logior ("*RSHIFT_OR.v4i8"))
(defmalisem "RSHIFT_XOR.v4i8" :bits :i8 :r logxor ("*RSHIFT_XOR.v4i8"))
(defmalisem "RSHIFT.v4i8" :bits :i8 :r nil)
(defmalisem "ARSHIFT_AND.v4i8" :bits :i8 :ar logand)
(defmalisem "ARSHIFT_OR.v4i8" :bits :i8 :ar logior)
(defmalisem "ARSHIFT_XOR.v4i8" :bits :i8 :ar logxor)
(defmalisem "ARSHIFT.v4i8" :bits :i8 :ar nil ("*ARSHIFT.v4i8"))
(defmalisem "LROT_AND.v4i8" :bits :i8 :rol logand)
(defmalisem "LROT_OR.v4i8" :bits :i8 :rol logior)
(defmalisem "LROT_XOR.v4i8" :bits :i8 :rol logxor)
(defmalisem "LROT.v4i8" :bits :i8 :rol nil)
(defmalisem "RROT_AND.v4i8" :bits :i8 :ror logand)
(defmalisem "RROT_OR.v4i8" :bits :i8 :ror logior)
(defmalisem "RROT_XOR.v4i8" :bits :i8 :ror logxor)
(defmalisem "RROT.v4i8" :bits :i8 :ror nil)
(defmalisem "AND.v4i8" :bits :i8 nil logand)
(defmalisem "OR.v4i8" :bits :i8 nil logior)
(defmalisem "XOR.v4i8" :bits :i8 nil logxor)
(defmalisem "NOT.v4i8" :bits :i8 nil lognot)
(defmalisem "LSHIFT_AND.i64" :bits :i64 :l logand)
(defmalisem "LSHIFT_OR.i64" :bits :i64 :l logior)
(defmalisem "LSHIFT_XOR.i64" :bits :i64 :l logxor)
(defmalisem "LSHIFT.i64" :bits :i64 :l nil)
(defmalisem "RSHIFT_AND.i64" :bits :i64 :r logand)
(defmalisem "RSHIFT_OR.i64" :bits :i64 :r logior)
(defmalisem "RSHIFT_XOR.i64" :bits :i64 :r logxor)
(defmalisem "RSHIFT.i64" :bits :i64 :r nil)
(defmalisem "ARSHIFT_AND.i64" :bits :i64 :ar logand)
(defmalisem "ARSHIFT_OR.i64" :bits :i64 :ar logior)
(defmalisem "ARSHIFT_XOR.i64" :bits :i64 :ar logxor)
(defmalisem "ARSHIFT.i64" :bits :i64 :ar nil)
(defmalisem "LROT_AND.i64" :bits :i64 :rol logand)
(defmalisem "LROT_OR.i64" :bits :i64 :rol logior)
(defmalisem "LROT_XOR.i64" :bits :i64 :rol logxor)
(defmalisem "LROT.i64" :bits :i64 :rol nil)
(defmalisem "RROT_AND.i64" :bits :i64 :ror logand)
(defmalisem "RROT_OR.i64" :bits :i64 :ror logior)
(defmalisem "RROT_XOR.i64" :bits :i64 :ror logxor)
(defmalisem "RROT.i64" :bits :i64 :ror nil)
(defmalisem "AND.i64" :bits :i64 nil logand)
(defmalisem "OR.i64" :bits :i64 nil logior)
(defmalisem "XOR.i64" :bits :i64 nil logxor)
(defmalisem "NOT.i64" :bits :i64 nil lognot)

;;; ---- conversions -----------------------------------------------------------------------------------------
;;; To an integer: toward zero (Mesa's ISA.xml marks them rtz, the builder sets I->round = BI_ROUND_RTZ);
;;; NIR's f2i32_rtne writes none. A NaN, a value outside the integer's range and, unsigned, any value below
;;; zero are poison to NIR (SPIR-V's rule) and Mesa says nothing of the GPU's value there: (undefined 32).
;;; To a float: the shader's rounding (bi_round_mode: nearest even unless the float controls ask rtz).

(defmacro mali-f2i (fmt signed rm x &optional (w 32))
  (let ((lo (if signed (- (ash 1 (1- w))) 0)) (hi (if signed (1- (ash 1 (1- w))) (1- (ash 1 w)))) (v (gensym "V")))
    `(let ((,v ,x))
       (if (and (= (logand (fflags fcvt-to-int ,fmt ,rm ,v ,lo ,hi) 1) 0)
                ,@(unless signed `((= (flt ,fmt ,v 0) 0))))
           (wrap ,w (fcvt-to-int ,fmt ,rm ,v ,lo ,hi))
           (undefined ,w)))))

(defmalisem "F32_TO_S32" (:f32) (:round) "f2i32 (rtz); f2i16 of 32 bits (the low half read)"
  (mali-f2i :f32 t (mali-rm (mali-mod :round)) (mali-fin :f32 (mali-ftz) (mali-s 0))))
(defmalisem "F32_TO_U32" (:f32) (:round) "f2u32 (rtz); f2u16 of 32 bits"
  (mali-f2i :f32 nil (mali-rm (mali-mod :round)) (mali-fin :f32 (mali-ftz) (mali-s 0))))
;; the f16 source's half: Valhall's lane0 (va_pack's lane, H0 or H1), Bifrost's swz; as widen here
(defmalisem "F16_TO_S32" (:f32) (:round) "f2i32 of 16 bits (before v11), the half widened"
  (mali-f2i :f32 t (mali-rm (mali-mod :round)) (mali-fin-widened (mali-ftz) (mali-s 0))))
(defmalisem "F16_TO_U32" (:f32) (:round) "f2u32 of 16 bits (before v11)"
  (mali-f2i :f32 nil (mali-rm (mali-mod :round)) (mali-fin-widened (mali-ftz) (mali-s 0))))
(defmacro mali-fin-widened (ftz x)
  "X, an f16 widened to f32 (exact), read as a 16-bit float operand under the mode FTZ: an f16 denormal (below
   2^-14, #x38800000 as an f32) is a zero of its sign where the mode flushes 16 bits"
  (let ((v (gensym "V")))
    `(let ((,v ,x))
       (if (and (= (mali-flushes :f16 ,ftz) 1) (< (logand ,v #x7FFFFFFF) #x38800000)) (logand ,v #x80000000) ,v))))

(defmalisem "F16_TO_F32" (:f32) () "f2f32: the half widened (exact), read under the 16-bit mode, written under the 32-bit one"
  (mali-fres :f32 :none (mali-ftz) (mali-fin-widened (mali-ftz) (mali-s 0))))
(defmalisem "S32_TO_F32" (:s32) (:round) "i2f32" (mali-fres :f32 :none (mali-ftz) (int-to-f :f32 (mali-rm (mali-mod :round)) (sext 32 (mali-s 0)))))
(defmalisem "U32_TO_F32" (:u32) (:round) "u2f32" (mali-fres :f32 :none (mali-ftz) (int-to-f :f32 (mali-rm (mali-mod :round)) (mali-s 0))))
;; [MESABI] lane0 and swz0. Every 8-bit integer fits in f16 and
;; every 16-bit integer fits in f32, so the rounding mode is immaterial.
(defmalisem "S8_TO_F32" (:byte) () "[MESABI] exact widening" (int-to-f :f32 :rne (sext 8 (mali-s 0))))
(defmalisem "S16_TO_F32" (:half) () "[MESABI] exact widening" (int-to-f :f32 :rne (sext 16 (mali-s 0))))
(defmalisem "S8_TO_S32" (:byte) () "[MESABI] exact widening" (wrap 32 (sext 8 (mali-s 0))))
(defmalisem "V2S8_TO_V2F16" (:bytes) () "[MESABI] exact widening" (int-to-f :f16 :rne (sext 8 (mali-s 0))))
(defmalisem "V2S8_TO_V2S16" (:bytes) () "[MESABI] exact widening" (wrap 16 (sext 8 (mali-s 0))))
(defmalisem "U8_TO_F32" (:byte) () "[MESABI] exact widening" (int-to-f :f32 :rne (mali-s 0)))
(defmalisem "U16_TO_F32" (:half) () "[MESABI] exact widening" (int-to-f :f32 :rne (mali-s 0)))
(defmalisem "U8_TO_U32" (:byte) () "[MESABI] exact widening" (wrap 32 (mali-s 0)))
(defmalisem "V2U8_TO_V2F16" (:bytes) () "[MESABI] exact widening" (int-to-f :f16 :rne (mali-s 0)))
(defmalisem "V2U8_TO_V2U16" (:bytes) () "[MESABI] exact widening" (wrap 16 (mali-s 0)))

;; the half's integer, extended (S16_TO_S32 h0 or h1: va_pack's lane)
(defmalisem "S16_TO_S32" (:s32) () "i2i32 of 16 bits, the half widened by its sign" (mali-s 0))
(defmalisem "U16_TO_U32" (:u32) () "u2u32 of 16 bits, the half widened with zeros" (mali-s 0))
;; Bifrost's f2f16 (bi_f32_to_f16_to before v9: V2F32_TO_V2F16 src, src): lane 0 the first source, lane 1 the
;; second, each rounded once
(defmalisem "V2F32_TO_V2F16" (:f32 :f32) (:round :clamp) "f2f16_rtne, f2f16_rtz before v9 (the lanes from the two sources)"
  (logior (mali-fres :f16 (mali-mod :clamp) (mali-ftz)
                     (fcvt :f16 :f32 (mali-rm (mali-mod :round)) (mali-fin :f32 (mali-ftz) (mali-s 0))))
          (ash (mali-fres :f16 (mali-mod :clamp) (mali-ftz)
                          (fcvt :f16 :f32 (mali-rm (mali-mod :round)) (mali-fin :f32 (mali-ftz) (mali-s 1))))
               16)))

(defmalisem "F32_TO_F16" (:f32) (:round :clamp) "[MESAPAN] narrow FADD with negative zero"
  (mali-fadd-dest :h0 (mali-mod :round) (mali-mod :clamp) (mali-ftz)
                  (mali-fin :f32 (mali-ftz) (mali-s 0)) #x80000000))
(defmalisem "V2F16_TO_V2S16" (:f16) (:round) "f2i16"
  (mali-f2i :f16 t (mali-rm (mali-mod :round)) (mali-fin :f16 (mali-ftz) (mali-s 0)) 16))
(defmalisem "V2F16_TO_V2U16" (:f16) (:round) "f2u16"
  (mali-f2i :f16 nil (mali-rm (mali-mod :round)) (mali-fin :f16 (mali-ftz) (mali-s 0)) 16))
(defmalisem "V2S16_TO_V2F16" (:s16) (:round) "i2f16"
  (int-to-f :f16 (mali-rm (mali-mod :round)) (sext 16 (mali-s 0))))
(defmalisem "V2U16_TO_V2F16" (:u16) (:round) "u2f16"
  (int-to-f :f16 (mali-rm (mali-mod :round)) (mali-s 0)))

(defmalisem "MUX.v4i8" (:i8 :i8 :i8) (:mux) "byte select"
  (mali-mux (mali-mod :mux) 8 (mali-s 0) (mali-s 1) (mali-s 2)))
(defmalisem "NOT_OLD.i32" (:i32) () "inot" (wrap 32 (lognot (mali-s 0))))
(defmalisem "NOT_OLD.i64" (:i64) () "inot" (wrap 64 (lognot (mali-s 0))))

;; [MESABI] the i forms encode equality and inequality separately.
(defmacro mali-equality (cmp a b)
  (ecase cmp (:eq `(b2i (= ,a ,b))) (:ne `(b2i (/= ,a ,b)))))
(defmalisem "ICMP.i32" (:i32 :i32) (:cmpf :result-type) "integer equality"
  (mali-cmp-result (mali-mod :result-type) 32 (mali-equality (mali-mod :cmpf) (mali-s 0) (mali-s 1))))
(defmalisem "CSEL.i32" (:i32 :i32 :i32 :i32) (:cmpf) "select by integer equality"
  (if (= (mali-equality (mali-mod :cmpf) (mali-s 0) (mali-s 1)) 1) (mali-s 2) (mali-s 3)))
(defmalisem "CSEL.f32" (:f32 :f32 :i32 :i32) (:cmpf) "select by float comparison"
  (let ((x (mali-fin :f32 (mali-ftz) (mali-s 0))) (y (mali-fin :f32 (mali-ftz) (mali-s 1))))
    (if (= (mali-cmpf (mali-mod :cmpf) (flt :f32 x y) (feq :f32 x y) (logxor 1 (funord :f32 x y))) 1)
        (mali-s 2) (mali-s 3))))
(defmalisem "ICMP.v2i16" (:i16 :i16) (:cmpf :result-type) "integer equality"
  (mali-cmp-result (mali-mod :result-type) 16 (mali-equality (mali-mod :cmpf) (mali-s 0) (mali-s 1))))
(defmalisem "CSEL.v2i16" (:i16 :i16 :i16 :i16) (:cmpf) "select by integer equality"
  (if (= (mali-equality (mali-mod :cmpf) (mali-s 0) (mali-s 1)) 1) (mali-s 2) (mali-s 3)))
(defmalisem "CSEL.v2f16" (:f16 :f16 :i16 :i16) (:cmpf) "select by float comparison"
  (let ((x (mali-fin :f16 (mali-ftz) (mali-s 0))) (y (mali-fin :f16 (mali-ftz) (mali-s 1))))
    (if (= (mali-cmpf (mali-mod :cmpf) (flt :f16 x y) (feq :f16 x y) (logxor 1 (funord :f16 x y))) 1)
        (mali-s 2) (mali-s 3))))
(defmalisem "ICMP.v4i8" (:i8 :i8) (:cmpf :result-type) "integer equality"
  (mali-cmp-result (mali-mod :result-type) 8 (mali-equality (mali-mod :cmpf) (mali-s 0) (mali-s 1))))
(defmalisem "ICMP.v4s8" (:i8 :i8) (:cmpf :result-type) "byte comparison"
  (mali-cmp-result (mali-mod :result-type) 8 (mali-icmp (mali-mod :cmpf) 8 t (mali-s 0) (mali-s 1))))
(defmalisem "ICMP.v4u8" (:i8 :i8) (:cmpf :result-type) "byte comparison"
  (mali-cmp-result (mali-mod :result-type) 8 (mali-icmp (mali-mod :cmpf) 8 nil (mali-s 0) (mali-s 1))))

;; [MESABI] bi_emit_alu maps frexp_exp and frexp_sig to the ordinary
;; FREXPE and FREXPM modes. Normalise the fraction before extracting
;; the exponent so that subnormals have the same decomposition.
(defmacro mali-frexp (fmt part x)
  (let* ((single (eq fmt :f32)) (w (if single 32 16))
         (bits (if single 23 10)) (bias (if single 127 15)))
    `(let ((v ,x))
       (if (or (fzero-p ,fmt v) (finf-p ,fmt v) (fnan-p ,fmt v))
           ,(if (eq part :exp) 0 'v)
           (let* ((fraction (ldb (byte ,bits 0) v))
                  (field (ldb (byte ,(- w bits 1) ,bits) v))
                  (shift (if (= field 0) (- ,(1+ bits) (integer-length fraction)) 0)))
             ,(ecase part
                (:exp `(wrap ,w (- (max field 1) ,(1- bias) shift)))
                (:sig `(fcopysign ,fmt
                           (logior ,(ash (1- bias) bits) (wrap ,bits (ash fraction shift))) v))))))))

;; [MESABI] fmul is FMA with a negative zero addend. A product of
;; two finite f32 numbers fits exactly in f64 before narrowing.
(defmacro mali-product (fmt rm dest clamp ftz a b)
  (let ((x `(mali-fin ,fmt ,ftz ,a)) (y `(mali-fin ,fmt ,ftz ,b)))
    (if (eq dest :none)
        `(mali-fres ,fmt ,clamp ,ftz (fmul ,fmt (mali-rm ,rm) ,x ,y))
        `(mali-fres :f16 ,clamp ,ftz
           (fcvt :f16 :f64 (mali-rm ,rm)
             (fmul :f64 :rne (fcvt :f64 :f32 :rne ,x) (fcvt :f64 :f32 :rne ,y)))))))

(defmalisem "FMUL.f32" (:f32 :f32) (:round :clamp :dest) "fmul"
  (mali-product :f32 (mali-mod :round) (mali-mod :dest) (mali-mod :clamp) (mali-ftz) (mali-s 0) (mali-s 1)))
(defmalisem "FMUL.v2f16" (:f16 :f16) (:round :clamp) "fmul"
  (mali-product :f16 (mali-mod :round) :none (mali-mod :clamp) (mali-ftz) (mali-s 0) (mali-s 1)))

(defmalisem "FREXPE.f32" (:f32) () "frexp_exp, ordinary mode"
  (mali-frexp :f32 :exp (mali-fin :f32 (mali-ftz) (mali-s 0))))
(defmalisem "FREXPM.f32" (:f32) () "frexp_sig, ordinary mode"
  (mali-frexp :f32 :sig (mali-fin :f32 (mali-ftz) (mali-s 0))))
(defmalisem "QUIET.f32" (:f32) () "[MESABI] quiet NaNs"
  (if (fnan-p :f32 (mali-s 0)) (fquiet :f32 (mali-s 0)) (mali-s 0)))
(defmalisem "FREXPE.v2f16" (:f16) () "frexp_exp, ordinary mode"
  (mali-frexp :f16 :exp (mali-fin :f16 (mali-ftz) (mali-s 0))))
(defmalisem "FREXPM.v2f16" (:f16) () "frexp_sig, ordinary mode"
  (mali-frexp :f16 :sig (mali-fin :f16 (mali-ftz) (mali-s 0))))
(defmalisem "QUIET.v2f16" (:f16) () "[MESABI] quiet NaNs"
  (if (fnan-p :f16 (mali-s 0)) (fquiet :f16 (mali-s 0)) (mali-s 0)))

;; [MESABI] ldexp: one rounding after scaling. The negative zero
;; addend preserves the sign of a zero input in every rounding mode.
(defmalisem "LDEXP.f32" (:f32 :s32) (:round) "ldexp"
  (mali-fres :f32 :none (mali-ftz)
    (ffma-scale :f32 (mali-rm (mali-mod :round)) (mali-fin :f32 (mali-ftz) (mali-s 0))
                #x3f800000 #x80000000 (max -512 (min 512 (sext 32 (mali-s 1)))))))
(defmalisem "FLUSH.v2f16" (:f16) (:ftz) "flush subnormal halves"
  (if (= (mali-mod :ftz) 1) (fdaz :f16 (mali-s 0)) (mali-s 0)))

;; [MESAPAN] full-width register pairs. These forms describe the
;; unsaturated operation on already widened sources.
(defmalisem "IADD.s64" (:i64 :i64) () "[MESAPAN] IADD modulo 2^64"
  (wrap 64 (+ (mali-s 0) (mali-s 1))))
(defmalisem "IADD.u64" (:i64 :i64) () "[MESAPAN] IADD modulo 2^64"
  (wrap 64 (+ (mali-s 0) (mali-s 1))))
(defmalisem "ISUB.s64" (:i64 :i64) () "[MESAPAN] ISUB modulo 2^64"
  (wrap 64 (- (mali-s 0) (mali-s 1))))
(defmalisem "ISUB.u64" (:i64 :i64) () "[MESAPAN] ISUB modulo 2^64"
  (wrap 64 (- (mali-s 0) (mali-s 1))))
(defmalisem "IMUL.s64" (:i64 :i64) () "[MESAPAN] IMUL modulo 2^64"
  (wrap 64 (* (mali-s 0) (mali-s 1))))
(defmalisem "IMUL.u64" (:i64 :i64) () "[MESAPAN] IMUL modulo 2^64"
  (wrap 64 (* (mali-s 0) (mali-s 1))))

;;; ---- each semantics' words on the two ISAs ---------------------------------------------------------------
;;; The semantics is written once; this table says which instruction it is on each ISA: Valhall's in Arm's
;;; XML (Mesa's Valhall ISA.xml names some apart: IMUL.i32 is Arm's IMUL.u32, the arithmetic RSHIFT_OR Arm's
;;; ARSHIFT_OR, Mesa's FADD.f32 to a half from v11 Arm's alias F32_TO_F16), Bifrost's FMA and ADD
;;; instructions (either unit's: the scheduler picks). nil: the ISA has none, Mesa writes the operation
;;; otherwise there.

(defparameter *mali-alu-encodings*
  (append *mali-bit-encodings* '(("FADD.f32" "FADD.f32" ("*FADD.f32" "+FADD.f32")) ("FADD.v2f16" "FADD.v2f16" ("*FADD.v2f16" "+FADD.v2f16"))
    ("FMA.f32" "FMA.f32" ("*FMA.f32")) ("FMA.v2f16" "FMA.v2f16" ("*FMA.v2f16"))
    ("FMIN.f32" "FMIN.f32" ("+FMIN.f32")) ("FMIN.v2f16" "FMIN.v2f16" ("+FMIN.v2f16") :bi-lacks (:clamp))
    ("FMAX.f32" "FMAX.f32" ("+FMAX.f32")) ("FMAX.v2f16" "FMAX.v2f16" ("+FMAX.v2f16") :bi-lacks (:clamp))
    ("FCMP.f32" nil ("*FCMP.f32" "+FCMP.f32")) ("FCMP.v2f16" nil ("*FCMP.v2f16" "+FCMP.v2f16"))
    ("FCMP_OR.f32" "FCMP_OR.f32" nil) ("FCMP_OR.v2f16" "FCMP_OR.v2f16" nil)
    ("FROUND.f32" "FROUND.f32" ("*FROUND.f32" "+FROUND.f32")) ("FROUND.v2f16" "FROUND.v2f16" ("*FROUND.v2f16" "+FROUND.v2f16"))
    ("FLUSH.f32" "FLUSH.f32" nil)
    ("IADD.s32" "IADD.s32" ("+IADD.s32")) ("IADD.u32" "IADD.u32" ("+IADD.u32"))
    ("IADD.v2s16" "IADD.v2s16" ("+IADD.v2s16")) ("IADD.v2u16" "IADD.v2u16" ("+IADD.v2u16"))
    ("ISUB.s32" "ISUB.s32" ("+ISUB.s32")) ("ISUB.u32" "ISUB.u32" ("+ISUB.u32"))
    ("ISUB.v2s16" "ISUB.v2s16" ("+ISUB.v2s16")) ("ISUB.v2u16" "ISUB.v2u16" ("+ISUB.v2u16"))
    ("IADD.v4s8" "IADD.v4s8" ("+IADD.v4s8"))
    ("IADD.v4u8" "IADD.v4u8" ("+IADD.v4u8"))
    ("ISUB.v4s8" "ISUB.v4s8" ("+ISUB.v4s8"))
    ("ISUB.v4u8" "ISUB.v4u8" ("+ISUB.v4u8"))
    ("IMUL.v4s8" "IMUL.v4s8" nil)
    ("IMUL.v4u8" "IMUL.v4u8" nil)
    ("IMUL.v2s16" "IMUL.v2s16" nil)
    ("IMUL.v2u16" "IMUL.v2u16" nil)
    ("IMUL.s32" "IMUL.s32" nil)
    ("IMUL.u32" "IMUL.u32" nil)
    ("MOV_IMM.i32" "MOV_IMM.i32" nil)
    ("IADD_IMM.i32" "IADD_IMM.i32" nil)
    ("AND_IMM.i32" "AND_IMM.i32" nil)
    ("OR_IMM.i32" "OR_IMM.i32" nil)
    ("XOR_IMM.i32" "XOR_IMM.i32" nil)
    ("MOV_IMM.v2i16" "MOV_IMM.v2i16" nil)
    ("IADD_IMM.v2i16" "IADD_IMM.v2i16" nil)
    ("MOV_IMM.v4i8" "MOV_IMM.v4i8" nil)
    ("IADD_IMM.v4i8" "IADD_IMM.v4i8" nil)
    ("FABS.f32" "FABS.f32" nil)
    ("FNEG.f32" "FNEG.f32" nil)
    ("FADD_IMM.f32" "FADD_IMM.f32" nil)
    ("FABS.v2f16" "FABS.v2f16" nil)
    ("FNEG.v2f16" "FNEG.v2f16" nil)
    ("FADD_IMM.v2f16" "FADD_IMM.v2f16" nil)
    ("HADD.s32" "HADD.s32" ("+HADD.s32"))
    ("HADD.u32" "HADD.u32" ("+HADD.u32"))
    ("HADD.v2s16" "HADD.v2s16" ("+HADD.v2s16"))
    ("HADD.v2u16" "HADD.v2u16" ("+HADD.v2u16"))
    ("HADD.v4s8" "HADD.v4s8" ("+HADD.v4s8"))
    ("HADD.v4u8" "HADD.v4u8" ("+HADD.v4u8"))
    ("IDPADD.v4s8" "IDPADD.v4s8" nil)
    ("IDPADD.v4u8" "IDPADD.v4u8" nil)
    ("F32_TO_F16" "F32_TO_F16" nil)
    ("V2F16_TO_V2S16" "V2F16_TO_V2S16" ("+V2F16_TO_V2S16"))
    ("V2F16_TO_V2U16" "V2F16_TO_V2U16" ("+V2F16_TO_V2U16"))
    ("V2S16_TO_V2F16" "V2S16_TO_V2F16" ("+V2S16_TO_V2F16"))
    ("V2U16_TO_V2F16" "V2U16_TO_V2F16" ("+V2U16_TO_V2F16"))
    ("MUX.v4i8" "MUX.v4i8" ("+MUX.v4i8"))
    ("NOT_OLD.i32" "NOT_OLD.i32" nil)
    ("NOT_OLD.i64" "NOT_OLD.i64" nil)
    ("ICMP.i32" nil ("+ICMP.i32"))
    ("CSEL.i32" nil ("*CSEL.i32"))
    ("CSEL.f32" "CSEL.f32" ("*CSEL.f32"))
    ("ICMP.v2i16" nil ("+ICMP.v2i16"))
    ("CSEL.v2i16" nil ("*CSEL.v2i16"))
    ("CSEL.v2f16" "CSEL.v2f16" ("*CSEL.v2f16"))
    ("ICMP.v4i8" nil ("+ICMP.v4i8"))
    ("ICMP.v4s8" "ICMP.v4s8" ("+ICMP.v4s8"))
    ("ICMP.v4u8" "ICMP.v4u8" ("+ICMP.v4u8"))
    ("FMUL.f32" "FMUL.f32" nil)
    ("FMUL.v2f16" "FMUL.v2f16" nil)
    ("FREXPE.f32" "FREXPE.f32" ("*FREXPE.f32" "+FREXPE.f32"))
    ("FREXPM.f32" "FREXPM.f32" ("*FREXPM.f32" "+FREXPM.f32"))
    ("QUIET.f32" nil ("*QUIET.f32" "+QUIET.f32"))
    ("FREXPE.v2f16" "FREXPE.v2f16" ("*FREXPE.v2f16" "+FREXPE.v2f16"))
    ("FREXPM.v2f16" "FREXPM.v2f16" ("*FREXPM.v2f16" "+FREXPM.v2f16"))
    ("QUIET.v2f16" nil ("*QUIET.v2f16" "+QUIET.v2f16"))
    ("LDEXP.f32" "LDEXP.f32" ("+LDEXP.f32"))
    ("FLUSH.v2f16" "FLUSH.v2f16" nil)
    ("IADD.s64" "IADD.s64" nil)
    ("IADD.u64" "IADD.u64" nil)
    ("ISUB.s64" "ISUB.s64" nil)
    ("ISUB.u64" "ISUB.u64" nil)
    ("IMUL.s64" "IMUL.s64" nil)
    ("IMUL.u64" "IMUL.u64" nil)
    ("CLZ.u32" "CLZ.u32" ("*CLZ.u32"))
    ("CLZ.v2u16" "CLZ.v2u16" ("*CLZ.v2u16"))
    ("CLZ.v4u8" "CLZ.v4u8" ("*CLZ.v4u8"))
    ("BITREV.i32" "BITREV.i32" ("*BITREV.i32"))
    ("POPCOUNT.i32" "POPCOUNT.i32" ("*POPCOUNT.i32"))
    ("MKVEC.v2i16" "MKVEC.v2i16" ("*MKVEC.v2i16" "+MKVEC.v2i16"))
    ("MKVEC.v4i8" nil ("*MKVEC.v4i8"))
    ("SWZ.v2i16" "SWZ.v2i16" ("+SWZ.v2i16"))
    ("SWZ.v4i8" "SWZ.v4i8" ("+SWZ.v4i8"))
    ("IMUL.v4i8" "IMUL.v4u8" ("*IMUL.v4i8"))
    ("IABS.v4s8" "IABS.v4s8" ("+IABS.v4s8"))
    ("IMUL.i32" "IMUL.u32" ("*IMUL.i32")) ("IMUL.v2i16" "IMUL.v2u16" ("*IMUL.v2i16"))
    ("IABS.s32" "IABS.s32" ("+IABS.s32")) ("IABS.v2s16" "IABS.v2s16" ("+IABS.v2s16"))
    ("MOV.i32" "MOV.i32" ("*MOV.i32" "+MOV.i32"))
    ("CSEL.s32" "CSEL.s32" ("*CSEL.s32")) ("CSEL.u32" "CSEL.u32" ("*CSEL.u32"))
    ("CSEL.v2s16" "CSEL.v2s16" ("*CSEL.v2s16")) ("CSEL.v2u16" "CSEL.v2u16" ("*CSEL.v2u16"))
    ("ICMP.s32" nil ("+ICMP.s32")) ("ICMP.u32" nil ("+ICMP.u32"))
    ("ICMP.v2s16" nil ("+ICMP.v2s16")) ("ICMP.v2u16" nil ("+ICMP.v2u16"))
    ("ICMP_OR.s32" "ICMP_OR.s32" nil) ("ICMP_OR.u32" "ICMP_OR.u32" nil)
    ("ICMP_OR.v2s16" "ICMP_OR.v2s16" nil) ("ICMP_OR.v2u16" "ICMP_OR.v2u16" nil)
    ("MUX.i32" "MUX.i32" ("+MUX.i32")) ("MUX.v2i16" "MUX.v2i16" ("+MUX.v2i16"))
    ("F32_TO_S32" "F32_TO_S32" ("+F32_TO_S32")) ("F32_TO_U32" "F32_TO_U32" ("+F32_TO_U32"))
    ("F16_TO_S32" "F16_TO_S32" ("+F16_TO_S32")) ("F16_TO_U32" "F16_TO_U32" ("+F16_TO_U32"))
    ("F16_TO_F32" "F16_TO_F32" ("*F16_TO_F32" "+F16_TO_F32"))
    ("S32_TO_F32" "S32_TO_F32" ("+S32_TO_F32")) ("U32_TO_F32" "U32_TO_F32" ("+U32_TO_F32"))
    ("S8_TO_F32" "S8_TO_F32" ("+S8_TO_F32"))
    ("S16_TO_F32" "S16_TO_F32" ("+S16_TO_F32"))
    ("S8_TO_S32" "S8_TO_S32" ("*S8_TO_S32" "+S8_TO_S32"))
    ("V2S8_TO_V2F16" "V2S8_TO_V2F16" ("+V2S8_TO_V2F16"))
    ("V2S8_TO_V2S16" "V2S8_TO_V2S16" ("+V2S8_TO_V2S16"))
    ("U8_TO_F32" "U8_TO_F32" ("+U8_TO_F32"))
    ("U16_TO_F32" "U16_TO_F32" ("+U16_TO_F32"))
    ("U8_TO_U32" "U8_TO_U32" ("*U8_TO_U32" "+U8_TO_U32"))
    ("V2U8_TO_V2F16" "V2U8_TO_V2F16" ("+V2U8_TO_V2F16"))
    ("V2U8_TO_V2U16" "V2U8_TO_V2U16" ("+V2U8_TO_V2U16"))
    ("S16_TO_S32" "S16_TO_S32" ("*S16_TO_S32" "+S16_TO_S32")) ("U16_TO_U32" "U16_TO_U32" ("*U16_TO_U32" "+U16_TO_U32"))
    ("V2F32_TO_V2F16" nil ("*V2F32_TO_V2F16" "+V2F32_TO_V2F16"))))
  "(semantics Valhall-name Bifrost-names [:bi-lacks (modifier ...)]): :bi-lacks, the modifiers Bifrost's
   instruction has no field for (Bifrost's FMIN.v2f16 and FMAX.v2f16 have no clamp: Mesa never asks one there)")

;; the instruction modifiers' fields on each ISA (Valhall: Arm's XML; Bifrost: Mesa's ISA.xml)
(defparameter *mali-mod-fields*
  '((:round "round" "round") (:clamp "clamp" "clamp") (:cmpf "cmpf" "cmpf") (:result-type "result_type" "result_type")
    (:saturate "saturate" "saturate") (:mux "muxf" "mux") (:not-result "not_result" "not_result")
    (:dest "dest_width_narrow" nil) (:ftz nil nil)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mali-alu-encoding (name)
    (let ((e (or (assoc name *mali-alu-encodings* :test #'string=)
                 (error "the Mali semantics ~A has no row in *mali-alu-encodings*" name))))
      (list :va (second e) :bi (third e))))

  (defun mali-va-has-p (name)
    (and name (assoc name (third (va-split (mali-arch))) :test #'string=)))

  (defun mali-alu-on-model (name)
    "the model's instructions for semantics NAME: Valhall's (one name) or Bifrost's (FMA and ADD), nil when
     the model's architecture has none"
    (let ((e (mali-alu-encoding name)))
      (if (bi-model-p)
          (getf e :bi)
          (and (mali-va-has-p (getf e :va)) (list (getf e :va))))))

  (defun mali-alu-check ()
    "every row and every semantics against the model's tables: a row with no semantics, a semantics with no
     row, a name the ISA's tables lack on every architecture, a modifier the semantics reads that the
     instruction has no field for. The problems, nil when none"
    (let ((out nil))
      (dolist (e *mali-alu-encodings*)
        (unless (find-mali-sem (first e)) (push (format nil "~A: a row and no semantics" (first e)) out)))
      (dolist (sem (mali-sem-list) (nreverse out))
        (let* ((name (msem-name sem)) (e (assoc name *mali-alu-encodings* :test #'string=)))
          (cond ((null e) (push (format nil "~A: no row" name) out))
                ;; on Bifrost a modifier one unit's instruction lacks is the other's to write (+FADD.v2f16 has
                ;; no clamp, *FADD.v2f16 has): one of the row's instructions must have each
                ((bi-model-p)
                 (let ((all nil))
                   (dolist (b (third e))
                     (let ((states (remove-if-not (lambda (s) (string= (bs-ins s) b))
                                                  (append (bi-states :fma) (bi-states :add)))))
                       (if states
                           (setq all (append all states))
                           (push (format nil "~A: no Bifrost instruction ~A" name b) out))))
                   (when all
                     (dolist (m (msem-mods sem))
                       (let ((f (third (assoc m *mali-mod-fields*))))
                         (when (and f (not (member m (getf (cdddr e) :bi-lacks)))
                                    (notany (lambda (s) (assoc f (bs-mods s) :test #'string=)) all))
                           (push (format nil "~A: none of ~{~A~^ ~} has the modifier ~A" name (third e) f) out)))))))
                ((second e)
                 (let ((ins (find (second e) *va-all-ins* :key #'va-ins-name :test #'string=)))
                   (if (null ins)
                       (push (format nil "~A: no Valhall instruction ~A on any architecture" name (second e)) out)
                       (when (mali-va-has-p (second e))
                         (dolist (m (msem-mods sem))
                           (let ((f (second (assoc m *mali-mod-fields*))))
                             (when (and f (not (find f (va-ins-fields (va-ins (second e))) :key #'first
                                                                                         :test #'string-equal)))
                               (push (format nil "~A: ~A has no field ~A" name (second e) f) out))))))))))))))
