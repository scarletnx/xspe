;;;; sem.lisp - the Voodoo's instructions: what each register write means.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An instruction of the Voodoo is a write of one of its registers ([SST1] 5). DEFVD states
;;;; one: its meaning on the abstract graphics state (src/core/gfx.lisp, GS forms on GFX), the
;;;; reference's own state (VD, the value V, the chip field CHIP), and its cost class
;;;; (cost.lisp):
;;;;
;;;;   (defvd fbzMode (:cost :state)
;;;;     (setf (gs depth test) (vd-field fbzMode depth v) ...))
;;;;
;;;; DEFVD records the body and the (group field) pairs it writes (GFX-COLLECT-WRITES), as DEFVK
;;;; does for Vulkan; the plans (plan.lisp) and the pairs read them. Commands call a gfx op
;;;; (gfx-draw, gfx-clear, gfx-flip) and the reference's (VD-TRIANGLE, VD-FASTFILL). VD-WRITE is
;;;; the decoder: a byte address of the register space ([SST1] 4, 5: chip 13:10, register 9:2)
;;;; to the instruction of the build's model's register there; a register without a DEFVD is
;;;; stored only.

(in-package :isa.voodoo)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *vd-sems* nil "((register cost body writes) ...) in definition order")
  (defun vd-sem (register) (find (string register) *vd-sems* :key (lambda (e) (string (car e))) :test #'string-equal))
  (defun vd-commands () (mapcar #'car *vd-sems*))
  (defun vd-sem-body (register) (third (vd-sem register)))
  (defun vd-writes (register) (fourth (vd-sem register)))
  (defun vd-sem-fn (register) (intern (format nil "VD-SEM-~:@(~A~)" register) :isa.voodoo)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *vd-helpers* nil "((name . body) ...): the DEFVDFUNs, whose writes count as their callers'")
  (defun vd-expand-helpers (body)
    "BODY with each call of a DEFVDFUN replaced by that function's body (for the record only)"
    (cond ((atom body) body)
          ((and (symbolp (car body)) (assoc (car body) *vd-helpers*))
           (cons 'progn (vd-expand-helpers (cdr (assoc (car body) *vd-helpers*)))))
          ((eq (car body) 'vd-set-stage) (vd-expand-helpers (macroexpand-1 body)))
          (t (cons (vd-expand-helpers (car body)) (vd-expand-helpers (cdr body)))))))

(defmacro defvdfun (name params &body body)
  "a DEFUN whose abstract-state writes count as those of the DEFVDs that call it"
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (setq *vd-helpers* (cons (cons ',name ',body) (remove ',name *vd-helpers* :key #'car))))
     (defun ,name ,params ,@body)))

(defmacro defvd (register &rest options-and-body)
  (let ((cost :state) (body options-and-body))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (let ((o (pop body))) (ecase (car o) (:cost (setq cost (cadr o))))))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setq *vd-sems* (append (remove ',register *vd-sems* :key #'car)
                                 (list (list ',register ,cost ',body ',(gfx-collect-writes (vd-expand-helpers body)))))))
       (defun ,(vd-sem-fn register) (vd v chip)
         (declare (type vd vd) (type u32 v) (type u8 chip) (ignorable chip))
         (let ((gfx (vd-gfx vd)))
           (declare (ignorable gfx))
           ,@body)
         nil))))

(defmacro vd-store (name) `(setf (vd-r vd ,name) v))
(defmacro vd-store-if (name)
  "store V into FBI register NAME when the build's model has it"
  (when (vd-find-register (vd-build-table) name nil)
    `(setf (vd-r vd ,name) v)))
(defmacro vd-r-if (vd name)
  "read FBI register NAME when the build's model has it, else 0"
  (if (vd-find-register (vd-build-table) name nil)
      `(vd-r ,vd ,name)
      0))

(defun vd-tmu-selected (chip tmu)
  "does the chip field CHIP select TMU? (0: every chip; bit 1 TREX0, bit 2 TREX1: [SST1] 5)"
  (declare (type u8 chip tmu))
  (or (= chip 0) (logbitp (+ tmu 1) chip)))

;;; ---- the iterated parameters ([SST1] 5.3 - 5.14) ------------------------------------------
;;; the integer registers at #x008 - #x07C, the float ones at #x088 - #x0FC (each its integer
;;; register's address + #x80, [SST1] 5's table). S, T and W go to the TMUs the chip field
;;; selects (and W to the FBI too).

(defun vd-float-fixed (v bits)
  "the float of bits V times 2^BITS, truncated ([SST1] 5.15: the floats are converted to the
   integer registers' fixed point)"
  (declare (type u32 v) (type u8 bits))
  (let ((f (bits-f32 v)))
    (if (or (/= f f) (> (abs f) 1.0e18)) 0 (truncate (* f (case bits (4 16.0) (12 4096.0) (t 4294967296.0)))))))

(defun vd-param-write (vd j k v chip float)
  "register J (0 R, 1 G, 2 B, 3 Z, 4 A, 5 S, 6 T, 7 W: [SST1] 5's order) of the starts (K 0),
   d/dx (1) or d/dy (2), from the register value V"
  (declare (type vd vd) (type u8 j k chip) (type u32 v))
  (macrolet ((val (bits int) `(if float (vd-float-fixed v ,bits) ,int)))
    (cond ((<= j +vd-a+)
           (let ((p j))                ; colours and alpha 12.12 (24 bits), Z 20.12 (32)
             (setf (vd-p vd p k) (val 12 (if (= p +vd-z+) (sext 32 v) (sext 24 (ldb (byte 24 0) v)))))))
          ((= j 7)                      ; W: 2.30
           (let ((w (val 32 (ash (sext 32 v) 2))))
             (when (or (= chip 0) (logbitp 0 chip)) (setf (vd-p vd +vd-w+ k) w))
             (dotimes (i +vd-tmus+) (when (vd-tmu-selected chip i) (setf (vd-p vd (+ +vd-w0+ (* 3 i)) k) w)))))
          (t                            ; S, T: 14.18
           (let ((x (val 32 (ash (sext 32 v) 14))))
             (dotimes (i +vd-tmus+)
               (when (vd-tmu-selected chip i) (setf (vd-p vd (+ (- j 5) (* 3 i) +vd-s0+) k) x))))))))

(defun vd-vertex-write (vd i v float)
  "vertex coordinate I (0 Ax, 1 Ay ... 5 Cy) in 12.4 ([SST1] 5.3)"
  (declare (type vd vd) (type u8 i) (type u32 v))
  (setf (aref (vd-vtx vd) i) (if float (vd-float-fixed v 4) (sext 16 (ldb (byte 16 0) v)))))

;;; ---- the triangle: its meaning on the abstract state ----------------------------------------
;;; Three immediate vertices in 12.4 (xy-fraction 4), each one's colour, depth and S, T, Q the
;;; plane of the start and gradients at that vertex; the rules VOODOO. The reference draws it
;;; from the start and gradients themselves (raster.lisp).

(defun vd-plane-at (vd p x y)
  "parameter P at the 12.4 point (X, Y): the start (at vertex A) moved by the gradients"
  (declare (type vd vd) (type u8 p) (type s32 x y))
  (let ((ax (aref (vd-vtx vd) 0)) (ay (aref (vd-vtx vd) 1)))
    (vd-s64 (+ (vd-p vd p 0) (ash (+ (vd-s64 (* (- x ax) (vd-p vd p 1))) (vd-s64 (* (- y ay) (vd-p vd p 2)))) -4)))))

(defvdfun vd-gfx-triangle (vd gfx)
  (declare (type vd vd) (type gfx gfx))
  (setf (gs primitive topology) (gfx-code topology triangle-list) (gs immediate count) 3
        (gs coordinates xy-fraction) 4 (gs coordinates offset-x) 0 (gs coordinates offset-y) 0
        (gs raster rules) (gfx-code raster-rules voodoo))
  (dotimes (i 3)
    (let ((x (aref (vd-vtx vd) (* 2 i))) (y (aref (vd-vtx vd) (+ (* 2 i) 1))))
      (macrolet ((c8 (p) `(vd-clamp (ash (vd-plane-at vd ,p x y) -12) 0 255)))
        (setf (gs immediate i x) x (gs immediate i y) y
              (gs immediate i z) (vd-clamp (ash (vd-plane-at vd +vd-z+ x y) -12) 0 #xFFFF)
              (gs immediate i color) (logior (c8 +vd-r+) (ash (c8 +vd-g+) 8) (ash (c8 +vd-b+) 16) (ash (c8 +vd-a+) 24))
              (gs immediate i s) (* (vd-plane-at vd +vd-s0+ x y) (/ 1.0 4294967296.0))
              (gs immediate i tt) (* (vd-plane-at vd +vd-t0+ x y) (/ 1.0 4294967296.0))
              (gs immediate i q) (* (vd-plane-at vd +vd-w0+ x y) (/ 1.0 4294967296.0)))))))

(defvd triangleCMD (:cost :draw)
  (vd-gfx-triangle vd gfx)
  (gfx-draw gfx (gfx-code draw-kind direct) 3 1 0 0 0)
  (vd-triangle vd))

(defvd ftriangleCMD (:cost :draw)
  (vd-gfx-triangle vd gfx)
  (gfx-draw gfx (gfx-code draw-kind direct) 3 1 0 0 0)
  (vd-triangle vd))

;;; ---- the pixel pipeline's state --------------------------------------------------------------

(defun vd-blend-code (k src)
  "alphaMode's blend factor K as a canonical blend-factor ([SST1] 5.18's table): A_COLOR is
   the other side's colour; 15 ASATURATE (source) or A_COLORBEFOREFOG (destination)"
  (declare (type u8 k))
  (case k
    (0 (gfx-code blend-factor zero)) (1 (gfx-code blend-factor src-alpha))
    (2 (if src (gfx-code blend-factor dst-color) (gfx-code blend-factor src-color)))
    (3 (gfx-code blend-factor dst-alpha)) (4 (gfx-code blend-factor one))
    (5 (gfx-code blend-factor one-minus-src-alpha))
    (6 (if src (gfx-code blend-factor one-minus-dst-color) (gfx-code blend-factor one-minus-src-color)))
    (7 (gfx-code blend-factor one-minus-dst-alpha))
    (t (if src (gfx-code blend-factor src-alpha-saturate) (gfx-code blend-factor color-before-fog)))))

(defvd fbzMode
  (vd-store "fbzMode")
  (setf (gs depth test) (vd-field fbzMode depth v) (gs depth write) (vd-field fbzMode aux-write v)
        (gs depth compare) (vd-field fbzMode depth-func v)
        (gs depth kind) (if (= (vd-field fbzMode wbuffer v) 1) (gfx-code depth-kind w-float) (gfx-code depth-kind z))
        (gs depth source-constant) (vd-field fbzMode depth-source v)
        (gs depth-bias enable) (vd-field fbzMode depth-bias v)
        (gs raster dither) (vd-field fbzMode dither v) (gs raster dither-rule) (gfx-code dither-rule ordered)
        (gs raster dither-size) (if (= (vd-field fbzMode dither-2x2 v) 1) 2 4)
        (gs blend 0 write-mask) (if (= (vd-field fbzMode rgb-write v) 1) 7 0)
        (gs chroma-key enable) (vd-field fbzMode chroma v)
        (gs stipple mode) (if (= (vd-field fbzMode stipple v) 0) (gfx-code stipple-mode none)
                              (if (= (vd-field fbzMode stipple-pattern v) 1) (gfx-code stipple-mode pattern)
                                  (gfx-code stipple-mode rotate)))
        (gs coordinates origin-bottom) (vd-field fbzMode y-origin v)
        (gs scissor count) (vd-field fbzMode clip v)))

(defvd alphaMode
  (vd-store "alphaMode")
  (setf (gs alpha-test enable) (vd-field alphaMode alpha-test v)
        (gs alpha-test compare) (vd-field alphaMode alpha-func v)
        (gs alpha-test reference) (* (vd-field alphaMode alpha-ref v) (/ 1.0 255.0))
        (gs blend count) 1
        (gs blend 0 enable) (vd-field alphaMode alpha-blend v)
        (gs blend 0 src-color) (vd-blend-code (vd-field alphaMode src-rgb v) t)
        (gs blend 0 dst-color) (vd-blend-code (vd-field alphaMode dst-rgb v) nil)
        (gs blend 0 color-op) (gfx-code blend-op add)
        (gs blend 0 src-alpha) (vd-blend-code (vd-field alphaMode src-alpha v) t)
        (gs blend 0 dst-alpha) (vd-blend-code (vd-field alphaMode dst-alpha v) nil)
        (gs blend 0 alpha-op) (gfx-code blend-op add)))

(defvd fogMode
  (vd-store "fogMode")
  (setf (gs fog enable) (vd-field fogMode enable v)
        (gs fog source) (cond ((= (vd-field fogMode fogz v) 1) (gfx-code fog-source iterated-depth))
                              ((= (vd-field fogMode fogalpha v) 1) (gfx-code fog-source iterated-alpha))
                              (t (gfx-code fog-source table)))
        (gs fog add-zero) (vd-field fogMode fogadd v) (gs fog mult-zero) (vd-field fogMode fogmult v)
        (gs fog constant) (vd-field fogMode fogconstant v)))

(defvd fogColor
  (vd-store "fogColor")
  (setf (gs fog r) (ldb (byte 8 16) v) (gs fog g) (ldb (byte 8 8) v) (gs fog b) (ldb (byte 8 0) v)))

(defvd zaColor
  (vd-store "zaColor")
  (setf (gs depth constant) (ldb (byte 16 0) v) (gs depth-bias constant) (float (sext 16 (ldb (byte 16 0) v)))))

(defvd chromaKey
  (vd-store "chromaKey")
  (setf (gs chroma-key r) (ldb (byte 8 16) v) (gs chroma-key g) (ldb (byte 8 8) v) (gs chroma-key b) (ldb (byte 8 0) v)))

(defvd stipple
  (vd-store "stipple")
  (setf (gs stipple pattern) v))

;; the clip rectangle ([SST1] 5.21): left 25:16 inclusive, right 9:0 exclusive; low Y and high
;; Y. The Voodoo2's edges are 12 bits ([V2SPEC]: 27:16 and 11:0)
(defvd clipLeftRight
  (vd-store "clipLeftRight")
  (setf (gs scissor 0 x) (ldb (byte +vd-clip-bits+ 16) v)
        (gs scissor 0 width) (max 0 (- (ldb (byte +vd-clip-bits+ 0) v) (ldb (byte +vd-clip-bits+ 16) v)))))
(defvd clipLowYHighY
  (vd-store "clipLowYHighY")
  (setf (gs scissor 0 y) (ldb (byte +vd-clip-bits+ 16) v)
        (gs scissor 0 height) (max 0 (- (ldb (byte +vd-clip-bits+ 0) v) (ldb (byte +vd-clip-bits+ 16) v)))))

;;; fbzColorPath: the colour and alpha combine units as the last stage ([SST1] 5.16)
(defmacro vd-source (sel kind)
  "the combine-source of a select field SEL of KIND :other-rgb (iterated, TREX, color1),
   :other-a (the same alphas), :local-rgb (iterated, color0), :local-a (iterated A, color0's
   A, iterated Z, the Voodoo2's W)"
  (ecase kind
    (:other-rgb `(case ,sel (0 (gfx-code combine-source shade)) (1 (gfx-code combine-source previous))
                   (t (gfx-code combine-source constant1))))
    (:other-a `(case ,sel (0 (gfx-code combine-source shade-alpha)) (1 (gfx-code combine-source previous-alpha))
                 (t (gfx-code combine-source constant1-alpha))))
    (:local-rgb `(if (= ,sel 0) (gfx-code combine-source shade) (gfx-code combine-source constant0)))
    (:local-a `(case ,sel (0 (gfx-code combine-source shade-alpha)) (1 (gfx-code combine-source constant0-alpha))
                 (2 (gfx-code combine-source depth)) (t (gfx-code combine-source w))))))

(defmacro vd-set-stage (i other local aother alocal tex texa cc ca)
  "stage I of the units with packed controls CC (colour) and CA (alpha), of the sources OTHER
   LOCAL A-OTHER A-LOCAL and the factor sources TEX TEXA (mselect 4 and 5)"
  `(let ((zero (gfx-code combine-source zero)))
     (macrolet ((factor (m c-local a-other a-local f4 f5)
                  `(case ,m (0 zero) (1 ,c-local) (2 ,a-other) (3 ,a-local) (4 ,f4) (t ,f5)))
                (add (a c-local a-local) `(case ,a (1 ,c-local) (2 ,a-local) (t zero))))
       (setf (gs stage ,i color-a) (if (= (ldb (byte 1 0) ,cc) 1) zero ,other)
             (gs stage ,i color-b) (if (= (ldb (byte 1 1) ,cc) 1) ,local zero)
             (gs stage ,i color-c) (factor (ldb (byte 3 2) ,cc) ,local ,aother ,alocal ,texa ,tex)
             (gs stage ,i color-c-complement) (- 1 (ldb (byte 1 5) ,cc))
             (gs stage ,i color-d) (add (ldb (byte 2 6) ,cc) ,local ,alocal)
             (gs stage ,i color-invert) (ldb (byte 1 8) ,cc)
             (gs stage ,i alpha-a) (if (= (ldb (byte 1 0) ,ca) 1) zero ,aother)
             (gs stage ,i alpha-b) (if (= (ldb (byte 1 1) ,ca) 1) ,alocal zero)
             (gs stage ,i alpha-c) (factor (ldb (byte 3 2) ,ca) ,alocal ,aother ,alocal ,texa ,texa)
             (gs stage ,i alpha-c-complement) (- 1 (ldb (byte 1 5) ,ca))
             (gs stage ,i alpha-d) (add (ldb (byte 2 6) ,ca) ,alocal ,alocal)
             (gs stage ,i alpha-invert) (ldb (byte 1 8) ,ca)))))

(defvdfun vd-stages-gfx (vd gfx)
  "the stages of the abstract state from fbzColorPath and the TMUs' textureMode: TMU1's, TMU0's
   (when texturing), then the colour path's"
  (declare (type vd vd) (type gfx gfx))
  (let* ((fcp (vd-r vd "fbzColorPath")) (n 0) (tex (= (vd-field fbzColorPath texture-enable fcp) 1)))
    (when tex
      (loop for tmu from (- +vd-tmus+ 1) downto 0
            do (let ((tm (vd-t vd tmu "textureMode"))
                     (texel (if (= tmu 0) (gfx-code combine-source texel0) (gfx-code combine-source texel1)))
                     (texela (if (= tmu 0) (gfx-code combine-source texel0-alpha) (gfx-code combine-source texel1-alpha)))
                     (prev (if (= n 0) (gfx-code combine-source zero) (gfx-code combine-source previous)))
                     (preva (if (= n 0) (gfx-code combine-source zero) (gfx-code combine-source previous-alpha))))
                 (vd-set-stage n prev texel preva texela (gfx-code combine-source lod-fraction)
                               (gfx-code combine-source lod) (vd-tc-color tm) (vd-tc-alpha tm))
                 (incf n))))
    (let ((other (vd-source (vd-field fbzColorPath rgbselect fcp) :other-rgb))
          (aother (vd-source (vd-field fbzColorPath aselect fcp) :other-a))
          (local (vd-source (vd-field fbzColorPath cc-localselect fcp) :local-rgb))
          (alocal (vd-source (vd-field fbzColorPath cca-localselect fcp) :local-a)))
      (vd-set-stage n other local aother alocal (gfx-code combine-source previous)
                    (gfx-code combine-source previous-alpha) (vd-cc-color fcp) (vd-cc-alpha fcp)))
    (setf (gs stage count) (+ n 1))))

(defvd fbzColorPath
  (vd-store "fbzColorPath")
  (vd-stages-gfx vd gfx))

;;; ---- the TMUs ([SST1] 5.50 - 5.53) ----------------------------------------------------------

(defvdfun vd-texture-gfx (vd gfx tmu)
  "texture unit TMU of the abstract state from its registers"
  (declare (type vd vd) (type gfx gfx) (type u8 tmu))
  (let* ((tm (vd-t vd tmu "textureMode")) (tl (vd-t vd tmu "tLOD"))
         (lod (min 8 (ash (vd-field tLOD lodmin tl) -2))) (aspect (vd-field tLOD lod-aspect tl))
         (wider (= (vd-field tLOD lod-s-is-wider tl) 1))
         (w (ash (if wider 256 (ash 256 (- aspect))) (- lod))) (h (ash (if wider (ash 256 (- aspect)) 256) (- lod))))
    (setf (gs texture tmu enable) 1 (gs texture tmu kind) (gfx-code texture-kind d2)
          (gs texture tmu format) (+ +vd-format-base+ (vd-field textureMode tformat tm))
          (gs texture tmu address) (+ (* tmu +vd-tex-bytes+) (vd-lod-offset vd tmu lod))
          (gs texture tmu layout) (gfx-code texture-layout linear)
          (gs texture tmu width) (max w 1) (gs texture tmu height) (max h 1)
          (gs texture tmu pitch) (* (max w 1) (vd-tex-bpp (vd-field textureMode tformat tm)))
          (gs texture tmu levels) (+ 1 (- (min 8 (ash (vd-field tLOD lodmax tl) -2)) lod))
          (gs sampler tmu address-u) (if (= (vd-field textureMode tclamps tm) 1) (gfx-code address-mode clamp-to-edge)
                                         (gfx-code address-mode repeat))
          (gs sampler tmu address-v) (if (= (vd-field textureMode tclampt tm) 1) (gfx-code address-mode clamp-to-edge)
                                         (gfx-code address-mode repeat))
          (gs coordinates perspective) (vd-field textureMode tpersp-st tm))))

(defmacro defvd-tmu (register)
  `(defvd ,register
     (dotimes (i +vd-tmus+)
       (when (vd-tmu-selected chip i)
         (setf (vd-t vd i ,(string register)) v)
         (vd-texture-gfx vd gfx i)))
     (vd-stages-gfx vd gfx)))
(defvd-tmu textureMode)
(defvd-tmu tLOD)
(defvd-tmu texBaseAddr)
(defvd-tmu tDetail)
(defvd-tmu texBaseAddr_1)
(defvd-tmu texBaseAddr_2)
(defvd-tmu texBaseAddr_3_8)

(defvd trexInit0
  (dotimes (i +vd-tmus+)
    (when (vd-tmu-selected chip i) (setf (vd-t vd i "trexInit0") v))))
(defvd trexInit1
  (dotimes (i +vd-tmus+)
    (when (vd-tmu-selected chip i) (setf (vd-t vd i "trexInit1") v))))
(defvd nccTable0
  (dotimes (i +vd-tmus+)
    (when (vd-tmu-selected chip i) (setf (vd-t vd i "nccTable0") v))))
(defvd nccTable1
  (dotimes (i +vd-tmus+)
    (when (vd-tmu-selected chip i) (setf (vd-t vd i "nccTable1") v))))

;;; ---- vertex, start, gradient, and fog table registers ([SST1] 5.3 - 5.15, 5.36) -------------

(defvd vertexAx (vd-vertex-write vd 0 v nil))
(defvd vertexAy (vd-vertex-write vd 1 v nil))
(defvd vertexBx (vd-vertex-write vd 2 v nil))
(defvd vertexBy (vd-vertex-write vd 3 v nil))
(defvd vertexCx (vd-vertex-write vd 4 v nil))
(defvd vertexCy (vd-vertex-write vd 5 v nil))
(defvd startR (vd-param-write vd 0 0 v chip nil))
(defvd startG (vd-param-write vd 1 0 v chip nil))
(defvd startB (vd-param-write vd 2 0 v chip nil))
(defvd startZ (vd-param-write vd 3 0 v chip nil))
(defvd startA (vd-param-write vd 4 0 v chip nil))
(defvd startS (vd-param-write vd 5 0 v chip nil))
(defvd startT (vd-param-write vd 6 0 v chip nil))
(defvd startW (vd-param-write vd 7 0 v chip nil))
(defvd dRdX (vd-param-write vd 0 1 v chip nil))
(defvd dGdX (vd-param-write vd 1 1 v chip nil))
(defvd dBdX (vd-param-write vd 2 1 v chip nil))
(defvd dZdX (vd-param-write vd 3 1 v chip nil))
(defvd dAdX (vd-param-write vd 4 1 v chip nil))
(defvd dSdX (vd-param-write vd 5 1 v chip nil))
(defvd dTdX (vd-param-write vd 6 1 v chip nil))
(defvd dWdX (vd-param-write vd 7 1 v chip nil))
(defvd dRdY (vd-param-write vd 0 2 v chip nil))
(defvd dGdY (vd-param-write vd 1 2 v chip nil))
(defvd dBdY (vd-param-write vd 2 2 v chip nil))
(defvd dZdY (vd-param-write vd 3 2 v chip nil))
(defvd dAdY (vd-param-write vd 4 2 v chip nil))
(defvd dSdY (vd-param-write vd 5 2 v chip nil))
(defvd dTdY (vd-param-write vd 6 2 v chip nil))
(defvd dWdY (vd-param-write vd 7 2 v chip nil))
(defvd fvertexAx (vd-vertex-write vd 0 v t))
(defvd fvertexAy (vd-vertex-write vd 1 v t))
(defvd fvertexBx (vd-vertex-write vd 2 v t))
(defvd fvertexBy (vd-vertex-write vd 3 v t))
(defvd fvertexCx (vd-vertex-write vd 4 v t))
(defvd fvertexCy (vd-vertex-write vd 5 v t))
(defvd fstartR (vd-param-write vd 0 0 v chip t))
(defvd fstartG (vd-param-write vd 1 0 v chip t))
(defvd fstartB (vd-param-write vd 2 0 v chip t))
(defvd fstartZ (vd-param-write vd 3 0 v chip t))
(defvd fstartA (vd-param-write vd 4 0 v chip t))
(defvd fstartS (vd-param-write vd 5 0 v chip t))
(defvd fstartT (vd-param-write vd 6 0 v chip t))
(defvd fstartW (vd-param-write vd 7 0 v chip t))
(defvd fdRdX (vd-param-write vd 0 1 v chip t))
(defvd fdGdX (vd-param-write vd 1 1 v chip t))
(defvd fdBdX (vd-param-write vd 2 1 v chip t))
(defvd fdZdX (vd-param-write vd 3 1 v chip t))
(defvd fdAdX (vd-param-write vd 4 1 v chip t))
(defvd fdSdX (vd-param-write vd 5 1 v chip t))
(defvd fdTdX (vd-param-write vd 6 1 v chip t))
(defvd fdWdX (vd-param-write vd 7 1 v chip t))
(defvd fdRdY (vd-param-write vd 0 2 v chip t))
(defvd fdGdY (vd-param-write vd 1 2 v chip t))
(defvd fdBdY (vd-param-write vd 2 2 v chip t))
(defvd fdZdY (vd-param-write vd 3 2 v chip t))
(defvd fdAdY (vd-param-write vd 4 2 v chip t))
(defvd fdSdY (vd-param-write vd 5 2 v chip t))
(defvd fdTdY (vd-param-write vd 6 2 v chip t))
(defvd fdWdY (vd-param-write vd 7 2 v chip t))

(defun vd-fogtab-write (vd slot v)
  "write fogTable word SLOT (0..31): two entries (2*SLOT and 2*SLOT+1)"
  (declare (type vd vd) (type u8 slot) (type u32 v))
  (let ((n (* 2 slot)))
    (setf (aref (vd-fogtab vd) n) (logior (ash (ldb (byte 8 8) v) 8) (ldb (byte 8 0) v))
          (aref (vd-fogtab vd) (+ n 1)) (logior (ash (ldb (byte 8 24) v) 8) (ldb (byte 8 16) v)))
    (setf (gfx-ref (vd-gfx vd) fog-table n value) (ldb (byte 8 8) v)
          (gfx-ref (vd-gfx vd) fog-table n delta) (ldb (byte 8 0) v)
          (gfx-ref (vd-gfx vd) fog-table (+ n 1) value) (ldb (byte 8 24) v)
          (gfx-ref (vd-gfx vd) fog-table (+ n 1) delta) (ldb (byte 8 16) v)))
  nil)

(defvd fogTable
  (vd-fogtab-write vd 0 v))

;;; ---- additional state, video, init, counters, interrupts, CMDFIFO ----------------------------

(defvd lfbMode (vd-store "lfbMode"))
(defvd color0 (vd-store "color0"))
(defvd color1 (vd-store "color1"))
(defvd chromaRange (vd-store-if "chromaRange"))

;; read-only status, performance counters, retrace counters, and reserved slots: writes ignored
(defvd status nil)
(defvd reserved nil)
(defvd fbiPixelsIn nil)
(defvd fbiChromaFail nil)
(defvd fbiZfuncFail nil)
(defvd fbiAfuncFail nil)
(defvd fbiPixelsOut nil)
(defvd fbiSwapHistory nil)
(defvd fbiTrianglesOut nil)
(defvd vRetrace nil)
(defvd hvRetrace nil)

;; video timing, board initialization, CLUT, DAC, borders
(defvd fbiInit0
  (vd-store "fbiInit0")
  (when (logbitp 1 v) (setf (vd-setup-cnt vd) 0 (vd-blt-active vd) 0)))
(defvd fbiInit1 (vd-store "fbiInit1"))
(defvd fbiInit2 (vd-store "fbiInit2"))
(defvd fbiInit3 (vd-store "fbiInit3"))
(defvd fbiInit4 (vd-store "fbiInit4"))
(defvd fbiInit5 (vd-store-if "fbiInit5"))
(defvd fbiInit6 (vd-store-if "fbiInit6"))
(defvd fbiInit7 (vd-store-if "fbiInit7"))
(defvd hSync (vd-store "hSync"))
(defvd vSync (vd-store "vSync"))
(defvd backPorch (vd-store "backPorch"))
(defvd videoDimensions (vd-store "videoDimensions"))
(defvd maxRgbDelta (vd-store "maxRgbDelta"))
(defvd hBorder (vd-store-if "hBorder"))
(defvd vBorder (vd-store-if "vBorder"))
(defvd borderColor (vd-store-if "borderColor"))
(defvd dacData (vd-store "dacData"))
(defvd clutData
  (vd-store "clutData")
  (let ((idx (ldb (byte 6 24) v)))
    (when (< idx 33) (setf (aref (vd-clut vd) idx) (logand v #xFFFFFF)))))

;; Voodoo2 interrupt status/control ([V2SPEC] 5.2, 5.30)
(defvd intrCtrl
  (let* ((old (vd-r-if vd "intrCtrl"))
         (en (ldb (byte 6 0) v))
         ;; writing 0 to a generated status bit (11:6) clears it; tag (19:12) is read-only
         (gen (logand (ldb (byte 6 6) old) (ldb (byte 6 6) v)))
         (tag (ldb (byte 8 12) old))
         (pin (if (/= (logand en gen) 0) 0 1))
         (nv (logior en (ash gen 6) (ash tag 12) (ash pin 31))))
    (declare (type u32 old en gen tag pin nv))
    (let ((v nv)) (vd-store-if "intrCtrl"))))

(defvd userIntrCMD
  (vd-store-if "userIntrCMD")
  (when (logbitp 0 v)
    (let* ((old (vd-r-if vd "intrCtrl"))
           (en (ldb (byte 6 0) old))
           (gen (logior (ldb (byte 6 6) old) (ash 1 5)))
           (tag (ldb (byte 8 2) v))
           (pin (if (/= (logand en gen) 0) 0 1))
           (nv (logior en (ash gen 6) (ash tag 12) (ash pin 31))))
      (declare (type u32 old en gen tag pin nv))
      (let ((v nv)) (vd-store-if "intrCtrl")))))

;; Voodoo2 Command FIFO registers ([V2SPEC] 5.60 - 5.66)
(defvd cmdFifoBaseAddr (vd-store-if "cmdFifoBaseAddr"))
(defvd cmdFifoRdPtr (vd-store-if "cmdFifoRdPtr"))
(defvd cmdFifoAMin (vd-store-if "cmdFifoAMin"))
(defvd cmdFifoAMax (vd-store-if "cmdFifoAMax"))
(defvd cmdFifoDepth (vd-store-if "cmdFifoDepth"))
(defvd cmdFifoHoles (vd-store-if "cmdFifoHoles"))
(defvd cmdFifoBump
  (vd-store-if "cmdFifoBump")
  (let ((v (wrap 16 (+ (vd-r-if vd "cmdFifoDepth") (ldb (byte 16 0) v)))))
    (vd-store-if "cmdFifoDepth")))

;;; ---- Voodoo2 hardware triangle setup unit ([V2SPEC] 5.69 - 5.85) ----------------------------

(defun vd-setup-copy-slot (vd dst src)
  (declare (type vd vd) (type u8 dst src))
  (let ((d (* 16 dst)) (s (* 16 src)))
    (dotimes (i 14) (setf (aref (vd-setup vd) (+ d i)) (aref (vd-setup vd) (+ s i)))))
  nil)

(defun vd-setup-attr (vd slot idx)
  (declare (type vd vd) (type u8 slot idx))
  (bits-f32 (aref (vd-setup vd) (+ (* 16 slot) idx))))

(defun vd-setup-plane (vd param chip attr-idx sa sb sc dx10 dy10 dx20 dy20 inv-area)
  "compute start (at sorted top vertex SA), d/dx, d/dy for setup attribute ATTR-IDX"
  (declare (type vd vd) (type u8 param chip attr-idx sa sb sc) (type single-float dx10 dy10 dx20 dy20 inv-area))
  (let* ((p0 (vd-setup-attr vd sa attr-idx))
         (p1 (vd-setup-attr vd sb attr-idx))
         (p2 (vd-setup-attr vd sc attr-idx))
         (dp01 (- p1 p0))
         (dp02 (- p2 p0))
         (dpdx (* (- (* dp01 dy20) (* dp02 dy10)) inv-area))
         (dpdy (* (- (* dp02 dx10) (* dp01 dx20)) inv-area)))
    (vd-param-write vd param 0 (f32-bits p0) chip t)
    (vd-param-write vd param 1 (f32-bits dpdx) chip t)
    (vd-param-write vd param 2 (f32-bits dpdy) chip t))
  nil)

(defvdfun vd-setup-draw (vd gfx)
  "Voodoo2 sDrawTriCMD: advance vertex ring, sort vertices by Y, compute plane equations, cull, and rasterize"
  (declare (type vd vd) (type gfx gfx))
  (let ((mode (vd-r-if vd "sSetupMode")) (cnt (vd-setup-cnt vd)))
    (declare (type u32 mode) (type u8 cnt))
    (cond ((= cnt 0)
           (vd-setup-copy-slot vd 1 0)
           (setf (vd-setup-cnt vd) 1 (vd-setup-parity vd) 0))
          ((= cnt 1)
           (vd-setup-copy-slot vd 2 0)
           (setf (vd-setup-cnt vd) 2))
          (t
           (vd-setup-copy-slot vd 3 0)
           (let* ((x0 (vd-setup-attr vd 1 0)) (y0 (vd-setup-attr vd 1 1))
                  (x1 (vd-setup-attr vd 2 0)) (y1 (vd-setup-attr vd 2 1))
                  (x2 (vd-setup-attr vd 3 0)) (y2 (vd-setup-attr vd 3 1))
                  (area0 (- (* (- x1 x0) (- y2 y0)) (* (- x2 x0) (- y1 y0))))
                  (fan (logbitp 16 mode))
                  (cull (logbitp 17 mode))
                  (cull-neg (logbitp 18 mode))
                  (no-pp (logbitp 19 mode))
                  (sign-area (if (and (not fan) (not no-pp) (= (vd-setup-parity vd) 1)) (- area0) area0)))
             (unless (or (= area0 0.0) (and cull (if cull-neg (< sign-area 0.0) (> sign-area 0.0))))
               ;; sort slots (1, 2, 3) by Y ascending so Ay <= By <= Cy for vd-triangle ([V2SPEC] 5.69)
               (let ((sa 1) (sb 2) (sc 3))
                 (declare (type u8 sa sb sc))
                 (when (> (vd-setup-attr vd sa 1) (vd-setup-attr vd sb 1)) (rotatef sa sb))
                 (when (> (vd-setup-attr vd sb 1) (vd-setup-attr vd sc 1)) (rotatef sb sc))
                 (when (> (vd-setup-attr vd sa 1) (vd-setup-attr vd sb 1)) (rotatef sa sb))
                 (let* ((ax (vd-setup-attr vd sa 0)) (ay (vd-setup-attr vd sa 1))
                        (bx (vd-setup-attr vd sb 0)) (by (vd-setup-attr vd sb 1))
                        (cx (vd-setup-attr vd sc 0)) (cy (vd-setup-attr vd sc 1))
                        (dx10 (- bx ax)) (dy10 (- by ay))
                        (dx20 (- cx ax)) (dy20 (- cy ay))
                        (area (- (* dx10 dy20) (* dx20 dy10)))
                        (inv-area (/ 1.0 area)))
                   (vd-vertex-write vd 0 (aref (vd-setup vd) (+ (* 16 sa) 0)) t)
                   (vd-vertex-write vd 1 (aref (vd-setup vd) (+ (* 16 sa) 1)) t)
                   (vd-vertex-write vd 2 (aref (vd-setup vd) (+ (* 16 sb) 0)) t)
                   (vd-vertex-write vd 3 (aref (vd-setup vd) (+ (* 16 sb) 1)) t)
                   (vd-vertex-write vd 4 (aref (vd-setup vd) (+ (* 16 sc) 0)) t)
                   (vd-vertex-write vd 5 (aref (vd-setup vd) (+ (* 16 sc) 1)) t)
                   (when (logbitp 0 mode) ; RGB
                     (vd-setup-plane vd 0 1 2 sa sb sc dx10 dy10 dx20 dy20 inv-area)
                     (vd-setup-plane vd 1 1 3 sa sb sc dx10 dy10 dx20 dy20 inv-area)
                     (vd-setup-plane vd 2 1 4 sa sb sc dx10 dy10 dx20 dy20 inv-area))
                   (when (logbitp 1 mode) ; Alpha
                     (vd-setup-plane vd 4 1 5 sa sb sc dx10 dy10 dx20 dy20 inv-area))
                   (when (logbitp 2 mode) ; Z
                     (vd-setup-plane vd 3 1 6 sa sb sc dx10 dy10 dx20 dy20 inv-area))
                   (when (logbitp 3 mode) ; Wb (FBI)
                     (vd-setup-plane vd 7 1 7 sa sb sc dx10 dy10 dx20 dy20 inv-area))
                   (when (logbitp 4 mode) ; W0 (TMU0)
                     (vd-setup-plane vd 7 2 8 sa sb sc dx10 dy10 dx20 dy20 inv-area))
                   (when (logbitp 5 mode) ; S0, T0 (TMU0)
                     (vd-setup-plane vd 5 2 9 sa sb sc dx10 dy10 dx20 dy20 inv-area)
                     (vd-setup-plane vd 6 2 10 sa sb sc dx10 dy10 dx20 dy20 inv-area))
                   (when (logbitp 6 mode) ; W1 (TMU1)
                     (vd-setup-plane vd 7 4 11 sa sb sc dx10 dy10 dx20 dy20 inv-area))
                   (when (logbitp 7 mode) ; S1, T1 (TMU1)
                     (vd-setup-plane vd 5 4 12 sa sb sc dx10 dy10 dx20 dy20 inv-area)
                     (vd-setup-plane vd 6 4 13 sa sb sc dx10 dy10 dx20 dy20 inv-area))
                   (vd-gfx-triangle vd gfx)
                   (gfx-draw gfx (gfx-code draw-kind direct) 3 1 0 0 0)
                   (vd-triangle vd))))
             ;; advance strip or fan vertex ring
             (if fan
                 (vd-setup-copy-slot vd 2 3)
                 (progn
                   (vd-setup-copy-slot vd 1 2)
                   (vd-setup-copy-slot vd 2 3)
                   (setf (vd-setup-parity vd) (logxor 1 (vd-setup-parity vd)))))))))
  nil)

(defvd sSetupMode (vd-store-if "sSetupMode"))
(defvd sVx (setf (aref (vd-setup vd) 0) v))
(defvd sVy (setf (aref (vd-setup vd) 1) v))
(defvd sARGB
  (setf (aref (vd-setup vd) 5) (f32-bits (float (ldb (byte 8 24) v) 1.0))
        (aref (vd-setup vd) 2) (f32-bits (float (ldb (byte 8 16) v) 1.0))
        (aref (vd-setup vd) 3) (f32-bits (float (ldb (byte 8 8) v) 1.0))
        (aref (vd-setup vd) 4) (f32-bits (float (ldb (byte 8 0) v) 1.0))))
(defvd sRed (setf (aref (vd-setup vd) 2) v))
(defvd sGreen (setf (aref (vd-setup vd) 3) v))
(defvd sBlue (setf (aref (vd-setup vd) 4) v))
(defvd sAlpha (setf (aref (vd-setup vd) 5) v))
(defvd sVz (setf (aref (vd-setup vd) 6) v))
(defvd sWb (setf (aref (vd-setup vd) 7) v))
(defvd sWtmu0 (setf (aref (vd-setup vd) 8) v (aref (vd-setup vd) 11) v))
(defvd sS/W0 (setf (aref (vd-setup vd) 9) v (aref (vd-setup vd) 12) v))
(defvd sT/W0 (setf (aref (vd-setup vd) 10) v (aref (vd-setup vd) 13) v))
(defvd sWtmu1 (setf (aref (vd-setup vd) 11) v))
(defvd sS/Wtmu1 (setf (aref (vd-setup vd) 12) v))
(defvd sT/Wtmu1 (setf (aref (vd-setup vd) 13) v))
(defvd sBeginTriCMD
  (vd-setup-copy-slot vd 1 0)
  (setf (vd-setup-cnt vd) 1 (vd-setup-parity vd) 0))
(defvd sDrawTriCMD (:cost :draw)
  (vd-setup-draw vd gfx))

;;; ---- Voodoo2 2D BitBLT engine ([V2SPEC] 5.93 - 5.105) ---------------------------------------

(defun vd-blt-rop (rop s d)
  "apply 4-bit Voodoo2 ROP truth table to 16-bit source S and destination D"
  (declare (type u8 rop) (type u16 s d))
  (logior (if (logbitp 0 rop) (logand (lognot s) (lognot d) #xFFFF) 0)
          (if (logbitp 1 rop) (logand (lognot s) d #xFFFF) 0)
          (if (logbitp 2 rop) (logand s (lognot d) #xFFFF) 0)
          (if (logbitp 3 rop) (logand s d) 0)))

(defun vd-blt-chroma-hit (px range)
  "is 16-bit RGB565 pixel PX inside [min, max] of bltSrc/DstChromaRange?"
  (declare (type u16 px) (type u32 range))
  (let ((r (ldb (byte 5 11) px)) (g (ldb (byte 6 5) px)) (b (ldb (byte 5 0) px)))
    (and (>= b (ldb (byte 5 0) range)) (<= b (ldb (byte 5 16) range))
         (>= g (ldb (byte 6 5) range)) (<= g (ldb (byte 6 21) range))
         (>= r (ldb (byte 5 11) range)) (<= r (ldb (byte 5 27) range)))))

(defun vd-blt-word-idx (base stride tiled x y)
  "16-bit word index into vd-fb for BitBLT pixel (X, Y)"
  (declare (type u32 base stride) (type u8 tiled) (type s32 x y))
  (let ((row-words (if (= tiled 1) (* 32 (logand stride #x3F)) (ash (logand stride #xFF8) -1)))
        (base-words (if (= tiled 1) (* (logand base #x3FF) 32 (logand stride #x3F)) (ash (logand base #x3FFFF8) -1))))
    (+ base-words (* y row-words) x)))

(defun vd-blt-write-px (vd dst-base dst-stride dst-tiled x y src-px cmd rops)
  "write one BitBLT pixel at (X, Y) with clipping, src/dst chroma-range, and 4-table ROP"
  (declare (type vd vd) (type u32 dst-base dst-stride cmd rops) (type u8 dst-tiled) (type s32 x y) (type u16 src-px))
  (when (and (>= x 0) (>= y 0))
    (let ((clip-ok t))
      (when (logbitp 16 cmd)
        (let ((cx (vd-r-if vd "bltClipX")) (cy (vd-r-if vd "bltClipY")))
          (when (or (< x (ldb (byte 12 16) cx)) (>= x (ldb (byte 12 0) cx))
                    (< y (ldb (byte 12 16) cy)) (>= y (ldb (byte 12 0) cy)))
            (setq clip-ok nil))))
      (when clip-ok
        (let ((wi (vd-blt-word-idx dst-base dst-stride dst-tiled x y)))
          (when (and (>= wi 0) (< wi +vd-fb-words+))
            (let* ((dst-px (aref (vd-fb vd) wi))
                   (sc (if (and (logbitp 10 cmd) (vd-blt-chroma-hit src-px (vd-r-if vd "bltSrcChromaRange"))) 2 0))
                   (dc (if (and (logbitp 12 cmd) (vd-blt-chroma-hit dst-px (vd-r-if vd "bltDstChromaRange"))) 1 0))
                   (rop (ldb (byte 4 (* 4 (logior sc dc))) rops)))
              (setf (aref (vd-fb vd) wi) (vd-blt-rop rop src-px dst-px))))))))
  nil)

(defun vd-blt-exec (vd)
  "execute the Voodoo2 2D BitBLT command in bltCommand ([V2SPEC] 5.93)"
  (declare (type vd vd))
  (let* ((cmd (vd-r-if vd "bltCommand"))
         (op (ldb (byte 3 0) cmd))
         (sz (vd-r-if vd "bltSize"))
         (sx-raw (sext 12 (ldb (byte 12 0) sz)))
         (sy-raw (sext 12 (ldb (byte 12 16) sz)))
         (w (+ (abs sx-raw) 1))
         (h (+ (abs sy-raw) 1))
         (step-x (if (< sx-raw 0) -1 1))
         (step-y (if (< sy-raw 0) -1 1))
         (sxy (vd-r-if vd "bltSrcXY"))
         (dxy (vd-r-if vd "bltDstXY"))
         (src-x0 (ldb (byte 11 0) sxy)) (src-y0 (ldb (byte 11 16) sxy))
         (dst-x0 (ldb (byte 11 0) dxy)) (dst-y0 (ldb (byte 11 16) dxy))
         (strides (vd-r-if vd "bltXYStrides"))
         (src-base (vd-r-if vd "bltSrcBaseAddr")) (dst-base (vd-r-if vd "bltDstBaseAddr"))
         (src-stride (ldb (byte 12 0) strides)) (dst-stride (ldb (byte 12 16) strides))
         (src-tiled (ldb (byte 1 14) cmd)) (dst-tiled (ldb (byte 1 15) cmd))
         (rops (vd-r-if vd "bltRop"))
         (fg (ldb (byte 16 0) (vd-r-if vd "bltColor"))))
    (case op
      (0 ; Screen-to-Screen BLT
       (setf (vd-blt-active vd) 0)
       (dotimes (j h)
         (let ((sy (+ src-y0 (* j step-y))) (dy (+ dst-y0 (* j step-y))))
           (dotimes (i w)
             (let* ((sx (+ src-x0 (* i step-x))) (dx (+ dst-x0 (* i step-x)))
                    (si (vd-blt-word-idx src-base src-stride src-tiled sx sy))
                    (px (if (and (>= sx 0) (>= sy 0) (>= si 0) (< si +vd-fb-words+)) (aref (vd-fb vd) si) 0)))
               (vd-blt-write-px vd dst-base dst-stride dst-tiled dx dy px cmd rops))))))
      (1 ; CPU-to-Screen BLT (arm bltData stream)
       (setf (vd-blt-active vd) 1 (vd-blt-cur-x vd) 0 (vd-blt-cur-y vd) 0))
      (2 ; Rectangle Fill
       (setf (vd-blt-active vd) 0)
       (dotimes (j h)
         (let ((dy (+ dst-y0 (* j step-y))))
           (dotimes (i w)
             (vd-blt-write-px vd dst-base dst-stride dst-tiled (+ dst-x0 (* i step-x)) dy fg cmd rops)))))
      (3 ; Screen-to-Screen Stretch BLT
       (setf (vd-blt-active vd) 0)
       (let ((sw (max 1 (ldb (byte 11 0) sxy))) (sh (max 1 (ldb (byte 11 16) sxy))))
         (dotimes (j h)
           (let ((sy (truncate (* j sh) h)) (dy (+ dst-y0 (* j step-y))))
             (dotimes (i w)
               (let* ((sx (truncate (* i sw) w)) (dx (+ dst-x0 (* i step-x)))
                      (si (vd-blt-word-idx src-base src-stride src-tiled sx sy))
                      (px (if (and (>= si 0) (< si +vd-fb-words+)) (aref (vd-fb vd) si) 0)))
                 (vd-blt-write-px vd dst-base dst-stride dst-tiled dx dy px cmd rops)))))))))
  nil)

(defun vd-blt-feed (vd data)
  "feed one 32-bit word (two 16-bit pixels) into an active CPU-to-Screen BitBLT"
  (declare (type vd vd) (type u32 data))
  (when (= (vd-blt-active vd) 1)
    (let* ((cmd (vd-r-if vd "bltCommand"))
           (sz (vd-r-if vd "bltSize"))
           (w (+ (abs (sext 12 (ldb (byte 12 0) sz))) 1))
           (h (+ (abs (sext 12 (ldb (byte 12 16) sz))) 1))
           (dxy (vd-r-if vd "bltDstXY"))
           (dst-x0 (ldb (byte 11 0) dxy)) (dst-y0 (ldb (byte 11 16) dxy))
           (dst-base (vd-r-if vd "bltDstBaseAddr"))
           (dst-stride (ldb (byte 12 16) (vd-r-if vd "bltXYStrides")))
           (dst-tiled (ldb (byte 1 15) cmd))
           (rops (vd-r-if vd "bltRop"))
           (w0 (if (logbitp 9 cmd) (logior (ash (ldb (byte 16 0) data) 16) (ldb (byte 16 16) data)) data))
           (w1 (if (logbitp 8 cmd)
                   (logior (ash (ldb (byte 8 0) w0) 8) (ldb (byte 8 8) w0)
                           (ash (ldb (byte 8 16) w0) 24) (ash (ldb (byte 8 24) w0) 16))
                   w0)))
      (dotimes (k 2)
        (when (< (vd-blt-cur-y vd) h)
          (let ((px (if (= k 0) (ldb (byte 16 0) w1) (ldb (byte 16 16) w1))))
            (vd-blt-write-px vd dst-base dst-stride dst-tiled
                             (+ dst-x0 (vd-blt-cur-x vd)) (+ dst-y0 (vd-blt-cur-y vd)) px cmd rops))
          (setf (vd-blt-cur-x vd) (+ (vd-blt-cur-x vd) 1))
          (when (>= (vd-blt-cur-x vd) w)
            (setf (vd-blt-cur-x vd) 0 (vd-blt-cur-y vd) (+ (vd-blt-cur-y vd) 1))
            (when (>= (vd-blt-cur-y vd) h) (setf (vd-blt-active vd) 0)))))))
  nil)

(defvd bltSrcBaseAddr (vd-store-if "bltSrcBaseAddr"))
(defvd bltDstBaseAddr (vd-store-if "bltDstBaseAddr"))
(defvd bltXYStrides (vd-store-if "bltXYStrides"))
(defvd bltSrcChromaRange (vd-store-if "bltSrcChromaRange"))
(defvd bltDstChromaRange (vd-store-if "bltDstChromaRange"))
(defvd bltClipX (vd-store-if "bltClipX"))
(defvd bltClipY (vd-store-if "bltClipY"))
(defvd bltSrcXY (vd-store-if "bltSrcXY"))
(defvd bltDstXY
  (vd-store-if "bltDstXY")
  (when (logbitp 31 v) (vd-blt-exec vd)))
(defvd bltSize
  (vd-store-if "bltSize")
  (when (logbitp 31 v) (vd-blt-exec vd)))
(defvd bltRop (vd-store-if "bltRop"))
(defvd bltColor (vd-store-if "bltColor"))
(defvd bltCommand
  (vd-store-if "bltCommand")
  (when (logbitp 31 v) (vd-blt-exec vd)))
(defvd bltData
  (vd-blt-feed vd v))

;;; ---- commands --------------------------------------------------------------------------------

(defvd fastfillCMD (:cost :fill)
  (let* ((fbz (vd-r vd "fbzMode")) (c1 (vd-r vd "color1")) (lr (vd-r vd "clipLeftRight")) (ly (vd-r vd "clipLowYHighY")))
    (gfx-clear gfx (logior (vd-field fbzMode rgb-write fbz) (ash (vd-field fbzMode aux-write fbz) 1)) 0
               (* (ldb (byte 8 16) c1) (/ 1.0 255.0)) (* (ldb (byte 8 8) c1) (/ 1.0 255.0))
               (* (ldb (byte 8 0) c1) (/ 1.0 255.0)) (* (ldb (byte 8 24) c1) (/ 1.0 255.0))
               (* (ldb (byte 16 0) (vd-r vd "zaColor")) (/ 1.0 65535.0)) 0
               (ldb (byte +vd-clip-bits+ 16) lr) (ldb (byte +vd-clip-bits+ 16) ly)
               (max 0 (- (ldb (byte +vd-clip-bits+ 0) lr) (ldb (byte +vd-clip-bits+ 16) lr)))
               (max 0 (- (ldb (byte +vd-clip-bits+ 0) ly) (ldb (byte +vd-clip-bits+ 16) ly))))
    (vd-fastfill vd)))

(defvd swapbufferCMD (:cost :swap)
  (setf (vd-front vd) (logxor 1 (vd-front vd)) (vd-swaps vd) (wrap 32 (+ (vd-swaps vd) 1)))
  (let ((v (logior (wrap 32 (ash (vd-r-if vd "fbiSwapHistory") 4)) (logand (vd-swaps vd) #xF))))
    (vd-store-if "fbiSwapHistory"))
  (let ((dims (vd-r vd "videoDimensions")))
    (gfx-flip gfx (vd-front vd) (* 2 (vd-buffer-base vd (vd-front vd)))
              (+ 1 (ldb (byte 10 0) dims)) (ldb (byte 10 16) dims) (* 2 (vd-row-pixels vd)) #x1400A)))

(defvd nopCMD (:cost :state)
  (when (= (vd-field nopCMD clear-counters v) 1)
    (setf (vd-pixels-in vd) 0 (vd-chroma-fail vd) 0 (vd-zfunc-fail vd) 0 (vd-afunc-fail vd) 0 (vd-pixels-out vd) 0)))


;;; ---- the decoder -----------------------------------------------------------------------------

(defmacro define-vd-write ()
  (let* ((rows (vd-registers (vd-build-table)))
         (fog-idx (vd-reg-index "fogTable"))
         (ncc0-first (ash (second (vd-find-register (vd-build-table) "nccTable0")) -2))
         (ncc0-last (ash (third (vd-find-register (vd-build-table) "nccTable0")) -2))
         (ncc1-first (ash (second (vd-find-register (vd-build-table) "nccTable1")) -2))
         (ncc1-last (ash (third (vd-find-register (vd-build-table) "nccTable1")) -2))
         (clauses nil))
    (dolist (r rows)
      (let ((name (first r)) (first (ash (second r) -2)) (last (ash (third r) -2)))
        (unless (or (and (>= first 2) (<= first 31))
                    (and (>= first 34) (<= first 63))
                    (= first fog-idx)
                    (= first ncc0-first)
                    (= first ncc1-first)
                    (string-equal name "reserved"))
          (when (vd-sem name)
            (push `(,(if (= first last) first (loop for i from first to last collect i))
                    (,(vd-sem-fn name) vd data chip))
                  clauses)))))
    `(defun vd-write (vd addr data)
       "a 32-bit write of the register space at byte ADDR: the instruction of its register"
       (declare (type vd vd) (type u32 addr data))
       (let ((chip (ldb (byte 4 10) addr)) (idx (ldb (byte 8 2) addr)))
         (when (and (= (vd-field fbiInit3 remap (vd-r vd "fbiInit3")) 1) (logbitp 21 addr))
           (vd-refuse vd remap))
         (cond
           ;; vertices, starts and gradients: integer then float forms
           ((and (>= idx 2) (<= idx 7)) (vd-vertex-write vd (- idx 2) data nil))
           ((and (>= idx 8) (<= idx 31)) (vd-param-write vd (logand (- idx 8) 7) (floor (- idx 8) 8) data chip nil))
           ((and (>= idx 34) (<= idx 39)) (vd-vertex-write vd (- idx 34) data t))
           ((and (>= idx 40) (<= idx 63)) (vd-param-write vd (logand (- idx 40) 7) (floor (- idx 40) 8) data chip t))
           ((and (>= idx ,fog-idx) (< idx ,(+ fog-idx 32)))
            (vd-fogtab-write vd (- idx ,fog-idx) data))
           ((or (and (>= idx ,ncc0-first) (<= idx ,ncc0-last))
                (and (>= idx ,ncc1-first) (<= idx ,ncc1-last)))
            (dotimes (i +vd-tmus+)
              (when (vd-tmu-selected chip i) (setf (aref (vd-treg vd) (+ (* 256 i) idx)) data))))
           (t
            (when (or (= chip 0) (logbitp 0 chip)) (setf (aref (vd-reg vd) idx) data))
            (case idx
              ,@(reverse clauses)
              (t nil))))
         nil))))
(define-vd-write)
