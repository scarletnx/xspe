;;;; pixel.lisp - the Voodoo's pixel as an ISA: one instruction for each rule, its word the register that rules it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A pixel goes through [SST1] 3's order (raster.lisp's head): clip, stipple, depth, the TMUs, the last first, chroma key,
;;;; alpha mask, colour and alpha combine, alpha test, fog, blend, the stores. Each rule is an instruction of VDPX. Its word
;;;; is a stage's number (8 bits) above the value of the register that rules it, whose fields are the register's own
;;;; (fields.lisp). A primitive's program is the list of the words its registers give (VD-PIXEL-PROGRAM, prim.lisp); a rule
;;;; that its register switches off is no word of it. What comes iterated (the colours, the depth, the texels' places) is
;;;; VDITER's (prim.lisp).
;;;;
;;;; FATE says what became of a pixel: 0 alive, 1 clipped, 2 the depth test, 3 the chroma key, 4 the alpha mask, 5 the
;;;; alpha test. A dead pixel stores nothing. What is counted (pixels, failures, refusals) is added up from it by who
;;;; runs the program: the pixels of a line share no register that they write.
;;;;
;;;; The combine units are combine.lisp's *VD-COMBINE-EXPR*, taken as it stands.

(in-package :isa.voodoo)

(defconstant +vd-texel-bytes+ (* +vd-tmus+ +vd-tex-bytes+))
(defconstant +vd-has-clamp+ (with-model (voodoo) (feature-case (:clamp t) (t nil))))
(defconstant +vd-has-setup+ (with-model (voodoo) (feature-case (:setup t) (t nil))))

(defmacro define-vd-regs ()
  `(defregs vd
     (fbi :count 256 :width 32 :slot vd-reg :doc "the FBI's registers, as last written")
     (tmu :count 512 :width 32 :slot vd-treg)
     (fb :count ,+vd-fb-words+ :width 16 :slot vd-fb)
     (tex :count ,+vd-texel-bytes+ :width 8 :slot vd-tex)
     (fogtab :count 64 :width 16 :slot vd-fogtab)
     (grad :count 36 :width 64 :slot vd-qgrad :doc "the parameters' start, d/dx and d/dy, 3 p + k")
     (start :count 12 :width 64 :slot vd-qstart :doc "their starts at vertex A's pixel")
     ,@(mapcar (lambda (n) `(,n :width 32 :slot ,(intern (format nil "VD-Q~A" n) :isa.voodoo))) *vd-drawing-registers*)))
(define-vd-regs)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun vd-word-encoding (stage register)
    "the encoding of a word of STAGE above REGISTER's value, its fields REGISTER's (NIL: a word with none)"
    (format nil "~8,'0B ~A" stage
            (if register
                (fields-encoding 32 (mapcar (lambda (f) (list (first f) (second f) (third f))) (vd-fields register)))
                "--------------------------------"))))

(defmacro defvdinsn (isa name stage register doc &body body)
  "the instruction NAME of ISA's STAGE, its word REGISTER's value"
  `(definsn ,isa ,name ,(vd-word-encoding stage register) (:doc ,doc) ,@body))

(defmacro vd-fbi (name) `(reg fbi (vd-reg-index ,name)))
(defmacro vd-s (name) `(sext 32 (reg ,name)))
(defmacro vd-live (&body body) `(when (= (reg fate) 0) ,@body))
(defmacro vd-kill (test fate) "the pixel dies of FATE where TEST holds" `(set-reg fate (if (and (= (reg fate) 0) ,test) ,fate (reg fate))))

(defmacro vd-test (func a b)
  "VD-COMPARE's table (raster.lisp) in an instruction"
  `(case ,func (0 nil) (1 (< ,a ,b)) (2 (= ,a ,b)) (3 (<= ,a ,b)) (4 (> ,a ,b)) (5 (/= ,a ,b)) (6 (>= ,a ,b)) (t t)))

(defmacro vd-combined (o l ao al f4v f5v zero sub msel rev ad inv)
  "a channel through a combine unit: *VD-COMBINE-EXPR*"
  `(let ((other ,o) (local ,l) (aother ,ao) (alocal ,al) (f4 ,f4v) (f5 ,f5v)
         (zero-other ,zero) (sub-local ,sub) (mselect ,msel) (reverse ,rev) (add ,ad) (invert ,inv))
     (declare (ignorable other local aother alocal f4 f5))
     ,*vd-combine-expr*))

;; the pixel's word of a buffer whose first word is BASE: its place, inside memory or not
(defmacro vd-at (base) `(+ (reg ,base) (* (reg sy) (reg row)) (reg x)))
(defmacro vd-inside (i) `(and (>= (vd-s sy) 0) (>= (vd-s x) 0) (< ,i +vd-fb-words+)))
(defmacro vd-read-word (base) `(let ((i (wrap 32 (vd-at ,base)))) (if (vd-inside i) (reg fb (min i (- +vd-fb-words+ 1))) 0)))
(defmacro vd-write-word (base v)
  `(let ((i (wrap 32 (vd-at ,base))))
     (when (and (= (reg fate) 0) (vd-inside i)) (set-reg fb (min i (- +vd-fb-words+ 1)) ,v))
     nil))

(defisa vdpx :width 40 :state vd :doc "a pixel of a primitive: a stage's number, then the ruling register")

;;; ---- which pixels ---------------------------------------------------------------------------------------

(defvdinsn vdpx begin #x01 nil "a pixel: alive, no texel"
  (set-reg fate 0)
  (set-reg texel 0))

(defvdinsn vdpx bounds #x02 fbzMode "the clip rectangle where fbzMode asks, and the picture's sides"
  (let* ((px (vd-s x)) (py (vd-s sy))
         (lr (vd-fbi "clipLeftRight")) (ly (vd-fbi "clipLowYHighY"))
         (out (or (< px 0) (< py 0) (>= px (vd-s row))
                  (and (= clip 1)
                       (not (and (>= px (ldb (byte +vd-clip-bits+ 16) lr)) (< px (ldb (byte +vd-clip-bits+ 0) lr))
                                 (>= py (ldb (byte +vd-clip-bits+ 16) ly)) (< py (ldb (byte +vd-clip-bits+ 0) ly))))))))
    (vd-kill out 1)))

(defvdinsn vdpx stipple-pattern #x03 fbzMode "the stipple register as a pattern of 32 x 4"
  (let ((bit (logior (ash (logand (reg sy) 3) 3) (- 7 (logand (reg x) 7)))))
    (vd-kill (= (logand (ash (vd-fbi "stipple") (- (logand bit 31))) 1) 0) 1)))

(defvdinsn vdpx stipple-rotate #x04 fbzMode "the stipple register turned by one for each pixel inside the picture"
  (vd-live
    (let* ((st (vd-fbi "stipple")) (new (logior (ash st -1) (ash (logand st 1) 31))))
      (set-reg fbi (vd-reg-index "stipple") new)
      (set-reg fate (if (= (ash new -31) 0) 1 0)))))

(defvdinsn vdpx zload #x08 fbzMode "the auxiliary buffer's word at the pixel, read before anything is stored"
  (set-reg dold (vd-read-word zbase)))

(defvdinsn vdpx ztest #x09 fbzMode "the depth test ([SST1] 5.19)"
  (vd-kill (not (vd-test depth-func (if (= depth-source 1) (ldb (byte 16 0) (vd-fbi "zaColor")) (reg depth)) (reg dold))) 2))

;;; ---- the texels: the last TMU first ----------------------------------------------------------------------

(defmacro vd-x3 (c) `(let ((c ,c)) (logior (ash c 5) (ash c 2) (ash c -1))))
(defmacro vd-x4 (c) `(* ,c 17))
(defmacro vd-x5 (c) `(let ((c ,c)) (logior (ash c 3) (ash c -2))))

(defmacro vd-decode (format v)
  "VD-TEXEL-DECODE (raster.lisp) in an instruction; what it refuses is 0"
  `(let ((w ,v))
       (case ,format
         ((0 8) (vd-argb (if (= ,format 8) (ldb (byte 8 8) w) #xFF)
                         (vd-x3 (ldb (byte 3 5) w)) (vd-x3 (ldb (byte 3 2) w)) (* 85 (ldb (byte 2 0) w))))
         (2 (let ((a (logand w 255))) (vd-argb a a a a)))
         (3 (let ((i (logand w 255))) (vd-argb #xFF i i i)))
         (4 (let ((i (vd-x4 (ldb (byte 4 0) w)))) (vd-argb (vd-x4 (ldb (byte 4 4) w)) i i i)))
         (10 (vd-565 w))
         (11 (vd-argb (if (logbitp 15 w) #xFF 0) (vd-x5 (ldb (byte 5 10) w)) (vd-x5 (ldb (byte 5 5) w)) (vd-x5 (ldb (byte 5 0) w))))
         (12 (vd-argb (vd-x4 (ldb (byte 4 12) w)) (vd-x4 (ldb (byte 4 8) w)) (vd-x4 (ldb (byte 4 4) w)) (vd-x4 (ldb (byte 4 0) w))))
         (13 (let ((i (ldb (byte 8 0) w))) (vd-argb (ldb (byte 8 8) w) i i i)))
         (t 0))))

(defmacro defvd-texel-rules (n stage-fetch stage-combine chain)
  "TMU N's two rules: its texel, at the place that VDITER gave, and its combine with CHAIN, the next TMU's output"
  (let ((fetch (intern (format nil "FETCH~D" n) :isa.voodoo)) (comb (intern (format nil "TCOMBINE~D" n) :isa.voodoo))
        (at (intern (format nil "TADDR~D" n) :isa.voodoo)) (to (intern (format nil "TEXEL~D" n) :isa.voodoo)))
    `(progn
       (defvdinsn vdpx ,fetch ,stage-fetch textureMode "the texel at the place, of 1 or 2 bytes as its format is"
         (let* ((a (logand (reg ,at) (- +vd-tex-bytes+ 1)))
                (base ,(* n +vd-tex-bytes+))
                (v (if (< tformat 8)
                       (reg tex (+ base a))
                       (logior (reg tex (+ base (logand a (- +vd-tex-bytes+ 2))))
                               (ash (reg tex (+ base (logand (+ a 1) (- +vd-tex-bytes+ 1)))) 8)))))
           (set-reg ,to (vd-decode tformat v))))
       (defvdinsn vdpx ,comb ,stage-combine textureMode "the TMU's texture combine: local its texel ([SST1] 5.50)"
         (let* ((o ,chain) (tx (reg ,to)) (ao (vd-ch o 3)) (al (vd-ch tx 3))
                (ca-add (ash (logior tca-add-clocal tca-add-alocal) 1))
                (cc-add (logior tc-add-clocal (ash tc-add-alocal 1))))
           (set-reg texel
                    (vd-argb (vd-combined ao al ao al 0 0 tca-zero-other tca-sub-clocal tca-mselect tca-reverse-blend ca-add tca-invert-output)
                             (vd-combined (vd-ch o 2) (vd-ch tx 2) ao al 0 0 tc-zero-other tc-sub-clocal tc-mselect tc-reverse-blend cc-add tc-invert-output)
                             (vd-combined (vd-ch o 1) (vd-ch tx 1) ao al 0 0 tc-zero-other tc-sub-clocal tc-mselect tc-reverse-blend cc-add tc-invert-output)
                             (vd-combined (vd-ch o 0) (vd-ch tx 0) ao al 0 0 tc-zero-other tc-sub-clocal tc-mselect tc-reverse-blend cc-add tc-invert-output))))))))

(defvd-texel-rules 1 #x10 #x11 0)
(defvd-texel-rules 0 #x12 #x13 (reg texel))

;;; ---- the colour path ([SST1] 5.16) ------------------------------------------------------------------------

(defmacro vd-byte (name) "an iterated colour, which VDITER clamped to a byte" `(ldb (byte 8 0) (reg ,name)))

(defvdinsn vdpx sources #x20 fbzColorPath "OTHER and LOCAL, colour and alpha, as fbzColorPath chooses them"
  (let* ((iterated (vd-argb (vd-byte ia) (vd-byte ir) (vd-byte ig) (vd-byte ib)))
         (c0 (vd-fbi "color0")) (c1 (vd-fbi "color1"))
         (orgb (logand (case rgbselect (0 iterated) (1 (reg texel)) (t c1)) #xFFFFFF))
         (oa (case aselect (0 (vd-byte ia)) (1 (vd-ch (reg texel) 3)) (2 (vd-ch c1 3)) (t 0)))
         (lrgb (logand (if (= cc-localselect 0) iterated c0) #xFFFFFF))
         (la (case cca-localselect (0 (vd-byte ia)) (1 (vd-ch c0 3)) (2 (ash (ldb (byte 16 0) (reg zi)) -8)) (t 0))))
    (set-reg other (logior orgb (ash oa 24)))
    (set-reg local (logior lrgb (ash la 24)))))

(defmacro vd-chroma-range ()
  "chromaRange where the board has it, else 0: a range that holds the key alone"
  (if +vd-has-setup+ '(vd-fbi "chromaRange") 0))

(defvdinsn vdpx chroma #x21 fbzMode "OTHER's colour against the chroma key, or the key's range ([V2SPEC] 5.33)"
  (let* ((orgb (logand (reg other) #xFFFFFF))
         (ck (vd-fbi "chromaKey"))
         (cr (vd-chroma-range))
         (r (ldb (byte 8 16) orgb)) (g (ldb (byte 8 8) orgb)) (b (ldb (byte 8 0) orgb))
         (mr (and (>= r (ldb (byte 8 16) ck)) (<= r (ldb (byte 8 16) cr))))
         (mg (and (>= g (ldb (byte 8 8) ck)) (<= g (ldb (byte 8 8) cr))))
         (mb (and (>= b (ldb (byte 8 0) ck)) (<= b (ldb (byte 8 0) cr))))
         (hr (logxor (if mr 1 0) (ldb (byte 1 26) cr)))
         (hg (logxor (if mg 1 0) (ldb (byte 1 25) cr)))
         (hb (logxor (if mb 1 0) (ldb (byte 1 24) cr)))
         (range (if (logbitp 27 cr) (logior hr hg hb) (logand hr hg hb)))
         (key (if (= orgb (logand ck #xFFFFFF)) 1 0))
         (hit (if (logbitp 28 cr) range key)))
    (vd-kill (= hit 1) 3)))

(defvdinsn vdpx amask #x22 fbzMode "the alpha mask: OTHER's alpha's bit 0"
  (vd-kill (= (logand (vd-ch (reg other) 3) 1) 0) 4))

(defvdinsn vdpx combine #x23 fbzColorPath "the colour and alpha combine units"
  (let* ((o (reg other)) (l (reg local)) (oa (vd-ch o 3)) (la (vd-ch l 3)) (tx (reg texel)) (ta (vd-ch tx 3))
         (ca-add (ash (logior cca-add-clocal cca-add-alocal) 1))
         (cc-add (logior cc-add-clocal (ash cc-add-alocal 1))))
    (set-reg color
             (vd-argb (vd-combined oa la oa la ta ta cca-zero-other cca-sub-clocal cca-mselect cca-reverse-blend ca-add cca-invert-output)
                      (vd-combined (vd-ch o 2) (vd-ch l 2) oa la ta (vd-ch tx 2) cc-zero-other cc-sub-clocal cc-mselect cc-reverse-blend cc-add cc-invert-output)
                      (vd-combined (vd-ch o 1) (vd-ch l 1) oa la ta (vd-ch tx 1) cc-zero-other cc-sub-clocal cc-mselect cc-reverse-blend cc-add cc-invert-output)
                      (vd-combined (vd-ch o 0) (vd-ch l 0) oa la ta (vd-ch tx 0) cc-zero-other cc-sub-clocal cc-mselect cc-reverse-blend cc-add cc-invert-output)))))

(defvdinsn vdpx atest #x24 alphaMode "the alpha test ([SST1] 5.18)"
  (vd-kill (not (vd-test alpha-func (vd-ch (reg color) 3) alpha-ref)) 5))

;;; ---- fog ([SST1] 5.17) ------------------------------------------------------------------------------------

(defvdinsn vdpx plain #x28 nil "no fog"
  (set-reg prefog (reg color))
  (set-reg final (reg color)))

(defvdinsn vdpx fog #x29 fogMode "the fog unit"
  (let* ((c (reg color)) (fc (vd-fbi "fogColor"))
         (fd (if (= (vd-field fbzMode depth-bias (vd-fbi "fbzMode")) 1)
                 (min (max (+ (ldb (byte 16 0) (reg wf)) (sext 16 (ldb (byte 16 0) (vd-fbi "zaColor")))) 0) #xFFFF)
                 (ldb (byte 16 0) (reg wf))))
         (e (reg fogtab (min 63 (ash fd -10))))
         (blend (vd-fog-blend fd fogz fogalpha (ldb (byte 16 0) (reg zi)) (vd-byte ia) e)))
    (set-reg prefog c)
    (set-reg final (vd-argb (vd-ch c 3)
                            (vd-fog-channel (vd-ch c 2) (vd-ch fc 2) fogconstant fogmult fogadd blend)
                            (vd-fog-channel (vd-ch c 1) (vd-ch fc 1) fogconstant fogmult fogadd blend)
                            (vd-fog-channel (vd-ch c 0) (vd-ch fc 0) fogconstant fogmult fogadd blend)))))

;;; ---- blending ([SST1] 5.18) -------------------------------------------------------------------------------

(defvdinsn vdpx blend #x30 alphaMode "the pixel there, blended with: S * a + D * b, clamped"
  (let* ((c (reg final)) (p (reg prefog))
         (dst (vd-565 (vd-read-word cbase)))
         (da (if (= (vd-field fbzMode alpha-planes (vd-fbi "fbzMode")) 1) (ldb (byte 16 0) (reg dold)) #xFF))
         (sa (vd-ch c 3))
         (a (min (max (ash (+ (* sa (if (= src-alpha 4) 256 0)) (* da (if (= dst-alpha 4) 256 0))) -8) 0) 255)))
    (set-reg final (vd-argb a (vd-mix 2 c dst p sa da src-rgb dst-rgb) (vd-mix 1 c dst p sa da src-rgb dst-rgb)
                            (vd-mix 0 c dst p sa da src-rgb dst-rgb)))))

;;; ---- the stores ([SST1] 5.19; the dither's matrices and formulas: [MAME]) ----------------------------------

(defvdinsn vdpx cstore #x38 fbzMode "the colour into the draw buffer"
  (vd-write-word cbase (vd-dithered (reg final) (reg x) (reg sy) dither dither-2x2)))

(defvdinsn vdpx zstore #x39 fbzMode "the auxiliary buffer: the depth, or the alpha where it holds alpha planes"
  (vd-write-word zbase (if (= alpha-planes 1) (vd-ch (reg final) 3) (ldb (byte 16 0) (reg depth)))))

(defvdinsn vdpx fill #x3A nil "a fill's pixel: alive, its colour color1"
  (set-reg fate 0)
  (set-reg final (vd-fbi "color1")))

(defvdinsn vdpx zfill #x3B nil "a fill's depth: zaColor's"
  (vd-write-word zbase (ldb (byte 16 0) (reg fillz))))

(defun vd-pixel-unassigned (vd stage value)
  "a stage of no instruction, which no program of VD-PIXEL-PROGRAM's has"
  (declare (type vd vd) (type (unsigned-byte 8) stage) (type u32 value) (ignore value))
  (vd-refuse vd unknown)
  (host-write-string "voodoo: no rule of a pixel at stage ") (host-write-hex stage 2) (host-newline)
  nil)

(define-executor vd-pixel-step vdpx :illegal vd-pixel-unassigned :parts ((stage 8) (value 32)))
