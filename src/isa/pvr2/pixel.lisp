;;;; pixel.lisp - the PowerVR2's pixel as an ISA: one instruction for each rule, its word the register or parameter word that rules it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A pixel of a triangle goes through these rules ([KOS-PVR], [MAME-PVR2]): the vertices' weights, the depth and its test,
;;;; the colour between the vertices, the texel's place and the texel, the texture function, the offset colour, the
;;;; punch-through test, blending, and what is stored. Each is an instruction of the ISA PV-PIXEL. Its word is a stage's
;;;; number (8 bits) above 32 bits that the program gave the chip: the triangle's ISP/TSP, TSP and texture control word, or
;;;; one of the chip's registers; the fields are that word's own (DEFINE-PV-WORDS). A triangle's program is the list of
;;;; the words that it has (PV-PIXEL-PROGRAM, prim.lisp), and every pixel of it runs it.
;;;;
;;;; A memory is a register file with a name, never an array: VRAM where a texel is read, PAL, ZBUF, and TARGET, the frame
;;;; buffer. A host may give each one a place of its own. TARGET is video memory too: a texture that lies where its own
;;;; triangle draws is no rule of the chip's, which has a tile's pixels to itself until all of them are drawn; here a
;;;; pixel then reads what the ones before it stored, and PV-PIXELS (prim.lisp) says how a host keeps that.
;;;;
;;;; Weights, depth, and texture coordinates are floats of 32 bits, worked out step by step in one order: another one would
;;;; round otherwise. Each is the bits of a float (src/core/float.lisp).
;;;;
;;;; What is drawn otherwise than by the chip, as it was before: README.md.

(in-package :isa.pvr2)

;;; ---- the words ----------------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *pv-words* nil "((name . encoding) ...): DEFINE-PV-WORDS's")
  (defun pv-word (name) (or (cdr (assoc name *pv-words*)) (error "no word of the PowerVR2 is ~S (there are: ~S)" name (mapcar #'car *pv-words*)))))

(defmacro define-pv-words (&rest words)
  "each (NAME ENCODING DOC): 32 bits that rule a stage"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *pv-words* ',(loop for (name encoding) in words collect (cons name encoding)))))

(define-pv-words
  (isp "compare:3 -- nowrite:1 --------------------------" "ISP/TSP instruction word: the depth test, 1: its depth is not stored")
  (tsp "src:3 dst:3 ----- usealpha:1 opaque:1 flipu:1 flipv:1 clampu:1 clampv:1 ------- function:2 usize:3 vsize:3" "TSP instruction word")
  (tcw "mip:1 vq:1 format:3 rows:1 strided:1 ---- addr:21" "texture control word of a texture that has colours")
  (tcw4 "----- bank:6 addr:21" "the same of one with 4 bits a texel, numbers of the palette's entries")
  (tcw8 "----- bank:2 ---- addr:21" "with 8 bits a texel")
  (fb-w-ctrl "----------------------------- pack:3" "how a pixel lies in the frame buffer")
  (fb-w-linestride "----------------------- units:9" "the frame buffer's row in 8 bytes")
  (fb-w-sof1 "--------- word:21 --" "where the frame buffer begins")
  (text-control "--------------------------- units:5" "a strided texture's row in 32 texels")
  (pal-ram-ctrl "------------------------------ form:2" "what an entry of the palette is")
  (pt-alpha-ref "------------------------ ref:8" "the alpha that a punch-through pixel needs")
  (param-base "--------- word:21 --" "where the scene's parameters begin")
  (backgnd-t "-------- tag:21 ---" "the background's parameters: how many words after that they lie")
  (colour "-------- r:8 g:8 b:8" "a colour that the program is given")
  (none "--------------------------------" "nothing rules it"))

(defmacro defpv (isa name stage word doc &body body)
  "the instruction NAME of ISA at the stage STAGE, ruled by WORD (DEFINE-PV-WORDS); NAME as (name K N): name0 ... at N stages
   from STAGE on, K their number in BODY"
  (flet ((one (name stage body) `(definsn ,isa ,name ,(format nil "~8,'0B ~A" stage (pv-word word)) (:doc ,doc) ,@body)))
    (if (consp name)
        `(progn ,@(loop for k below (third name)
                        collect (one (intern (format nil "~A~D" (first name) k) :isa.pvr2) (+ stage k) (subst k (second name) body))))
        (one name stage body))))

;;; ---- floats, by their bits ----------------------------------------------------------------------------

(defmacro f+ (a b) `(fadd :f32 :rne ,a ,b))
(defmacro f- (a b) `(fsub :f32 :rne ,a ,b))
(defmacro f* (a b) `(fmul :f32 :rne ,a ,b))
(defmacro f/ (a b) `(fdiv :f32 :rne ,a ,b))
(defmacro f< (a b) `(= (flt :f32 ,a ,b) 1))
(defmacro f<= (a b) `(= (fle :f32 ,a ,b) 1))
(defmacro f= (a b) `(= (feq :f32 ,a ,b) 1))
(defmacro fnumber (x) "the bits of the number X, a literal" (f32-bits x))
(defmacro fwhole (i) "the whole number I" `(int-to-f :f32 :rne ,i))
(defmacro fcut (a lo hi) "A without its fraction, held between LO and HI; 0 for what is no number" `(min ,hi (max ,lo (fcvt-to-int :f32 :rtz ,a -2147483648 2147483647))))
(defmacro fweighed (a b c) "A, B and C by the vertices' weights" `(f+ (f+ (f* (reg w 0) ,a) (f* (reg w 1) ,b)) (f* (reg w 2) ,c)))
(defmacro weighed (file) "FILE's three by the vertices' weights" `(fweighed (reg ,file 0) (reg ,file 1) (reg ,file 2)))
(defmacro centre (i) "the middle of pixel I" `(f+ (fwhole ,i) (fnumber 0.5)))

;;; ---- is the pixel the triangle's, and is it seen ---------------------------------------------------------

(defmacro edge-weight (k x)
  "vertex K's weight at column X of the row: the pixel's place against the edge that begins at vertex K + 1, over the area"
  `(f* (f- (reg ry ,k) (f* (reg ey ,k) (f- (centre ,x) (reg vx (+ ,k 1))))) (reg inv)))

(defpv pv-pixel weigh 0 none "the vertices' weights at the pixel's middle; none is below 0 in the triangle, which BOUND has seen to for two of them"
  (let* ((w0 (edge-weight 0 (reg x))) (w1 (edge-weight 1 (reg x))) (w2 (f- (fnumber 1.0) (f+ w0 w1))))
    (declare (type u32 w0 w1 w2))
    (set-registers ((w 0) w0) ((w 1) w1) ((w 2) w2) (at (+ (* 640 (reg y)) (reg x)))
                   (keep (if (f<= 0 w2) 1 0)))))

(defpv pv-pixel depth 1 none "its 1/W"
  (set-registers (z (weighed vz))))

(defpv pv-pixel ztest 2 isp "against the depth that is there: 0 never, 1 less, 2 equal, 3 less or equal, 4 greater, 5 not equal, 6 greater or equal, 7 always"
  (let ((z (reg z)) (there (reg zbuf (reg at))))
    (declare (type u32 z there))
    (set-registers (keep (if (case compare (0 nil) (1 (f< z there)) (2 (f= z there)) (3 (f<= z there))
                               (4 (f< there z)) (5 (not (f= z there))) (6 (f<= there z)) (t t))
                             (reg keep) 0)))))

;;; ---- its colour ----------------------------------------------------------------------------------------

(defmacro channel (file n lsb) "the channel at bit LSB of vertex N's colour" `(fwhole (ldb (byte 8 ,lsb) (reg ,file ,n))))
(defmacro shaded (file lsb)
  "the same between the vertices, without its fraction"
  `(logand (fcut (fweighed (channel ,file 0 ,lsb) (channel ,file 1 ,lsb) (channel ,file 2 ,lsb)) 0 255) 255))

(defpv pv-pixel shade 3 none "the base colour"
  (set-registers ((c 0) (shaded vc 16)) ((c 1) (shaded vc 8)) ((c 2) (shaded vc 0)) ((c 3) (shaded vc 24))))

(defpv pv-pixel project 4 none "the texture coordinates, U / W over 1 / W; a pixel too far away has U itself"
  (let* ((near (f< (fnumber 1.0e-9) (reg z))) (w (f/ (fnumber 1.0) (reg z))))
    (declare (type u32 w))
    (set-registers (u (if near (f* (weighed uz) w) (weighed vu))) (v (if near (f* (weighed vvz) w) (weighed vv))))))

(defmacro texel-of (a size clamp flip)
  "the texel of 2^SIZE that the coordinate A lies in: held at the border, or repeated, or every other time mirrored"
  `(let* ((n (ash 1 ,size)) (c (fcut (fround-int :f32 :rdn (f* ,a (fwhole n))) -65536 65536)))
     (declare (type u32 n) (type (signed-byte 32) c))
     (cond ((= ,clamp 1) (max 0 (min (- n 1) c)))
           ((and (= ,flip 1) (/= (logand c n) 0)) (logand (lognot c) (- n 1)))
           (t (logand c (- n 1))))))
(defpv pv-pixel wrap 5 tsp "the texel's column and row"
  (set-registers (tu (texel-of (reg u) (reg lu) clampu flipu)) (tv (texel-of (reg v) (reg lv) clampv flipv))))

;;; ---- the texel -----------------------------------------------------------------------------------------
;;; A texture is twiddled: the texel's number has the bits of its row and column by turns, a row's lowest first, as far as
;;; the shorter side has bits; the longer side's others stand above. Or its colours lie row by row.

(defmacro spread (a)
  "the 10 bits of A at the even places"
  `(let* ((s ,a) (s (logand (logior s (ash s 8)) #x300FF)) (s (logand (logior s (ash s 4)) #x30F0F)) (s (logand (logior s (ash s 2)) #x33333)))
     (declare (type u32 s))
     (logand (logior s (ash s 1)) #x55555)))
(defmacro twiddled (column row lu lv)
  "the number of the texel in COLUMN and ROW among 2^LU x 2^LV, 2^20 at most"
  `(let* ((cu ,column) (cv ,row) (lu ,lu) (lv ,lv) (n (min lu lv)) (low (- (ash 1 n) 1)))
     (declare (type u32 cu cv lu lv n low))
     (logand (logior (spread (logand cv low)) (ash (spread (logand cu low)) 1) (ash (if (> lu lv) (ash cu (- n)) (if (< lu lv) (ash cv (- n)) 0)) (* 2 n))) #xFFFFF)))

(defpv pv-pixel in-rows 6 none "the texel's number in a texture that lies row by row"
  (set-registers (index (+ (* (reg tv) (reg pitch)) (reg tu)))))
(defpv pv-pixel in-turns 7 none "in a twiddled one"
  (set-registers (index (twiddled (reg tu) (reg tv) (reg lu) (reg lv)))))
(defpv pv-pixel in-cells 8 none "VQ: the number of its cell of 2 x 2 texels, which are twiddled"
  (set-registers (index (twiddled (ash (reg tu) -1) (ash (reg tv) -1) (- (max 1 (reg lu)) 1) (- (max 1 (reg lv)) 1)))))

(defmacro vram-byte (at) "the byte AT of video memory" `(let ((a ,at)) (declare (type u32 a)) (logand (ash (reg vram (ash a -1)) (- (* 8 (logand a 1)))) 255)))
(defmacro within (at) "byte AT held within video memory" `(logand ,at #x7FFFFF))

(defpv pv-pixel spot 9 none "a texel's halfword"
  (set-registers (spot (logand (+ (ash (reg base) -1) (reg index)) #x3FFFFF))))
(defpv pv-pixel cell 10 tcw "VQ: a cell's byte is the number of four texels in the code book, which the texture begins with"
  (set-registers (spot (logand (+ (ash addr 2) (* 4 (vram-byte (within (+ (reg base) (reg index))))) (* 2 (logand (reg tu) 1)) (logand (reg tv) 1)) #x3FFFFF))))

(defpv pv-pixel fetch 11 none "the texel as it is stored"
  (set-registers (raw (reg vram (reg spot)))))
(defpv pv-pixel fetch4 12 tcw4 "a number of 4 bits: its entry of the 16 that BANK says"
  (set-registers (raw (reg pal (+ (* 16 bank) (logand (ash (vram-byte (within (+ (reg base) (ash (reg index) -1)))) (- (* 4 (logand (reg index) 1)))) 15))))))
(defpv pv-pixel fetch8 13 tcw8 "a number of 8 bits: its entry of the 256 that BANK says"
  (set-registers (raw (reg pal (+ (* 256 bank) (vram-byte (within (+ (reg base) (reg index)))))))))

(defmacro set-texel (r g b a) `(set-registers ((te 0) ,r) ((te 1) ,g) ((te 2) ,b) ((te 3) ,a)))
(defmacro bits-as-8 (n lsb)
  "the N bits (4, 5 or 6) of RAW at LSB, spread over 8: their highest again below them"
  `(let ((k (ldb (byte ,n ,lsb) (reg raw)))) (declare (type u32 k)) (logior (ash k ,(- 8 n)) (ash k ,(- 8 (* 2 n))))))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *stored-colours*
    '((1555 (bits-as-8 5 10) (bits-as-8 5 5) (bits-as-8 5 0) (if (logbitp 15 (reg raw)) 255 0))
      (565 (bits-as-8 5 11) (bits-as-8 6 5) (bits-as-8 5 0) 255)
      (4444 (bits-as-8 4 8) (bits-as-8 4 4) (bits-as-8 4 0) (bits-as-8 4 12))
      (8888 (ldb (byte 8 16) (reg raw)) (ldb (byte 8 8) (reg raw)) (ldb (byte 8 0) (reg raw)) (ldb (byte 8 24) (reg raw))))
    "how a colour is stored: its R G B A out of RAW"))
(defmacro set-texel-by (value &rest arms)
  "the texel out of RAW, stored as the arm (NUMBER HOW) of VALUE says"
  `(set-texel ,@(loop for channel from 1 to 4
                      collect `(case ,value ,@(loop for (number how) in arms collect (list number (nth channel (assoc how *stored-colours*))))))))

(defpv pv-pixel colour 14 tcw "the texel's colour: 1 bit of alpha and 5 of each colour, or 4 of all, or 5, 6 and 5"
  (set-texel-by format (0 1555) (2 4444) (t 565)))
(defpv pv-pixel entry 15 pal-ram-ctrl "the palette's: the same three, or 8 bits of each"
  (set-texel-by form (0 1555) (1 565) (2 4444) (t 8888)))
(defpv pv-pixel yuv 16 tcw "two texels side by side have a Y each, and share the first one's low byte as U and the second one's as V"
  (let* ((beside (if (and (= vq 0) (= rows 1)) 1 2))       ; the bit that tells the two: a column is bit 1 of a twiddled number
         (y (ash (reg vram (reg spot)) -8))
         (d (- (logand (reg vram (logand (reg spot) (- #x3FFFFF beside))) 255) 128)) (e (- (logand (reg vram (logior (reg spot) beside)) 255) 128)))
    (declare (type u32 beside y) (type (signed-byte 32) d e))
    (set-texel (max 0 (min 255 (+ y (ash (* 359 e) -8)))) (max 0 (min 255 (- y (ash (+ (* 88 d) (* 183 e)) -8)))) (max 0 (min 255 (+ y (ash (* 454 d) -8)))) 255)))

;;; ---- what the texel does to the colour -----------------------------------------------------------------

(defmacro texel-alpha () "OPAQUE: whatever the texel's is" '(if (= opaque 1) 255 (reg te 3)))
(defpv pv-pixel function 17 tsp "0 the texel, 1 the colour times it with the texel's alpha, 2 the texel over the colour by its alpha, 3 times it, alpha too"
  (let ((ta (texel-alpha)))
    (declare (type u32 ta))
    (set-registers ((c i 3) (case function
                              (0 (reg te i)) (2 (min 255 (ash (+ (* (reg te i) ta) (* (reg c i) (- 255 ta))) -8))) (t (ash (* (reg c i) (reg te i)) -8))))
                   ((c 3) (case function ((0 1) ta) (2 (reg c 3)) (t (ash (* (reg c 3) ta) -8)))))))

(defpv pv-pixel offset 18 none "the offset colour, added"
  (set-registers ((c 0) (min 255 (+ (reg c 0) (shaded vo 16)))) ((c 1) (min 255 (+ (reg c 1) (shaded vo 8)))) ((c 2) (min 255 (+ (reg c 2) (shaded vo 0))))))

(defpv pv-pixel punch 19 pt-alpha-ref "a punch-through pixel is drawn whole or not at all; one without any alpha never is"
  (set-registers (keep (if (>= (reg c 3) (max 1 ref)) (reg keep) 0))))

;;; ---- the frame buffer ----------------------------------------------------------------------------------

(defmacro by-32 (at)
  "the halfword of video memory that holds byte AT of it as the 32-bit bus has it: the words of the first half and of the last by turns"
  `(let ((a (within ,at))) (declare (type u32 a)) (logior (logand a #x3FFFFC) (ash (logand a #x400000) -21) (ldb (byte 1 1) a))))
(defmacro of-16 () "is a pixel 16 bits?" '(<= pack 2))

(defpv pv-pixel aim 20 fb-w-ctrl "the pixel's place, the first of its two halfwords where it has 32 bits"
  (set-registers (place (by-32 (+ (reg sof) (* (reg y) (reg stride)) (* (reg x) (if (of-16) 2 4)))))))

(defpv pv-pixel load 21 fb-w-ctrl "the colour that is there"
  (let ((low (reg target (reg place))) (high (reg target (logior (reg place) 1))))
    (declare (type u32 low high))
    (set-registers ((d 0) (if (of-16) (logior (ash (ldb (byte 5 11) low) 3) (ldb (byte 3 13) low)) (logand high 255)))
                   ((d 1) (if (of-16) (logior (ash (ldb (byte 6 5) low) 2) (ldb (byte 2 9) low)) (ash low -8)))
                   ((d 2) (if (of-16) (logior (ash (ldb (byte 5 0) low) 3) (ldb (byte 3 2) low)) (logand low 255))))))

(defmacro factor (by alpha other)
  "of 255: 0 nothing, 1 all, 2 the other colour, 3 what that lacks, 4 the pixel's alpha, 5 what that lacks, 6 all, 7 nothing"
  `(case ,by ((1 6) 255) (2 ,other) (3 (- 255 ,other)) (4 ,alpha) (5 (- 255 ,alpha)) (t 0)))
(defpv pv-pixel blend 22 tsp "the colour and the one that is there, each by its factor"
  (let ((a (if (= usealpha 1) (reg c 3) 255)))
    (declare (type u32 a))
    (set-registers ((c i 3) (min 255 (ash (+ (* (reg c i) (factor src a (reg d i))) (* (reg d i) (factor dst a (reg c i))) 128) -8))))))

(defpv pv-pixel zstore 23 isp "its 1/W, but where NOWRITE is set"
  (when (and (= (reg keep) 1) (= nowrite 0)) (set-reg zbuf (reg at) (reg z))))

(defpv pv-pixel store 24 fb-w-ctrl "its colour: 5, 6 and 5 bits, or 8 of each below an alpha of 255"
  (let ((low (if (of-16)
                 (logior (ash (ash (reg c 0) -3) 11) (ash (ash (reg c 1) -2) 5) (ash (reg c 2) -3))
                 (logior (ash (reg c 1) 8) (reg c 2))))
        (high (logior #xFF00 (reg c 0))) (place (reg place)))
    (declare (type u32 low high place))
    (when (= (reg keep) 1) (set-reg target place (wrap 16 low)))
    (when (and (= (reg keep) 1) (not (of-16))) (set-reg target (logior place 1) (wrap 16 high)))))

;;; a scene begins with one colour everywhere, behind all that is drawn: such a pixel is FLAT, AIM, ZSTORE and STORE
(defpv pv-pixel flat 25 colour "that colour, and a 1/W of 0: as far away as can be"
  (set-registers ((c 0) r) ((c 1) g) ((c 2) b) (z 0) (keep 1) (at (+ (* 640 (reg y)) (reg x)))))

(defun pv-pixel-unassigned (p stage value)
  "a stage of no instruction, which no program of PV-PIXEL-PROGRAM's has"
  (declare (type pv p) (type u8 stage) (type u32 value) (ignore p))
  (host-write-string "pvr2: no stage of a pixel is ") (host-write-hex stage 2) (host-write-string ", its word ") (host-write-hex value 8) (host-newline)
  nil)
(define-executor pv-pixel-step pv-pixel :illegal pv-pixel-unassigned :parts ((stage 8) (value 32)))
