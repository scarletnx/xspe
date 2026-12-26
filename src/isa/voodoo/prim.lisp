;;;; prim.lisp - a Voodoo primitive as instructions: what is worked out once for it, once for each of its rows and what is
;;;; iterated for each of its pixels; and its drawing by them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Three ISAs on the card's state, as pixel.lisp's VDPX is: VDSET once a primitive (the rows it covers, the parameters'
;;;; starts at vertex A's pixel), VDROW once a row (the pixels it covers there), VDITER once a pixel before its rules (the
;;;; colours, the depth, the place of each TMU's texel). Their numbers are of 64 bits and the perspective divides, so they
;;;; run on the processor. Coverage and iteration are raster.lisp's head's.

(in-package :isa.voodoo)

(defisa vdset :width 40 :state vd :doc "a triangle's set-up: a stage's number, then the ruling register")
(defisa vdrow :width 40 :state vd :doc "a row of a triangle")
(defisa vditer :width 40 :state vd :doc "what a pixel is given before its rules")

(defmacro vd-v (name) "a coordinate of a vertex, 12.4" `(sext 32 (reg ,name)))
(defmacro vd-s64v (x) "X wrapped to 64 bits, signed" `(sext 64 (wrap 64 ,x)))
(defmacro vd-g (p k) `(sext 64 (reg grad (+ (* 3 ,p) ,k))))

(defvdinsn vdset wind #x01 nil "the rows: vertices A, B, C from top to bottom, or none"
  (let* ((ay (vd-v ay)) (by (vd-v by)) (cy (vd-v cy)))
    (set-reg covered (if (and (<= ay by) (<= by cy) (< ay cy)) 1 0))
    (set-reg y0 (wrap 32 (ash (+ ay 7) -4)))
    (set-reg y1 (wrap 32 (ash (+ cy 7) -4)))
    (set-reg pxa (wrap 32 (ash (vd-v ax) -4)))
    (set-reg pya (wrap 32 (ash ay -4)))))

(defmacro defvd-adjust (p)
  `(defvdinsn vdset ,(intern (format nil "ADJUST~D" p) :isa.voodoo) ,(+ #x10 p) fbzColorPath
       "a parameter's start, moved to the centre of vertex A's pixel where asked ([SST1] 9.4)"
     (let ((dx (- 8 (logand (vd-v ax) 15))) (dy (- 8 (logand (vd-v ay) 15))))
       (set-reg start ,p (wrap 64 (if (= param-adjust 1)
                                      (+ (vd-g ,p 0) (ash (+ (* dy (vd-g ,p 2)) (* dx (vd-g ,p 1))) -4))
                                      (vd-g ,p 0)))))))
(defvd-adjust 0) (defvd-adjust 1) (defvd-adjust 2) (defvd-adjust 3) (defvd-adjust 4) (defvd-adjust 5)
(defvd-adjust 6) (defvd-adjust 7) (defvd-adjust 8) (defvd-adjust 9) (defvd-adjust 10) (defvd-adjust 11)

(defmacro vd-edge (ax ay bx by fy)
  "the first pixel whose centre is at or right of edge (AX, AY)-(BX, BY) on the row of centre FY (all 12.4): the
   smallest x with (16x + 8) >= the edge's x there, num / dy"
  `(let* ((dy (- ,by ,ay)) (num (+ (* ,ax dy) (* (- ,fy ,ay) (- ,bx ,ax)))))
     (- (floor (- (* 8 dy) num) (* 16 dy)))))

(defvdinsn vdrow span #x01 fbzMode "the row's pixels, FIRST to before PAST, between the long edge and the short one"
  (let* ((ax (vd-v ax)) (ay (vd-v ay)) (bx (vd-v bx)) (by (vd-v by)) (cx (vd-v cx)) (cy (vd-v cy))
         (y (sext 32 (reg y))) (fy (+ (* 16 y) 8))
         (xl (vd-edge ax ay cx cy fy))
         (xs (if (< fy by) (vd-edge ax ay bx by fy) (vd-edge bx by cx cy fy)))
         ;; which edge is left: the long edge's x against the short one's, exactly
         (dl (- cy ay)) (nl (+ (* ax dl) (* (- fy ay) (- cx ax))))
         (sa (if (< fy by) ax bx)) (sb (if (< fy by) ay by))
         (sc (if (< fy by) bx cx)) (sd (if (< fy by) by cy))
         (ds (- sd sb)) (ns (+ (* sa ds) (* (- fy sb) (- sc sa))))
         (long-left (if (= ds 0) (< (- bx ax) 0) (<= (* nl ds) (* ns dl)))))
    (set-reg first (wrap 32 (if long-left xl xs)))
    (set-reg past (wrap 32 (if long-left xs xl)))
    (set-reg sy (wrap 32 (if (= y-origin 1) (- (sext 32 (reg yorg)) y) y)))
    (set-reg dy (wrap 32 (- y (sext 32 (reg pya)))))))

;;; ---- the iterated values ([SST1] 5.4 - 5.14) --------------------------------------------------------------

(defmacro vd-value (p)
  "parameter P at the pixel: its start and its gradients, wrapped to 64 bits"
  `(vd-s64v (+ (sext 64 (reg start ,p)) (vd-s64v (* (sext 32 (reg dy)) (vd-g ,p 2))) (vd-s64v (* (sext 32 (reg dx)) (vd-g ,p 1))))))

(defmacro vd-colour (p clamp)
  "an iterated colour or alpha (12.12) as 8 bits: clamped with the Voodoo2's clamp bit, else the specification's
   pseudo-clamp ([V2SPEC] 5.17)"
  `(let ((c (vd-value ,p)))
     (if (and +vd-has-clamp+ (= ,clamp 1))
         (min (max (ash c -12) 0) 255)
         (let ((v (ldb (byte 12 12) c)))
           (cond ((= v #xFFF) 0) ((= v #x100) #xFF) (t (logand v #xFF)))))))

(defvdinsn vditer colours #x01 fbzColorPath "the iterated red, green, blue and alpha"
  (set-reg ir (vd-colour +vd-r+ clamp))
  (set-reg ig (vd-colour +vd-g+ clamp))
  (set-reg ib (vd-colour +vd-b+ clamp))
  (set-reg ia (vd-colour +vd-a+ clamp)))

(defvdinsn vditer zed #x02 fbzColorPath "the iterated Z (20.12) as 16 bits"
  (let ((z (vd-value +vd-z+)))
    (set-reg zi (if (and +vd-has-clamp+ (= clamp 1))
                    (min (max (ash z -12) 0) #xFFFF)
                    (let ((v (ldb (byte 20 12) z)))
                      (cond ((= v #xFFFFF) 0) ((= v #x10000) #xFFFF) (t (logand v #xFFFF))))))))

(defvdinsn vditer depth #x03 fbzMode "the W-float, and the depth value: Z or W, biased"
  (let* ((wf (vd-wfloat-of (vd-value +vd-w+)))
         (d (if (= wbuffer 1) wf (reg zi))))
    (set-reg wf wf)
    (set-reg depth (if (= depth-bias 1) (min (max (+ d (sext 16 (ldb (byte 16 0) (vd-fbi "zaColor")))) 0) #xFFFF) d))))

(defmacro defvd-address (n stage s tt w)
  "the byte of TMU N's texel at level LODmin: S and T with 8 fraction bits, S/W when perspective ([MAME] fetch_texel),
   wrapped or clamped ([SST1] 5.50, 5.51)"
  (flet ((n-of (base) (intern (format nil "~A~D" base n) :isa.voodoo)))
    `(defvdinsn vditer ,(n-of "ADDRESS") ,stage textureMode "the place of the TMU's texel in its memory"
       (let* ((w (vd-value ,w))
              (ss (vd-value ,s)) (tt (vd-value ,tt))
              (lod (reg ,(n-of "LODN")))
              (s8 (if (= tpersp-st 1) (if (= w 0) 0 (truncate (* ss 256) w)) (ash ss -24)))
              (t8 (if (= tpersp-st 1) (if (= w 0) 0 (truncate (* tt 256) w)) (ash tt -24)))
              (si (ash s8 (- (+ 8 lod)))) (ti (ash t8 (- (+ 8 lod))))
              (smax (reg ,(n-of "SMAX"))) (tmax (reg ,(n-of "TMAX")))
              (u (if (= tclamps 1) (min (max si 0) smax) si))
              (v (if (= tclampt 1) (min (max ti 0) tmax) ti))
              (bpp (if (< tformat 8) 1 2)))
         (set-reg ,(n-of "TADDR")
                  (wrap 32 (+ (reg ,(n-of "LODOFF")) (* bpp (+ (logand u smax) (* (logand v tmax) (+ smax 1)))))))))))
(defvd-address 0 #x10 +vd-s0+ +vd-t0+ +vd-w0+)
(defvd-address 1 #x11 +vd-s1+ +vd-t1+ +vd-w1+)

;;; a test plants its faults here (tests/isa/voodoo/pixel.lisp): a program of WHICH (0 set-up, 1 iteration, 2 pixel,
;;; 3 a row's word) as it was made, N words; 4: the registers that a primitive's programs are about to read
(declaim (notinline vd-made))
(defun vd-made (vd which n)
  (declare (type vd vd) (type u8 which) (type u32 n) (ignore vd which))
  n)

;;; ---- the programs, from the registers ---------------------------------------------------------------------

(defun vd-unassigned (vd stage value)
  "a stage of no instruction, which no program of the driver's has"
  (declare (type vd vd) (type (unsigned-byte 8) stage) (type u32 value) (ignore value))
  (vd-refuse vd unknown)
  (host-write-string "voodoo: no rule of a primitive at stage ") (host-write-hex stage 2) (host-newline)
  nil)

(define-executor vd-set-step vdset :illegal vd-unassigned :parts ((stage 8) (value 32)))
(define-executor vd-row-step vdrow :illegal vd-unassigned :parts ((stage 8) (value 32)))
(define-executor vd-iter-step vditer :illegal vd-unassigned :parts ((stage 8) (value 32)))

(defmacro vd-run (step vd word)
  "the word, a stage's number above a value, through the executor STEP"
  `(let ((w ,word))
     (declare (type (unsigned-byte 64) w))
     (,step ,vd (ldb (byte 8 32) w) (ldb (byte 32 0) w))))

(deftype vd-program () '(simple-array (unsigned-byte 64) (32)))
(declaim (type vd-program *vd-set-program* *vd-iter-program* *vd-pixel-program*))
(defvar *vd-set-program* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *vd-iter-program* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *vd-pixel-program* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))

(defmacro with-vd-program ((add isa program count) &body body)
  "BODY, where (ADD name value) puts the word of ISA's instruction NAME over VALUE at the end of PROGRAM -> its words"
  `(let ((,count 0))
     (declare (type u32 ,count))
     (macrolet ((,add (name value)
                  (list 'progn
                        (list 'setf (list 'aref ',program ',count)
                              (list 'logior (insn-match (find-insn ',isa name)) (list 'the 'u32 value)))
                        (list 'setq ',count (list '+ ',count 1)))))
       ,@body)
     ,count))

(defun vd-set-words (vd)
  (declare (type vd vd))
  (let ((fcp (vd-r vd "fbzColorPath")))
    (with-vd-program (word vdset *vd-set-program* n)
      (word wind 0)
      (word adjust0 fcp) (word adjust1 fcp) (word adjust2 fcp) (word adjust3 fcp) (word adjust4 fcp) (word adjust5 fcp)
      (word adjust6 fcp) (word adjust7 fcp) (word adjust8 fcp) (word adjust9 fcp) (word adjust10 fcp) (word adjust11 fcp))))

(defun vd-iter-words (vd)
  (declare (type vd vd))
  (let ((fcp (vd-r vd "fbzColorPath")))
    (with-vd-program (word vditer *vd-iter-program* n)
      (word colours fcp)
      (word zed fcp)
      (word depth (vd-r vd "fbzMode"))
      (when (= (vd-field fbzColorPath texture-enable fcp) 1)
        (word address0 (vd-t vd 0 "textureMode"))
        (when (> +vd-tmus+ 1) (word address1 (vd-t vd 1 "textureMode")))))))

(defmacro vd-when-tmu1 (&body body)
  (when (> +vd-tmus+ 1) `(progn ,@body)))

(defun vd-pixel-words (vd)
  "the program of a triangle's pixel: a rule that its register switches off is left out"
  (declare (type vd vd))
  (let ((fbz (vd-r vd "fbzMode")) (fcp (vd-r vd "fbzColorPath")) (am (vd-r vd "alphaMode")) (fm (vd-r vd "fogMode")))
    (with-vd-program (word vdpx *vd-pixel-program* n)
      (word begin 0)
      (word bounds fbz)
      (when (= (vd-field fbzMode stipple fbz) 1)
        (if (= (vd-field fbzMode stipple-pattern fbz) 1) (word stipple-pattern fbz) (word stipple-rotate fbz)))
      (word zload fbz)
      (when (= (vd-field fbzMode depth fbz) 1) (word ztest fbz))
      (when (= (vd-field fbzColorPath texture-enable fcp) 1)
        (vd-when-tmu1
          (word fetch1 (vd-t vd 1 "textureMode"))
          (word tcombine1 (vd-t vd 1 "textureMode")))
        (word fetch0 (vd-t vd 0 "textureMode"))
        (word tcombine0 (vd-t vd 0 "textureMode")))
      (word sources fcp)
      (when (= (vd-field fbzMode chroma fbz) 1) (word chroma fbz))
      (when (= (vd-field fbzMode alpha-mask fbz) 1) (word amask fbz))
      (word combine fcp)
      (when (= (vd-field alphaMode alpha-test am) 1) (word atest am))
      (if (= (vd-field fogMode enable fm) 1) (word fog fm) (word plain 0))
      (when (= (vd-field alphaMode alpha-blend am) 1) (word blend am))
      (when (= (vd-field fbzMode rgb-write fbz) 1) (word cstore fbz))
      (when (= (vd-field fbzMode aux-write fbz) 1) (word zstore fbz)))))

;;; ---- what is counted --------------------------------------------------------------------------------------

(defmacro vd-bump (place n) `(setf ,place (wrap 32 (+ ,place ,n))))
(defmacro vd-refuse-times (vd kind n)
  `(vd-bump (aref (vd-refused ,vd) ,(position kind *vd-refuse-names*)) ,n))

(defun vd-tmu-refusals (vd tmu)
  "what TMU's texel of a pixel is refused for"
  (declare (type vd vd) (type u8 tmu))
  (let* ((tm (vd-t vd tmu "textureMode")) (tl (vd-t vd tmu "tLOD")))
    (when (or (= (vd-field textureMode tminfilter tm) 1) (= (vd-field textureMode tmagfilter tm) 1))
      (vd-refuse vd bilinear))
    (when (/= (vd-field tLOD lodmin tl) (vd-field tLOD lodmax tl)) (vd-refuse vd mipmap))
    (case (vd-field textureMode tformat tm)
      ((0 2 3 4 8 10 11 12 13) nil)
      (t (vd-refuse vd texture-format)))
    (when (or (= (vd-field textureMode tc-mselect tm) 4) (= (vd-field textureMode tca-mselect tm) 4)
              (= (vd-field textureMode tc-mselect tm) 5) (= (vd-field textureMode tca-mselect tm) 5))
      (vd-refuse vd detail-factor)))
  nil)

(defun vd-tally (vd fate)
  "a pixel that ran, by what became of it"
  (declare (type vd vd) (type u32 fate))
  (vd-bump (vd-pixels-in vd) 1)
  (let ((fbz (vd-r vd "fbzMode")) (fcp (vd-r vd "fbzColorPath")))
    (case fate
      (2 (vd-bump (vd-zfunc-fail vd) 1))
      (3 (vd-bump (vd-chroma-fail vd) 1))
      (5 (vd-bump (vd-afunc-fail vd) 1)))
    (when (and (/= fate 1) (/= fate 2) (= (vd-field fbzColorPath texture-enable fcp) 1))
      (when (> +vd-tmus+ 1) (vd-tmu-refusals vd 1))
      (vd-tmu-refusals vd 0))
    (when (and (or (= fate 0) (= fate 5)) (= (vd-field fbzColorPath cc-localselect-override fcp) 1))
      (vd-refuse vd local-override))
    (when (= fate 0)
      (when (and (= (vd-field alphaMode alpha-blend (vd-r vd "alphaMode")) 1) (= (vd-field fbzMode dither-subtract fbz) 1))
        (vd-refuse vd dither-subtract))
      (vd-bump (vd-pixels-out vd) 1)))
  nil)

;;; ---- the triangle ([SST1] 5.15, 9) ------------------------------------------------------------------------

(defun vd-buffers (vd)
  "the drawing's registers that the buffers' layout gives"
  (declare (type vd vd))
  (setf (vd-qrow vd) (wrap 32 (vd-row-pixels vd))
        (vd-qcbase vd) (wrap 32 (vd-buffer-base vd (vd-draw-buffer vd)))
        (vd-qzbase vd) (wrap 32 (vd-buffer-base vd 2))
        (vd-qyorg vd) (ldb (byte 10 22) (vd-r vd "fbiInit3"))
        (vd-qfillz vd) (ldb (byte 16 0) (vd-r vd "zaColor")))
  nil)

(defmacro vd-texture-of (vd tmu lodoff smax tmax lodn)
  "level LODmin of TMU: where it starts and its greatest S and T"
  `(let* ((tl (vd-t ,vd ,tmu "tLOD")) (lod (min 8 (ash (vd-field tLOD lodmin tl) -2)))
          (aspect (vd-field tLOD lod-aspect tl)) (wider (vd-field tLOD lod-s-is-wider tl)))
     (setf (,lodoff ,vd) (wrap 32 (vd-lod-offset ,vd ,tmu lod))
           (,smax ,vd) (ash (if (= wider 1) 255 (ash 255 (- aspect))) (- lod))
           (,tmax ,vd) (ash (if (= wider 1) (ash 255 (- aspect)) 255) (- lod))
           (,lodn ,vd) lod)))

(defun vd-prepare (vd)
  "what a triangle's programs read besides its registers"
  (declare (type vd vd))
  (let ((v (vd-vtx vd)))
    (setf (vd-qax vd) (wrap 32 (aref v 0)) (vd-qay vd) (wrap 32 (aref v 1))
          (vd-qbx vd) (wrap 32 (aref v 2)) (vd-qby vd) (wrap 32 (aref v 3))
          (vd-qcx vd) (wrap 32 (aref v 4)) (vd-qcy vd) (wrap 32 (aref v 5))))
  (dotimes (i 36) (setf (aref (vd-qgrad vd) i) (wrap 64 (aref (vd-param vd) i))))
  (vd-buffers vd)
  (when (= (vd-field fbzColorPath texture-enable (vd-r vd "fbzColorPath")) 1)
    (vd-texture-of vd 0 vd-qlodoff0 vd-qsmax0 vd-qtmax0 vd-qlodn0)
    (when (> +vd-tmus+ 1) (vd-texture-of vd 1 vd-qlodoff1 vd-qsmax1 vd-qtmax1 vd-qlodn1)))
  nil)

(defun vd-draw-row (vd iter pixel)
  "the row's pixels, one after the other"
  (declare (type vd vd) (type u32 iter pixel))
  (let ((past (sext 32 (vd-qpast vd))) (pxa (sext 32 (vd-qpxa vd))))
    (declare (type s32 past pxa))
    (loop for x from (sext 32 (vd-qfirst vd)) below past do
      (setf (vd-qx vd) (wrap 32 x) (vd-qdx vd) (wrap 32 (- x pxa)))
      (dotimes (k iter) (vd-run vd-iter-step vd (aref *vd-iter-program* k)))
      (dotimes (k pixel) (vd-run vd-pixel-step vd (aref *vd-pixel-program* k)))
      (vd-tally vd (vd-qfate vd))))
  nil)

(defvar *vd-line-pixels* 0 "the pixels that were drawn in lines (line.lisp)")
(declaim (type u32 *vd-line-pixels*))

;; line.lisp has it again, for a machine whose build wrote the pixel's loops
(declaim (notinline vd-draw-rows))
(defmacro vd-row-span () (insn-match (find-insn 'vdrow 'span)))

(defun vd-draw-rows (vd iter pixel rows)
  "the rows of the triangle that VD-SET-PROGRAM set up: ITER and PIXEL words of their programs; ROWS 0 plants a row's
   word left out"
  (declare (type vd vd) (type u32 iter pixel rows))
  (let ((span (logior (vd-row-span) (vd-r vd "fbzMode"))))
    (declare (type (unsigned-byte 64) span))
    (loop for y from (sext 32 (vd-qy0 vd)) below (sext 32 (vd-qy1 vd)) do
      (setf (vd-qy vd) (wrap 32 y))
      (when (= rows 1) (vd-run vd-row-step vd span))
      (vd-draw-row vd iter pixel)))
  nil)

(defun vd-triangle (vd)
  "triangleCMD: the triangle of vertices A, B, C with the parameters' starts and gradients"
  (declare (type vd vd))
  (vd-bump (vd-triangles vd) 1)
  (vd-prepare vd)
  (vd-made vd 4 0)
  (let ((set (vd-made vd 0 (vd-set-words vd))))
    (declare (type u32 set))
    (dotimes (k set) (vd-run vd-set-step vd (aref *vd-set-program* k))))
  (when (= (vd-qcovered vd) 1)
    (let ((iter (vd-made vd 1 (vd-iter-words vd))) (pixel (vd-made vd 2 (vd-pixel-words vd)))
          (rows (vd-made vd 3 1)))
      (declare (type u32 iter pixel rows))
      (vd-draw-rows vd iter pixel rows)))
  nil)

;;; ---- fastfill ([SST1] 5.23) -------------------------------------------------------------------------------

(defun vd-fastfill (vd)
  "the clip rectangle filled with color1 (dithered when fbzMode says) and zaColor's depth, as the RGB and auxiliary
   masks allow"
  (declare (type vd vd))
  (let* ((fbz (vd-r vd "fbzMode")) (lr (vd-r vd "clipLeftRight")) (ly (vd-r vd "clipLowYHighY"))
         (n (with-vd-program (word vdpx *vd-pixel-program* count)
              (word fill 0)
              (when (= (vd-field fbzMode rgb-write fbz) 1) (word cstore fbz))
              (when (= (vd-field fbzMode aux-write fbz) 1) (word zfill 0)))))
    (declare (type u32 fbz lr ly n))
    (vd-buffers vd)
    (setq n (vd-made vd 2 n))
    (loop for y from (ldb (byte +vd-clip-bits+ 16) ly) below (ldb (byte +vd-clip-bits+ 0) ly)
          do (setf (vd-qsy vd) (wrap 32 (if (= (vd-field fbzMode y-origin fbz) 1) (- (sext 32 (vd-qyorg vd)) y) y)))
             (loop for x from (ldb (byte +vd-clip-bits+ 16) lr) below (min (ldb (byte +vd-clip-bits+ 0) lr) (vd-row-pixels vd))
                   do (setf (vd-qx vd) x)
                      (dotimes (k n) (vd-run vd-pixel-step vd (aref *vd-pixel-program* k))))))
  nil)
