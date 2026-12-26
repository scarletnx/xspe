;;;; vdp1.lisp - the Saturn's VDP1: what it draws into the frame buffer, as instructions at three rates and quad primitives.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The erase, a polygon and a normal sprite run through three programs on VDP1:
;;;;   VDP1-SETUP   once a rectangle: its first column and row, and the ones past its last (X0 to X1, Y0 to Y1)
;;;;   VDP1-ROW     once a row Y
;;;;   VDP1-PIXEL   once a pixel (X, Y): its colour (CM=0..5: 4bpp bank/LUT, 8bpp 64/128/256 bank, 16bpp RGB555)
;;;; Scaled sprites (1h), distorted textured quads (2h), quad polygons (4h), polylines (5h) and lines (6h)
;;;; share the same CM=0..5 texel decoder, H/V flip (DIR), SPD transparency, and System/User clipping ([YMIR], [MEDNAFEN-SS]).

(in-package :isa.satvdp)

(defconstant +vdp1-vram-at+ #x05C00000 "where the machine has the VDP1's video memory, 512 KiB")
(defconstant +vdp1-fb-at+ #x05C80000 "and its frame buffer: 256 rows of 512 words")

(deftype vdp1-words (n) `(simple-array (unsigned-byte 32) (,n)))
(defmacro vdp1-words (n) `(make-array ,n :element-type '(unsigned-byte 32) :initial-element 0))

(defstruct (vdp1 (:conc-name vdp1-))
  ;; the chip's own, as the command table left them
  (local-x 0 :type u32) (local-y 0 :type u32) (clip-x 319 :type u32) (clip-y 223 :type u32)
  (uclip-x0 0 :type u32) (uclip-y0 0 :type u32) (uclip-x1 319 :type u32) (uclip-y1 223 :type u32)
  ;; once a rectangle
  (cx (vdp1-words 4) :type (vdp1-words 4)) (cy (vdp1-words 4) :type (vdp1-words 4))
  (x0 0 :type u32) (x1 0 :type u32) (y0 0 :type u32) (y1 0 :type u32) (colour 0 :type u32) (base 0 :type u32) (wide 0 :type u32)
  ;; once a row, once a pixel
  (y 0 :type u32) (before 0 :type u32) (x 0 :type u32) (dot 0 :type u32) (raw 0 :type u32) (keep 0 :type u32))

(defregs vdp1
  (vram :count 262144 :width 16 :memory +vdp1-vram-at+ :order :be)
  (fb :count 131072 :width 16 :memory +vdp1-fb-at+ :order :be)
  (local-x :width 32 :doc "what is added to a vertex's place, in two's complement as these four are") (local-y :width 32)
  (clip-x :width 32 :doc "the last column and row that are drawn, 511 and 255 at most") (clip-y :width 32)
  (cx :count 4 :width 32 :doc "the vertices' place in the frame buffer") (cy :count 4 :width 32)
  (x0 :width 10 :storage 32) (x1 :width 10 :storage 32) (y0 :width 9 :storage 32) (y1 :width 9 :storage 32)
  (colour :width 16 :storage 32 :doc "a polygon's colour, or a sprite's colour bank / LUT base")
  (base :width 18 :storage 32 :doc "the word of video memory that a sprite begins at") (wide :width 9 :storage 32 :doc "its dots a row")
  (y :width 8 :storage 32) (before :width 18 :storage 32 :doc "the sprite's dots before its column 0 is at the frame buffer's, less those left of it, in 18 bits")
  (x :width 9 :storage 32) (dot :width 18 :storage 32 :doc "the sprite's dot, from its first") (raw :width 16 :storage 32 :doc "the word that is stored") (keep :width 1 :storage 32))

(defisa vdp1-setup :width 40 :state vdp1 :doc "what a rectangle is, once for it")
(defisa vdp1-row :width 40 :state vdp1 :doc "its row")
(defisa vdp1-pixel :width 40 :state vdp1 :doc "its pixel")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +vdp1-no-word+ (if (boundp '+vdp1-no-word+) (symbol-value '+vdp1-no-word+) "--------------------------------")))
(defmacro defvdp1 (isa name stage word doc &body body)
  "the instruction NAME of ISA at the stage STAGE, ruled by 32 bits whose fields WORD names, or by none"
  `(definsn ,isa ,name ,(format nil "~8,'0B ~A" stage (or word +vdp1-no-word+)) (:doc ,doc) ,@body))
(defmacro signed (&rest place) "a register in two's complement" `(sext 32 (reg ,@place)))

;;; ---- once a rectangle -------------------------------------------------------------------------------------

(defvdp1 vdp1-setup all 0 "wide:16 high:16" "the erase: the picture's columns and rows from the first on, those that the frame buffer has"
  (set-registers (x0 0) (x1 (min 512 wide)) (y0 0) (y1 (min 256 high))))

(defvdp1 vdp1-setup corner0 1 "px:16 py:16" "CMDXA, CMDYA" (set-registers ((cx 0) (wrap 32 (+ (reg local-x) (sext 13 (logand px #x1FFF))))) ((cy 0) (wrap 32 (+ (reg local-y) (sext 13 (logand py #x1FFF)))))))
(defvdp1 vdp1-setup corner1 2 "px:16 py:16" "CMDXB, CMDYB" (set-registers ((cx 1) (wrap 32 (+ (reg local-x) (sext 13 (logand px #x1FFF))))) ((cy 1) (wrap 32 (+ (reg local-y) (sext 13 (logand py #x1FFF)))))))
(defvdp1 vdp1-setup corner2 3 "px:16 py:16" "CMDXC, CMDYC" (set-registers ((cx 2) (wrap 32 (+ (reg local-x) (sext 13 (logand px #x1FFF))))) ((cy 2) (wrap 32 (+ (reg local-y) (sext 13 (logand py #x1FFF)))))))
(defvdp1 vdp1-setup corner3 4 "px:16 py:16" "CMDXD, CMDYD" (set-registers ((cx 3) (wrap 32 (+ (reg local-x) (sext 13 (logand px #x1FFF))))) ((cy 3) (wrap 32 (+ (reg local-y) (sext 13 (logand py #x1FFF)))))))

(defmacro set-box (left right top low)
  "the pixels from column LEFT to RIGHT and row TOP to LOW, both among them, that the clip rectangle leaves"
  `(let ((left ,left) (right ,right) (top ,top) (low ,low))
     (declare (type (signed-byte 32) left right top low))
     (set-registers (x0 (max 0 (min 512 left))) (x1 (max 0 (min 512 (+ 1 (min right (signed clip-x))))))
                    (y0 (max 0 (min 256 top))) (y1 (max 0 (min 256 (+ 1 (min low (signed clip-y)))))))))

(defvdp1 vdp1-setup hull 5 nil "a polygon: all from its first column and row to its last"
  (set-box (min (signed cx 0) (signed cx 1) (signed cx 2) (signed cx 3)) (max (signed cx 0) (signed cx 1) (signed cx 2) (signed cx 3))
           (min (signed cy 0) (signed cy 1) (signed cy 2) (signed cy 3)) (max (signed cy 0) (signed cy 1) (signed cy 2) (signed cy 3))))

(defvdp1 vdp1-setup size 6 "------------------ eights:6 high:8" "CMDSIZE: a sprite's dots across and down, from vertex A on"
  (set-reg wide (* 8 eights))
  (set-box (signed cx 0) (+ (signed cx 0) (* 8 eights) -1) (signed cy 0) (+ (signed cy 0) high -1)))

(defvdp1 vdp1-setup source 7 "---------------- srca:16" "CMDSRCA: where its dots begin, in 8 bytes" (set-reg base (* 4 srca)))
(defvdp1 vdp1-setup paint 8 "---------------- colr:16" "EWDR, CMDCOLR: the erase's, a polygon's or a sprite's colour" (set-reg colour colr))

;;; ---- once a row -------------------------------------------------------------------------------------------

(defvdp1 vdp1-row line 0 nil "the sprite's dots before the row, as if it began in column 0"
  (set-reg before (wrap 18 (- (* (- (reg y) (signed cy 0)) (reg wide)) (signed cx 0)))))

;;; ---- once a pixel -----------------------------------------------------------------------------------------

(defvdp1 vdp1-pixel plain 0 nil "one colour" (set-registers (raw (reg colour)) (keep 1)))
(defvdp1 vdp1-pixel dot 1 nil "which dot of the sprite it is" (set-reg dot (wrap 18 (+ (reg before) (reg x)))))
(defvdp1 vdp1-pixel words 2 nil "CM=5 (32768 colours): 16-bit XBGR1555; bit 15 clear is transparent"
  (let ((v (reg vram (wrap 18 (+ (reg base) (reg dot))))))
    (declare (type (unsigned-byte 16) v))
    (set-registers (raw v) (keep (if (logbitp 15 v) 1 0)))))
(defvdp1 vdp1-pixel bytes 3 nil "CM=4 (256-col bank): 8bpp; (CMDCOLR & FF00h) | px; 0 is transparent"
  (let* ((pair (reg vram (wrap 18 (+ (reg base) (ash (reg dot) -1)))))
         (n (if (= (logand (reg dot) 1) 0) (ash pair -8) (logand pair 255))))
    (declare (type (unsigned-byte 16) pair) (type (unsigned-byte 8) n))
    (set-registers (raw (logior (logand (reg colour) #xFF00) n)) (keep (if (= n 0) 0 1)))))
(defvdp1 vdp1-pixel store 4 nil "into the frame buffer, a row of it 512 words"
  (let ((at (logior (ash (reg y) 9) (reg x))) (v (reg raw)))
    (declare (type (unsigned-byte 17) at) (type (unsigned-byte 16) v))
    (when (= (reg keep) 1) (set-reg fb at v))))
(defvdp1 vdp1-pixel nibbles-bank 5 nil "CM=0 (4bpp 16-col bank): (CMDCOLR & FFF0h) | nib; 0 is transparent"
  (let* ((w (reg vram (wrap 18 (+ (reg base) (ash (reg dot) -2)))))
         (nib (logand (case (logand (reg dot) 3) (0 (ash w -12)) (1 (ash w -8)) (2 (ash w -4)) (t w)) 15)))
    (declare (type (unsigned-byte 16) w) (type (unsigned-byte 8) nib))
    (set-registers (raw (logior (logand (reg colour) #xFFF0) nib)) (keep (if (= nib 0) 0 1)))))
(defvdp1 vdp1-pixel nibbles-lut 6 nil "CM=1 (4bpp 16-col LUT at CMDCOLR*8): 16-bit VRAM lookup; 0 is transparent"
  (let* ((w (reg vram (wrap 18 (+ (reg base) (ash (reg dot) -2)))))
         (nib (logand (case (logand (reg dot) 3) (0 (ash w -12)) (1 (ash w -8)) (2 (ash w -4)) (t w)) 15))
         (lut-w (reg vram (wrap 18 (+ (ash (logand (reg colour) #xFFFC) 2) nib)))))
    (declare (type (unsigned-byte 16) w lut-w) (type (unsigned-byte 8) nib))
    (set-registers (raw lut-w) (keep (if (= nib 0) 0 1)))))
(defvdp1 vdp1-pixel bytes-64 7 nil "CM=2 (8bpp 64-col bank): (CMDCOLR & FFC0h) | (px & 3Fh); 0 is transparent"
  (let* ((pair (reg vram (wrap 18 (+ (reg base) (ash (reg dot) -1)))))
         (n (if (= (logand (reg dot) 1) 0) (ash pair -8) (logand pair 255))))
    (declare (type (unsigned-byte 16) pair) (type (unsigned-byte 8) n))
    (set-registers (raw (logior (logand (reg colour) #xFFC0) (logand n #x3F))) (keep (if (= n 0) 0 1)))))
(defvdp1 vdp1-pixel bytes-128 8 nil "CM=3 (8bpp 128-col bank): (CMDCOLR & FF80h) | (px & 7Fh); 0 is transparent"
  (let* ((pair (reg vram (wrap 18 (+ (reg base) (ash (reg dot) -1)))))
         (n (if (= (logand (reg dot) 1) 0) (ash pair -8) (logand pair 255))))
    (declare (type (unsigned-byte 16) pair) (type (unsigned-byte 8) n))
    (set-registers (raw (logior (logand (reg colour) #xFF80) (logand n #x7F))) (keep (if (= n 0) 0 1)))))

(defun vdp1-unassigned (p stage value)
  "a stage of no instruction, which none of the programs below has"
  (declare (type vdp1 p) (type u8 stage) (type u32 value) (ignore p))
  (host-write-string "vdp1: no stage is ") (host-write-hex stage 2) (host-write-string ", its word ") (host-write-hex value 8) (host-newline)
  nil)
(define-executor vdp1-setup-step vdp1-setup :illegal vdp1-unassigned :parts ((stage 8) (value 32)))
(define-executor vdp1-row-step vdp1-row :illegal vdp1-unassigned :parts ((stage 8) (value 32)))
(define-executor vdp1-pixel-step vdp1-pixel :illegal vdp1-unassigned :parts ((stage 8) (value 32)))

;;; ---- the drawing -------------------------------------------------------------------------------------------

(deftype vdp1-program () '(simple-array (unsigned-byte 64) (8)))
(declaim (type vdp1-program *vdp1-setup* *vdp1-row* *vdp1-pixel*) (type u32 *vdp1-setup-n* *vdp1-row-n* *vdp1-pixel-n*))
(defvar *vdp1-setup* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0) "the words of a set-up; 8 is more than any program has")
(defvar *vdp1-row* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0) "a row's")
(defvar *vdp1-pixel* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0) "a pixel's")
(defvar *vdp1-setup-n* 0) (defvar *vdp1-row-n* 0) (defvar *vdp1-pixel-n* 0)

(defmacro vdp1-run (p step program n)
  "the first N words of PROGRAM through the executor STEP"
  `(dotimes (k ,n) (,step ,p (wrap 8 (ash (aref ,program k) -32)) (wrap 32 (aref ,program k)))))

(defmacro do-vdp1-rows ((p y) &body body)
  "BODY for each row Y of the rectangle that was set up"
  `(loop for ,y of-type u32 from (vdp1-y0 ,p) below (vdp1-y1 ,p) do
     (setf (vdp1-y ,p) ,y)
     (vdp1-run ,p vdp1-row-step *vdp1-row* *vdp1-row-n*)
     ,@body))

(defun vdp1-one-by-one (p)
  "the pixels of the rectangle that was set up, each for itself"
  (declare (type vdp1 p))
  (do-vdp1-rows (p y)
    (loop for x of-type u32 from (vdp1-x0 p) below (vdp1-x1 p) do
      (setf (vdp1-x p) x)
      (vdp1-run p vdp1-pixel-step *vdp1-pixel* *vdp1-pixel-n*)))
  nil)

;;; a build that has the loops defines it again (line.lisp)
(declaim (notinline vdp1-pixels))
(defun vdp1-pixels (p)
  "the pixels of the rectangle that was set up"
  (declare (type vdp1 p))
  (vdp1-one-by-one p)
  nil)

(defun vdp1-draw (p)
  "the rectangle that the three programs say"
  (declare (type vdp1 p))
  (vdp1-run p vdp1-setup-step *vdp1-setup* *vdp1-setup-n*)
  (vdp1-pixels p)
  nil)

(defmacro define-vdp1-drawing (name (&rest arguments) doc &body body)
  "(NAME p argument ...) draws what BODY says, and (NAME-PROGRAMS argument ...) only makes its three programs"
  (let ((programs (intern (format nil "~A-PROGRAMS" name))) (names (mapcar #'first arguments)) (types (loop for (n type) in arguments collect `(type ,type ,n))))
    `(progn
       (defun ,programs ,names
         ,doc
         (declare ,@types)
         (setq *vdp1-setup-n* 0 *vdp1-row-n* 0 *vdp1-pixel-n* 0)
         (macrolet ((put (isa program n name word) `(setf (aref ,program ,n) (logior ,(insn-match (find-insn isa name)) (the u32 ,word)) ,n (+ ,n 1)))
                    (once (name word) `(put vdp1-setup *vdp1-setup* *vdp1-setup-n* ,name ,word))
                    (row (name) `(put vdp1-row *vdp1-row* *vdp1-row-n* ,name 0))
                    (pixel (name) `(put vdp1-pixel *vdp1-pixel* *vdp1-pixel-n* ,name 0)))
           ,@body)
         nil)
       (defun ,name (p ,@names)
         ,doc
         (declare (type vdp1 p) ,@types)
         (,programs ,@names)
         (vdp1-draw p)
         nil))))

(define-vdp1-drawing vdp1-erase ((wide u16) (high u16) (value u16))
    "the picture's WIDE x HIGH pixels of the frame buffer are VALUE (EWDR)"
  (once all (logior (ash wide 16) high)) (once paint value) (pixel plain) (pixel store))

(defmacro command-word (at) "the 16 bits at byte AT of the command" `(mem-read 16 (+ command ,at)))
(defmacro command-pair (at) "the 32 bits there" `(mem-read 32 (+ command ,at)))

;;; ---- Shared VDP1 pixel plot, texel decode (CM=0..5), and quad/line rasterizers -----------

(defun vdp1-plot (p x y val pmod)
  "Write 16-bit pixel VAL at (X, Y) in VDP1 framebuffer honoring System Clip and User Clip (CMDPMOD.CLIP/CMOD)."
  (declare (type vdp1 p) (type (signed-byte 32) x y) (type u16 val pmod))
  (let ((cx (sext 32 (vdp1-clip-x p)))
        (cy (sext 32 (vdp1-clip-y p))))
    (declare (type (signed-byte 32) cx cy))
    (when (and (>= x 0) (<= x cx) (< x 512) (>= y 0) (<= y cy) (< y 256))
      (let ((ok 1))
        (declare (type u8 ok))
        (when (logbitp 10 pmod) ; User Clip enable
          (let* ((ux0 (sext 32 (vdp1-uclip-x0 p)))
                 (uy0 (sext 32 (vdp1-uclip-y0 p)))
                 (ux1 (sext 32 (vdp1-uclip-x1 p)))
                 (uy1 (sext 32 (vdp1-uclip-y1 p)))
                 (inside (and (>= x ux0) (<= x ux1) (>= y uy0) (<= y uy1))))
            (declare (type (signed-byte 32) ux0 uy0 ux1 uy1))
            (if (logbitp 9 pmod) ; CMOD=1: clip inside (draw outside)
                (when inside (setq ok 0))
                (unless inside (setq ok 0)))))
        (when (= ok 1)
          (mem-write 16 (+ +vdp1-fb-at+ (ash (logior (ash (wrap 32 y) 9) (wrap 32 x)) 1)) val)))))
  nil)

(defun vdp1-fetch-and-plot (p x y base w colr pmod u v)
  "Fetch texel (U, V) from VDP1 VRAM in CM=0..5 and plot at (X, Y) if opaque (or SPD=1)."
  (declare (type vdp1 p) (type (signed-byte 32) x y) (type u32 base w u v) (type u16 colr pmod))
  (let* ((cm (ldb (byte 3 3) pmod))
         (spd (logbitp 6 pmod))
         (dot (+ (* v w) u))
         (val 0)
         (keep 0))
    (declare (type u8 cm keep) (type u32 dot) (type u16 val))
    (case cm
      (0 ; 4bpp 16-col bank
       (let* ((ww (mem-read 16 (+ +vdp1-vram-at+ (ash (logand (+ base (ash dot -2)) #x3FFFF) 1))))
              (nib (logand (ash ww (- (* 4 (logand dot 3)) 12)) 15)))
         (declare (type u16 ww) (type u8 nib))
         (setq val (logior (logand colr #xFFF0) nib)
               keep (if (or spd (/= nib 0)) 1 0))))
      (1 ; 4bpp 16-col LUT
       (let* ((ww (mem-read 16 (+ +vdp1-vram-at+ (ash (logand (+ base (ash dot -2)) #x3FFFF) 1))))
              (nib (logand (ash ww (- (* 4 (logand dot 3)) 12)) 15)))
         (declare (type u16 ww) (type u8 nib))
         (when (or spd (/= nib 0))
           (setq val (mem-read 16 (+ +vdp1-vram-at+ (ash (logand (+ (ash (logand colr #xFFFC) 2) nib) #x3FFFF) 1)))
                 keep 1))))
      (2 ; 8bpp 64-col bank
       (let* ((ww (mem-read 16 (+ +vdp1-vram-at+ (ash (logand (+ base (ash dot -1)) #x3FFFF) 1))))
              (px (if (= (logand dot 1) 0) (ash ww -8) (logand ww 255))))
         (declare (type u16 ww) (type u8 px))
         (setq val (logior (logand colr #xFFC0) (logand px #x3F))
               keep (if (or spd (/= px 0)) 1 0))))
      (3 ; 8bpp 128-col bank
       (let* ((ww (mem-read 16 (+ +vdp1-vram-at+ (ash (logand (+ base (ash dot -1)) #x3FFFF) 1))))
              (px (if (= (logand dot 1) 0) (ash ww -8) (logand ww 255))))
         (declare (type u16 ww) (type u8 px))
         (setq val (logior (logand colr #xFF80) (logand px #x7F))
               keep (if (or spd (/= px 0)) 1 0))))
      (4 ; 8bpp 256-col bank
       (let* ((ww (mem-read 16 (+ +vdp1-vram-at+ (ash (logand (+ base (ash dot -1)) #x3FFFF) 1))))
              (px (if (= (logand dot 1) 0) (ash ww -8) (logand ww 255))))
         (declare (type u16 ww) (type u8 px))
         (setq val (logior (logand colr #xFF00) px)
               keep (if (or spd (/= px 0)) 1 0))))
      (t ; 16bpp RGB555
       (let ((ww (mem-read 16 (+ +vdp1-vram-at+ (ash (logand (+ base dot) #x3FFFF) 1)))))
         (declare (type u16 ww))
         (setq val ww
               keep (if (or spd (logbitp 15 ww)) 1 0)))))
    (when (= keep 1)
      (vdp1-plot p x y val pmod)))
  nil)

(defun vdp1-line-seg (p x0 y0 x1 y1 val pmod)
  "Draw a 1-pixel Bresenham line from (X0, Y0) to (X1, Y1) in colour VAL."
  (declare (type vdp1 p) (type (signed-byte 32) x0 y0 x1 y1) (type u16 val pmod))
  (let* ((dx (abs (- x1 x0)))
         (dy (abs (- y1 y0)))
         (sx (if (< x0 x1) 1 -1))
         (sy (if (< y0 y1) 1 -1))
         (err (- dx dy))
         (x x0) (y y0)
         (steps (min 1024 (+ dx dy 1))))
    (declare (type (signed-byte 32) dx dy sx sy err x y steps))
    (dotimes (i steps)
      (vdp1-plot p x y val pmod)
      (when (and (= x x1) (= y y1)) (return))
      (let ((e2 (* 2 err)))
        (declare (type (signed-byte 32) e2))
        (when (> e2 (- dy)) (setq err (- err dy) x (+ x sx)))
        (when (< e2 dx)     (setq err (+ err dx) y (+ y sy))))))
  nil)

(defun vdp1-draw-quad (p ax ay bx by cx cy dx dy textured base tw th colr pmod ctrl)
  "Walk left edge A->D and right edge B->C, rasterizing a textured or solid Saturn quad."
  (declare (type vdp1 p) (type (signed-byte 32) ax ay bx by cx cy dx dy)
           (type u8 textured) (type u32 base tw th) (type u16 colr pmod ctrl))
  (let* ((lsteps (max (abs (- dx ax)) (abs (- dy ay))))
         (rsteps (max (abs (- cx bx)) (abs (- cy by))))
         (vsteps (min 512 (max lsteps rsteps)))
         (hflip (logbitp 4 ctrl))
         (vflip (logbitp 5 ctrl)))
    (declare (type (signed-byte 32) lsteps rsteps vsteps))
    (loop for vs of-type (signed-byte 32) from 0 to vsteps do
      (let* ((lx (if (= vsteps 0) ax (+ ax (truncate (* (- dx ax) vs) vsteps))))
             (ly (if (= vsteps 0) ay (+ ay (truncate (* (- dy ay) vs) vsteps))))
             (rx (if (= vsteps 0) bx (+ bx (truncate (* (- cx bx) vs) vsteps))))
             (ry (if (= vsteps 0) by (+ by (truncate (* (- cy by) vs) vsteps))))
             (hsteps (min 512 (max (abs (- rx lx)) (abs (- ry ly)))))
             (tv (if (= textured 1)
                     (let ((raw-v (min (- th 1) (wrap 32 (truncate (* th vs) (+ vsteps 1))))))
                       (declare (type u32 raw-v))
                       (if vflip (- th 1 raw-v) raw-v))
                     0)))
        (declare (type (signed-byte 32) lx ly rx ry hsteps) (type u32 tv))
        (loop for hs of-type (signed-byte 32) from 0 to hsteps do
          (let ((px (if (= hsteps 0) lx (+ lx (truncate (* (- rx lx) hs) hsteps))))
                (py (if (= hsteps 0) ly (+ ly (truncate (* (- ry ly) hs) hsteps)))))
            (declare (type (signed-byte 32) px py))
            (if (= textured 1)
                (let* ((raw-u (min (- tw 1) (wrap 32 (truncate (* tw hs) (+ hsteps 1)))))
                       (tu (if hflip (- tw 1 raw-u) raw-u)))
                  (declare (type u32 raw-u tu))
                  (vdp1-fetch-and-plot p px py base tw colr pmod tu tv))
                (vdp1-plot p px py colr pmod)))))))
  nil)

(define-vdp1-drawing vdp1-polygon ((command u32))
    "the polygon whose command lies at the address COMMAND"
  (once corner0 (command-pair #x0C)) (once corner1 (command-pair #x10)) (once corner2 (command-pair #x14)) (once corner3 (command-pair #x18))
  (once hull 0) (once paint (command-word #x06))
  (pixel plain) (pixel store))

(define-vdp1-drawing vdp1-sprite ((command u32))
    "the normal sprite (0h) at COMMAND across all 6 VDP1 colour modes (CM=0..5)"
  (once corner0 (command-pair #x0C)) (once size (command-word #x0A)) (once source (command-word #x08)) (once paint (command-word #x06))
  (row line)
  (pixel dot)
  (case (ldb (byte 3 3) (command-word #x04))
    (0 (pixel nibbles-bank))
    (1 (pixel nibbles-lut))
    (2 (pixel bytes-64))
    (3 (pixel bytes-128))
    (4 (pixel bytes))
    (t (pixel words)))
  (pixel store))

(defun vdp1-normal-sprite (p command)
  "Draw VDP1 Normal Sprite (0h) at COMMAND, using fast 3-stage pipeline unless DIR/SPD/User Clip is set."
  (declare (type vdp1 p) (type u32 command))
  (let ((ctrl (command-word #x00))
        (pmod (command-word #x04)))
    (declare (type u16 ctrl pmod))
    (if (and (= (logand ctrl #x30) 0) (= (logand pmod #x0640) 0))
        (vdp1-sprite p command)
        (let* ((colr (command-word #x06))
               (base (* 4 (command-word #x08)))
               (sz (command-word #x0A))
               (tw (* 8 (ldb (byte 6 8) sz)))
               (th (ldb (byte 8 0) sz))
               (ax (+ (sext 32 (vdp1-local-x p)) (sext 13 (logand (command-word #x0C) #x1FFF))))
               (ay (+ (sext 32 (vdp1-local-y p)) (sext 13 (logand (command-word #x0E) #x1FFF)))))
          (declare (type u16 colr sz) (type u32 base tw th) (type (signed-byte 32) ax ay))
          (when (and (> tw 0) (> th 0))
            (let ((bx (+ ax tw -1))
                  (dy (+ ay th -1)))
              (declare (type (signed-byte 32) bx dy))
              (vdp1-draw-quad p ax ay bx ay bx dy ax dy 1 base tw th colr pmod ctrl))))))
  nil)

(defun vdp1-quad-polygon (p command)
  "Draw VDP1 Polygon (4h) at COMMAND, using fast 3-stage box when unclipped and axis-aligned, else quad raster."
  (declare (type vdp1 p) (type u32 command))
  (let* ((pmod (command-word #x04))
         (colr (command-word #x06))
         (lx (sext 32 (vdp1-local-x p)))
         (ly (sext 32 (vdp1-local-y p)))
         (ax (+ lx (sext 13 (logand (command-word #x0C) #x1FFF))))
         (ay (+ ly (sext 13 (logand (command-word #x0E) #x1FFF))))
         (bx (+ lx (sext 13 (logand (command-word #x10) #x1FFF))))
         (by (+ ly (sext 13 (logand (command-word #x12) #x1FFF))))
         (cx (+ lx (sext 13 (logand (command-word #x14) #x1FFF))))
         (cy (+ ly (sext 13 (logand (command-word #x16) #x1FFF))))
         (dx (+ lx (sext 13 (logand (command-word #x18) #x1FFF))))
         (dy (+ ly (sext 13 (logand (command-word #x1A) #x1FFF)))))
    (declare (type u16 pmod colr) (type (signed-byte 32) lx ly ax ay bx by cx cy dx dy))
    (if (and (= (logand pmod #x0600) 0) (= ay by) (= cy dy) (= ax dx) (= bx cx))
        (vdp1-polygon p command)
        (vdp1-draw-quad p ax ay bx by cx cy dx dy 0 0 0 0 colr pmod 0)))
  nil)

(defun vdp1-scaled-sprite (p command)
  "Draw VDP1 Scaled Sprite (1h) at COMMAND with ZP[3:0] zoom point, DIR flip, and CM=0..5 [YMIR], [MEDNAFEN-SS]."
  (declare (type vdp1 p) (type u32 command))
  (let* ((ctrl (command-word #x00))
         (pmod (command-word #x04))
         (colr (command-word #x06))
         (base (* 4 (command-word #x08)))
         (sz (command-word #x0A))
         (tw (* 8 (ldb (byte 6 8) sz)))
         (th (ldb (byte 8 0) sz))
         (xa (sext 13 (logand (command-word #x0C) #x1FFF)))
         (ya (sext 13 (logand (command-word #x0E) #x1FFF)))
         (xb-u (command-word #x10))
         (yb-u (command-word #x12))
         (dx (if (> xb-u 0) (- xb-u 1) 0))
         (dy (if (> yb-u 0) (- yb-u 1) 0))
         (xc (sext 13 (logand (command-word #x14) #x1FFF)))
         (yc (sext 13 (logand (command-word #x16) #x1FFF)))
         (zph (ldb (byte 2 8) ctrl))
         (zpv (ldb (byte 2 10) ctrl))
         (lx (sext 32 (vdp1-local-x p)))
         (ly (sext 32 (vdp1-local-y p)))
         (x0 xa) (x1 xa) (y0 ya) (y1 ya))
    (declare (type u16 ctrl pmod colr sz xb-u yb-u) (type u32 base tw th)
             (type u8 zph zpv) (type (signed-byte 32) xa ya dx dy xc yc lx ly x0 x1 y0 y1))
    (when (or (= tw 0) (= th 0)) (return-from vdp1-scaled-sprite nil))
    (case zph
      (0 (setq x1 xc))
      (1 (setq x1 (+ xa dx)))
      (2 (setq x0 (- xa (ash xb-u -1)) x1 (+ (- xa (ash xb-u -1)) dx)))
      (t (setq x0 (- xa dx))))
    (case zpv
      (0 (setq y1 yc))
      (1 (setq y1 (+ ya dy)))
      (2 (setq y0 (- ya (ash yb-u -1)) y1 (+ (- ya (ash yb-u -1)) dy)))
      (t (setq y0 (- ya dy))))
    (let ((ax (+ x0 lx)) (bx (+ x1 lx)) (ay (+ y0 ly)) (dy-v (+ y1 ly)))
      (declare (type (signed-byte 32) ax bx ay dy-v))
      (vdp1-draw-quad p ax ay bx ay bx dy-v ax dy-v 1 base tw th colr pmod ctrl)))
  nil)

(defun vdp1-distorted-sprite (p command)
  "Draw VDP1 Distorted Sprite (2h/3h) textured quad at COMMAND [YMIR], [MEDNAFEN-SS]."
  (declare (type vdp1 p) (type u32 command))
  (let* ((ctrl (command-word #x00))
         (pmod (command-word #x04))
         (colr (command-word #x06))
         (base (* 4 (command-word #x08)))
         (sz (command-word #x0A))
         (tw (* 8 (ldb (byte 6 8) sz)))
         (th (ldb (byte 8 0) sz))
         (lx (sext 32 (vdp1-local-x p)))
         (ly (sext 32 (vdp1-local-y p)))
         (ax (+ lx (sext 13 (logand (command-word #x0C) #x1FFF))))
         (ay (+ ly (sext 13 (logand (command-word #x0E) #x1FFF))))
         (bx (+ lx (sext 13 (logand (command-word #x10) #x1FFF))))
         (by (+ ly (sext 13 (logand (command-word #x12) #x1FFF))))
         (cx (+ lx (sext 13 (logand (command-word #x14) #x1FFF))))
         (cy (+ ly (sext 13 (logand (command-word #x16) #x1FFF))))
         (dx (+ lx (sext 13 (logand (command-word #x18) #x1FFF))))
         (dy (+ ly (sext 13 (logand (command-word #x1A) #x1FFF)))))
    (declare (type u16 ctrl pmod colr sz) (type u32 base tw th)
             (type (signed-byte 32) lx ly ax ay bx by cx cy dx dy))
    (when (or (= tw 0) (= th 0)) (return-from vdp1-distorted-sprite nil))
    (vdp1-draw-quad p ax ay bx by cx cy dx dy 1 base tw th colr pmod ctrl))
  nil)

(defun vdp1-polyline (p command)
  "Draw VDP1 Polyline (5h/7h): 4 edges A->B->C->D->A."
  (declare (type vdp1 p) (type u32 command))
  (let* ((pmod (command-word #x04))
         (colr (command-word #x06))
         (lx (sext 32 (vdp1-local-x p)))
         (ly (sext 32 (vdp1-local-y p)))
         (ax (+ lx (sext 13 (logand (command-word #x0C) #x1FFF))))
         (ay (+ ly (sext 13 (logand (command-word #x0E) #x1FFF))))
         (bx (+ lx (sext 13 (logand (command-word #x10) #x1FFF))))
         (by (+ ly (sext 13 (logand (command-word #x12) #x1FFF))))
         (cx (+ lx (sext 13 (logand (command-word #x14) #x1FFF))))
         (cy (+ ly (sext 13 (logand (command-word #x16) #x1FFF))))
         (dx (+ lx (sext 13 (logand (command-word #x18) #x1FFF))))
         (dy (+ ly (sext 13 (logand (command-word #x1A) #x1FFF)))))
    (declare (type u16 pmod colr) (type (signed-byte 32) lx ly ax ay bx by cx cy dx dy))
    (vdp1-line-seg p ax ay bx by colr pmod)
    (vdp1-line-seg p bx by cx cy colr pmod)
    (vdp1-line-seg p cx cy dx dy colr pmod)
    (vdp1-line-seg p dx dy ax ay colr pmod))
  nil)

(defun vdp1-line (p command)
  "Draw VDP1 Line (6h): single edge A->B."
  (declare (type vdp1 p) (type u32 command))
  (let* ((pmod (command-word #x04))
         (colr (command-word #x06))
         (lx (sext 32 (vdp1-local-x p)))
         (ly (sext 32 (vdp1-local-y p)))
         (ax (+ lx (sext 13 (logand (command-word #x0C) #x1FFF))))
         (ay (+ ly (sext 13 (logand (command-word #x0E) #x1FFF))))
         (bx (+ lx (sext 13 (logand (command-word #x10) #x1FFF))))
         (by (+ ly (sext 13 (logand (command-word #x12) #x1FFF)))))
    (declare (type u16 pmod colr) (type (signed-byte 32) lx ly ax ay bx by))
    (vdp1-line-seg p ax ay bx by colr pmod))
  nil)
