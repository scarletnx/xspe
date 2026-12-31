;; A cube map whose faces were drawn: each of the six, and each of its
;; levels, is a render target of its own, face 0 at the cube's address. A
;; 64 x 64 A8R8G8B8 cube with two levels has its twelve images cleared to
;; twelve colours; then a 16 x 16 display buffer is filled with the cube's
;; texel in one direction, for each face, and for one in the second level. A
;; face is cleared again and read in the same frame, and read once more with
;; nothing new. Then a cube that the CPU wrote, one of whose faces was
;; cleared: another face of it is read from memory. Then a draw that reads one
;; face as a 2D texture and the cube, made again in that draw, in another unit.
;; Last a cube whose faces were drawn as one 32-bit float a texel and that is
;; read as A8R8G8B8. The cube that the CPU wrote is read in the face that was
;; cleared, too. Then 2D textures whose levels were drawn: level 0 is the CPU's
;; and levels 1 and 2 are cleared; one of them again in the same frame; a level
;; that nobody drew; level 0 written anew by the CPU; levels 0 and 1 both drawn;
;; and one of 16-bit floats, level 1 drawn. Then surfaces that a texture of another
;; kind reads: memory drawn as colours, as a depth, and as colours again, read
;; as A8R8G8B8 each time. Then a texture in memory whose red comes from the
;; texels' alpha, with gamma. Then a depth texture whose remap has zero for its
;; green and one for its blue, and the same with a compare. Last cubes of depths:
;; one whose six faces were drawn, and one with a face drawn and the others in
;; memory (16 bits a depth), both read with a compare. And a texture of 32 MiB when the frame's
;; upload space has 24 left. Each line: the pixel, which must be
;; that face's or level's colour (the sum of both textures' in the draw with
;; two), and how often a texture was made from its targets.
;; Lowered with the vulkan resolute (tests/present/gpu.cmake) it runs under
;; the Khronos validation layer: a target's image is not a cube, and a cube's
;; shader that reads it reads past the image's end. In ctil --eval
;; (cpufliptrace.lisp) the reference device has no pixels.
;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ps3.present)

(defconstant +io+ #x10000000)           ; IO offset 0
(defconstant +control+ #x0FFFF000)
(defconstant +local+ #xC0000000)

;; (define-words name words-form): a typed u32 array computed at compile time
(defmacro define-words (name form)
  (let ((words (eval form)))
    `(progn
       (declaim (type (simple-array (unsigned-byte 32) (,(length words))) ,name))
       (defparameter ,name (make-array ,(length words) :element-type '(unsigned-byte 32)
                                                       :initial-contents ',words)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *directions* '((1.0 0.0 0.0) (-1.0 0.0 0.0) (0.0 1.0 0.0) (0.0 -1.0 0.0) (0.0 0.0 1.0) (0.0 0.0 -1.0)))
  (defparameter *colours* '(#xFF102030 #xFF405060 #xFF708090 #xFFA0B0C0 #xFFD0E0F0 #xFF153759))
  (defparameter *small-colours* '(#xFF010203 #xFF040506 #xFF070809 #xFF0A0B0C #xFF0D0E0F #xFF101112))
  (defparameter *face-bytes* (* 256 (+ 64 32)))           ; both levels' rows are 256 bytes apart

  (defun cube-vp-words ()
    "o[0] = v[0]"
    (loop for i in (list (isa.rsx::vp-assemble :vec 'isa.rsx::vmov :vres t :dst 0 :isrc 0
                                               :src0 (isa.rsx::vp-src-bits :input 0) :end t))
          append (loop for k below 4 collect (ldb (byte 32 (* 32 (- 3 k))) i))))

  (defun cube-fp-words (direction)
    "R0 = TEX0(DIRECTION), a cube of depths compared with 0.5"
    (isa.rsx::fp-memory-words
     (list (isa.rsx::fp-assemble 'isa.rsx::mov :dst 1 :src0 (isa.rsx::fp-src-bits :const 0))
           (apply #'isa.rsx::fp-constant (append direction '(0.5)))
           (isa.rsx::fp-assemble 'isa.rsx::tex :dst 0 :tex 0 :src0 (isa.rsx::fp-src-bits :temp 1) :end t))))

  (defun two-fp-words ()
    "R0 = TEX0(0.5 0.5) + TEX1(-x)"
    (isa.rsx::fp-memory-words
     (list (isa.rsx::fp-assemble 'isa.rsx::mov :dst 1 :src0 (isa.rsx::fp-src-bits :const 0))
           (isa.rsx::fp-constant 0.5 0.5 0.0 0.0)
           (isa.rsx::fp-assemble 'isa.rsx::mov :dst 2 :src0 (isa.rsx::fp-src-bits :const 0))
           (isa.rsx::fp-constant -1.0 0.0 0.0 0.0)
           (isa.rsx::fp-assemble 'isa.rsx::tex :dst 1 :tex 0 :src0 (isa.rsx::fp-src-bits :temp 1))
           (isa.rsx::fp-assemble 'isa.rsx::tex :dst 2 :tex 1 :src0 (isa.rsx::fp-src-bits :temp 2))
           (isa.rsx::fp-assemble 'isa.rsx::add :dst 0 :src0 (isa.rsx::fp-src-bits :temp 1)
                                 :src1 (isa.rsx::fp-src-bits :temp 2) :end t))))

  (defun surface (side pitch offset &optional (format #x108))
    `((NV4097_SET_SURFACE_CLIP_HORIZONTAL ,(ash side 16) ,(ash side 16) ,format ,pitch ,offset)
      (NV4097_SET_VIEWPORT_HORIZONTAL ,(ash side 16) ,(ash side 16))
      (NV4097_SET_SCISSOR_HORIZONTAL ,(ash side 16) ,(ash side 16))
      (NV4097_SET_CLEAR_RECT_HORIZONTAL ,(ash side 16) ,(ash side 16))))

  (defun clear-target (side offset colour &optional (format #x108))
    `(,@(surface side 256 offset format) (NV4097_SET_COLOR_CLEAR_VALUE ,colour) (NV4097_CLEAR_SURFACE #xF0)))

  (defun clear-depth (side offset value &optional (format #x148))
    "a surface of SIDE x SIDE depths, Z24S8, at OFFSET, and no colours beside it, cleared to VALUE"
    `((NV4097_SET_SURFACE_COLOR_TARGET 0)
      ,@(surface side 256 #x700000 format) (NV4097_SET_CONTEXT_DMA_ZETA #xFEED0000)
      (NV4097_SET_SURFACE_ZETA_OFFSET ,offset) (NV4097_SET_SURFACE_PITCH_Z 256)
      (NV4097_SET_ZSTENCIL_CLEAR_VALUE ,value) (NV4097_CLEAR_SURFACE 3) (NV4097_SET_SURFACE_COLOR_TARGET 1)))

  (defun cube (offset levels min-lod &optional (unit 0) (format #xA5) (address #x00030303))
    "texture UNIT: an A8R8G8B8 cube, 64 x 64, linear, nearest texel and level, rows 256 bytes apart"
    `(((NV4097_SET_TEXTURE_OFFSET ,unit) ,offset ,(logior 1 4 8 (ash 2 4) (ash format 8) (ash levels 16)) ,address
                                 ,(logior #x80000000 (ash min-lod 27) (ash #xC00 7)) #xAAE4
                                 ,(logior (ash 3 16) (ash 1 24)) ,(logior (ash 64 16) 64))
      ((NV4097_SET_TEXTURE_CONTROL3 ,unit) 256)))

  (defun flat (offset)
    "texture 0: the 64 x 64 texels at OFFSET as a 2D A8R8G8B8 texture"
    `(((NV4097_SET_TEXTURE_OFFSET 0) ,offset ,(logior 1 8 (ash 2 4) (ash #xA5 8) (ash 1 16)) #x00030303 #x80000000 #xAAE4
                                     ,(logior (ash 1 16) (ash 1 24)) ,(logior (ash 64 16) 64))
      ((NV4097_SET_TEXTURE_CONTROL3 0) 256)))

  (defun levels (offset levels min-lod &key (side 64) (format #xA5) (address #x00030303) (remap #xAAE4) (kill 0))
    "texture 0: SIDE x SIDE texels at OFFSET and LEVELS levels, 2D, nearest texel and level, rows 256 bytes apart. ADDRESS:
     also the gamma (bits 20 up: R G B A) and the depth compare (28 up); REMAP: what each of A R G B gets; KILL: the
     alpha kill, with which a depth format is read as a value and not compared"
    `(((NV4097_SET_TEXTURE_OFFSET 0) ,offset ,(logior 1 8 (ash 2 4) (ash format 8) (ash levels 16)) ,address
                                     ,(logior #x80000000 (ash min-lod 27) (ash #xC00 7) (ash kill 2)) ,remap
                                     ,(logior (ash 3 16) (ash 1 24)) ,(logior (ash side 16) side))
      ((NV4097_SET_TEXTURE_CONTROL3 0) 256)))

  (defun show (face step)
    "the display buffer filled with the cube's texel in FACE's direction, and a flip"
    `(,@(surface 16 64 0)
      (NV4097_SET_VIEWPORT_OFFSET 8.0 8.0 0.5 0.0 8.0 8.0 0.5 0.0)
      (NV4097_SET_SHADER_PROGRAM ,(logior 1 (+ #x20000 (* 256 face))))
      (NV4097_SET_BEGIN_END 8) (NV4097_DRAW_ARRAYS ,(ash 3 24)) (NV4097_SET_BEGIN_END 0)
      (GCM_FLIP_COMMAND 0) ,(intern (format nil "STEP-~D" step))))

  (defparameter *cube-source*
    `((NV4097_SET_CONTEXT_DMA_COLOR_A #xFEED0000 #xFEED0000)
      (NV4097_SET_SURFACE_COLOR_TARGET 1)
      (NV4097_SET_COLOR_MASK #x01010101)
      (NV4097_SET_TRANSFORM_PROGRAM_LOAD 0)
      (NV4097_SET_TRANSFORM_PROGRAM ,@(cube-vp-words))
      (NV4097_SET_TRANSFORM_PROGRAM_START 0)
      (NV4097_SET_VERTEX_ATTRIB_OUTPUT_MASK 1)
      (NV4097_SET_SHADER_CONTROL #x40)
      (NV4097_SET_VERTEX_DATA_ARRAY_OFFSET #x80100000)
      (NV4097_SET_VERTEX_DATA_ARRAY_FORMAT #x1042)
      ,@(loop for c in *colours* for d in *small-colours* for f from 0
              append (clear-target 64 (+ #x100000 (* f *face-bytes*)) c)
              append (clear-target 32 (+ #x100000 (* f *face-bytes*) (* 64 256)) d))
      ,@(cube #x100000 2 0)
      ,@(loop for f below 6 append (show f (+ f 1)))
      ,@(cube #x100000 2 1) ,@(show 3 7)
      ,@(cube #x100000 2 0)
      ,@(clear-target 64 (+ #x100000 (* 4 *face-bytes*)) #xFFABCDEF) ,@(show 4 8)
      ,@(show 4 9)
      ,@(clear-target 64 #x200000 #xFF998877) ,@(cube #x200000 1 0) ,@(show 1 10)
      ,@(clear-target 64 (+ #x100000 (* 4 *face-bytes*)) #xFF112233)
      ,@(flat (+ #x100000 (* 4 *face-bytes*))) ,@(cube #x100000 2 0 1) ,@(show 6 11)
      ((NV4097_SET_TEXTURE_CONTROL0 1) 0)
      ,@(loop for f below 6 append (clear-target 64 (+ #x300000 (* f 256 64)) (if (= f 2) #xFF300000 #xFF000000) #x10D))
      ,@(cube #x300000 1 0) ,@(show 2 12)
      ,@(cube #x200000 1 0) ,@(show 0 13)
      ,@(clear-target 32 #x404000 #xFF1A2B3C) ,@(clear-target 16 #x406000 #xFF4D5E6F)
      ,@(loop for l below 3 append (levels #x400000 3 l) append (show 0 (+ 14 l)))
      ,@(clear-target 32 #x404000 #xFF7A8B9C) ,@(levels #x400000 3 1) ,@(show 0 17)
      ,@(show 0 18)
      ,@(levels #x400000 4 3) ,@(show 0 19)
      ,@(levels #x400000 3 0) ,@(show 0 20)
      ,@(levels #x400000 3 2) ,@(show 0 21)
      ,@(clear-target 64 #x400000 #xFF0F1E2D) ,@(levels #x400000 2 1) ,@(show 0 22)
      ,@(levels #x400000 2 0) ,@(show 0 23)
      ,@(clear-target 16 #x502000 #xFF80FF40 #x10B)
      ,@(levels #x500000 2 1 :side 32 :format #xBA) ,@(show 0 24)
      ,@(levels #x500000 2 0 :side 32 :format #xBA) ,@(show 0 25)
      ,@(clear-target 64 #x600000 #xFF112233) ,@(levels #x600000 1 0) ,@(show 0 26)
      ,@(clear-depth 64 #x600000 #x80402000) ,@(show 0 27)
      ,@(clear-target 64 #x600000 #xFF445566) ,@(show 0 28)
      ,@(levels #x608000 1 0 :format #xA8 :address #x00730303 :remap #xAAE0) ,@(show 0 29)
      ,@(clear-depth 64 #x600000 #x80402000)
      ,@(levels #x600000 1 0 :format #xB0 :remap #x4AE4 :kill 1) ,@(show 0 30)
      ,@(levels #x600000 1 0 :format #xB0 :remap #x4AE4 :address #x10030303) ,@(show 0 31) ,@(show 4 32)
      ,@(loop for f below 6 append (clear-depth 64 (+ #x800000 (* f 256 64)) (if (= f 2) #xC0000000 #x40000000)))
      ,@(cube #x800000 1 0 0 #xB0 #x10030303) ,@(show 1 33) ,@(show 2 34)
      ,@(clear-depth 64 #x840000 #x4000 #x128)
      ,@(cube #x840000 1 0 0 #xB2 #x10030303) ,@(show 0 35) ,@(show 1 36)
      ((NV4097_SET_TEXTURE_OFFSET 0) #x2000000 ,(logior 1 8 (ash 2 4) (ash #xA5 8) (ash 1 16)) #x00030303 #x80000000
                                     #xAAE4 ,(logior (ash 1 16) (ash 1 24)) ,(logior (ash 4096 16) 2048))
      ((NV4097_SET_TEXTURE_CONTROL3 0) 16384) ,@(show 0 37)
      (:jump step-37))))

(define-words *stream* (rsx-assemble #x1000 *cube-source*))
(define-words *fragment-programs* (loop for w in (append (mapcar #'cube-fp-words *directions*) (list (two-fp-words)))
                                        append (append w (loop repeat (- 64 (length w)) collect 0))))
(define-words *positions* (mapcar #'f32-bits '(-1.0 -1.0 0.5 1.0  1.0 -1.0 0.5 1.0  1.0 1.0 0.5 1.0  -1.0 1.0 0.5 1.0)))
(define-words *cube-steps* (let ((labels (rsx-assemble-labels #x1000 *cube-source*)))
                        (loop for k from 1 to 37
                              collect (cdr (assoc (format nil "STEP-~D" k) labels :key #'symbol-name :test #'string=)))))

(declaim (type rsx *rsx*))
(defvar *rsx* (make-rsx))

(defmacro put-words (ea words)
  "the u32 array WORDS at guest EA"
  `(dotimes (i (length ,words)) (mem-write 32 (+ ,ea (* 4 i)) (aref ,words i))))

(defun cube-step (k label)
  "run step K (1 the first): the pixel of the picture it flips, and the cubes made from targets"
  (declare (type (unsigned-byte 32) k))
  (let* ((r *rsx*) (flips (rsx-flips r)) (copies (present::vgx-cube-copies present::*vkgfx*)))
    (declare (type (unsigned-byte 32) flips copies))
    (mem-write 32 +control+ (aref *cube-steps* (- k 1)))
    (rsx-run r 1000)
    (host-write-string label)
    (unless (= (rsx-status r) +rsx-idle+)
      (host-write-string ": status ") (host-write-udec (rsx-status r)))
    (unless (= (rsx-flips r) flips)
      (host-write-string ": ") (host-write-hex (host-vkp-pixel 8 8) 8))
    (host-write-string ", made ") (host-write-udec (- (present::vgx-cube-copies present::*vkgfx*) copies))
    (host-newline))
  nil)

(define-entry main "main" ()
  (let ((r *rsx*))
    (setf (rsx-io-base r) +io+ (rsx-io-size r) #x1000000 (rsx-control r) +control+ (rsx-label-base r) #x0FF00000
          (aref (rsx-display-width r) 0) 16 (aref (rsx-display-height r) 0) 16
          (aref (rsx-display-pitch r) 0) 64 (rsx-display-count r) 1)
    (put-words (+ +io+ #x100000) *positions*)
    (put-words (+ +local+ #x20000) *fragment-programs*)
    (put-words (+ +io+ #x1000) *stream*)
    ;; the cube the CPU wrote: one level, so its faces are 64 rows apart; -x in one colour
    (dotimes (i 4096) (mem-write 32 (+ +local+ #x204000 (* 4 i)) #xFF314253))
    ;; DXT5: alpha 80h, colour 428284h in each texel. Its view can decode gamma, the texel's red green and blue
    (dotimes (i 256)
      (let ((ea (+ +local+ #x608000 (* 16 i))))
        (mem-write 32 ea #x80800000) (mem-write 32 (+ ea 4) 0) (mem-write 32 (+ ea 8) #x10441044) (mem-write 32 (+ ea 12) 0)))
    (dotimes (i 4096) (mem-write 32 (+ +local+ #x844000 (* 4 i)) #xC000C000))
    (mem-write 32 (+ +local+ #x2000000 (* 4 4095)) #xFF5A6B7C)
    ;; levels 0 and 3 of a texture, and level 0 of one of floats: 1.0 0.5 0.0 1.0
    (dotimes (i 4096) (mem-write 32 (+ +local+ #x400000 (* 4 i)) #xFFA1B2C3))
    (dotimes (i 512) (mem-write 32 (+ +local+ #x407000 (* 4 i)) #xFFD4E5F6))
    (dotimes (i 1024)
      (mem-write 32 (+ +local+ #x500000 (* 8 i)) #x3C003800) (mem-write 32 (+ +local+ #x500004 (* 8 i)) #x00003C00))
    (mem-write 32 (+ +control+ 4) #x1000)
    (when (/= (present-open 16 16 2) 0)
      (host-write-string "SKIP: no Vulkan device") (host-newline)
      (return-from main nil))
    (cube-step 1 "+x") (cube-step 2 "-x") (cube-step 3 "+y") (cube-step 4 "-y") (cube-step 5 "+z") (cube-step 6 "-z")
    (cube-step 7 "-y, the second level")
    (cube-step 8 "+z, cleared again in this frame")
    (cube-step 9 "+z, nothing new")
    (cube-step 10 "-x of a cube in memory, its +x cleared")
    (cube-step 11 "+z as a 2D texture, cleared again, and -x of the cube")
    (cube-step 12 "+y drawn as a float, read as A8R8G8B8")
    (cube-step 13 "+x of the cube in memory, cleared")
    (cube-step 14 "level 0 in memory, levels 1 and 2 cleared: level 0")
    (cube-step 15 "level 1") (cube-step 16 "level 2")
    (cube-step 17 "level 1, cleared again in this frame")
    (cube-step 18 "level 1, nothing new")
    (cube-step 19 "level 3, in memory")
    (dotimes (i 4096) (mem-write 32 (+ +local+ #x400000 (* 4 i)) #xFF123456))
    (cube-step 20 "level 0, written anew")
    (cube-step 21 "level 2")
    (cube-step 22 "level 0 cleared: level 1")
    (cube-step 23 "level 0")
    (cube-step 24 "floats, level 1 cleared")
    (cube-step 25 "floats, level 0 in memory")
    (cube-step 26 "a surface of colours")
    (cube-step 27 "drawn as a depth, 804020h, since")
    (cube-step 28 "and as colours again")
    (cube-step 29 "gamma of 428284h, alpha 80h, its red from the alpha")
    (cube-step 30 "a depth, 804020h, green zero and blue one")
    (cube-step 31 "the same, less than 0") (cube-step 32 "less than 1")
    (cube-step 33 "-x of a cube of depths, 1/4: less than 1/2") (cube-step 34 "+y, 3/4")
    (cube-step 35 "+x of one of 16 bits, drawn, 1/4") (cube-step 36 "-x, in memory, 3/4")
    (present::present-frame *present*)
    ;; the reference device has 16 MiB in all
    (let ((limit (present::pr-upload-limit *present*)) (left (* 24 1024 1024)))
      (declare (type (unsigned-byte 32) limit left))
      (when (> limit left)
        (present::present-upload-chunk-at *present* (- limit left))
        (cube-step 37 "a texture for which the frame has no room")))
    (host-write-string "skipped ") (host-write-udec (pr-skipped *present*)) (host-newline)
    (host-vkp-dump "present.ppm")
    (present-close)))
