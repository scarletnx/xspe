;;;; cfl.lisp - the 3DS's Mii parts, CFL_Res.dat, from the same parts: its meshes and RGBA4 textures, in the RomFS of its archive.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/common/utilities/mii_model.c ([SCARLETNX]:
;;;; part_mesh, cfl_mesh, cfl_tex, snx_mii_cfl_write, snx_mii_cfl_romfs), the
;;;; layout citra_system_archives' mii.py writes.
;;;;
;;;; CFL_Res.dat is the one file of the 3DS's Mii data archive
;;;; (0004009B00010202) that a game's face library builds a Mii's head from:
;;;; 20 sections, 9 of meshes (beard, hat, faceline, forehead, glass, hair,
;;;; mask, noseline, nose) and 11 of textures (hat, eye, eyebrow, beard,
;;;; wrinkle, makeup, glass, mole, mouth, mustache, noseline). A section is its
;;;; item count and largest item, then an offset an item (from the section's
;;;; data, its low 22 bits; its high 10 bits 1 + the earlier item it is the
;;;; same as, which has the data) and the data's end. A hat, forehead or hair
;;;; section has 264 items, the cap forms from 132.
;;;;
;;;;   * A mesh: a faceline's hair, nose and beard places (9 floats), a hair
;;;;     style's hat front, side and top (each a rotation, then a place: 18);
;;;;     its vertex, normal and texture coordinate counts and one index list;
;;;;     each vertex's place and normal in 1/256ths, its texture coordinate in
;;;;     1/8192ths, signed 16 bits; then the list (4, its count) and its
;;;;     indices, a byte each, so no mesh has more than 256 vertices (the
;;;;     shapes of model.lisp at MM-Q-CTR); a mask's triangles each cover all
;;;;     of its 16 by 16 grid. Every item 4-aligned.
;;;;   * A texture: its width and height (a power of two at most half the
;;;;     Switch's Low one, 8 to 64), one level, format RGBA4 (10), its wrap on u
;;;;     (clamped for a noseline, repeated for a hat, mirrored at the face's
;;;;     middle else), then its texels in the 3DS's 8 by 8 tiles. A one-channel
;;;;     drawing in all four channels; an eye's and a mouth's as the Switch's (G
;;;;     white or teeth, B iris, R lips, A all of it); a glass's cover in A too.
;;;;
;;;; (mm-cfl-romfs out room): the archive's RomFS (level 3: its header, the
;;;; root folder, CFL_Res.dat in it) at OUT -> its size, 0 when it does not
;;;; fit ROOM (said).

(in-package :lib.mii)

(defconstant mm-cfl-sections 20)
(defconstant mm-cfl-meshes 9)
(defconstant mm-cfl-faceline 2)
(defconstant mm-cfl-hair 5)
(defconstant mm-cfl-mask 6)

(declaim (type (simple-array (unsigned-byte 16) (20)) *mm-cfl-items*)
         (type (simple-array (unsigned-byte 8) (18)) *mm-cfl-shape*)
         (type (simple-array (unsigned-byte 8) (11)) *mm-cfl-texture*)
         (type (simple-array (unsigned-byte 8) (8)) *mm-cfl-lut*)
         (type (unsigned-byte 32) *mm-cfl-bad* *mm-cfl-same*))
;; the items of each section, the meshes' then the textures'
(defparameter *mm-cfl-items*
  (make-array 20 :element-type '(unsigned-byte 16)
   :initial-contents '(4 264 12 264 1 264 12 18 18 132 62 24 3 12 12 9 2 37 6 18)))
;; a mesh section's shape kind over the hair and (a hat, forehead or hair, from item 132) under a cap
(defparameter *mm-cfl-shape*
  (make-array 18 :element-type '(unsigned-byte 8) :initial-contents '(0 0 3 4 1 1 5 6 9 9 7 8 2 2 11 11 10 10)))
;; a texture section's kind
(defparameter *mm-cfl-texture*
  (make-array 11 :element-type '(unsigned-byte 8) :initial-contents '(0 1 2 3 4 5 6 7 8 9 10)))
;; x's bits in an 8 by 8 tile
(defparameter *mm-cfl-lut* (make-array 8 :element-type '(unsigned-byte 8) :initial-contents '(0 1 4 5 16 17 20 21)))
(defparameter *mm-cfl-bad* 0)                      ; a value past a fixed's reach
(defparameter *mm-cfl-same* 0)                     ; 1 + the earlier item an item is the same as, or 0

(defun mm-cfl-kind (section item)
  "the shape kind of mesh SECTION's ITEM (its part's index: ITEM, or past 132 the cap form's)"
  (declare (type (unsigned-byte 32) section item))
  (let ((cap (if (and (= (aref *mm-cfl-items* section) (* 2 mm-hair-styles)) (>= item mm-hair-styles)) 1 0)))
    (declare (type (unsigned-byte 32) cap))
    (aref *mm-cfl-shape* (+ (* 2 section) cap))))
(defun mm-cfl-part (section item)
  (declare (type (unsigned-byte 32) section item))
  (if (and (= (aref *mm-cfl-items* section) (* 2 mm-hair-styles)) (>= item mm-hair-styles))
      (- item mm-hair-styles)
      item))

(defun mm-cfl-fixed (v scale)
  "V in 1/SCALE steps as the file's signed 16 bits; 0 with *MM-CFL-BAD* set when it does not fit"
  (declare (type single-float v scale))
  (let ((f (* v scale)))
    (declare (type single-float f))
    (if (and (> f -32768.5) (< f 32767.5))
        (logand (mm-lround f) #xFFFF)
        (progn (setq *mm-cfl-bad* 1) 0))))

(defun mm-cfl-mesh (section item out at room)
  "mesh SECTION's ITEM at OUT + AT -> the end (AT when the part is absent or *MM-CFL-SAME* names the earlier item
   it is drawn as), 0 when it does not fit in ROOM, #xFFFFFFFF when a vertex is past a fixed's reach (said)"
  (declare (type (unsigned-byte 32) section item out at room))
  (let ((kind (mm-cfl-kind section item)) (i (mm-cfl-part section item)))
    (declare (type (unsigned-byte 32) kind i))
    (setq *mm-cfl-same* 0)
    (cond
      ((= (mm-shape-present kind i) 0) at)
      (t
       ;; an earlier item of the section drawn the same: this one is it
       (dotimes (j item)
         (when (and (= *mm-cfl-same* 0) (= (mm-cfl-kind section j) kind)
                    (= (mm-shape-present kind (mm-cfl-part section j)) 1)
                    (= (mm-shape-variant kind (mm-cfl-part section j)) (mm-shape-variant kind i)))
           (setq *mm-cfl-same* (+ j 1))))
       (if (/= *mm-cfl-same* 0)
           at
           (progn
             (mm-shape-in kind (mm-shape-variant kind i) mm-q-ctr)
             (mm-raw-size)
             (let* ((uv (logbitp mm-a-uv *mm-attrs*)) (nv *mm-vertices*) (indices (floor *mm-idx-size* 2))
                    (anchors (cond ((= section mm-cfl-faceline) 9) ((= section mm-cfl-hair) 18) (t 0)))
                    (per (if uv 16 12))
                    (end (logand (+ at (* 4 anchors) 8 (* per nv) 4 indices
                                    (if (= section mm-cfl-mask) (floor (* 2 indices) 3) 0) 3)
                                 (lognot 3))))
               (declare (type (unsigned-byte 32) nv indices anchors per end))
               (cond
                 ((or (> end room) (> nv mm-ctr-vertices)) 0)
                 (t
                  ;; the anchors: a faceline's places; a hair's hat places, each its rotation, then its place
                  (cond ((= section mm-cfl-faceline)
                         (mm-faceline-transform i)
                         (dotimes (a 9) (mm-stf (+ out at (* 4 a)) (aref *mm-tf* a))))
                        ((= section mm-cfl-hair)
                         (mm-hair-transform i)
                         (dotimes (k 3)
                           (dotimes (a 3)
                             (mm-stf (+ out at (* 4 (+ (* 6 k) a))) (aref *mm-tf* (+ (* 6 k) 3 a)))
                             (mm-stf (+ out at (* 4 (+ (* 6 k) 3 a))) (aref *mm-tf* (+ (* 6 k) a)))))
                         ;; the transform took the shape over: this item's again
                         (mm-shape-in kind (mm-shape-variant kind i) mm-q-ctr)
                         (mm-raw-size)))
                  (let ((p (+ at (* 4 anchors))) (n 0))
                    (declare (type (unsigned-byte 32) p n))
                    (mm-st16 (+ out p) nv) (mm-st16 (+ out p 2) nv) (mm-st16 (+ out p 4) (if uv nv 0))
                    (mm-st16 (+ out p 6) 1)              ; one index list
                    (setq p (+ p 8) *mm-cfl-bad* 0)
                    (dotimes (g *mm-grids*)
                      (setq *mm-g* g)
                      (dotimes (j (+ (aref *mm-nt* g) 1))
                        (dotimes (k (+ (aref *mm-ns* g) 1))
                          (let ((s (/ (float k) (float (aref *mm-ns* g)))) (tt (/ (float j) (float (aref *mm-nt* g)))))
                            (declare (type single-float s tt))
                            (mm-let ((v (mm-at s tt)) (nr (mm-normal s tt v-x v-y v-z)))
                              (mm-st16 (+ out p) (mm-cfl-fixed v-x 256.0))
                              (mm-st16 (+ out p 2) (mm-cfl-fixed v-y 256.0))
                              (mm-st16 (+ out p 4) (mm-cfl-fixed v-z 256.0))
                              (mm-st16 (+ out p 6) (mm-cfl-fixed nr-x 256.0))
                              (mm-st16 (+ out p 8) (mm-cfl-fixed nr-y 256.0))
                              (mm-st16 (+ out p 10) (mm-cfl-fixed nr-z 256.0))
                              (setq p (+ p 12))
                              (when uv
                                (mm-let ((c (mm-uv s tt v-x v-y)))
                                  (mm-st16 (+ out p) (mm-cfl-fixed c-x 8192.0))
                                  (mm-st16 (+ out p 2) (mm-cfl-fixed c-y 8192.0)))
                                (setq p (+ p 4))))
                            (setq n (+ n 1))))))
                    (mm-st16 (+ out p) 4)                ; a list of triangles
                    (mm-st16 (+ out p 2) indices)
                    (setq p (+ p 4))
                    ;; the triangles, two a quad, counterclockwise as the Switch's
                    (let ((base 0))
                      (declare (type (unsigned-byte 32) base))
                      (dotimes (g *mm-grids*)
                        (let ((w (+ (aref *mm-ns* g) 1)))
                          (declare (type (unsigned-byte 32) w))
                          (dotimes (j (aref *mm-nt* g))
                            (dotimes (k (aref *mm-ns* g))
                              (let* ((a (+ base (* j w) k)) (b (+ a 1)) (c (+ a w 1)) (d (+ a w)))
                                (declare (type (unsigned-byte 32) a b c d))
                                (mem-write 8 (+ out p) a) (mem-write 8 (+ out p 1) b) (mem-write 8 (+ out p 2) c)
                                (mem-write 8 (+ out p 3) a) (mem-write 8 (+ out p 4) c) (mem-write 8 (+ out p 5) d)
                                (setq p (+ p 6)))))
                          (setq base (+ base (* w (+ (aref *mm-nt* g) 1)))))))
                    (when (= section mm-cfl-mask)        ; each triangle's cover of the mask's grid: all of it
                      (dotimes (k (floor indices 3))
                        (mem-write 8 (+ out p) #x0F) (mem-write 8 (+ out p 1) #x0F) (setq p (+ p 2))))
                    (loop while (< p end) do (mem-write 8 (+ out p) 0) (setq p (+ p 1)))
                    (if (= *mm-cfl-bad* 0)
                        end
                        (progn (say 0 "mii parts: a 3DS part's vertex is past 128 or its texture coordinate past 4")
                               #xFFFFFFFF))))))))))))

(defun mm-cfl-side (v)
  "a texture side for the 3DS: the power of two at most half the Switch's Low one, 8 to 64"
  (declare (type (unsigned-byte 32) v))
  (let ((p 8))
    (declare (type (unsigned-byte 32) p))
    (loop while (and (<= (* p 2) (floor v 2)) (< p 64)) do (setq p (* p 2)))
    p))

(defun mm-cfl-tex (section item out at room)
  "texture SECTION's ITEM at OUT + AT -> the end (AT when the part is absent, or *MM-CFL-SAME* the earlier item it
   is drawn as), 0 when it does not fit in ROOM"
  (declare (type (unsigned-byte 32) section item out at room))
  (let ((kind (aref *mm-cfl-texture* (- section mm-cfl-meshes))))
    (declare (type (unsigned-byte 32) kind))
    (setq *mm-cfl-same* 0)
    (if (= (mm-tex-present kind item) 0)
        at
        (let ((v (mod (mm-tex-variant kind item) (aref *mm-tex-variants* kind))))
          (declare (type (unsigned-byte 32) v))
          (dotimes (j item)
            (when (and (= *mm-cfl-same* 0) (= (mm-tex-present kind j) 1)
                       (= (mod (mm-tex-variant kind j) (aref *mm-tex-variants* kind)) v))
              (setq *mm-cfl-same* (+ j 1))))
          (if (/= *mm-cfl-same* 0)
              at
              (progn
                (mm-tex-geom kind item 0)
                (let* ((w (mm-cfl-side *mm-tw*)) (h (mm-cfl-side *mm-th*)) (ar (/ (float *mm-tw*) (float *mm-th*)))
                       (aa (/ 1.4 (float h))) (end (+ at 8 (* 2 w h))))
                  (declare (type (unsigned-byte 32) w h end) (type single-float ar aa))
                  (if (> end room)
                      0
                      (progn
                        (mm-st16 (+ out at) w) (mm-st16 (+ out at 2) h)
                        (mem-write 8 (+ out at 4) 1)       ; one level
                        (mem-write 8 (+ out at 5) 10)      ; RGBA4
                        ;; u: clamped, repeated, or mirrored at the face's middle
                        (mem-write 8 (+ out at 6) (cond ((= kind mm-t-noseline) 0) ((= kind mm-t-hat) 1) (t 2)))
                        (mem-write 8 (+ out at 7) 0)
                        (dotimes (y h)
                          (dotimes (x w)
                            (let ((px (+ (* (floor y 8) w 8) (* (floor x 8) 64) (aref *mm-cfl-lut* (mod x 8))
                                         (* 2 (aref *mm-cfl-lut* (mod y 8)))))
                                  (rgba 0))
                              (declare (type (unsigned-byte 32) px rgba))
                              (mm-texel kind v (* (/ (+ (float x) 0.5) (float w)) ar) (/ (+ (float y) 0.5) (float h))
                                        aa ar)
                              (cond ((= kind mm-t-glass) (setf (aref *mm-c* 3) (aref *mm-c* 1)))
                                    ((not (or (= kind mm-t-eye) (= kind mm-t-mouth) (= kind mm-t-makeup)))
                                     (setf (aref *mm-c* 1) (aref *mm-c* 0) (aref *mm-c* 2) (aref *mm-c* 0)
                                           (aref *mm-c* 3) (aref *mm-c* 0))))
                              (dotimes (k 4)
                                (setq rgba (logior rgba (ash (mm-lround (* (mm-clamp (aref *mm-c* k) 0.0 1.0) 15.0))
                                                             (- 12 (* 4 k))))))
                              (mm-st16 (+ out at 8 (* 2 px)) rgba))))
                        end)))))))))

(defun mm-cfl-write (out room)
  "CFL_Res.dat at OUT from our own parts -> its size, 0 when it does not fit ROOM or a part stopped it (said)"
  (declare (type (unsigned-byte 32) out room))
  (let ((at (+ 4 (* 4 mm-cfl-sections))) (ok 1))
    (declare (type (unsigned-byte 32) at ok))
    (if (< room at)
        0
        (progn
          (mm-st16 out mm-cfl-sections)
          (mm-st16 (+ out 2) #x0509)
          (dotimes (s mm-cfl-sections)
            (when (= ok 1)
              (let* ((n (aref *mm-cfl-items* s)) (head at) (base (+ at 4 (* 4 (+ n 1)))) (most 0))
                (declare (type (unsigned-byte 32) n head base most))
                (if (> base room)
                    (setq ok 0)
                    (progn
                      (mm-st32 (+ out 4 (* 4 s)) at)
                      (mm-st16 (+ out head) n)
                      (setq at base)
                      (dotimes (i n)
                        (when (= ok 1)
                          (let* ((start at)
                                 (e (if (< s mm-cfl-meshes)
                                        (mm-cfl-mesh s i out at room)
                                        (mm-cfl-tex s i out at room))))
                            (declare (type (unsigned-byte 32) start e))
                            (if (or (= e 0) (= e #xFFFFFFFF))
                                (setq ok 0)
                                (progn
                                  (setq at e)
                                  (mm-st32 (+ out head 4 (* 4 i)) (logior (- start base) (ash *mm-cfl-same* 22)))
                                  (setq most (max most (- at start))))))))
                      (mm-st32 (+ out head 4 (* 4 n)) (- at base))
                      (mm-st16 (+ out head 2) most))))))
          (if (= ok 1)
              at
              (progn (say 0 "mii parts: CFL_Res.dat takes more than the " (udec room) " bytes given") 0))))))

(defun mm-cfl-romfs (out room)
  "the Mii data archive's RomFS (level 3) at OUT: its header, the root folder, CFL_Res.dat in it -> its size, 0 when
   it does not fit ROOM (said)"
  (declare (type (unsigned-byte 32) out room))
  (let* ((len 22) (dirhash #x28) (dirmeta (+ dirhash 12)) (filehash (+ dirmeta #x18)) (filemeta (+ filehash 12))
         (meta (+ #x20 len 2)) (data (logand (+ filemeta meta 15) (lognot 15))) (size 0))
    (declare (type (unsigned-byte 32) len dirhash dirmeta filehash filemeta meta data size))
    (if (< room data)
        (progn (say 0 "mii parts: the RomFS takes more than the " (udec room) " bytes given") 0)
        (progn
          (setq size (mm-cfl-write (+ out data) (- room data)))
          (if (or (= size 0) (> (logand (+ size 15) (lognot 15)) (- room data)))
              0
              (let ((h (logxor 0 123456789)))
                (declare (type (unsigned-byte 32) h))
                (dotimes (i data) (mem-write 8 (+ out i) 0))
                (loop for i from size below (logand (+ size 15) (lognot 15)) do (mem-write 8 (+ out data i) 0))
                (mm-st32 out #x28)
                (mm-st32 (+ out 4) dirhash) (mm-st32 (+ out 8) 12)
                (mm-st32 (+ out 12) dirmeta) (mm-st32 (+ out 16) #x18)
                (mm-st32 (+ out 20) filehash) (mm-st32 (+ out 24) 12)
                (mm-st32 (+ out 28) filemeta) (mm-st32 (+ out 32) meta)
                (mm-st32 (+ out 36) data)
                (dotimes (i 3)                       ; three slots each: the root's and its file's
                  (mm-st32 (+ out dirhash (* 4 i)) #xFFFFFFFF)
                  (mm-st32 (+ out filehash (* 4 i)) #xFFFFFFFF))
                (mm-st32 (+ out dirhash (* 4 (mod h 3))) 0)
                ;; the name's hash over its UTF-16 units (ASCII here), from the root's offset
                (macrolet ((name-hash ()
                             `(progn ,@(loop for c across "CFL_Res.dat"
                                             collect `(setq h (logxor (rotr 32 h 5) ,(char-code c)))))))
                  (name-hash))
                (mm-st32 (+ out filehash (* 4 (mod h 3))) 0)
                ;; the root: no parent, sibling or folder, its file the first, no other in its slot, no name
                (mm-st32 (+ out dirmeta 4) #xFFFFFFFF) (mm-st32 (+ out dirmeta 8) #xFFFFFFFF)
                (mm-st32 (+ out dirmeta 16) #xFFFFFFFF)
                ;; the file: in the root, no sibling, its data at the start, its size, no other in its slot, its name
                (mm-st32 (+ out filemeta 4) #xFFFFFFFF)
                (mm-st32 (+ out filemeta 16) size)
                (mm-st32 (+ out filemeta 24) #xFFFFFFFF)
                (mm-st32 (+ out filemeta 28) len)
                (macrolet ((name-units ()
                             `(progn ,@(loop for c across "CFL_Res.dat" for i from 0
                                             collect `(mm-st16 (+ out filemeta 32 ,(* 2 i)) ,(char-code c))))))
                  (name-units))
                (+ data (logand (+ size 15) (lognot 15)))))))))
