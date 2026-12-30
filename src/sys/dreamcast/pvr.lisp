;;;; pvr.lisp - PowerVR2 (CLX2) registers, SPG scanline timing, Tile Accelerator; its triangles are drawn by src/isa/pvr2.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dreamcast)

(deftexfmt pvr2-rgba8 (:code #x1F100 :usage (:color) :props (:endian :little))
  (32 (a 8 unorm) (b 8 unorm) (g 8 unorm) (r 8 unorm)))
(deftexfmt pvr2-df32 (:code #x1F200 :usage (:depth) :channels (d 0 0 1) :props (:endian :little))
  (32 (d 32 sfloat)) (8 (s 8 uint)))

(defconstant +pvr-color-fmt+ #x1F100)
(defconstant +pvr-depth-fmt+ #x1F200)

(declaim (notinline pvr-render-hook pvr-vk-active-p maple-vblank-trigger))
(defun pvr-render-hook () 0)
(defun pvr-vk-active-p () 0)
(defun maple-vblank-trigger () nil)

(defconstant +ta-max-tris+ 16384)
(defconstant +ta-max-verts+ 49152)

(declaim (type (simple-array u32 (128)) *pvr-regs* *pvr-fog*)
         (type (simple-array u32 (1024)) *pvr-pal*)
         (type (simple-array u32 (64)) *ta-ol-ptrs*)
         (type (simple-array u32 (16)) *ta-buf*)
         (type (simple-array u8 (512)) *ta-yuv-buf*)
         (type u32 *ta-yuv-pos* *ta-yuv-cnt* *ta-yuv-mbx* *ta-yuv-mby*
                   *ta-next-opb* *ta-itp-current*)
         (type u8 *pvr-field* *ta-list-mask*)
         (type pv *pv*)
         (type u8 *ta-pos* *ta-list* *ta-list-open* *ta-vtx-64* *ta-is-sprite* *ta-textured* *ta-col-type* *ta-vol*
                  *ta-uv16* *ta-offset-en* *ta-clip-en*)
         (type u32 *ta-strip-count* *ta-tri-count* *ta-poly-pcw* *ta-poly-isp* *ta-poly-tsp* *ta-poly-tcw*
                   *ta-sprite-col* *ta-sprite-off* *ta-face-col* *ta-face-off*
                   *ta-clip-x0* *ta-clip-y0* *ta-clip-x1* *ta-clip-y1*)
         (type u32 *ta-pcw* *ta-left*)
         (type (simple-array single-float (3)) *ta-v-x* *ta-v-y* *ta-v-z* *ta-v-u* *ta-v-v*)
         (type (simple-array u32 (3)) *ta-v-c* *ta-v-o*)
         (type (simple-array single-float (49152)) *ta-tri-x* *ta-tri-y* *ta-tri-z* *ta-tri-u* *ta-tri-v*)
         (type (simple-array u32 (49152)) *ta-tri-c* *ta-tri-o*)
         (type (simple-array u32 (16384)) *ta-tri-isp* *ta-tri-tsp* *ta-tri-tcw* *ta-tri-clip0* *ta-tri-clip1*)
         (type (simple-array u8 (16384)) *ta-tri-list* *ta-tri-tex* *ta-tri-off*))

(defparameter *pvr-regs* (make-array 128 :element-type 'u32 :initial-element 0))
(defparameter *pvr-fog* (make-array 128 :element-type 'u32 :initial-element 0))
(defparameter *pvr-pal* (make-array 1024 :element-type 'u32 :initial-element 0))
(defparameter *ta-ol-ptrs* (make-array 64 :element-type 'u32 :initial-element #xF0000000))
(defparameter *pv* (make-pv))
(defparameter *ta-buf* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *ta-yuv-buf* (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *ta-yuv-pos* 0)
(defparameter *ta-yuv-cnt* 0)
(defparameter *ta-yuv-mbx* 0)
(defparameter *ta-yuv-mby* 0)
(defparameter *ta-next-opb* 0)
(defparameter *ta-itp-current* 0)
(defparameter *pvr-field* 0)
(defparameter *ta-list-mask* 0)
(defparameter *ta-pos* 0)          ; the word of the parameter that comes next, 0 the control word
(defparameter *ta-pcw* 0)          ; the control word, while the others come
(defparameter *ta-left* 0)         ; how many are still to come
(defparameter *ta-list* 0)
(defparameter *ta-list-open* 0)
(defparameter *ta-vtx-64* 0)
(defparameter *ta-is-sprite* 0)
(defparameter *ta-textured* 0)
(defparameter *ta-col-type* 0)
(defparameter *ta-vol* 0)
(defparameter *ta-uv16* 0)
(defparameter *ta-offset-en* 0)
(defparameter *ta-clip-en* 0)
(defparameter *ta-clip-x0* 0)
(defparameter *ta-clip-y0* 0)
(defparameter *ta-clip-x1* 640)
(defparameter *ta-clip-y1* 480)
(defparameter *ta-poly-pcw* 0)
(defparameter *ta-poly-isp* 0)
(defparameter *ta-poly-tsp* 0)
(defparameter *ta-poly-tcw* 0)
(defparameter *ta-sprite-col* #xFFFFFFFF)
(defparameter *ta-sprite-off* 0)
(defparameter *ta-face-col* #xFFFFFFFF)
(defparameter *ta-face-off* 0)
(defparameter *ta-strip-count* 0)
(defparameter *ta-v-x* (make-array 3 :element-type 'single-float :initial-element 0.0))
(defparameter *ta-v-y* (make-array 3 :element-type 'single-float :initial-element 0.0))
(defparameter *ta-v-z* (make-array 3 :element-type 'single-float :initial-element 0.0))
(defparameter *ta-v-u* (make-array 3 :element-type 'single-float :initial-element 0.0))
(defparameter *ta-v-v* (make-array 3 :element-type 'single-float :initial-element 0.0))
(defparameter *ta-v-c* (make-array 3 :element-type 'u32 :initial-element #xFFFFFFFF))
(defparameter *ta-v-o* (make-array 3 :element-type 'u32 :initial-element 0))
(defparameter *ta-tri-count* 0)
(defparameter *ta-tri-x* (make-array 49152 :element-type 'single-float :initial-element 0.0))
(defparameter *ta-tri-y* (make-array 49152 :element-type 'single-float :initial-element 0.0))
(defparameter *ta-tri-z* (make-array 49152 :element-type 'single-float :initial-element 0.0))
(defparameter *ta-tri-u* (make-array 49152 :element-type 'single-float :initial-element 0.0))
(defparameter *ta-tri-v* (make-array 49152 :element-type 'single-float :initial-element 0.0))
(defparameter *ta-tri-c* (make-array 49152 :element-type 'u32 :initial-element #xFFFFFFFF))
(defparameter *ta-tri-o* (make-array 49152 :element-type 'u32 :initial-element 0))
(defparameter *ta-tri-isp* (make-array 16384 :element-type 'u32 :initial-element 0))
(defparameter *ta-tri-tsp* (make-array 16384 :element-type 'u32 :initial-element 0))
(defparameter *ta-tri-tcw* (make-array 16384 :element-type 'u32 :initial-element 0))
(defparameter *ta-tri-clip0* (make-array 16384 :element-type 'u32 :initial-element 0))
(defparameter *ta-tri-clip1* (make-array 16384 :element-type 'u32 :initial-element 0))
(defparameter *ta-tri-list* (make-array 16384 :element-type 'u8 :initial-element 0))
(defparameter *ta-tri-tex* (make-array 16384 :element-type 'u8 :initial-element 0))
(defparameter *ta-tri-off* (make-array 16384 :element-type 'u8 :initial-element 0))

(defmacro pvr-reg (off) `(aref *pvr-regs* (ash ,off -2)))

(defun safe-trunc-s32 (x lo hi)
  "NaN/Inf-safe single-float to s32 truncation clamped to [LO, HI]."
  (declare (type single-float x) (type s32 lo hi))
  (let ((flo (float lo 1.0))
        (fhi (float hi 1.0)))
    (declare (type single-float flo fhi))
    (cond ((>= x fhi) hi)
          ((> x flo) (truncate x))
          (t lo))))

(defun clamp-u8-f32 (x)
  (declare (type single-float x))
  (wrap 8 (safe-trunc-s32 (* x 255.0) 0 255)))

(defun pack-argb-f32 (fa fr fg fb)
  (declare (type u32 fa fr fg fb))
  (let ((a (clamp-u8-f32 (bits-f32 fa)))
        (r (clamp-u8-f32 (bits-f32 fr)))
        (g (clamp-u8-f32 (bits-f32 fg)))
        (b (clamp-u8-f32 (bits-f32 fb))))
    (declare (type u8 a r g b))
    (logior (ash a 24) (ash r 16) (ash g 8) b)))

(defun scale-argb-f32 (col int-bits)
  (declare (type u32 col int-bits))
  (let* ((fi (bits-f32 int-bits))
         (s (wrap 32 (safe-trunc-s32 (* fi 255.0) 0 255)))
         (a (ldb (byte 8 24) col))
         (r (ash (* (ldb (byte 8 16) col) s) -8))
         (g (ash (* (ldb (byte 8 8) col) s) -8))
         (b (ash (* (ldb (byte 8 0) col) s) -8)))
    (declare (type single-float fi) (type u32 s a r g b))
    (logior (ash a 24) (ash r 16) (ash g 8) b)))

(defun ta-opb-bytes (code)
  "OPB block size in bytes from TA_ALLOC_CTRL 2-bit list field (0=none, 1=32B, 2=64B, 3=128B) [KOS-PVR]."
  (declare (type u8 code))
  (case code (1 32) (2 64) (3 128) (t 0)))

(defun ta-init-opb ()
  "Initialize Tile Accelerator VRAM OPB/ISP pointers on TA_LIST_INIT [KOS-PVR] *(unverified: from [WASHDC])*."
  (let* ((ol-base  (logand (pvr-reg #x124) #x007FFFFC))
         (isp-base (logand (pvr-reg #x128) #x007FFFFC))
         (ol-lim   (logand (pvr-reg #x12C) #x007FFFFC))
         (opb-init (logand (pvr-reg #x164) #x007FFFFC))
         (alloc    (pvr-reg #x140))
         (gclip    (pvr-reg #x13C))
         (tx       (+ (logand gclip #x3F) 1))
         (ty       (+ (ldb (byte 4 16) gclip) 1))
         (tiles    (min 64 (* tx ty)))
         (cur-opb  (if (/= opb-init 0) opb-init ol-base)))
    (declare (type u32 ol-base isp-base ol-lim opb-init alloc gclip tx ty tiles cur-opb))
    (setq *ta-itp-current* isp-base
          *ta-next-opb*    cur-opb
          *ta-list-mask*   0)
    (dotimes (i 64) (setf (aref *ta-ol-ptrs* i) #xF0000000))
    ;; Populate initial OPB pointers for active lists when VRAM region is configured
    ;; TA_ALLOC_CTRL bit 20 (OPB_MODE): 0 = grow up, 1 = grow down [KOS-PVR]
    (when (and (/= ol-base 0) (/= ol-lim 0))
      (let ((opb-down (ldb (byte 1 20) alloc))
            (ptr ol-base))
        (declare (type u8 opb-down) (type u32 ptr))
        (dotimes (lt 5)
          (let ((bsz (ta-opb-bytes (ldb (byte 2 (* lt 4)) alloc))))
            (declare (type u32 bsz))
            (when (> bsz 0)
              (let ((slot (min 63 (* lt 12))))
                (declare (type u32 slot))
                (setf (aref *ta-ol-ptrs* slot) ptr))
              ;; Write initial EOL sentinel (0xF0000000) into 32-bit VRAM OPB head
              (mem-write 32 (+ +vram+ (vram-off-32 (logand ptr #x007FFFFC))) #xF0000000 :le)
              (let ((span (* bsz tiles)))
                (declare (type u32 span))
                (setq ptr (if (= opb-down 0)
                              (logand (+ ptr span) #x007FFFFC)
                              (logand (- ptr span) #x007FFFFC)))))))))
    nil))

(defun ta-record-isp-param (nwords)
  "Mirror NWORDS of submitted TA parameter data into 32-bit VRAM at TA_ITP_CURRENT and check TA_ISP_LIMIT."
  (declare (type u32 nwords))
  (let ((isp-base (logand (pvr-reg #x128) #x007FFFFC))
        (isp-lim  (logand (pvr-reg #x130) #x007FFFFC))
        (cur *ta-itp-current*))
    (declare (type u32 isp-base isp-lim cur))
    (when (and (> isp-lim isp-base) (>= cur isp-base))
      (if (> (+ cur (* nwords 4)) isp-lim)
          (holly-raise-err +ist-err-isp-limit+)
          (progn
            (dotimes (i nwords)
              (mem-write 32 (+ +vram+ (vram-off-32 (logand (+ cur (* i 4)) #x007FFFFC)))
                         (aref *ta-buf* i) :le))
            (setq *ta-itp-current* (logand (+ cur (* nwords 4)) #x007FFFFC))))))
  nil)

(defun ta-close-list-opb (list-id)
  "Advance TA_NEXT_OPB and record OPB end-of-list marker in VRAM on End-of-List."
  (declare (type u8 list-id))
  (let* ((alloc    (pvr-reg #x140))
         (ol-lim   (logand (pvr-reg #x12C) #x007FFFFC))
         (opb-down (ldb (byte 1 20) alloc))
         (bsz      (ta-opb-bytes (if (< list-id 5) (ldb (byte 2 (* list-id 4)) alloc) 0)))
         (cur      *ta-next-opb*))
    (declare (type u32 alloc ol-lim bsz cur) (type u8 opb-down))
    (setq *ta-list-mask* (logior *ta-list-mask* (wrap 8 (ash 1 (min 7 list-id)))))
    (when (and (> bsz 0) (/= cur 0))
      (mem-write 32 (+ +vram+ (vram-off-32 (logand cur #x007FFFFC))) #xF0000000 :le)
      (let ((nxt (if (= opb-down 0)
                     (logand (+ cur bsz) #x007FFFFC)
                     (logand (- cur bsz) #x007FFFFC))))
        (declare (type u32 nxt))
        (when (and (/= ol-lim 0)
                   (if (= opb-down 0)
                       (or (> (+ cur bsz) ol-lim) (< nxt cur))
                       (or (< cur bsz) (< nxt ol-lim))))
          (holly-raise-err +ist-err-opb-limit+))
        (setq *ta-next-opb* nxt))))
  nil)

(defun ta-reset ()
  (dc-pvr-sync-all)
  (dotimes (i 16) (setf (aref *ta-buf* i) 0))
  (dotimes (i 3)
    (setf (aref *ta-v-x* i) 0.0 (aref *ta-v-y* i) 0.0 (aref *ta-v-z* i) 0.0
          (aref *ta-v-u* i) 0.0 (aref *ta-v-v* i) 0.0 (aref *ta-v-c* i) #xFFFFFFFF
          (aref *ta-v-o* i) 0))
  (setq *ta-pos* 0 *ta-pcw* 0 *ta-left* 0 *ta-list* 0 *ta-list-open* 0 *ta-vtx-64* 0 *ta-is-sprite* 0
        *ta-textured* 0 *ta-col-type* 0 *ta-vol* 0 *ta-uv16* 0 *ta-offset-en* 0 *ta-clip-en* 0
        *ta-clip-x0* 0 *ta-clip-y0* 0 *ta-clip-x1* 640 *ta-clip-y1* 480
        *ta-strip-count* 0 *ta-tri-count* 0)
  (ta-init-opb)
  nil)

(defun ta-push-tri (i0 i1 i2)
  (declare (type u32 i0 i1 i2))
  (when (< *ta-tri-count* +ta-max-tris+)
    (let ((ti *ta-tri-count*)
          (base (* *ta-tri-count* 3)))
      (declare (type u32 ti base))
      (setf (aref *ta-tri-x* base)       (aref *ta-v-x* i0)
            (aref *ta-tri-x* (+ base 1)) (aref *ta-v-x* i1)
            (aref *ta-tri-x* (+ base 2)) (aref *ta-v-x* i2)
            (aref *ta-tri-y* base)       (aref *ta-v-y* i0)
            (aref *ta-tri-y* (+ base 1)) (aref *ta-v-y* i1)
            (aref *ta-tri-y* (+ base 2)) (aref *ta-v-y* i2)
            (aref *ta-tri-z* base)       (aref *ta-v-z* i0)
            (aref *ta-tri-z* (+ base 1)) (aref *ta-v-z* i1)
            (aref *ta-tri-z* (+ base 2)) (aref *ta-v-z* i2)
            (aref *ta-tri-u* base)       (aref *ta-v-u* i0)
            (aref *ta-tri-u* (+ base 1)) (aref *ta-v-u* i1)
            (aref *ta-tri-u* (+ base 2)) (aref *ta-v-u* i2)
            (aref *ta-tri-v* base)       (aref *ta-v-v* i0)
            (aref *ta-tri-v* (+ base 1)) (aref *ta-v-v* i1)
            (aref *ta-tri-v* (+ base 2)) (aref *ta-v-v* i2)
            (aref *ta-tri-c* base)       (aref *ta-v-c* i0)
            (aref *ta-tri-c* (+ base 1)) (aref *ta-v-c* i1)
            (aref *ta-tri-c* (+ base 2)) (aref *ta-v-c* i2)
            (aref *ta-tri-o* base)       (aref *ta-v-o* i0)
            (aref *ta-tri-o* (+ base 1)) (aref *ta-v-o* i1)
            (aref *ta-tri-o* (+ base 2)) (aref *ta-v-o* i2)
            (aref *ta-tri-isp* ti)       *ta-poly-isp*
            (aref *ta-tri-tsp* ti)       *ta-poly-tsp*
            (aref *ta-tri-tcw* ti)       *ta-poly-tcw*
            (aref *ta-tri-clip0* ti)     (if (= *ta-clip-en* 1) (logior *ta-clip-x0* (ash *ta-clip-y0* 16)) 0)
            (aref *ta-tri-clip1* ti)     (if (= *ta-clip-en* 1) (logior *ta-clip-x1* (ash *ta-clip-y1* 16)) 0)
            (aref *ta-tri-list* ti)      *ta-list*
            (aref *ta-tri-tex* ti)       *ta-textured*
            (aref *ta-tri-off* ti)       *ta-offset-en*))
    (setq *ta-tri-count* (+ *ta-tri-count* 1)
          *ta-poly-count* (+ *ta-poly-count* 1)))
  nil)

;; ---- the parameters ------------------------------------------------------------------------
;; Eight or sixteen words, the first the parameter control word, whose bits 31-29 are the parameter's type. A vertex
;; is what the last global parameter and its list made it.

(defcommands ta-parameter
  :width 32 :word *ta-pcw* :left *ta-left* :at *ta-pos* :items ((k) (aref *ta-buf* k))
  :doc "the tile accelerator's parameters")

(definsn ta-parameter end-of-list "000 -----------------------------" (:doc "the list is closed and its interrupt raised")
  (:takes 7)
  (say 3 "dreamcast: TA EOL list=" (udec *ta-list*) " pcw=" (hex *ta-pcw* 8) " tris=" (udec *ta-tri-count*))
  (ta-close-list-opb *ta-list*)
  (case *ta-list*
    (0 (holly-raise-nrm +ist-opaque+))
    (1 (holly-raise-nrm +ist-opaquemod+))
    (2 (holly-raise-nrm +ist-trans+))
    (3 (holly-raise-nrm +ist-transmod+))
    (4 (holly-raise-nrm +ist-punchthru+))
    (t (holly-raise-nrm +ist-opaque+)))
  (setq *ta-list-open* 0 *ta-strip-count* 0))
(definsn ta-parameter user-tile-clip
    "001 ----------------------------- -------------------------------- -------------------------------- -------------------------------- -------------------------- xmin:6 -------------------------- ymin:6 -------------------------- xmax:6 -------------------------- ymax:6"
  (:doc "the clip's inclusive bounds in 32x32 tiles")
  (setq *ta-clip-x0* (min 640 (* xmin 32))
        *ta-clip-y0* (min 480 (* ymin 32))
        *ta-clip-x1* (min 640 (* (+ xmax 1) 32))
        *ta-clip-y1* (min 480 (* (+ ymax 1) 32))))
(definsn ta-parameter object-list-set "010 -----------------------------"
  (:doc "Object List Set: update TA_OL_POINTERS entry from word 1")
  (:takes 7)
  (let ((slot (logand (item 1) 63))
        (ptr  (logand (item 2) #x007FFFFC)))
    (declare (type u32 slot ptr))
    (when (/= ptr 0) (setf (aref *ta-ol-ptrs* slot) ptr))))
(definsn ta-parameter reserved-3 "011 -----------------------------" (:doc "eight words, nothing done") (:takes 7))
(definsn ta-parameter reserved-6 "110 -----------------------------" (:doc "eight words, nothing done") (:takes 7))
(definsn ta-parameter polygon
    "100 - - list-type:3 - --- -- clip:2 -------- - volume:1 col-type:2 texture:1 offset:1 - uv16:1"
  (:doc "a polygon's or modifier volume's global parameter: ISP, TSP and TCW in words 1 to 3; 16 words with face colours
(colour type 2) beside an offset colour or two volumes")
  (:takes (if (and (= col-type 2) (or (= offset 1) (= volume 1))) 15 7))
  (ta-record-isp-param (if (and (= col-type 2) (or (= offset 1) (= volume 1))) 16 8))
  (let ((lt (if (= *ta-list-open* 0) list-type *ta-list*)))
    (declare (type u8 lt))
    (setq *ta-list* lt
          *ta-list-open* 1
          *ta-is-sprite* 0
          *ta-textured* texture
          *ta-col-type* col-type
          *ta-vol* volume
          *ta-uv16* uv16
          *ta-offset-en* offset
          *ta-clip-en* (if (= clip 2) 1 0)
          *ta-poly-pcw* *ta-pcw*
          *ta-poly-isp* (item 1)
          *ta-poly-tsp* (item 2)
          *ta-poly-tcw* (item 3)
          ;; CLX2 64-byte vertices: modifier volumes (lt 1/3), textured float color (Type 5/6),
          ;; or textured two-volume polygons (Types 11-14). Untextured two-volume (Types 9/10) are 32B.
          *ta-vtx-64* (if (or (= lt 1) (= lt 3) (and (= texture 1) (or (= volume 1) (= col-type 1)))) 1 0)
          *ta-strip-count* 0)
    (when (= col-type 2)
      (cond
        ((= volume 1)
         (setq *ta-face-col* (pack-argb-f32 (item 8) (item 9) (item 10) (item 11))
               *ta-face-off* 0))
        ((= offset 1)
         (setq *ta-face-col* (pack-argb-f32 (item 8) (item 9) (item 10) (item 11))
               *ta-face-off* (pack-argb-f32 (item 12) (item 13) (item 14) (item 15))))
        (t
         (setq *ta-face-col* (pack-argb-f32 (item 4) (item 5) (item 6) (item 7))
               *ta-face-off* 0))))))
(definsn ta-parameter sprite
    "101 - - list-type:3 - --- -- clip:2 -------- - - -- texture:1 offset:1 - -"
  (:doc "a sprite's global parameter: ISP, TSP, TCW, base and offset colour; its vertices are 64-byte quads")
  (:takes 7)
  (when (= *ta-list-open* 0)
    (setq *ta-list* list-type *ta-list-open* 1))
  (setq *ta-is-sprite* 1
        *ta-textured* texture
        *ta-col-type* 0
        *ta-uv16* 1
        *ta-offset-en* offset
        *ta-clip-en* (if (= clip 2) 1 0)
        *ta-poly-pcw* *ta-pcw*
        *ta-poly-isp* (item 1)
        *ta-poly-tsp* (item 2)
        *ta-poly-tcw* (item 3)
        *ta-sprite-col* (item 4)
        *ta-sprite-off* (item 5)
        *ta-vtx-64* 1
        *ta-strip-count* 0))
(definsn ta-parameter sprite-vertex "111 - ----------------------------"
  (:doc "a quad's four corners, A=(w1,w2,w3), B=(w4,w5,w6), C=(w7,w8,w9), D=(w10,w11,w3), the 16-bit UVs of A, B, C in
w13 to w15; D's UV is A + C - B")
  (:when (= *ta-is-sprite* 1))
  (:takes (if (= *ta-vtx-64* 1) 15 7))
  (let* ((ax (bits-f32 (item 1)))
         (ay (bits-f32 (item 2)))
         (az (bits-f32 (item 3)))
         (bx (bits-f32 (item 4)))
         (by (bits-f32 (item 5)))
         (bz (bits-f32 (item 6)))
         (cx (bits-f32 (item 7)))
         (cy (bits-f32 (item 8)))
         (cz (bits-f32 (item 9)))
         (dx (bits-f32 (item 10)))
         (dy (bits-f32 (item 11)))
         (uva (item 13))
         (uvb (item 14))
         (uvc (item 15))
         (au (bits-f32 (logand uva #xFFFF0000)))
         (av (bits-f32 (ash (logand uva #xFFFF) 16)))
         (bu (bits-f32 (logand uvb #xFFFF0000)))
         (bv (bits-f32 (ash (logand uvb #xFFFF) 16)))
         (cu (bits-f32 (logand uvc #xFFFF0000)))
         (cv (bits-f32 (ash (logand uvc #xFFFF) 16)))
         (du (- (+ au cu) bu))
         (dv (- (+ av cv) bv))
         (col *ta-sprite-col*))
    (declare (type single-float ax ay az bx by bz cx cy cz dx dy au av bu bv cu cv du dv)
             (type u32 uva uvb uvc col))
    (setf (aref *ta-v-x* 0) ax (aref *ta-v-y* 0) ay (aref *ta-v-z* 0) az
          (aref *ta-v-u* 0) au (aref *ta-v-v* 0) av (aref *ta-v-c* 0) col (aref *ta-v-o* 0) *ta-sprite-off*
          (aref *ta-v-x* 1) bx (aref *ta-v-y* 1) by (aref *ta-v-z* 1) bz
          (aref *ta-v-u* 1) bu (aref *ta-v-v* 1) bv (aref *ta-v-c* 1) col (aref *ta-v-o* 1) *ta-sprite-off*
          (aref *ta-v-x* 2) cx (aref *ta-v-y* 2) cy (aref *ta-v-z* 2) cz
          (aref *ta-v-u* 2) cu (aref *ta-v-v* 2) cv (aref *ta-v-c* 2) col (aref *ta-v-o* 2) *ta-sprite-off*)
    (ta-push-tri 0 1 2)
    (setf (aref *ta-v-x* 1) cx (aref *ta-v-y* 1) cy (aref *ta-v-z* 1) cz
          (aref *ta-v-u* 1) cu (aref *ta-v-v* 1) cv
          (aref *ta-v-x* 2) dx (aref *ta-v-y* 2) dy (aref *ta-v-z* 2) az
          (aref *ta-v-u* 2) du (aref *ta-v-v* 2) dv)
    (ta-push-tri 0 1 2)))
(definsn ta-parameter volume-vertex "111 - ----------------------------"
  (:doc "a modifier volume's triangle, A=(w1..3), B=(w4..6), C=(w7..9)")
  (:when (or (= *ta-list* 1) (= *ta-list* 3)))
  (:takes (if (= *ta-vtx-64* 1) 15 7))
  (setf (aref *ta-v-x* 0) (bits-f32 (item 1))
        (aref *ta-v-y* 0) (bits-f32 (item 2))
        (aref *ta-v-z* 0) (bits-f32 (item 3))
        (aref *ta-v-x* 1) (bits-f32 (item 4))
        (aref *ta-v-y* 1) (bits-f32 (item 5))
        (aref *ta-v-z* 1) (bits-f32 (item 6))
        (aref *ta-v-x* 2) (bits-f32 (item 7))
        (aref *ta-v-y* 2) (bits-f32 (item 8))
        (aref *ta-v-z* 2) (bits-f32 (item 9))
        (aref *ta-v-c* 0) #xFFFFFFFF (aref *ta-v-c* 1) #xFFFFFFFF (aref *ta-v-c* 2) #xFFFFFFFF
        (aref *ta-v-o* 0) 0 (aref *ta-v-o* 1) 0 (aref *ta-v-o* 2) 0)
  (ta-push-tri 0 1 2))
(definsn ta-parameter vertex "111 end:1 ----------------------------" (:doc "a strip's vertex, END the strip's last")
  (:takes (if (= *ta-vtx-64* 1) 15 7))
  (let* ((vx (bits-f32 (item 1)))
         (vy (bits-f32 (item 2)))
         (vz (bits-f32 (item 3)))
         (vu (if (= *ta-textured* 1)
                 (if (= *ta-uv16* 1)
                     (bits-f32 (logand (item 4) #xFFFF0000))
                     (bits-f32 (item 4)))
                 0.0))
         (vv (if (= *ta-textured* 1)
                 (if (= *ta-uv16* 1)
                     (bits-f32 (ash (logand (item 4) #xFFFF) 16))
                     (bits-f32 (item 5)))
                 0.0))
         (vcol (cond
                 ((= *ta-col-type* 0)
                  (item (if (and (= *ta-vol* 1) (= *ta-textured* 0)) 4 6)))
                 ((= *ta-col-type* 1)
                  (if (= *ta-textured* 1)
                      (pack-argb-f32 (item 8) (item 9)
                                     (item 10) (item 11))
                      (pack-argb-f32 (item 4) (item 5)
                                     (item 6) (item 7))))
                 (t (scale-argb-f32 *ta-face-col*
                                    (item (if (and (= *ta-vol* 1) (= *ta-textured* 0)) 4 6))))))
         (voff (if (= *ta-offset-en* 0)
                   0
                   (cond
                     ((= *ta-col-type* 0) (item 7))
                     ((= *ta-col-type* 1)
                      (if (= *ta-textured* 1)
                          (pack-argb-f32 (item 12) (item 13)
                                         (item 14) (item 15))
                          0))
                     (t (scale-argb-f32 *ta-face-off* (item 7))))))
         (idx (mod *ta-strip-count* 3)))
    (declare (type single-float vx vy vz vu vv) (type u32 vcol voff idx))
    (setf (aref *ta-v-x* idx) vx
          (aref *ta-v-y* idx) vy
          (aref *ta-v-z* idx) vz
          (aref *ta-v-u* idx) vu
          (aref *ta-v-v* idx) vv
          (aref *ta-v-c* idx) vcol
          (aref *ta-v-o* idx) voff)
    (when (>= *ta-strip-count* 2)
      (if (= (logand *ta-strip-count* 1) 0)
          (ta-push-tri (mod (+ idx 1) 3) (mod (+ idx 2) 3) idx)
          (ta-push-tri (mod (+ idx 2) 3) (mod (+ idx 1) 3) idx)))
    (setq *ta-strip-count* (+ *ta-strip-count* 1))
    (when (= end 1)
      (setq *ta-strip-count* 0))))
(define-commands ta-parameter :take ta-word)

(defun ta-fifo-write32 (pa v)
  (declare (type u32 pa v) (ignore pa))
  (dc-pvr-sync-all)
  (setq *ta-writes* (+ *ta-writes* 1))
  (ta-word v)
  nil)

(defun ta-yuv-reset ()
  (setq *ta-yuv-pos* 0 *ta-yuv-cnt* 0 *ta-yuv-mbx* 0 *ta-yuv-mby* 0)
  nil)

(defun ta-yuv-flush-mb ()
  "Convert one 16x16 YUV420 (384B) or YUV422 (512B) macroblock into 64-bit VRAM."
  (let* ((base (logand (pvr-reg #x148) #x007FFFF8))
         (ctrl (pvr-reg #x14C))
         (mb-w (+ (logand ctrl #x3F) 1))
         (mb-h (+ (ldb (byte 6 8) ctrl) 1))
         (tex-mode (ldb (byte 1 16) ctrl))
         (tex-w (* mb-w 16))
         (mbx *ta-yuv-mbx*)
         (mby *ta-yuv-mby*))
    (declare (type u32 base ctrl mb-w mb-h tex-w mbx mby) (type u8 tex-mode))
    (if (= tex-mode 0)
        ;; YUV420: bytes 0..63 = U (8x8), 64..127 = V (8x8), 128..383 = Y0/Y1/Y2/Y3 (four 8x8 blocks)
        (dotimes (py 16)
          (let ((cy (ash py -1))
                (by (ash py -3))
                (ly (logand py 7))
                (dst-row (+ base (* (+ (* (+ (* mby 16) py) tex-w) (* mbx 16)) 2))))
            (declare (type u32 cy by ly dst-row))
            (dotimes (px2 8)
              (let* ((px (ash px2 1))
                     (cx px2)
                     (bx (ash px -3))
                     (lx (logand px 7))
                     (u (aref *ta-yuv-buf* (+ (* cy 8) cx)))
                     (v (aref *ta-yuv-buf* (+ 64 (* cy 8) cx)))
                     (yblk (+ 128 (* (+ (* by 2) bx) 64) (* ly 8) lx))
                     (y0 (aref *ta-yuv-buf* yblk))
                     (y1 (aref *ta-yuv-buf* (+ yblk 1)))
                     (word (logior (the u32 u) (ash (the u32 y0) 8)
                                   (ash (the u32 v) 16) (ash (the u32 y1) 24))))
                (declare (type u32 px cx bx lx yblk word) (type u8 u v y0 y1))
                (mem-write 32 (+ +vram+ (logand (+ dst-row (* px 2)) #x007FFFFC)) word :le)))))
        ;; YUV422: raw 16x16 macroblock (512 bytes, 32 bytes/row)
        (dotimes (py 16)
          (let ((dst-row (+ base (* (+ (* (+ (* mby 16) py) tex-w) (* mbx 16)) 2)))
                (src-row (* py 32)))
            (declare (type u32 dst-row src-row))
            (dotimes (b 32)
              (mem-write 8 (+ +vram+ (logand (+ dst-row b) #x007FFFFF))
                         (aref *ta-yuv-buf* (+ src-row b)))))))
    (setq *ta-yuv-cnt* (+ *ta-yuv-cnt* 1)
          mbx (+ mbx 1))
    (when (>= mbx mb-w)
      (setq mbx 0 mby (+ mby 1))
      (when (>= mby mb-h)
        (setq mby 0)
        (holly-raise-nrm +ist-yuv-done+)))
    (setq *ta-yuv-mbx* mbx *ta-yuv-mby* mby))
  nil)

(defun ta-yuv-write32 (pa v)
  "Accept one 32-bit word into the PowerVR2 YUV converter FIFO (0x10800000..0x10FFFFFF)."
  (declare (type u32 pa v) (ignore pa))
  (dc-pvr-sync-all)
  (let* ((tex-mode (ldb (byte 1 16) (pvr-reg #x14C)))
         (need (if (= tex-mode 0) 384 512))
         (p *ta-yuv-pos*))
    (declare (type u8 tex-mode) (type u32 need p))
    (when (<= (+ p 4) 512)
      (setf (aref *ta-yuv-buf* p)       (logand v #xFF)
            (aref *ta-yuv-buf* (+ p 1)) (ldb (byte 8 8) v)
            (aref *ta-yuv-buf* (+ p 2)) (ldb (byte 8 16) v)
            (aref *ta-yuv-buf* (+ p 3)) (ldb (byte 8 24) v)))
    (setq p (+ p 4))
    (if (>= p need)
        (progn (setq *ta-yuv-pos* 0) (ta-yuv-flush-mb))
        (setq *ta-yuv-pos* p)))
  nil)

;;; what a texel and a triangle are is src/isa/pvr2's
(defun pvr-rules-registers (&optional (pal-p t))
  "the registers and (when PAL-P) the palette that rule a texel, as they are now, for the chip's rules"
  (setf (pv-text-control *pv*) (pvr-reg #xE4) (pv-pal-ram-ctrl *pv*) (pvr-reg #x108))
  (when pal-p
    (dotimes (i 1024) (setf (aref (pv-pal *pv*) i) (aref *pvr-pal* i))))
  nil)

(defun pvr-tcw-pal-p (tcw)
  "T when TCW uses palette RAM (PAL4BPP=5 or PAL8BPP=6, non-VQ)"
  (declare (type u32 tcw))
  (and (= (ldb (byte 1 30) tcw) 0)
       (let ((fmt (ldb (byte 3 27) tcw)))
         (declare (type u32 fmt))
         (or (= fmt 5) (= fmt 6)))))

(defun pvr-texture-base (tsp tcw)
  "the byte of video memory, before it is held within it, at which the texture's largest level begins: with VQ its cells' numbers"
  (declare (type u32 tsp tcw))
  (dc-pvr-sync-all)
  (setf (pv-tsp *pv*) tsp (pv-tcw *pv*) tcw (pv-text-control *pv*) (pvr-reg #xE4))
  (pv-texture-base *pv*))

(defun pvr-texel-begin (tsp tcw)
  "Set up *PV* registers, palette (if paletted), and texture base once before decoding texels of TSP/TCW."
  (declare (type u32 tsp tcw))
  (dc-pvr-sync-all)
  (setf (pv-tsp *pv*) tsp (pv-tcw *pv*) tcw)
  (pvr-rules-registers (pvr-tcw-pal-p tcw))
  (pv-texture-base *pv*)
  nil)

(defun pvr-texel-at (tx ty)
  "ARGB8888 texel TX,TY of the texture prepared by PVR-TEXEL-BEGIN."
  (declare (type u32 tx ty))
  (pv-texel-there *pv* tx ty))

(defun pvr-texel-mip-prepare (tcw)
  "Set up *PV* registers and palette (if paletted) once before decoding mip levels of TCW."
  (declare (type u32 tcw))
  (dc-pvr-sync-all)
  (pvr-rules-registers (pvr-tcw-pal-p tcw))
  nil)

(defun pvr-texel-mip-begin (tcw dim)
  "Set up *PV* for square mip level DIM (1..1024) of TCW once before decoding that level's texels."
  (declare (type u32 tcw dim))
  (setf (pv-tcw *pv*) tcw)
  (pv-level-setup *pv* (- (integer-length dim) 1))
  nil)

(defun pvr-texel-mip-at (dim tx ty)
  "ARGB8888 texel TX,TY of the mip level prepared by PVR-TEXEL-MIP-BEGIN."
  (declare (type u32 dim tx ty))
  (if (= dim 1) (pv-texel-there *pv* 1 1) (pv-texel-there *pv* tx ty)))

(defun pvr-texel-mip-xy (tcw dim tx ty)
  "ARGB8888 texel TX,TY of the level of DIM x DIM texels (1..1024) of a texture that has its smaller levels, by the chip's rules."
  (declare (type u32 tcw dim tx ty))
  (pvr-texel-mip-prepare tcw)
  (pvr-texel-mip-begin tcw dim)
  (pvr-texel-mip-at dim tx ty))

(defun pvr-texel-xy (tsp tcw tw th tx ty)
  "ARGB8888 texel TX,TY of a texture whose size TSP says (TW x TH), by the chip's rules (src/isa/pvr2)."
  (declare (type u32 tsp tcw tw th tx ty) (ignorable tw th))
  (pvr-texel-begin tsp tcw)
  (pvr-texel-at tx ty))

(defun pvr-draw-list-n (pass ntris)
  "Draw the first NTRIS queued triangles of list PASS (0 opaque, 2 translucent, 4 punch-through) by src/isa/pvr2."
  (declare (type u8 pass) (type u32 ntris))
  (let ((p *pv*))
    (dotimes (ti ntris)
      (when (= (aref *ta-tri-list* ti) pass)
        (dotimes (i 3)
          (let ((v (+ (* 3 ti) i)))
            (declare (type u32 v))
            (setf (aref (pv-vx p) i) (f32-bits (aref *ta-tri-x* v)) (aref (pv-vy p) i) (f32-bits (aref *ta-tri-y* v))
                  (aref (pv-vz p) i) (f32-bits (aref *ta-tri-z* v)) (aref (pv-vu p) i) (f32-bits (aref *ta-tri-u* v))
                  (aref (pv-vv p) i) (f32-bits (aref *ta-tri-v* v)) (aref (pv-vc p) i) (aref *ta-tri-c* v) (aref (pv-vo p) i) (aref *ta-tri-o* v))))
        (setf (pv-list p) pass (pv-textured p) (aref *ta-tri-tex* ti) (pv-offset p) (aref *ta-tri-off* ti)
              (pv-isp p) (aref *ta-tri-isp* ti) (pv-tsp p) (aref *ta-tri-tsp* ti) (pv-tcw p) (aref *ta-tri-tcw* ti))
        (pv-triangle p))))
  nil)

(defun pvr-draw-list (pass)
  "Draw the queued triangles of list PASS (0 opaque, 2 translucent, 4 punch-through) by the chip's rules (src/isa/pvr2)."
  (declare (type u8 pass))
  (pvr-draw-list-n pass *ta-tri-count*))

(defun dc-pvr-step (ntris bg)
  "DC-PVR :STREAM unit body: fill background BG and rasterize NTRIS queued triangles into VRAM."
  (declare (type u64 ntris bg))
  (let ((n (wrap 32 ntris)))
    (declare (type u32 n))
    (pv-fill *pv* (wrap 32 bg))
    ;; the hardware's order of the lists: opaque, punch-through, translucent
    (pvr-draw-list-n 0 n)
    (pvr-draw-list-n 4 n)
    (pvr-draw-list-n 2 n))
  nil)

(defun pvr-bg-color ()
  "Read PowerVR2 background clear color from ISP_BACKGND_T plane in 32-bit VRAM, else VO_BORDER_COL."
  (let ((tag (pvr-reg #x8C)))
    (declare (type u32 tag))
    (if (= tag 0) (logand (pvr-reg #x40) #xFFFFFF) (pv-background *pv* (pvr-reg #x20) tag))))

(defun pvr-render-scene ()
  "Rasterize queued TA triangles (opaque -> punch-through -> translucent) into VRAM framebuffer, then raise render-done IRQs."
  (dc-pvr-sync-all)
  (when (> *ta-tri-count* 0)
    (if (and (= *hash-every* 0) (= (pvr-render-hook) 1))
        (setq *ta-tri-count* 0 *ta-strip-count* 0)
        (let* ((sof1 (logand (pvr-reg #x60) #x007FFFFC))
               (sof2 (logand (pvr-reg #x64) #x007FFFFC))
               (fb-base (if (and (= *pvr-field* 1) (logbitp 4 (pvr-reg #xD0)) (/= sof2 0)) sof2 sof1))
               (ntris *ta-tri-count*))
          (declare (type u32 sof1 sof2 fb-base ntris))
          (setf (pv-wide *pv*) *screen-w* (pv-high *pv*) *screen-h*
                (pv-fb-w-ctrl *pv*) (pvr-reg #x48) (pv-fb-w-linestride *pv*) (pvr-reg #x4C) (pv-fb-w-sof1 *pv*) fb-base
                (pv-pt-alpha-ref *pv*) (pvr-reg #x11C))
          (pvr-rules-registers)
          (let ((bg (pvr-bg-color)))
            (declare (type u32 bg))
            (setq *ta-tri-count* 0 *ta-strip-count* 0)
            (when (dc-pvr-threaded-p)
              (setq *dc-pvr-async-dirty* 1))
            (dc-pvr-push ntris bg)))))
  (setq *pvr-renders* (+ *pvr-renders* 1))
  (holly-raise-nrm (logior +ist-render-done-vd+ +ist-render-done-isp+ +ist-render-done+))
  nil)

(defun pvr-soft-reset (val)
  "Handle PowerVR2 SOFTRESET (0x005F8008): bit 0 = TA reset, bit 1 = CORE reset, bit 2 = SDRAM."
  (declare (type u32 val))
  (dc-pvr-sync-all)
  (when (logbitp 0 val) (ta-reset))
  (when (logbitp 1 val)
    (dotimes (i +pv-depths+) (setf (aref (pv-zbuf *pv*) i) 0)))
  nil)

(defun pvr-reset ()
  (dc-pvr-sync-all)
  (dotimes (i 128) (setf (aref *pvr-regs* i) 0 (aref *pvr-fog* i) 0))
  (dotimes (i 1024) (setf (aref *pvr-pal* i) 0))
  (setf (pvr-reg #x00) #x17FD11DB
        (pvr-reg #x04) (machine-model-value dreamcast :pvr-rev)
        (pvr-reg #x44) #x00000005
        (pvr-reg #x48) #x00000001
        (pvr-reg #x50) #x00000000
        (pvr-reg #x54) #x00000000
        (pvr-reg #x5C) (logior (ash 479 10) 319)
        ;; SPG_HBLANK_INT defaults to mode 2 (every line) so line-IRQ tests trigger immediately;
        ;; guest writes configure exact mode 0 (line match), mode 1 (periodic), mode 2 (every line), or mode 3 (off).
        (pvr-reg #xC8) #x00002000
        (pvr-reg #xCC) (logior (ash 21 16) 480)
        (pvr-reg #xD0) #x00000100
        (pvr-reg #xD4) (logior (ash 857 16) 126)
        (pvr-reg #xD8) (logior (ash (- (machine-model-value dreamcast :lines) 1) 16) 857)
        (pvr-reg #xDC) (logior (ash 21 16) 480))
  (setq *pvr-line* 0 *pvr-field* 0 *pvr-renders* 0 *screen-w* 640 *screen-h* 480
        *ta-next-opb* 0 *ta-itp-current* 0 *ta-list-mask* 0)
  (ta-reset)
  (ta-yuv-reset)
  (sched-in +ev-spg+ +line-cycles+)
  nil)

;;; ---- the shown picture (FB_R_CTRL, FB_R_SIZE, FB_R_SOF1/2; VO_BORDER_COL): its pixels are src/isa/scanout's

(defun scanout-base ()
  "FB_R_SOF2 on odd interlaced fields when non-zero, else FB_R_SOF1."
  (let ((sof1 (logand (pvr-reg #x50) #x7FFFFC))
        (sof2 (logand (pvr-reg #x54) #x7FFFFC)))
    (declare (type u32 sof1 sof2))
    (if (and (= *pvr-field* 1) (logbitp 4 (pvr-reg #xD0)) (/= sof2 0)) sof2 sof1)))
(defun scanout-size ()
  "the size that the registers ask for, as far as there is a picture for it"
  (let* ((size (pvr-reg #x5C)) (words (+ (ldb (byte 10 0) size) 1)))
    (declare (type u32 size words))
    (setq *screen-w* (min +max-w+ (case (ldb (byte 2 2) (pvr-reg #x44)) ((0 1) (* 2 words)) (2 (max 1 (floor (* 4 words) 3))) (t words)))
          *screen-h* (min +max-h+ (+ (ldb (byte 10 10) size) 1))))
  nil)
(defun scanout-format ()
  "bit 0 of FB_R_CTRL shows the frame buffer, bits 2 and 3 are its packing"
  (let ((ctrl (pvr-reg #x44)))
    (declare (type u32 ctrl))
    (if (logbitp 0 ctrl)
        (case (ldb (byte 2 2) ctrl) (0 isa.scanout:+rgb555+) (1 isa.scanout:+rgb565+) (2 isa.scanout:+rgb888+) (t isa.scanout:+xrgb8888+))
        isa.scanout:+blank+)))
(defun scanout-stride ()
  "a line's words and those left out up to the next, as pixels; as words where a pixel has three bytes"
  (let* ((size (pvr-reg #x5C)) (words (+ (ldb (byte 10 0) size) (max 1 (ldb (byte 10 20) size)))))
    (declare (type u32 size words))
    (if (logbitp 3 (pvr-reg #x44)) words (* 2 words))))
(define-fb-picture screen
  :size (+max-w+ +max-h+) :now (*screen-w* *screen-h*) :format (scanout-format) :stride (scanout-stride) :border (logand (pvr-reg #x40) #xFFFFFF)
  :word (i (mem-read 32 (+ +vram+ (vram-off-32 (logand (+ (scanout-base) (* 4 i)) #x7FFFFF))) :le)))

(defun pvr-scanout ()
  "a new picture, by the registers as they are now"
  (dc-pvr-sync-all)
  (scanout-size)
  (screen-latch)
  nil)

(defun pvr-spg-status ()
  "Synthesize SPG_STATUS (0x005F810C): scanline[9:0], fieldnum[10], blank[11], hsync[12], vsync[13] [KOS-PVR]."
  (let* ((line *pvr-line*)
         (vbl (pvr-reg #xDC))
         (vb-start (logand vbl #x3FF))
         (vb-end   (ldb (byte 10 16) vbl))
         (in-vbl (if (or (>= line (if (> vb-start 0) vb-start +vblank-line+))
                         (< line vb-end))
                     1 0)))
    (declare (type u16 line) (type u32 vbl vb-start vb-end) (type u8 in-vbl))
    (logior (logand line #x3FF)
            (ash (the u32 *pvr-field*) 10)
            (if (= in-vbl 1) #x2800 0))))

(defun pvr-spg-event ()
  "Advance SPG raster scanline per SPG_LOAD, firing SPG_HBLANK_INT and SPG_VBLANK_INT [KOS-PVR] [MAME-PVR2]."
  (let* ((line *pvr-line*)
         (hbi (pvr-reg #xC8))
         (hbi-mode (ldb (byte 2 12) hbi))
         (hbi-comp (logand hbi #x3FF))
         (vbi (pvr-reg #xCC))
         (vbl-in  (logand vbi #x3FF))
         (vbl-out (ldb (byte 10 16) vbi))
         (load-reg (pvr-reg #xD8))
         (total-lines (max 64 (+ (ldb (byte 10 16) load-reg) 1))))
    (declare (type u16 line) (type u32 hbi hbi-comp vbi vbl-in vbl-out load-reg total-lines) (type u8 hbi-mode))
    ;; HBlank-in interrupt per SPG_HBLANK_INT mode (0=match line, 1=periodic, 2=every line, 3=off)
    (when (or (= hbi-mode 2)
              (and (= hbi-mode 0) (= line hbi-comp))
              (and (= hbi-mode 1) (or (= hbi-comp 0) (= (mod line hbi-comp) 0))))
      (holly-raise-nrm +ist-hblank-in+))
    (setq line (+ line 1))
    (when (= line (if (> vbl-in 0) vbl-in +vblank-line+))
      (dc-aica-flush)
      (when (= (pvr-vk-active-p) 0)
        (pvr-scanout))
      (holly-raise-nrm +ist-vblank-in+)
      (maple-vblank-trigger)
      (setq *frames* (+ *frames* 1) *frame-done* 1)
      (dreamcast-frame))
    (when (and (> vbl-out 0) (< vbl-out total-lines) (= line vbl-out))
      (holly-raise-nrm +ist-vblank-out+))
    (when (>= line total-lines)
      (setq line 0)
      (when (logbitp 4 (pvr-reg #xD0))
        (setq *pvr-field* (logxor *pvr-field* 1)))
      (when (= vbl-out 0)
        (holly-raise-nrm +ist-vblank-out+)))
    (setq *pvr-line* line)
    (sched-in +ev-spg+ +line-cycles+))
  nil)

;; the chip's 2000h bytes. A word below 200h that has no register here is kept as written.
(defdevice pvr :size #x2000 :aligned t
  :rest (let ((o (logand off #x1FFF)))
          (cond ((< o #x200) (pvr-reg o))
                ((logtest o 3) (pvr-read32 (logandc2 o 3)))    ; a table's word, from any of its bytes
                (t 0)))
  :rest-write ((let ((o (logand off #x1FFF)))
                 (cond ((< o #x200) (setf (pvr-reg o) v))
                       ((logtest o 3) (pvr-write32 (logandc2 o 3) v))))))
(defdevreg pvr id         #x00 :access :ro :read #x17FD11DB)
(defdevreg pvr revision   #x04 :access :ro :read (machine-model-value dreamcast :pvr-rev))
(defdevreg pvr softreset  #x08 :place (pvr-reg #x08) :write ((pvr-soft-reset v)))
;; STARTRENDER and TA_LIST_INIT keep nothing
(defdevreg pvr startrender #x14 :place (pvr-reg #x14) :access :ro
  :write ((say 3 "dreamcast: PVR STARTRENDER tris=" (udec *ta-tri-count*) " fb_w=" (hex (pvr-reg #x60) 8))
          (pvr-render-scene)))
(defdevreg pvr spg-status #x10C :place (pvr-reg #x10C) :moves t
  :read (pvr-spg-status))
(defdevreg pvr ta-next-opb    #x134 :access :ro :place *ta-next-opb*)
(defdevreg pvr ta-itp-current #x138 :access :ro :place *ta-itp-current*)
(defdevreg pvr ta-list-init   #x144 :place (pvr-reg #x144) :access :ro
  :write ((say 3 "dreamcast: PVR TA_LIST_INIT v=" (hex v 8) " tris=" (udec *ta-tri-count*))
          (ta-reset)))
(defdevreg pvr ta-yuv-tex-base #x148 :place (pvr-reg #x148) :write ((ta-yuv-reset)))
(defdevreg pvr ta-yuv-tex-ctrl #x14C :place (pvr-reg #x14C) :write ((ta-yuv-reset)))
(defdevreg pvr ta-yuv-tex-cnt  #x150 :place (pvr-reg #x150) :read *ta-yuv-cnt*)
(defdevreg pvr ta-list-cont    #x160 :place (pvr-reg #x160)
  :write ((say 3 "dreamcast: PVR TA_LIST_CONT v=" (hex v 8) " tris=" (udec *ta-tri-count*))))
(defdevreg pvr fog     (#x200 :count 128) :place (aref *pvr-fog* i))
(defdevreg pvr ol-ptrs (#x600 :count 64)  :access :ro :place (aref *ta-ol-ptrs* i))
(defdevreg pvr palette (#x1000 :count 1024) :place (aref *pvr-pal* i))
(define-device-access pvr :read pvr-read32 :write pvr-write32)

