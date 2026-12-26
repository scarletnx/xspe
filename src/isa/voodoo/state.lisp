;;;; state.lisp - the Voodoo as a machine: registers, iterated parameters, frame and texture memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The card ([SST1] 3, 4; [V2SPEC] 3, 4) is a frame buffer interface (the FBI; the Voodoo2's
;;;; Chuck) with its frame buffer memory, and one or two texture units (TREX; Bruce) with their
;;;; texture memory. The host writes registers ([SST1] 5), the frame buffer through the LFB
;;;; window ([SST1] 4, 5.20) and texture memory through the texture window ([SST1] 8). Here:
;;;;
;;;;   reg      the FBI's 256 registers as last written (a float register's value is the
;;;;            integer register's, converted: [SST1] 5.15)
;;;;   treg     each TMU's 256 registers (textureMode, tLOD, tDetail, texBaseAddr, nccTable)
;;;;   param    the iterated parameters' start value, d/dx and d/dy: element 3p, 3p+1, 3p+2 of
;;;;            parameter p (+vd-r+ ... +vd-w1+). Colours and alpha 12.12 and Z 20.12 as the
;;;;            integer registers hold them; S, T and W with 32 fraction bits (startS's 14.18
;;;;            shifted by 14, startW's 2.30 by 2: one scale for the float and integer forms)
;;;;   vtx      vertex A, B, C's x and y in 12.4 ([SST1] 5.3)
;;;;   fb       the frame buffer memory, 16-bit words: colour buffers 0 and 1 and the
;;;;            auxiliary (depth or alpha) buffer, each FBIINIT2's page offset apart, rows of
;;;;            FBIINIT1's tiles * 64 pixels ([SST1] 5.43, 5.44): a linear picture of it (the
;;;;            card's own order of tiles is not visible through the LFB)
;;;;   tex      each TMU's texture memory, bytes, TMU i at i * :tex-bytes
;;;;   front    the colour buffer shown (0 or 1); swapbufferCMD exchanges them ([SST1] 5.24)
;;;;   fogtab   fogTable's 64 entries: the factor in bits 15:8, the step in bits 7:0 ([SST1] 5.36)
;;;;   counters fbiPixelsIn, fbiChromaFail, fbiZfuncFail, fbiAfuncFail, fbiPixelsOut ([SST1]
;;;;            5.31-5.35), fbiTrianglesOut, and the swaps
;;;;   refused  what the reference does not model, counted by kind (VD-REFUSE)

(in-package :isa.voodoo)

(defconstant +vd-r+ 0) (defconstant +vd-g+ 1) (defconstant +vd-b+ 2) (defconstant +vd-z+ 3)
(defconstant +vd-a+ 4) (defconstant +vd-w+ 5) (defconstant +vd-s0+ 6) (defconstant +vd-t0+ 7)
(defconstant +vd-w0+ 8) (defconstant +vd-s1+ 9) (defconstant +vd-t1+ 10) (defconstant +vd-w1+ 11)
(defconstant +vd-params+ 12)
(defconstant +vd-fb-words+ (ash (with-model (voodoo) (model-value :fb-bytes)) -1))
(defconstant +vd-tex-bytes+ (with-model (voodoo) (model-value :tex-bytes)))
(defconstant +vd-tmus+ (with-model (voodoo) (model-value :tmus)))
;; the clip registers' edge width ([SST1] 5.21: 10 bits; [V2SPEC]: 12)
(defconstant +vd-clip-bits+ (with-model (voodoo) (model-value :clip-bits)))

;; what the reference refuses or approximates, by kind: VD-REFUSE counts them
(defconstant +vd-refuse-kinds+ 12)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *vd-refuse-names*
    '(remap lfb-pipeline lfb-format texture-format bilinear mipmap detail-factor local-override
      dither-subtract antialias register unknown)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *vd-drawing-registers*
    '(ax ay bx by cx cy covered y fate x sy dx dy fillz texel texel0 texel1 other local color prefog final dold depth wf zi ir ig ib ia taddr0 taddr1
      y0 y1 pxa pya first past xl xs yorg row cbase zbase lodn0 lodn1 lodoff0 lodoff1 smax0 smax1 tmax0 tmax1)
    "what the drawing's instructions (prim.lisp, pixel.lisp) pass from one to the next: the pixel's, the row's, the
     primitive's, 32 bits each, the slot of NAME qNAME"))

(defmacro define-vd-struct ()
 `(defstruct (vd (:conc-name vd-))
  ,@(mapcar (lambda (n) `(,(intern (format nil "Q~A" n) :isa.voodoo) 0 :type (unsigned-byte 32))) *vd-drawing-registers*)
  (qgrad (make-array 36 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (36)))
  (qstart (make-array 12 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (12)))
  (reg (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (256)))
  (treg (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (param (make-array 36 :element-type '(signed-byte 64) :initial-element 0)
   :type (simple-array (signed-byte 64) (36)))
  (vtx (make-array 6 :element-type '(signed-byte 32) :initial-element 0)
   :type (simple-array (signed-byte 32) (6)))
  (fb (make-array ,+vd-fb-words+ :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (,+vd-fb-words+)))
  (tex (make-array ,(* +vd-tmus+ +vd-tex-bytes+) :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (,(* +vd-tmus+ +vd-tex-bytes+))))
  (fogtab (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (64)))
  ;; video gamma lookup table (clutData: 33 entries of 24-bit RGB, [SST1] 5.47, [V2SPEC] 5.67)
  (clut (make-array 33 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (33)))
  ;; Voodoo2 triangle setup staging + 3-vertex ring (4 slots x 16 f32 bit-words:
  ;; 0 Vx, 1 Vy, 2 R, 3 G, 4 B, 5 A, 6 Vz, 7 Wb, 8 Wtmu0, 9 S0, 10 T0, 11 Wtmu1, 12 S1, 13 T1)
  (setup (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (setup-cnt 0 :type u8)
  (setup-parity 0 :type u8)
  ;; Voodoo2 2D BitBLT CPU-to-Screen streaming cursor
  (blt-active 0 :type u8)
  (blt-cur-x 0 :type u32)
  (blt-cur-y 0 :type u32)
  (gfx (make-gfx) :type gfx)
  (front 0 :type u8)
  (pixels-in 0 :type u32) (chroma-fail 0 :type u32) (zfunc-fail 0 :type u32) (afunc-fail 0 :type u32)
  (pixels-out 0 :type u32) (triangles 0 :type u32) (swaps 0 :type u32)
  (refused (make-array +vd-refuse-kinds+ :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (12)))))
(define-vd-struct)

(defun vd-model-tmus () +vd-tmus+)

(defmacro vd-refuse (vd kind)
  "count one KIND (of *VD-REFUSE-NAMES*): what the reference does not do, or does otherwise"
  (let ((i (position kind *vd-refuse-names*)))
    (unless i (error "VD-REFUSE: no kind ~S" kind))
    `(setf (aref (vd-refused ,vd) ,i) (wrap 32 (+ (aref (vd-refused ,vd) ,i) 1)))))

(defmacro vd-r (vd name)
  "the FBI register NAME as last written"
  `(aref (vd-reg ,vd) (vd-reg-index ,name)))

(defmacro vd-t (vd tmu name)
  "TMU's register NAME as last written"
  `(aref (vd-treg ,vd) (+ (* 256 ,tmu) (vd-reg-index ,name))))

(defmacro vd-p (vd p k)
  "parameter P's start (K 0), d/dx (1) or d/dy (2)"
  `(aref (vd-param ,vd) (+ (* 3 ,p) ,k)))

(defun vd-reset (vd)
  "the state after a reset: registers 0, buffer 0 shown, counters 0"
  (declare (type vd vd))
  (dotimes (i 256) (setf (aref (vd-reg vd) i) 0))
  (dotimes (i 512) (setf (aref (vd-treg vd) i) 0))
  (dotimes (i 36) (setf (aref (vd-param vd) i) 0))
  (dotimes (i 6) (setf (aref (vd-vtx vd) i) 0))
  (dotimes (i 33) (setf (aref (vd-clut vd) i) 0))
  (dotimes (i 64) (setf (aref (vd-setup vd) i) 0))
  (dotimes (i +vd-refuse-kinds+) (setf (aref (vd-refused vd) i) 0))
  (setf (vd-front vd) 0 (vd-pixels-in vd) 0 (vd-chroma-fail vd) 0 (vd-zfunc-fail vd) 0
        (vd-afunc-fail vd) 0 (vd-pixels-out vd) 0 (vd-triangles vd) 0 (vd-swaps vd) 0
        (vd-setup-cnt vd) 0 (vd-setup-parity vd) 0 (vd-blt-active vd) 0 (vd-blt-cur-x vd) 0 (vd-blt-cur-y vd) 0)
  vd)

;;; ---- the frame buffer's layout ([SST1] 5.43, 5.44; [V2SPEC] 5.53, 5.54, 5.58) -------------

(defun vd-row-pixels (vd)
  "pixels in a row of every buffer: the tiles across times their width"
  (declare (type vd vd))
  (let ((i1 (vd-r vd "fbiInit1")))
    (with-model (voodoo)
     (feature-case
      (:setup (* 32 (logior (ash (vd-field fbiInit1 tiles-5 i1) 5) (ash (vd-field fbiInit1 tiles i1) 1)
                            (vd-field fbiInit6 tiles-0 (vd-r vd "fbiInit6")))))
      (t (* 64 (vd-field fbiInit1 tiles i1)))))))

(defun vd-buffer-base (vd buffer)
  "the first word of BUFFER: 0 and 1 the colour buffers (physical), 2 the auxiliary one"
  (declare (type vd vd) (type u8 buffer))
  (* buffer (ash (* 4096 (vd-field fbiInit2 buffer-offset (vd-r vd "fbiInit2"))) -1)))

(defun vd-draw-buffer (vd)
  "the physical colour buffer fbzMode's draw buffer names (0 front, 1 back)"
  (declare (type vd vd))
  (if (= (vd-field fbzMode draw-buffer (vd-r vd "fbzMode")) 0) (vd-front vd) (logxor 1 (vd-front vd))))

(defun vd-pixel (vd buffer x y)
  "the word of pixel (X, Y) of BUFFER (2: auxiliary), 0 outside memory"
  (declare (type vd vd) (type u8 buffer) (type s32 x y))
  (let ((i (+ (vd-buffer-base vd buffer) (* y (vd-row-pixels vd)) x)))
    (if (and (>= x 0) (>= y 0) (< i +vd-fb-words+)) (aref (vd-fb vd) i) 0)))

(defun vd-pixel-set (vd buffer x y v)
  (declare (type vd vd) (type u8 buffer) (type s32 x y) (type u16 v))
  (let ((i (+ (vd-buffer-base vd buffer) (* y (vd-row-pixels vd)) x)))
    (when (and (>= x 0) (>= y 0) (< i +vd-fb-words+)) (setf (aref (vd-fb vd) i) v))
    v))
