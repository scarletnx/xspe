;;;; file.lisp - the Switch's MiiModel files (system data 0100000000000802), laid out as the SDK reads them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/common/utilities/mii_model.c ([SCARLETNX]:
;;;; texture_file, shape_file, snx_mii_model_*).
;;;;
;;;; The archive is six files, each read whole by the SDK and indexed from its
;;;; start without a check of its header: four of textures (NFTR: Low and Mid
;;;; quality, each in a Linear and an SRGB copy, the same here) and two of
;;;; shapes (NFSR: Mid and High). A file is 0xC bytes of header (its magic,
;;;; version 1, its size), then per part kind its largest decompressed part
;;;; and that part's alignment (which size the SDK's pool), then a table of one
;;;; entry per part, then (shapes only) the hair and faceline transforms, then
;;;; each part's data as a zlib stream (deflate.lisp, or stored blocks where
;;;; that takes no more), at a multiple of 16. A part whose decompressed size
;;;; is 0 is absent; parts that share a drawing share its data. A game sizes
;;;; its Mii heap for the console's files, which the SDK reads whole into it:
;;;; no file here is bigger than the console's of its name.
;;;;
;;;; (mm-model-file i b): file I (MM-MODEL-NAME) at B in guest memory (zeroed
;;;; before, MM-MODEL-ROOM bytes) -> its size; B 0 measures only, every part
;;;; stored, the most it takes. (mm-model-same i): the earlier file whose bytes
;;;; file I has, or I.

(in-package :lib.mii)

(defconstant mm-tex-table #x64)                    ; past the header and the 11 largest sizes and alignments
(defconstant mm-tex-entry #x1C)
(defconstant mm-tex-data (+ #x64 (* #x1C 327)))
(defconstant mm-shape-table #x6C)                  ; past the header and the 12 largest sizes and alignments
(defconstant mm-shape-entry #x58)
(defconstant mm-hair-tf (+ #x6C (* #x58 857)))     ; 72 bytes of hair transforms a hair style
(defconstant mm-face-tf (+ mm-hair-tf (* #x48 132))) ; 36 of faceline transforms a faceline
(defconstant mm-shape-data (+ mm-face-tf (* #x24 12)))
(defconstant mm-part-zlib #x806)                   ; a part's zlib parameters, as the console's parts carry them
(defconstant mm-tex-align #x200)                   ; the alignment the SDK gives a texture's decompressed image
(defconstant mm-shape-align 4)
(defconstant mm-variants-max 34)                   ; MM-HAIR-VARIANTS + MM-TAIL-STYLES
(defconstant mm-raw-max #x40000)                   ; a part's decompressed bytes, at most (Mid makeup 2B400h)
(defconstant mm-model-files 6)

;; the data a drawing shared by several parts already has in the file, by kind and variant: its place, its
;; decompressed and stored bytes; for a shape its attributes and triangles in its decompressed bytes and its box
(declaim (type (simple-array (unsigned-byte 32) (408)) *mp-off* *mp-raw* *mp-stored* *mp-idx-off* *mp-idx-size*)
         (type (simple-array (unsigned-byte 32) (2040)) *mp-aoff* *mp-asize*)
         (type (simple-array single-float (2448)) *mp-box*)
         (type (simple-array (unsigned-byte 32) (12)) *mp-largest*)
         (type (unsigned-byte 32) *mm-scratch*))
(defparameter *mp-off* (make-array 408 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mp-raw* (make-array 408 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mp-stored* (make-array 408 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mp-idx-off* (make-array 408 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mp-idx-size* (make-array 408 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mp-aoff* (make-array 2040 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mp-asize* (make-array 2040 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mp-box* (make-array 2448 :element-type 'single-float :initial-element 0.0))
(defparameter *mp-largest* (make-array 12 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mm-scratch* 0)                      ; a part made before its stream, MM-RAW-MAX bytes staged

(defun mm-zstored-size (n)
  "the bytes N raw bytes take as a zlib stream of stored blocks: its header, a 5-byte header a block of 65535
   bytes at most, and the Adler-32"
  (declare (type (unsigned-byte 32) n))
  (+ 2 (* 5 (floor (+ n 65534) 65535)) n 4))

(defun mm-zstored (raw n dst)
  "the N bytes at RAW as a zlib stream of stored blocks at DST"
  (declare (type (unsigned-byte 32) raw n dst))
  (let ((blocks (floor (+ n 65534) 65535)) (a (adler32 raw n)) (at (+ dst 2)))
    (declare (type (unsigned-byte 32) blocks a at))
    ;; deflate, a 32 KiB window, no dictionary, and the check bits that make it a multiple of 31
    (mem-write 8 dst #x78) (mem-write 8 (+ dst 1) #x01)
    (dotimes (k blocks)
      (let ((len (min 65535 (- n (* 65535 k)))))
        (declare (type (unsigned-byte 32) len))
        (mem-write 8 at (if (= (+ k 1) blocks) 1 0)) ; BFINAL on the last, BTYPE 0: stored
        (mm-st16 (+ at 1) len)
        (mm-st16 (+ at 3) (logand (lognot len) #xFFFF))
        (guest-move (+ at 5) (+ raw (* 65535 k)) len)
        (setq at (+ at 5 len))))
    (dotimes (i 4) (mem-write 8 (+ at i) (ldb (byte 8 (- 24 (* 8 i))) a))))
  nil)

(defun mm-zpart (n dst)
  "the N bytes of the part at *MM-SCRATCH* into a zlib stream at DST, deflated, or in stored blocks where that takes
   no more -> its bytes, MM-ZSTORED-SIZE at most"
  (declare (type (unsigned-byte 32) n dst))
  (let ((z (zlib-deflate *mm-scratch* n dst (mm-zstored-size n))))
    (declare (type (unsigned-byte 32) z))
    (if (/= z 0) z (progn (mm-zstored *mm-scratch* n dst) (mm-zstored-size n)))))

(defun mm-scratch-ready ()
  "*MM-SCRATCH* staged, once: 0, or 1 when the staging area has no room for it"
  (when (= *mm-scratch* 0) (setq *mm-scratch* (stage-alloc mm-raw-max)))
  (if (= *mm-scratch* 0) 1 0))

(defun mm-texture-file (mid b)
  "texture file MID (0 Low, 1 Mid) at B, or measured when B is 0 -> its size"
  (declare (type (unsigned-byte 32) mid b))
  (let ((at mm-tex-data) (e 0))
    (declare (type (unsigned-byte 32) at e))
    (dotimes (i 408) (setf (aref *mp-raw* i) 0))
    (dotimes (k 12) (setf (aref *mp-largest* k) 0))
    (dotimes (kind mm-t-kinds)
      (dotimes (i (aref *mm-tex-counts* kind))
        (when (= (mm-tex-present kind i) 1)
          (mm-tex-geom kind i mid)
          (let* ((v (mm-tex-variant kind i)) (raw (mm-tex-raw-size)) (p (+ (* kind mm-variants-max) v)))
            (declare (type (unsigned-byte 32) v raw p))
            (when (= (aref *mp-raw* p) 0)
              (setq at (logand (+ at 15) (lognot 15)))
              (setf (aref *mp-off* p) at (aref *mp-raw* p) raw (aref *mp-stored* p) (mm-zstored-size raw))
              (when (/= b 0)
                (dotimes (k raw) (mem-write 8 (+ *mm-scratch* k) 0))
                (mm-tex-write kind v *mm-scratch*)
                (setf (aref *mp-stored* p) (mm-zpart raw (+ b at))))
              (setq at (+ at (aref *mp-stored* p))))
            (setf (aref *mp-largest* kind) (max (aref *mp-largest* kind) raw))
            (when (/= b 0)
              (let ((tb (+ b mm-tex-table (* mm-tex-entry e))))
                (declare (type (unsigned-byte 32) tb))
                (mm-st32 tb (aref *mp-off* p)) (mm-st32 (+ tb 4) raw) (mm-st32 (+ tb 8) (aref *mp-stored* p))
                (mm-st32 (+ tb #xC) mm-part-zlib) (mm-st32 (+ tb #x10) mm-tex-align)
                (mm-st16 (+ tb #x14) *mm-tw*) (mm-st16 (+ tb #x16) *mm-th*)
                (mem-write 8 (+ tb #x18) *mm-tfmt*) (mem-write 8 (+ tb #x19) *mm-tlevels*)))))
        (setq e (+ e 1))))
    (when (/= b 0)
      (mem-write 8 b 78) (mem-write 8 (+ b 1) 70) (mem-write 8 (+ b 2) 84) (mem-write 8 (+ b 3) 82) ; NFTR
      (mm-st32 (+ b 4) 1) (mm-st32 (+ b 8) at)
      (dotimes (kind mm-t-kinds)
        (mm-st32 (+ b #xC (* 4 kind)) (aref *mp-largest* kind))
        (mm-st32 (+ b #xC (* 4 mm-t-kinds) (* 4 kind)) mm-tex-align)))
    at))

(defun mm-shape-file (q b)
  "shape file Q (MM-Q-MID, MM-Q-HIGH) at B, or measured when B is 0 -> its size"
  (declare (type (unsigned-byte 32) q b))
  (let ((at mm-shape-data) (e 0))
    (declare (type (unsigned-byte 32) at e))
    (dotimes (i 408) (setf (aref *mp-raw* i) 0))
    (dotimes (k 12) (setf (aref *mp-largest* k) 0))
    (dotimes (kind mm-s-kinds)
      (dotimes (i (aref *mm-shape-counts* kind))
        (mm-shape-in kind (mm-shape-variant kind i) q)
        (when (= (mm-shape-present kind i) 1)
          (let ((p (+ (* kind mm-variants-max) *mm-variant*)))
            (declare (type (unsigned-byte 32) p))
            (when (= (aref *mp-raw* p) 0)
              (let ((raw (mm-raw-size)))
                (declare (type (unsigned-byte 32) raw))
                (dotimes (a 5)
                  (setf (aref *mp-aoff* (+ (* 5 p) a)) (aref *mm-off* a)
                        (aref *mp-asize* (+ (* 5 p) a)) (aref *mm-size* a)))
                (setf (aref *mp-idx-off* p) *mm-idx-off* (aref *mp-idx-size* p) *mm-idx-size*)
                (setq at (logand (+ at 15) (lognot 15)))
                (setf (aref *mp-off* p) at (aref *mp-raw* p) raw (aref *mp-stored* p) (mm-zstored-size raw))
                (when (/= b 0)
                  (dotimes (k raw) (mem-write 8 (+ *mm-scratch* k) 0))
                  (mm-shape-write *mm-scratch*)
                  (dotimes (k 6) (setf (aref *mp-box* (+ (* 6 p) k)) (aref *mm-box* k)))
                  (setf (aref *mp-stored* p) (mm-zpart raw (+ b at))))
                (setq at (+ at (aref *mp-stored* p)))))
            (setf (aref *mp-largest* kind) (max (aref *mp-largest* kind) (aref *mp-raw* p)))
            (when (/= b 0)
              (let ((tb (+ b mm-shape-table (* mm-shape-entry e))))
                (declare (type (unsigned-byte 32) tb))
                (mm-st32 tb (aref *mp-off* p)) (mm-st32 (+ tb 4) (aref *mp-raw* p))
                (mm-st32 (+ tb 8) (aref *mp-stored* p)) (mm-st32 (+ tb #xC) mm-part-zlib)
                (dotimes (k 5)
                  (mm-st32 (+ tb #x10 (* 4 k)) (aref *mp-aoff* (+ (* 5 p) k)))
                  (mm-st32 (+ tb #x24 (* 4 k)) (aref *mp-asize* (+ (* 5 p) k))))
                (mm-st32 (+ tb #x38) (aref *mp-idx-off* p)) (mm-st32 (+ tb #x3C) (aref *mp-idx-size* p))
                (dotimes (k 6) (mm-stf (+ tb #x40 (* 4 k)) (aref *mp-box* (+ (* 6 p) k))))))))
        (setq e (+ e 1))))
    (when (/= b 0)
      (mem-write 8 b 78) (mem-write 8 (+ b 1) 70) (mem-write 8 (+ b 2) 83) (mem-write 8 (+ b 3) 82) ; NFSR
      (mm-st32 (+ b 4) 1) (mm-st32 (+ b 8) at)
      (dotimes (kind mm-s-kinds)
        (mm-st32 (+ b #xC (* 4 kind)) (aref *mp-largest* kind))
        (mm-st32 (+ b #xC (* 4 mm-s-kinds) (* 4 kind)) mm-shape-align))
      (dotimes (i mm-hair-styles)
        (mm-hair-transform i)
        (dotimes (k 18) (mm-stf (+ b mm-hair-tf (* #x48 i) (* 4 k)) (aref *mm-tf* k))))
      (dotimes (i mm-facelines)
        (mm-faceline-transform i)
        (dotimes (k 9) (mm-stf (+ b mm-face-tf (* #x24 i) (* 4 k)) (aref *mm-tf* k)))))
    at))

(defun mm-model-same (i)
  "the file whose bytes file I has: an earlier one (a Linear and an SRGB copy are the same), or I"
  (declare (type (unsigned-byte 32) i))
  (if (or (= i 1) (= i 3)) (- i 1) i))

(defun mm-model-file (i b)
  "file I at B (zeroed before), or measured when B is 0 -> its size; 0 when the staging area has no room for a
   part's scratch"
  (declare (type (unsigned-byte 32) i b))
  (cond ((and (/= b 0) (= (mm-scratch-ready) 1)) 0)
        ((< i 4) (mm-texture-file (if (>= i 2) 1 0) b))
        (t (mm-shape-file (- i 4) b))))

(defmacro mm-model-name (i ea)
  "file I's name, as the SDK opens it, at EA -> its length"
  `(case ,i
     (0 (put-literal ,ea "NXTextureLowLinear.dat") 22)
     (1 (put-literal ,ea "NXTextureLowSRGB.dat") 20)
     (2 (put-literal ,ea "NXTextureMidLinear.dat") 22)
     (3 (put-literal ,ea "NXTextureMidSRGB.dat") 20)
     (4 (put-literal ,ea "ShapeMid.dat") 12)
     (t (put-literal ,ea "ShapeHigh.dat") 13)))
