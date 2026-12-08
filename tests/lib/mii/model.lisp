;;;; model.lisp - the MiiModel's six files (src/lib/mii/file.lisp) against the layout the SDK reads.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Lowered to C (lower_lib_miimodel; the files take a few seconds there, minutes evaluated). After ScarletNX's
;;;; tests/mii_model.c [SCARLETNX], with its own copy of the console's part list: each file's header (its magic,
;;;; version 1, its size); every part of the list present and none of its absent ones; each part's zlib stream
;;;; (78h, the console's parameters 806h, inside the file, at a multiple of 16) inflated by lib's inflate to its
;;;; decompressed size; a texture's format, size and levels, the largest of each kind in the Mid file the console's
;;;; (which sizes the SDK's pool); a shape's attributes for its vertices, whole triangles of them, its box, each
;;;; kind's largest within the console's and the header's the largest given; the shape files within the console's
;;;; sizes; the SRGB copies the Linear ones. What each part draws is held to ScarletNX's own (the textures the same
;;;; bytes, the shapes but a normal's step): see the PR.
(in-package :lib.mii)

(declaim (type u32 *mt-fails*))
(defparameter *mt-fails* 0)

(defun mt-fail (what e)
  (declare (type u32 e))
  (setq *mt-fails* (+ *mt-fails* 1))
  (when (< *mt-fails* 20)
    (host-write-string what) (host-write-string ": entry ") (host-write-udec e) (host-newline)))

(defun mt-le32 (ea) (declare (type u32 ea)) (logior (mem-read 8 ea) (ash (mem-read 8 (+ ea 1)) 8)
                                                    (ash (mem-read 8 (+ ea 2)) 16) (ash (mem-read 8 (+ ea 3)) 24)))
(defun mt-le16 (ea) (declare (type u32 ea)) (logior (mem-read 8 ea) (ash (mem-read 8 (+ ea 1)) 8)))

;; the console's part list, as the SDK indexes it: the parts of each texture and shape kind, the hats
(declaim (type (simple-array u32 (11)) *mt-tex-counts* *mt-mid-largest*)
         (type (simple-array u32 (12)) *mt-shape-counts*)
         (type (simple-array u32 (24)) *mt-shape-console*)
         (type (simple-array u32 (55)) *mt-tex-dims*))
(defparameter *mt-tex-counts* (make-array 11 :element-type 'u32 :initial-contents '(132 62 24 2 12 12 20 2 37 6 18)))
(defparameter *mt-shape-counts*
  (make-array 12 :element-type 'u32 :initial-contents '(4 12 12 132 132 132 132 132 132 1 18 18)))
;; the console's largest Mid texture of each kind, which the same layout gives
(defparameter *mt-mid-largest*
  (make-array 11 :element-type 'u32
   :initial-contents '(#x6000 #x7600 #x4200 #x16000 #x16000 #x2B400 #x10000 #x3400 #x8200 #x6000 #x2000)))
;; the console's largest shape of each kind in its Mid and High files
(defparameter *mt-shape-console*
  (make-array 24 :element-type 'u32
   :initial-contents '(#x6FA #xBF0 #x9F8 #x10F0 #x390 #x6D0 #x420 #x23B8 #x1F70 #x4C #x33C #xE4
                       #xA4A #x18C4 #x12DC #x6088 #x684 #x1B78 #xD0C #x10872 #xB23C #x4C #xB82 #xE4)))
;; each texture kind's format, Low width and height, Mid width and height
(defparameter *mt-tex-dims*
  (make-array 55 :element-type 'u32
   :initial-contents '(3 8 8 8 8  6 76 64 152 128  3 144 128 144 128  3 256 512 256 512  3 96 192 256 512
                       6 96 192 256 512  4 128 128 256 256  3 32 32 128 128  6 88 64 176 128  3 64 128 128 256
                       3 96 96 128 128)))

(defmacro mt-in (i &rest list) `(or ,@(mapcar (lambda (v) `(= ,i ,v)) list)))
(defun mt-hat-p (i) (declare (type u32 i)) (mt-in i 9 26 34 46 57 61 77 78 84 97 109 114 126 130))
(defun mt-tex-present (k i)
  (declare (type u32 k i))
  (case k (0 (mt-hat-p i)) (2 (/= i 23)) ((4 5 6 9) (/= i 0)) (7 (= i 1)) (t t)))
(defun mt-shape-present (k i)
  (declare (type u32 k i))
  (case k
    (0 (/= i 0)) (3 (mt-hat-p i)) (4 (mt-in i 9 84 97 130))
    (5 (not (mt-in i 13 33 34 37 100 107 112 115 119 120)))
    (6 (not (mt-in i 13 33 37 79 91 100 107 112 115 119 120 123)))
    ((7 8) (/= i 30)) (10 (and (/= i 0) (/= i 2))) (t t)))

(defun mt-stream (f size off stored raw buf e)
  "the part at OFF of the file at F (SIZE bytes), STORED bytes, inflates to RAW bytes at BUF"
  (declare (type u32 f size off stored raw buf e))
  (cond ((or (/= (logand off 15) 0) (> (+ off stored) size)) (mt-fail "a part out of its file or not at 16" e) 0)
        ((/= (mem-read 8 (+ f off)) #x78) (mt-fail "a part's stream not zlib's" e) 0)
        ((/= (zlib-inflate (+ f off) stored buf raw) raw) (mt-fail "a part's stream not its bytes" e) 0)
        (t 1)))

(defun mt-header (f size magic)
  (declare (type u32 f size magic))
  (unless (and (= (mt-le32 f) magic) (= (mt-le32 (+ f 4)) 1) (= (mt-le32 (+ f 8)) size))
    (mt-fail "the header" 0)))

(defun mt-textures (f size mid buf)
  "texture file F of quality MID"
  (declare (type u32 f size mid buf))
  (mt-header f size #x5254464E)                    ; NFTR
  (let ((e 0) (parts 0))
    (declare (type u32 e parts))
    (dotimes (k 11)
      (let ((largest 0))
        (declare (type u32 largest))
        (dotimes (i (aref *mt-tex-counts* k))
          (let* ((t0 (+ f #x64 (* #x1C e))) (off (mt-le32 t0)) (raw (mt-le32 (+ t0 4))) (stored (mt-le32 (+ t0 8))))
            (declare (type u32 t0 off raw stored))
            (if (not (mt-tex-present k i))
                (unless (and (= raw 0) (= stored 0)) (mt-fail "an absent texture given" e))
                (let ((w (aref *mt-tex-dims* (+ (* 5 k) (if (= mid 1) 3 1))))
                      (h (aref *mt-tex-dims* (+ (* 5 k) (if (= mid 1) 4 2)))))
                  (declare (type u32 w h))
                  (when (and (= k 0) (= i 34)) (setq w (if (= mid 1) 128 64) h (if (= mid 1) 256 128)))
                  (when (and (= k 0) (= i 57)) (setq w 64 h 16))
                  (unless (and (= (mt-le32 (+ t0 #xC)) #x806) (= (mt-le32 (+ t0 #x10)) #x200)
                               (= (mt-le16 (+ t0 #x14)) w) (= (mt-le16 (+ t0 #x16)) h)
                               (= (mem-read 8 (+ t0 #x18)) (aref *mt-tex-dims* (* 5 k))))
                    (mt-fail "a texture's entry" e))
                  ;; every level down to 1 texel, but glasses and noselines
                  (let ((levels 1) (big (max w h)))
                    (declare (type u32 levels big))
                    (loop while (> big 1) do (setq big (ash big -1) levels (+ levels 1)))
                    (when (or (= k 6) (= k 10)) (setq levels 1))
                    (unless (= (mem-read 8 (+ t0 #x19)) levels) (mt-fail "a texture's levels" e)))
                  (setq largest (max largest raw) parts (+ parts (mt-stream f size off stored raw buf e)))))
            (setq e (+ e 1))))
        (unless (= (mt-le32 (+ f #xC (* 4 k))) largest) (mt-fail "a kind's largest in the header" k))
        (when (and (= mid 1) (/= largest (aref *mt-mid-largest* k))) (mt-fail "a Mid kind's largest" k))))
    parts))

(defun mt-shapes (f size q buf)
  "shape file F of quality Q (0 Mid, 1 High)"
  (declare (type u32 f size q buf))
  (mt-header f size #x5253464E)                    ; NFSR
  (when (> size (if (= q 0) #xE517C #x2BCF40)) (mt-fail "the file past the console's size" q))
  (let ((e 0) (parts 0))
    (declare (type u32 e parts))
    (dotimes (k 12)
      (let ((largest 0))
        (declare (type u32 largest))
        (dotimes (i (aref *mt-shape-counts* k))
          (let* ((t0 (+ f #x6C (* #x58 e))) (off (mt-le32 t0)) (raw (mt-le32 (+ t0 4))) (stored (mt-le32 (+ t0 8))))
            (declare (type u32 t0 off raw stored))
            (if (not (mt-shape-present k i))
                (unless (and (= raw 0) (= stored 0)) (mt-fail "an absent shape given" e))
                (let* ((pos-size (mt-le32 (+ t0 #x24))) (nv (floor pos-size 8)) (idx-off (mt-le32 (+ t0 #x38)))
                       (idx-size (mt-le32 (+ t0 #x3C))) (hair (or (= k 7) (= k 8))))
                  (declare (type u32 pos-size nv idx-off idx-size))
                  ;; position 8 bytes a vertex, then normals, texture coordinates or a hair's tangents and colours
                  (unless (and (= (mt-le32 (+ t0 #xC)) #x806) (> nv 0) (= (mt-le32 (+ t0 #x10)) 0)
                               (= (mt-le32 (+ t0 #x28)) (* 4 nv))
                               (= (mt-le32 (+ t0 #x2C)) (if hair 0 (* 4 nv)))
                               (= (mt-le32 (+ t0 #x30)) (if hair (* 4 nv) 0))
                               (= (mt-le32 (+ t0 #x34)) (if hair (* 4 nv) 0))
                               (= (mod idx-size 6) 0) (> idx-size 0) (= (+ idx-off idx-size) raw))
                    (mt-fail "a shape's attributes" e))
                  (when (> raw (aref *mt-shape-console* (+ (* 12 q) k))) (mt-fail "a shape past the console's" e))
                  (let ((ok (mt-stream f size off stored raw buf e)))
                    (declare (type u32 ok))
                    (setq parts (+ parts ok))
                    (when (= ok 1)
                      (dotimes (n (floor idx-size 2))
                        (when (>= (mt-le16 (+ buf idx-off (* 2 n))) nv) (mt-fail "a triangle past the vertices" e)))))
                  ;; the box: its least not above its most on each axis (a glass's and a noseline's quad is flat)
                  (dotimes (a 3)
                    (unless (<= (bits-f32 (mt-le32 (+ t0 #x40 (* 4 a)))) (bits-f32 (mt-le32 (+ t0 #x4C (* 4 a)))))
                      (mt-fail "a shape's box" e)))
                  (setq largest (max largest raw))))
            (setq e (+ e 1))))
        (unless (= (mt-le32 (+ f #xC (* 4 k))) largest) (mt-fail "a kind's largest in the header" k))))
    parts))

(define-entry main "main" ()
  (stage-reset)
  (let ((buf (stage-alloc #x40000)) (files (stage-alloc 24)))
    (declare (type u32 buf files))
    (dotimes (i 6)
      (let* ((room (mm-model-file i 0)) (b (stage-alloc room)) (n 0) (parts 0))
        (declare (type u32 room b n parts))
        (dotimes (k room) (mem-write 8 (+ b k) 0))
        (setq n (mm-model-file i b))
        (mem-write 32 (+ files (* 4 i)) b :le)
        (setq parts (if (< i 4) (mt-textures b n (if (>= i 2) 1 0) buf) (mt-shapes b n (- i 4) buf)))
        (host-write-string "file ") (host-write-udec i) (host-write-string ": ") (host-write-udec parts)
        (host-write-string " parts inflated")
        (when (or (= i 1) (= i 3))                 ; the SRGB copy: the Linear one's bytes
          (let ((same 1) (lin (mem-read 32 (+ files (* 4 (- i 1))) :le)))
            (declare (type u32 same lin))
            (dotimes (k n) (when (/= (mem-read 8 (+ b k)) (mem-read 8 (+ lin k))) (setq same 0)))
            (if (= same 1)
                (host-write-string ", the Linear file's bytes")
                (progn (host-write-string ", WRONG: not the Linear file's") (setq *mt-fails* (+ *mt-fails* 1))))))
        (host-newline))))
  (if (= *mt-fails* 0)
      (host-write-string "all ok")
      (progn (host-write-udec *mt-fails*) (host-write-string " WRONG")))
  (host-newline))
