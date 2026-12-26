;;;; pixel.lisp - the Voodoo's triangles and fills by their instructions (src/isa/voodoo) against the same drawn by hand
;;;; (before.lisp), on random registers, memories and vertices: the colour and auxiliary buffers, the stipple register and
;;;; the counters compared.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.voodoo)

(declaim (type u32 *seed* *differ* *fault*) (type vd *vd* *by-hand*))
(defparameter *seed* #x2545F491)
(defparameter *differ* 0)
(defparameter *fault* 0 "a planted fault, 0: none")
(defvar *vd* (make-vd))
(defvar *by-hand* (make-vd))
(defconstant +vt-words+ 32768 "the words of the frame buffer that the states use: the rest stays 0")
(defconstant +vt-texels+ 131072 "the bytes of each TMU's memory that are random")

(defun random-bits ()
  "xorshift32"
  (let ((x *seed*))
    (declare (type u32 x))
    (setq x (logxor x (wrap 32 (ash x 13))))
    (setq x (logxor x (ash x -17)))
    (setq x (logxor x (wrap 32 (ash x 5))))
    (setq *seed* x)))

(defun below (n) (declare (type u32 n)) (mod (random-bits) n))
(defun chance (n) "true one time in N" (declare (type u32 n)) (= (mod (random-bits) n) 0))

(defun fill-memories ()
  (dotimes (tmu +vd-tmus+)
    (dotimes (i +vt-texels+) (setf (aref (vd-tex *vd*) (+ (* tmu +vd-tex-bytes+) i)) (logand (random-bits) 255))))
  (dotimes (i +vd-tex-bytes+)
    (dotimes (tmu +vd-tmus+)
      (setf (aref (vd-tex *by-hand*) (+ (* tmu +vd-tex-bytes+) i)) (aref (vd-tex *vd*) (+ (* tmu +vd-tex-bytes+) i)))))
  nil)

(defmacro both (name value)
  "the FBI register NAME of both cards"
  `(let ((v ,value)) (declare (type u32 v)) (setf (vd-r *vd* ,name) v (vd-r *by-hand* ,name) v)))

(defun tmu-both (tmu index value)
  (declare (type u32 tmu index value))
  (setf (aref (vd-treg *vd*) (+ (* 256 tmu) index)) value
        (aref (vd-treg *by-hand*) (+ (* 256 tmu) index)) value)
  nil)

(declaim (type (simple-array u8 (9)) *vd-tex-fmts*))
(defparameter *vd-tex-fmts* (make-array 9 :element-type 'u8 :initial-contents '(0 2 3 4 8 10 11 12 13)))

(defun random-state ()
  (both "fbzColorPath" (random-bits))
  (both "fogMode" (logand (random-bits) #x3F))
  (both "alphaMode" (if (chance 2) (logior (logand (random-bits) #xFFFFFFF1) #x0E) (random-bits)))
  (both "fbzMode" (let ((m (logand (random-bits) #x3FFFFF)))
                    (declare (type u32 m))
                    ;; the stores mostly on, the draw buffer front or back
                    (logior (logand m (lognot #xC000)) (if (chance 4) 0 #x600) (if (chance 2) #x4000 0))))
  (both "color0" (random-bits)) (both "color1" (random-bits)) (both "zaColor" (random-bits))
  (both "fogColor" (random-bits)) (both "chromaKey" (random-bits)) (both "stipple" (random-bits))
  (when (vd-has-register "chromaRange")
    (with-model (voodoo) (feature-case (:setup (both "chromaRange" (random-bits))) (t nil))))
  ;; a clip rectangle about the picture's corner, wider on some states for > 64 and > 128 px spans
  (let ((wide (chance 4)))
    (both "clipLeftRight" (logior (ash (below 24) 16) (if wide (+ 160 (below 64)) (+ 20 (below 60)))))
    (both "clipLowYHighY" (logior (ash (below 16) 16) (+ 8 (below 40))))
    (both "fbiInit1" (ash (if wide 4 (+ 1 (below 2))) 4)))
  (both "fbiInit2" (ash (below 4) 11))
  (both "fbiInit3" (ash (+ 20 (below 30)) 22))
  (dotimes (tmu +vd-tmus+)
    (tmu-both tmu (vd-reg-index "textureMode")
              (let ((m (random-bits)))
                (declare (type u32 m))
                (if (chance 2) m (dpb (aref *vd-tex-fmts* (below 9)) (byte 4 8) m))))
    (tmu-both tmu (vd-reg-index "tLOD")
              (logior (* 4 (below 9)) (ash (* 4 (below 9)) 6) (ash (logand (random-bits) #x3F) 18)
                      (if (chance 4) (ash 1 24) 0)))
    (tmu-both tmu (vd-reg-index "texBaseAddr") (below 4096))
    (tmu-both tmu (vd-reg-index "texBaseAddr_1") (below 4096))
    (tmu-both tmu (vd-reg-index "texBaseAddr_2") (below 4096))
    (tmu-both tmu (vd-reg-index "texBaseAddr_3_8") (below 4096)))
  (dotimes (i 64) (let ((e (logand (random-bits) #xFFFF))) (setf (aref (vd-fogtab *vd*) i) e (aref (vd-fogtab *by-hand*) i) e)))
  (dotimes (i +vt-words+)
    (let ((w (logand (random-bits) #xFFFF))) (setf (aref (vd-fb *vd*) i) w (aref (vd-fb *by-hand*) i) w)))
  (let ((front (below 2)))
    (setf (vd-front *vd*) front (vd-front *by-hand*) front))
  nil)

(defun vertex (i x y)
  (declare (type u32 i) (type s32 x y))
  (setf (aref (vd-vtx *vd*) (* 2 i)) x (aref (vd-vtx *vd*) (+ (* 2 i) 1)) y
        (aref (vd-vtx *by-hand*) (* 2 i)) x (aref (vd-vtx *by-hand*) (+ (* 2 i) 1)) y)
  nil)

(defun signed (bits)
  "a random signed number of BITS bits"
  (declare (type u32 bits))
  (- (logand (random-bits) (- (ash 1 bits) 1)) (ash 1 (- bits 1))))

(defun random-triangle ()
  "a triangle of some pixels about the picture's corner (including wide spans > 64 and > 128 px), its vertices from top to bottom mostly, and random parameters"
  (let ((ay (- (below 320) 64)) (by 0) (cy 0) (wide (chance 4)))
    (declare (type s32 ay by cy))
    (setq by (+ ay (below (if wide 48 160))) cy (+ by (below (if wide 48 160))))
    (when (chance 16) (setq by (- ay 1)))
    (if wide
        (progn
          (vertex 0 (below 256) ay)
          (vertex 1 (+ 1200 (below 1200)) by)
          (vertex 2 (+ 2400 (below 1000)) cy))
        (progn
          (vertex 0 (- (below 700) 64) ay)
          (vertex 1 (- (below 700) 64) by)
          (vertex 2 (- (below 700) 64) cy))))
  (dotimes (p +vd-params+)
    ;; colours 12.12, Z 20.12, S, T and W with 32 fraction bits
    (let ((bits (if (< p +vd-w+) (if (chance 8) 28 22) (if (chance 8) 31 28)))
          (up (if (< p +vd-w+) 0 8)))
      (declare (type u32 bits up))
      (dotimes (k 3)
        (let ((v (ash (signed (if (= k 0) bits (- bits 4))) up)))
          (declare (type s64 v))
          (setf (vd-p *vd* p k) v (vd-p *by-hand* p k) v)))))
  nil)

(defun counters-of (v k)
  (declare (type vd v) (type u32 k))
  (case k
    (0 (vd-pixels-in v)) (1 (vd-pixels-out v)) (2 (vd-zfunc-fail v)) (3 (vd-afunc-fail v)) (4 (vd-chroma-fail v))
    (5 (vd-triangles v)) (6 (vd-r v "stipple"))
    (t (aref (vd-refused v) (- k 7)))))

(defun compare-cards ()
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (i +vt-words+)
      (unless (= (aref (vd-fb *vd*) i) (aref (vd-fb *by-hand*) i)) (setq n (+ n 1))))
    (dotimes (k (+ 7 +vd-refuse-kinds+))
      (unless (= (counters-of *vd* k) (counters-of *by-hand* k)) (setq n (+ n 1))))
    n))

(defun one-state (fill)
  "one random state drawn by both; FILL 1: a fill instead of a triangle -> how many words and counters differ"
  (declare (type u32 fill))
  (random-state)
  (if (= fill 1)
      (progn (old-fastfill *by-hand*) (vd-fastfill *vd*))
      (progn (random-triangle) (old-triangle *by-hand*) (vd-triangle *vd*)))
  (compare-cards))

(defun draws-judge (states)
  (declare (type u32 states))
  (fill-memories)
  (setq *differ* 0)
  (dotimes (k states)
    (let ((d (one-state (if (= (logand k 15) 15) 1 0))))
      (declare (type u32 d))
      (unless (= d 0)
        (setq *differ* (+ *differ* 1))
        (when (< *differ* 4)
          (host-write-string "voodoo-draw: state ") (host-write-dec k) (host-write-string " differs in ") (host-write-dec d)
          (host-newline)))))
  (host-write-string "voodoo-draw: ") (host-write-dec states) (host-write-string " states, ")
  (host-write-dec (vd-pixels-in *by-hand*)) (host-write-string " pixels in, ")
  (host-write-dec (vd-pixels-out *by-hand*)) (host-write-string " out, ")
  (host-write-dec (vd-zfunc-fail *by-hand*)) (host-write-string " depth, ")
  (host-write-dec (vd-chroma-fail *by-hand*)) (host-write-string " chroma, ")
  (host-write-dec (vd-afunc-fail *by-hand*)) (host-write-string " alpha; states that differ: ")
  (host-write-dec *differ*) (host-newline)
  (host-write-string "voodoo-draw: pixels drawn in lines: ") (host-write-dec *vd-line-pixels*) (host-newline)
  *differ*)

;;; ---- planted faults --------------------------------------------------------------------------------------

(defun vd-made (vd which n)
  "the hook of prim.lisp with the fault *FAULT* planted: 1000 (WHICH + 1) + stage, that program without the word of that
   stage; 100 and on, a place that is wrong"
  (declare (type vd vd) (type u8 which) (type u32 n))
  (cond ((= *fault* 0) n)
        ((= which 4)
         (case *fault*
           (100 (setf (vd-qcbase vd) (wrap 32 (+ (vd-qcbase vd) 256))))
           (101 (setf (vd-qzbase vd) (wrap 32 (+ (vd-qzbase vd) 256))))
           (102 (setf (vd-qcbase vd) (wrap 32 (+ (vd-qcbase vd) 4096))))
           (103 (setf (vd-qzbase vd) (vd-qcbase vd)))
           (104 (setf (vd-qlodoff0 vd) (wrap 32 (+ (vd-qlodoff0 vd) 256))))
           (105 (setf (vd-qlodoff1 vd) (wrap 32 (+ (vd-qlodoff1 vd) 256)))))
         n)
        ((< *fault* 1000) n)
        ((= which 3) (if (= *fault* 4001) 0 n))
        (t (let ((program (case which (0 *vd-set-program*) (1 *vd-iter-program*) (t *vd-pixel-program*)))
                 (out 0))
             (declare (type u32 out))
             (dotimes (k n)
               (unless (= (+ (* 1000 (+ which 1)) (ldb (byte 8 32) (aref program k))) *fault*)
                 (setf (aref program out) (aref program k))
                 (setq out (+ out 1))))
             out))))

(defmacro vd-swap-textures-body ()
  (when (> +vd-tmus+ 1)
    '(dotimes (i +vt-texels+)
       (let ((a (aref (vd-tex *vd*) i)))
         (setf (aref (vd-tex *vd*) i) (aref (vd-tex *vd*) (+ +vd-tex-bytes+ i))
               (aref (vd-tex *vd*) (+ +vd-tex-bytes+ i)) a)))))

(defun swap-textures ()
  "the TMUs' memories of the card drawn by the instructions change places: the right place of the wrong memory"
  (vd-swap-textures-body)
  nil)

(declaim (type (simple-array u32 (48)) *faults*))
(defparameter *faults*
  (make-array 48 :element-type 'u32 :initial-contents
    '(1001 1016 1017 1018 1019 1020 1021 1022 1023 1024 1025 1026 1027          ; set-up
      2001 2002 2003 2016 2017                                                   ; iteration
      3001 3002 3003 3004 3008 3009 3016 3017 3018 3019 3032 3033 3034 3035 3036 3040 3041 3048 3056 3057 3058 3059 ; pixel
      4001                                                                       ; a row
      100 101 102 103 104 105 106))                                              ; places
  "what is planted, one after the other")

(defun faults-judge ()
  "-> how many planted faults no state of 96 finds"
  (let ((planted 0) (missed 0))
    (declare (type u32 planted missed))
    (dotimes (fi 48)
      (let ((f (aref *faults* fi)))
        (declare (type u32 f))
        (unless (and (= +vd-tmus+ 1) (or (= f 2017) (= f 3016) (= f 3017) (= f 105) (= f 106)))
          (setq planted (+ planted 1))
          (when (= f 106) (swap-textures))
          (let ((found 0))
            (declare (type u32 found))
            (loop for k below 96 while (= found 0) do
              (setq *fault* f)
              (unless (= (one-state (if (= (logand k 7) 7) 1 0)) 0) (setq found 1)))
            (setq *fault* 0)
            (when (= f 106) (swap-textures))
            (when (= found 0)
              (setq missed (+ missed 1))
              (host-write-string "voodoo-draw: planted fault ") (host-write-dec f) (host-write-string " not found") (host-newline))))))
    (host-write-string "voodoo-draw: ") (host-write-dec planted) (host-write-string " faults planted, ")
    (host-write-dec (- planted missed)) (host-write-string " found") (host-newline)
    missed))

(define-entry main "main" ()
  (let ((differ (draws-judge 400)))
    (declare (type u32 differ))
    (if (and (= (faults-judge) 0) (= differ 0)) 0 1)))
