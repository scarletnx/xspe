;;;; draw.lisp - the PowerVR2's triangles on random states: their three programs (src/isa/pvr2) against how they were drawn before (before.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each state is a random triangle in a picture of any size up to 640 x 480: small ones on fractions of a pixel, on whole
;;;; pixels, on one another's row or column, and in a small picture some that reach far over it; 1/W from next to nothing
;;;; to large, now and then the depth that is there already; colours, texture coordinates, all bits of the parameter
;;;; words and of the registers that rule a stage; a frame buffer anywhere in video memory, its rows as long as they come;
;;;; now and then a texture that lies where the triangle draws. Video memory begins as random numbers, so that every
;;;; address has a colour of its own. One state in six is no triangle but the clear that a scene begins with, in the colour of
;;;; the plane behind it.
;;;;
;;;; The old text draws it, then the programs from the same start, and every pixel's halfwords and depth are compared; the
;;;; texel in a random place is compared for itself, and one of the texture's smaller levels. After all states video memory and the depths are compared whole
;;;; with what they were before the first: neither text may have stored beside the picture. Then each instruction is left
;;;; out of the triangles that have it, until one of them comes out otherwise.

(defpackage :pvr2-draw-test
  (:use :cl :core :isa.pvr2 :pvr2-before)
  (:import-from :isa.pvr2 #:pv-setup #:pv-row #:pv-pixel #:*pv-setup* #:*pv-row* #:*pv-pixel* #:pv-program #:pv-setup-program #:pv-row-program #:pv-pixel-program
                #:pv-background-program #:pv-whole-program #:pv-fill-program #:pv-behind #:pv-setup-step #:pv-pixels #:pv-run #:pv-some #:pv-x0 #:pv-x1 #:pv-y0 #:pv-y1))
(in-package :pvr2-draw-test)

(defconstant +vram+ +pv-vram-at+)
(defconstant +most+ 4096)               ; pixels that a state compares
(defconstant +states+ (if (boundp 'cl-user::*pvr2-states*) (symbol-value 'cl-user::*pvr2-states*) 1500))
(declaim (type pv *p*) (type u64 *seed*) (type u32 *wide* *high* *sof* *stride* *bytes* *left* *top* *right* *low* *apart* *pixels* *drawn* *texels* *kind* *param* *tag* *out-isa* *out-stage*)
         (type (simple-array u64 (4096)) *start* *start2* *want* *want2*) (type (simple-array u32 (4096)) *start-z* *want-z*))
(defvar *p* (make-pv))
(defparameter *seed* 88172645463325252)
(defparameter *wide* 0) (defparameter *high* 0) (defparameter *sof* 0) (defparameter *stride* 0) (defparameter *bytes* 2)
(defparameter *left* 0) (defparameter *top* 0) (defparameter *right* 0) (defparameter *low* 0)     ; the pixels that are compared
(defparameter *apart* 0) (defparameter *pixels* 0) (defparameter *drawn* 0) (defparameter *texels* 0)
(defparameter *kind* 0) (defparameter *param* 0) (defparameter *tag* 0)     ; 1: the clear, by those two registers
(defparameter *out-isa* 9) (defparameter *out-stage* 0)                                                 ; the instruction left out
(defvar *start* (make-array 4096 :element-type 'u64 :initial-element 0))
(defvar *start2* (make-array 4096 :element-type 'u64 :initial-element 0))
(defvar *want* (make-array 4096 :element-type 'u64 :initial-element 0))
(defvar *want2* (make-array 4096 :element-type 'u64 :initial-element 0))
(defvar *start-z* (make-array 4096 :element-type 'u32 :initial-element 0))
(defvar *want-z* (make-array 4096 :element-type 'u32 :initial-element 0))

(defun random-64 ()
  (let ((s *seed*))
    (declare (type u64 s))
    (setq s (logxor s (wrap 64 (ash s 13))) s (logxor s (ash s -7)) s (logxor s (wrap 64 (ash s 17))) *seed* s)
    s))
(defun below (n) (declare (type u32 n)) (wrap 32 (mod (ash (random-64) -20) n)))
(defun chance (n) "true once in N" (declare (type u32 n)) (= (below n) 0))
(defun word () (wrap 32 (ash (random-64) -16)))
(defun scramble (i) "the start of video memory's 8 bytes I" (declare (type u32 i))
  (let ((v (wrap 64 (* (+ (the u64 i) 1) #x9E3779B97F4A7C15)))) (declare (type u64 v)) (logxor v (ash v -29))))
(defmacro say (&rest things) `(progn ,@(loop for x in things collect (if (stringp x) `(host-write-string ,x) `(host-write-udec ,x)))))

;;; ---- a state ---------------------------------------------------------------------------------------------

(defun a-place (size far)
  "a vertex's place along a picture of SIZE, near its middle or FAR over it: whole, in sixteenths, or any fraction"
  (declare (type u32 size))
  (let ((at (if far
                (case (below 4) (0 (- (float (below 200000) 1.0) 100000.0)) (1 (- (float (below 4000) 1.0) 2000.0)) (t (float (below size) 1.0)))
                (- (+ (float (below size) 1.0) 0.0) 0.0))))
    (declare (type single-float at))
    (case (below 4) (0 at) (1 (+ at 0.5)) (2 (+ at (/ (float (below 16) 1.0) 16.0))) (t (+ at (/ (float (below 1000000) 1.0) 1000000.0))))))

(defun a-depth ()
  (case (below 12)
    (0 0.0) (1 (/ (float (below 1000) 1.0) 4.0e11)) (2 (- (/ (float (below 1000) 1.0) 1000.0))) (3 1.0) (4 0.5) (5 (* (float (below 1000000) 1.0) 1000.0))
    (t (/ (float (+ 1 (below 1000000)) 1.0) 1000000.0))))

(defun a-coordinate ()
  (let ((v (case (below 8)
             (0 (float (below 4) 1.0)) (1 (/ (float (below 64) 1.0) 8.0)) (2 (* (float (below 1000) 1.0) 1.0e17)) (3 (* (float (below 1000) 1.0) 100.0))
             (t (/ (float (below 3000000) 1.0) 1000000.0)))))
    (declare (type single-float v))
    (if (chance 3) (- v) v)))

(defun a-colour () (declare (values u32)) (case (below 6) (0 #xFFFFFFFF) (1 0) (t (word))))

(defmacro both-word (slot array value) `(let ((v ,value)) (declare (type u32 v)) (setf (,slot *p*) v (aref ,array 0) v)))
(defmacro both-float (slot array i value) `(let ((v ,value)) (declare (type single-float v)) (setf (aref (,slot *p*) ,i) (f32-bits v) (aref ,array ,i) v)))
(defmacro both-reg (slot offset value) `(let ((v ,value)) (declare (type u32 v)) (setf (,slot *p*) v (aref *pvr-regs* ,(ash offset -2)) v)))

(defun random-state (small)
  "a triangle and the registers, the same for both. SMALL 1: in a picture of at most +MOST+ pixels, all of them compared"
  (declare (type u32 small))
  (if (= small 1)
      (setq *wide* (+ 1 (below 64)) *high* (+ 1 (below 64)))
      (setq *wide* (if (chance 3) 640 (+ 1 (below 640))) *high* (if (chance 3) 480 (+ 1 (below 480)))))
  (setf (pv-wide *p*) *wide* (pv-high *p*) *high*)
  (both-reg pv-fb-w-ctrl #x48 (word))
  (both-reg pv-fb-w-linestride #x4C (if (chance 3) (logand (word) #xFFFFFE00) (word)))
  (both-reg pv-fb-w-sof1 #x60 (word))
  (both-reg pv-text-control #xE4 (word))
  (both-reg pv-pal-ram-ctrl #x108 (word))
  (both-reg pv-pt-alpha-ref #x11C (if (chance 4) (logand (word) #xFFFFFF00) (word)))
  (setq *kind* (if (and (= small 1) (chance 6)) 1 0) *param* (word) *tag* (logior (word) 1))
  (setf (aref *pvr-regs* #x08) *param* (aref *pvr-regs* #x23) *tag*)
  (let ((far (and (= small 1) (chance 4))) (cx (below *wide*)) (cy (below *high*)) (flat (chance 4)) (z (a-depth)) (level (below 8)) (upright (below 8)))
    (declare (type u32 cx cy level upright) (type single-float z))
    (dotimes (i 3)
      (both-float pv-vx *ta-tri-x* i (if (or far (= small 1)) (a-place *wide* far) (- (+ (float cx 1.0) (a-place 24 nil)) 12.0)))
      (both-float pv-vy *ta-tri-y* i (if (or far (= small 1)) (a-place *high* far) (- (+ (float cy 1.0) (a-place 24 nil)) 12.0)))
      (both-float pv-vz *ta-tri-z* i (if flat z (a-depth)))
      (both-float pv-vu *ta-tri-u* i (a-coordinate)) (both-float pv-vv *ta-tri-v* i (a-coordinate))
      (let ((c (a-colour)) (o (a-colour))) (declare (type u32 c o)) (setf (aref (pv-vc *p*) i) c (aref *ta-tri-c* i) c (aref (pv-vo *p*) i) o (aref *ta-tri-o* i) o)))
    ;; two on one row or column, or the three in one point
    (when (= level 0) (both-float pv-vy *ta-tri-y* 1 (aref *ta-tri-y* 0)))
    (when (= upright 0) (both-float pv-vx *ta-tri-x* 2 (aref *ta-tri-x* 1)))
    ;; next to nothing, about as small as the least that is drawn, at a pixel's middle
    (when (chance 24)
      (let ((x (+ (float cx 1.0) 0.5)) (y (+ (float cy 1.0) 0.5)))
        (declare (type single-float x y))
        (dotimes (i 3)
          (both-float pv-vx *ta-tri-x* i (if (= i 1) (+ x (/ (float (+ 1 (below 4)) 1.0) 64.0)) x))
          (both-float pv-vy *ta-tri-y* i (if (= i 2) (+ y (/ (float (+ 1 (below 4)) 1.0) 64.0)) y))))))
  (let ((list (case (below 3) (0 0) (1 2) (t 4))) (tex (if (chance 4) 0 1)) (off (below 2)))
    (declare (type u8 list tex off))
    (setf (pv-list *p*) list (aref *ta-tri-list* 0) list (pv-textured *p*) tex (aref *ta-tri-tex* 0) tex (pv-offset *p*) off (aref *ta-tri-off* 0) off))
  (both-word pv-isp *ta-tri-isp* (case (below 8) (0 0) ((1 2 3) (logior (logand (word) #x1FFFFFFF) #xC0000000)) (4 (logior (word) #xE0000000)) (t (word))))
  (both-word pv-tsp *ta-tri-tsp* (if (chance 8) (logior (logand (word) #x03FFFFFF) #x20000000) (word)))
  (let* ((pack (logand (pv-fb-w-ctrl *p*) 7))
         (bytes (if (<= pack 3) 2 (if (= pack 4) 3 4)))
         (units (logand (pv-fb-w-linestride *p*) #x1FF)))
    (declare (type u32 pack bytes units))
    (setq *bytes* bytes *stride* (if (= units 0) (* *wide* bytes) (* 8 units)) *sof* (logand (pv-fb-w-sof1 *p*) #x7FFFFC)))
  (both-word pv-tcw *ta-tri-tcw* (if (chance 8) (logior (logand (word) #xFFE00000) (ash (vram-off-32 *sof*) -3)) (word)))
  nil)

(defmacro do-compared ((i x y) &body body)
  `(let ((,i 0))
     (declare (type u32 ,i))
     (loop for ,y of-type u32 from *top* below *low* do
       (loop for ,x of-type u32 from *left* below *right* do
         ,@body
         (setq ,i (+ ,i 1))))))
(defmacro place (x y) "the 8 bytes of video memory that hold the pixel's first byte" `(+ +vram+ (logand (vram-off-32 (logand (+ *sof* (* ,y *stride*) (* ,x *bytes*)) #x7FFFFF)) #x7FFFF8)))
(defmacro place2 (x y) "the 8 bytes of video memory that hold byte +2 (for 3-byte RGB888 pixels spanning a 4-byte boundary)" `(+ +vram+ (logand (vram-off-32 (logand (+ *sof* (* ,y *stride*) (* ,x *bytes*) 2) #x7FFFFF)) #x7FFFF8)))

(defun lowest-coord (a)
  (declare (type (simple-array single-float (3)) a))
  (max 0 (min 639 (- (the s32 (truncate (min (aref a 0) (min (aref a 1) (aref a 2))))) 2))))

(defun compared-pixels (small)
  "the whole of a small picture, or what lies around the triangle"
  (declare (type u32 small))
  (if (= small 1)
      (setq *left* 0 *top* 0 *right* *wide* *low* *high*)
      (let ((l (lowest-coord *ta-tri-x*)) (tp (lowest-coord *ta-tri-y*)))
        (declare (type s32 l tp))
        (setq *left* (wrap 32 (min l *wide*)) *top* (wrap 32 (min tp *high*)) *right* (min *wide* (+ *left* 40)) *low* (min *high* (+ *top* 40)))))
  nil)

(defun depths-for-it ()
  "the depths there: near the triangle's own, some exactly one of them"
  (do-compared (i x y)
    (let ((z (case (below 4) (0 (aref *ta-tri-z* (below 3))) (1 0.0) (t (a-depth)))) (at (+ (* y *wide*) x)))
      (declare (type single-float z) (type u32 at))
      (setf (aref *pvr-zbuf* at) z (aref (pv-zbuf *p*) (+ (* 640 y) x)) (f32-bits z) (aref *start-z* i) (f32-bits z))
      (setf (aref *start* i) (mem-read 64 (place x y) :le)
            (aref *start2* i) (mem-read 64 (place2 x y) :le))))
  nil)

(defun back ()
  "what the compared pixels were"
  (do-compared (i x y)
    (mem-write 64 (place x y) (aref *start* i) :le)
    (mem-write 64 (place2 x y) (aref *start2* i) :le)
    (setf (aref *pvr-zbuf* (+ (* y *wide*) x)) (bits-f32 (aref *start-z* i)) (aref (pv-zbuf *p*) (+ (* 640 y) x)) (aref *start-z* i)))
  nil)

(defun by-hand ()
  (if (= *kind* 1) (pvr-clear (wrap 16 *wide*) (wrap 16 *high*)) (lists-by-hand))
  (do-compared (i x y)
    (setf (aref *want* i) (mem-read 64 (place x y) :le)
          (aref *want2* i) (mem-read 64 (place2 x y) :le)
          (aref *want-z* i) (f32-bits (aref *pvr-zbuf* (+ (* y *wide*) x)))))
  nil)

(defun lists-by-hand ()
  (let ((fmt (logand (aref *pvr-regs* #x12) 7)))
    (declare (type u32 fmt))
    (macrolet ((lists (&rest numbers)
                 `(progn ,@(loop for l in numbers
                                 collect `(pvr-draw-list ,l *sof* *stride* *bytes* fmt (wrap 16 *wide*) (wrap 16 *high*) (logand (aref *pvr-regs* #x47) #xFF))))))
      (lists 0 4 2)))
  nil)

(defun kept (program n isa)
  "the first N words of PROGRAM without the one left out -> how many"
  (declare (type pv-program program) (type u32 n isa))
  (let ((m 0))
    (declare (type u32 m))
    (dotimes (k n)
      (let ((w (aref program k)))
        (declare (type u64 w))
        (unless (and (= isa *out-isa*) (= (ash w -32) *out-stage*)) (setf (aref program m) w) (setq m (+ m 1)))))
    m))

(defun clear-by-rules ()
  "the clear by its programs, as PV-FILL and PV-BACKGROUND run them, but for the instruction left out"
  (if (= *out-isa* 9)
      (pv-fill *p* (pv-background *p* *param* *tag*))
      (progn
        (let ((n (kept *pv-setup* (pv-background-program *param* *tag*) 0))) (declare (type u32 n)) (pv-run *p* pv-setup-step *pv-setup* n))
        (setf (pv-textured *p*) 0)
        (let ((n (kept *pv-setup* (pv-whole-program *p*) 0))) (declare (type u32 n)) (pv-run *p* pv-setup-step *pv-setup* n))
        (let ((n (kept *pv-pixel* (pv-fill-program *p* (pv-behind *p*)) 2))) (declare (type u32 n)) (pv-pixels *p* 0 n))))
  nil)

(defun by-rules () (if (= *kind* 1) (clear-by-rules) (triangle-by-rules)) nil)

(defun triangle-by-rules ()
  "the triangle by its programs, as PV-TRIANGLE draws it, but for the instruction left out"
  (if (= *out-isa* 9)
      (pv-triangle *p*)
      (let ((n (kept *pv-setup* (pv-setup-program *p*) 0)))
        (declare (type u32 n))
        (pv-run *p* pv-setup-step *pv-setup* n)
        (when (= (pv-some *p*) 1)
          (let ((rows (kept *pv-row* (pv-row-program) 1)) (pixels (kept *pv-pixel* (pv-pixel-program *p*) 2)))
            (declare (type u32 rows pixels))
            (pv-pixels *p* rows pixels)))))
  nil)

(defun pixels-apart (count)
  "how many of the compared pixels came out otherwise. COUNT 1: they are counted among those that both texts drew"
  (declare (type u32 count) (values u32))
  (let ((n 0) (drawn 0))
    (declare (type u32 n drawn))
    (do-compared (i x y)
      (let ((z (aref (pv-zbuf *p*) (+ (* 640 y) x))))
        (declare (type u32 z))
        (unless (and (= (mem-read 64 (place x y) :le) (aref *want* i))
                     (= (mem-read 64 (place2 x y) :le) (aref *want2* i))
                     (= z (aref *want-z* i)))
          (setq n (+ n 1)))
        (unless (and (= (aref *want* i) (aref *start* i))
                     (= (aref *want2* i) (aref *start2* i))
                     (= z (aref *start-z* i)))
          (setq drawn (+ drawn 1)))))
    (when (= count 1) (setq *drawn* (+ *drawn* drawn) *pixels* (+ *pixels* (* (- *right* *left*) (- *low* *top*)))))
    n))

(defun say-state (texel)
  (declare (type boolean texel))
  (cond (texel (say "differs: a texel")) ((= *kind* 1) (say "differs: a clear")) (t (say "differs: a triangle")))
  (say ", picture " *wide* " x " *high*)
  (macrolet ((hex (&rest forms) `(progn ,@(loop for f in forms collect `(progn (host-write-string " ") (host-write-hex (the u32 ,f) 8))))))
    (say ", list " (pv-list *p*) ", textured " (pv-textured *p*) ", isp tsp tcw")
    (hex (pv-isp *p*) (pv-tsp *p*) (pv-tcw *p*))
    (say ", fb") (hex (pv-fb-w-ctrl *p*) (pv-fb-w-linestride *p*) (pv-fb-w-sof1 *p*))
    (say ", others") (hex (pv-text-control *p*) (pv-pal-ram-ctrl *p*) (pv-pt-alpha-ref *p*))
    (host-newline)
    (dotimes (i 3)
      (say "  vertex") (hex (aref (pv-vx *p*) i) (aref (pv-vy *p*) i) (aref (pv-vz *p*) i) (aref (pv-vu *p*) i) (aref (pv-vv *p*) i) (aref (pv-vc *p*) i) (aref (pv-vo *p*) i))
      (host-newline)))
  nil)

(defun expected-mip-texel (tcw level x y)
  "Verbatim before.lisp mip texel, with the two named [KOS-PVRTEX] corrections where src/isa/pvr2 fixes before.lisp:
   (1) 1x1 level (level=0): last of the first four texels, RGB565 for YUV;
   (2) PAL4BPP non-VQ at 2x2 (level=1) and 4x4 (level=2): offsets 0x02 and 0x04 instead of before.lisp's 0x04 and 0x06."
  (declare (type u32 tcw level x y))
  (let* ((vq (ldb (byte 1 30) tcw)) (fmt (ldb (byte 3 27) tcw)) (addr (ash (logand tcw #x1FFFFF) 3)) (dim (ash 1 level)))
    (declare (type u32 vq fmt addr dim))
    (cond
      ((= level 0)
       (let ((fmt1 (if (= fmt 3) 1 fmt)))
         (declare (type u32 fmt1))
         (cond ((= vq 1)
                (let ((code (mem-read 8 (+ +vram+ (logand (+ addr 2048) #x007FFFFF)))))
                  (declare (type u32 code))
                  (pvr2-before::pvr-decode-16 (mem-read 16 (+ +vram+ (logand (+ addr (* code 8) 6) #x007FFFFE)) :le) fmt1)))
               ((= fmt 5) (pvr2-before::pvr-pal-color (+ (ash (ldb (byte 6 21) tcw) 4) (ash (mem-read 8 (+ +vram+ (logand (+ addr 1) #x007FFFFF))) -4))))
               ((= fmt 6) (pvr2-before::pvr-pal-color (+ (ash (ldb (byte 2 25) tcw) 8) (mem-read 8 (+ +vram+ (logand (+ addr 3) #x007FFFFF))))))
               (t (pvr2-before::pvr-decode-16 (mem-read 16 (+ +vram+ (logand (+ addr 6) #x007FFFFE)) :le) fmt1)))))
      ((and (= vq 0) (= fmt 5) (or (= level 1) (= level 2)))
       (let* ((base (+ addr (if (= level 1) #x02 #x04)))
              (ti (pvr2-before::pvr-twiddle-idx x y dim dim))
              (b (mem-read 8 (+ +vram+ (logand (+ base (ash ti -1)) #x007FFFFF))))
              (nib (if (= (logand ti 1) 0) (logand b #xF) (ash b -4))))
         (declare (type u32 base ti) (type u8 b nib))
         (pvr2-before::pvr-pal-color (+ (ash (ldb (byte 6 21) tcw) 4) nib))))
      (t (pvr-texel-mip-xy tcw dim x y)))))

(defun one-texel ()
  "the texel in a random place of the state's texture"
  (let* ((tsp (pv-tsp *p*)) (tcw (pv-tcw *p*)) (tw (ash 8 (ldb (byte 3 3) tsp))) (th (ash 8 (ldb (byte 3 0) tsp))) (x (below tw)) (y (below th)))
    (declare (type u32 tsp tcw tw th x y))
    (setq *texels* (+ *texels* 1))
    (unless (= (pvr-texel-xy tsp tcw tw th x y) (pv-texel *p* x y))
      (setq *apart* (+ *apart* 1))
      (when (<= *apart* 4) (say-state t) (say "  at " x " " y) (host-newline))))
  (let* ((level (below 11)) (dim (ash 1 level)) (x (below dim)) (y (below dim)) (tcw (pv-tcw *p*)))
    (declare (type u32 level dim x y tcw))
    (setq *texels* (+ *texels* 1))
    (unless (= (expected-mip-texel tcw level x y) (pv-level-texel *p* level x y))
      (setq *apart* (+ *apart* 1))
      (when (<= *apart* 4) (say-state t) (say "  of level " level " at " x " " y) (host-newline)))
    (setf (pv-tcw *p*) tcw))
  nil)

(defun one-state (small)
  (declare (type u32 small))
  (random-state small)
  (compared-pixels small)
  (depths-for-it)
  (one-texel)
  (by-hand)
  (back)
  (by-rules)
  (let ((n (pixels-apart 1)))
    (declare (type u32 n))
    (when (> n 0) (setq *apart* (+ *apart* n)) (when (<= *apart* 4) (say-state nil))))
  (back)
  nil)

(defun beside ()
  "the 8 bytes of video memory that are not what they were at the start"
  (declare (values u32))
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (i 1048576) (unless (= (mem-read 64 (+ +vram+ (* 8 i)) :le) (scramble i)) (setq n (+ n 1))))
    n))

;;; the instructions, each left out in turn
(defmacro define-left-out (name &rest isas)
  "(NAME) leaves each instruction of ISAS out of small states until one comes out otherwise -> how many never did, and says which"
  (let ((all (loop for isa in isas for number from 0
                   append (loop for insn in (isa-insn-list isa) collect (list number (ash (insn-match insn) -32) (string-downcase (symbol-name (insn-name insn))))))))
    `(defun ,name ()
       (declare (values u32))
       (let ((missed 0))
         (declare (type u32 missed))
         ,@(loop for (isa stage what) in all
                 collect `(unless (left-out-seen ,isa ,stage) (say "  not seen without it: " ,what) (host-newline) (setq missed (+ missed 1))))
         (say ,(length all) " instructions left out, " missed " not missed")
         (host-newline)
         missed))))

(defun has-stage (isa stage)
  "is that instruction in the state's programs?"
  (declare (type u32 isa stage))
  (let ((has nil))
    (macrolet ((look (program n) `(dotimes (k ,n) (when (= stage (ash (aref ,program k) -32)) (setq has t)))))
      (cond ((= *kind* 0) (case isa (0 (look *pv-setup* (pv-setup-program *p*))) (1 (look *pv-row* (pv-row-program))) (t (look *pv-pixel* (pv-pixel-program *p*)))))
            ((= isa 0) (look *pv-setup* (pv-background-program *param* *tag*)) (look *pv-setup* (pv-whole-program *p*)))
            ((= isa 2) (look *pv-pixel* (pv-fill-program *p* 0)))))
    has))

(defun left-out-seen (isa stage)
  (declare (type u32 isa stage))
  (let ((seen nil))
    (loop repeat 600 until seen do
      (random-state 1)
      (setq *out-isa* 9)
      (when (has-stage isa stage)
        (compared-pixels 1) (depths-for-it) (by-hand) (back)
        (setq *out-isa* isa *out-stage* stage)
        (by-rules)
        (setq *out-isa* 9 seen (> (pixels-apart 0) 0))
        (back)))
    seen))
(define-left-out leave-out pv-setup pv-row pv-pixel)

(define-entry main "main" ()
  (dotimes (i 1048576) (mem-write 64 (+ +vram+ (* 8 i)) (scramble i) :le))
  (dotimes (i 1024) (let ((v (word))) (declare (type u32 v)) (setf (aref (pv-pal *p*) i) v (aref *pvr-pal* i) v)))
  (dotimes (k +states+) (one-state (if (chance 2) 1 0)))
  (say +states+ " triangles and clears, " *pixels* " pixels compared, " *drawn* " of them changed; " *texels* " texels; differ " *apart*)
  (host-newline)
  (let ((stray (beside)))
    (declare (type u32 stray))
    (say "8 bytes of video memory beside the pictures that changed: " stray)
    (host-newline)
    (let ((missed (leave-out)))
      (declare (type u32 missed))
      (if (= (+ *apart* stray missed) 0) 0 1))))
#-ctil (main)
