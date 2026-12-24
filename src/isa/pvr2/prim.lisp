;;;; prim.lisp - a triangle of the PowerVR2 as instructions: what is worked out once for it, and once for each of its rows; and its drawing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Which pixels a triangle covers and what they are given is said in three programs, one for each rate, each an ISA of its
;;;; own on one state (PV, state.lisp):
;;;;
;;;;   PV-SETUP   once a triangle: its area, its box, its edges, U / W and V / W; its texture's size and place; the frame buffer
;;;;   PV-ROW     once a row Y: the edges' share of it, and the pixels that are tried there (FIRST to PAST)
;;;;   PV-PIXEL   once a pixel (pixel.lisp)
;;;;
;;;; What a slower rate writes, a faster one reads, by the registers' names. SET-UP and ROW run on the processor; a graph is
;;;; made of PV-PIXEL alone. A word is a stage's number above what rules it (DEFINE-PV-WORDS).
;;;;
;;;; A pixel is covered where none of the three weights at its middle is below 0. Along a row the first two weights only
;;;; rise or only fall, since each step of theirs is a rounded product or sum of one number that does and one that is the
;;;; same all along the row. So each cuts the row once, and ROW finds where by halving. The third is 1 less the sum of both, whose
;;;; roundings follow no such rule: the pixel itself looks at it (WEIGH).

(in-package :isa.pvr2)

;;; ---- once a triangle -------------------------------------------------------------------------------------

(defmacro side (file to from) "how much farther vertex TO is than FROM" `(f- (reg ,file ,to) (reg ,file ,from)))

(defpv pv-setup area 0 none "twice its area, and one over that; none is drawn whose area is next to nothing, or beyond 10^12"
  (let* ((a (f- (f* (side vx 1 0) (side vy 2 0)) (f* (side vy 1 0) (side vx 2 0)))) (size (fabs :f32 a)))
    (declare (type u32 a size))
    (set-registers (some (if (and (f< (fnumber 0.001) size) (f< size (fnumber 1.0e12))) 1 0)) (inv (f/ (fnumber 1.0) a)))))

(defmacro least (file) `(let* ((a (reg ,file 0)) (b (reg ,file 1)) (c (reg ,file 2)) (m (if (f< c b) c b))) (declare (type u32 a b c m)) (if (f< m a) m a)))
(defmacro most (file) `(let* ((a (reg ,file 0)) (b (reg ,file 1)) (c (reg ,file 2)) (m (if (f< b c) c b))) (declare (type u32 a b c m)) (if (f< a m) m a)))
(defpv pv-setup box 1 none "the columns and rows that it may cover, held to the picture"
  (let ((c (- (reg wide) 1)) (r (- (reg high) 1)))
    (declare (type (signed-byte 32) c r))
    (set-registers (x0 (fcut (least vx) 0 c)) (x1 (+ 1 (fcut (f+ (most vx) (fnumber 0.999)) 0 c)))
                   (y0 (fcut (least vy) 0 r)) (y1 (+ 1 (fcut (f+ (most vy) (fnumber 0.999)) 0 r))))))

(defpv pv-setup (edge k 2) 2 none "the edge that vertex K is weighed against: from vertex K + 1 to the next"
  (set-registers ((ex k) (side vx (mod (+ k 2) 3) (+ k 1))) ((ey k) (side vy (mod (+ k 2) 3) (+ k 1)))))

(defpv pv-setup over-w 4 none "what is linear on the picture: U / W and V / W"
  (set-registers ((uz i 3) (f* (reg vu i) (reg vz i))) ((vvz i 3) (f* (reg vv i) (reg vz i)))))

(defpv pv-setup size 5 tsp "a texture has 8 to 1024 texels each way"
  (set-registers (lu (+ usize 3)) (lv (+ vsize 3)) (pitch (ash 8 usize))))
(defpv pv-setup strided 6 text-control "one that lies row by row may have longer rows than it shows"
  (set-registers (pitch (max (reg pitch) (* 32 units)))))

;;; A texture with its smaller levels has them before the largest, each after the one below it: a level of N x N texels
;;; begins after (N x N - 1) / 3 others, whose number in binary is 1 at every other bit, and room for 3 texels. With VQ a texel
;;; is a cell of four, the smallest level is one too, and there is room for none.
(defmacro texels-before (l) "the texels before the level of 2^L x 2^L" `(logand (- (ash 1 (* 2 ,l)) 1) #x55555))
(defpv pv-setup level 7 tcw "where the texture's largest level begins"
  (set-registers (base (+ (* 8 addr)
                          (if (= vq 1) 2048 0)
                          (cond ((= mip 0) 0)
                                ((= vq 1) (+ 1 (texels-before (- (reg lu) 1))))
                                ((= format 5) (ash (+ 3 (texels-before (reg lu))) -1))
                                ((= format 6) (+ 3 (texels-before (reg lu))))
                                (t (* 2 (+ 3 (texels-before (reg lu))))))))))

(defpv pv-setup begin-at 8 fb-w-sof1 "the frame buffer" (set-registers (sof (* 4 word))))
(defpv pv-setup row-bytes 9 fb-w-linestride "its rows" (set-registers (stride (* 8 units))))
(defpv pv-setup row-full 10 fb-w-ctrl "where that register is 0, a row after the other" (set-registers (stride (* (reg wide) (if (of-16) 2 4)))))

;;; ---- once a row -------------------------------------------------------------------------------------------

(defpv pv-row (share k 2) 0 none "the row's part of vertex K's weight; and all the columns, before BOUND"
  (set-registers ((ry k) (f* (reg ex k) (f- (centre (reg y)) (reg vy (+ k 1))))) (first (reg x0)) (past (reg x1))))

(defpv pv-row (bound k 2) 2 none "the columns where that weight is not below 0: all, none, those on to one, or those from one on"
  (let ((low (reg first)) (high (reg past)))
    (declare (type (unsigned-byte 32) low high))
    (when (< low high)
      (setq high (- high 1))
      (let ((at-low (fle :f32 0 (edge-weight k low))) (at-high (fle :f32 0 (edge-weight k high))))
        (declare (type u32 at-low at-high))
        (cond ((= (+ at-low at-high) 2) nil)
              ((= (+ at-low at-high) 0) (set-reg past (reg first)))
              (t (loop while (> (- high low) 1) do
                   (let ((mid (ash (+ low high) -1)))
                     (declare (type (unsigned-byte 32) mid))
                     (if (= (fle :f32 0 (edge-weight k mid)) at-low) (setq low mid) (setq high mid))))
                 (if (= at-low 1) (set-reg past (wrap 10 high)) (set-reg first (wrap 10 high)))))))
    nil))

(defun pv-setup-unassigned (p stage value) (declare (type pv p) (type u8 stage) (type u32 value)) (pv-pixel-unassigned p stage value))
(define-executor pv-setup-step pv-setup :illegal pv-setup-unassigned :parts ((stage 8) (value 32)))
(define-executor pv-row-step pv-row :illegal pv-setup-unassigned :parts ((stage 8) (value 32)))

;;; ---- a triangle's programs ----------------------------------------------------------------------------------

(deftype pv-program () '(simple-array (unsigned-byte 64) (24)))
(declaim (type pv-program *pv-setup* *pv-row* *pv-pixel*))
(defvar *pv-setup* (make-array 24 :element-type '(unsigned-byte 64) :initial-element 0) "the words of a set-up; 24 is more than any program has")
(defvar *pv-row* (make-array 24 :element-type '(unsigned-byte 64) :initial-element 0) "a row's")
(defvar *pv-pixel* (make-array 24 :element-type '(unsigned-byte 64) :initial-element 0) "a pixel's")

(defmacro pv-stage-word (isa name word) "the instruction NAME of ISA with WORD below it" `(logior ,(insn-match (find-insn isa name)) (the u32 ,word)))
(defmacro with-program ((isa program) &body body)
  "how many words BODY put into PROGRAM: it calls (stage name word)"
  `(let ((n 0))
     (declare (type u32 n))
     (macrolet ((stage (name word) `(setf (aref ,',program n) (pv-stage-word ,',isa ,name ,word) n (+ n 1)))) ,@body)
     n))

(defun pv-setup-program (p)
  "the set-up of the triangle that P holds"
  (declare (type pv p))
  (with-program (pv-setup *pv-setup*)
    (stage area 0) (stage box 0) (stage edge0 0) (stage edge1 0)
    (when (= (pv-textured p) 1)
      (stage over-w 0) (stage size (pv-tsp p))
      (when (= (ldb (byte 2 25) (pv-tcw p)) 3) (stage strided (pv-text-control p)))
      (stage level (pv-tcw p)))
    (stage begin-at (pv-fb-w-sof1 p))
    (if (= (ldb (byte 9 0) (pv-fb-w-linestride p)) 0) (stage row-full (pv-fb-w-ctrl p)) (stage row-bytes (pv-fb-w-linestride p)))))

(defun pv-row-program ()
  "a row's, the same for all"
  (with-program (pv-row *pv-row*) (stage share0 0) (stage share1 0) (stage bound0 0) (stage bound1 0)))

(defmacro stage-texel (p)
  "the stages from the texel's column and row to its colour"
  `(let* ((tcw (pv-tcw ,p)) (format (ldb (byte 3 27) tcw)) (vq (logbitp 30 tcw)))
     (declare (type u32 tcw format))
     (cond (vq (stage in-cells 0) (stage cell tcw))
           ((or (= format 5) (= format 6)) (stage in-turns 0))
           ((logbitp 26 tcw) (stage in-rows 0) (stage spot 0))
           (t (stage in-turns 0) (stage spot 0)))
     (cond ((= format 3) (stage yuv tcw))
           ((and (= format 5) (not vq)) (stage fetch4 tcw) (stage entry (pv-pal-ram-ctrl ,p)))
           ((and (= format 6) (not vq)) (stage fetch8 tcw) (stage entry (pv-pal-ram-ctrl ,p)))
           (t (stage fetch 0) (stage colour tcw)))))

(defun pv-pixel-program (p)
  "a pixel's: a rule that changes nothing has no instruction in it. The list a triangle is in says what it is: 2 is translucent and
   blended, 4 punch-through, any other opaque"
  (declare (type pv p))
  (let ((isp (pv-isp p)) (tsp (pv-tsp p)) (blended nil))
    (declare (type u32 isp tsp))
    (setq blended (and (= (pv-list p) 2) (/= (ldb (byte 6 26) tsp) #b001000)))
    (with-program (pv-pixel *pv-pixel*)
      (stage weigh 0) (stage depth 0)
      (stage ztest (if (= isp 0) #xC0000000 isp))           ; no word at all: greater or equal
      (stage shade 0)
      (when (= (pv-textured p) 1)
        (stage project 0) (stage wrap tsp)
        (stage-texel p)
        (stage function tsp)
        (when (= (pv-offset p) 1) (stage offset 0)))
      (when (= (pv-list p) 4) (stage punch (pv-pt-alpha-ref p)))
      (stage aim (pv-fb-w-ctrl p))
      (when blended (stage load (pv-fb-w-ctrl p)) (stage blend tsp))
      (when (/= (pv-list p) 2) (stage zstore isp))
      (stage store (pv-fb-w-ctrl p)))))

;;; ---- and its drawing -----------------------------------------------------------------------------------------

(defmacro pv-run (p step program n)
  "the first N words of PROGRAM through the executor STEP"
  `(dotimes (k ,n) (,step ,p (wrap 8 (ash (aref ,program k) -32)) (wrap 32 (aref ,program k)))))

(defmacro do-pv-rows ((p rows y) &body body)
  "BODY for each row Y of the triangle that was set up, whose pixels are FIRST to PAST"
  `(loop for ,y of-type u32 from (pv-y0 ,p) below (pv-y1 ,p) do
     (setf (pv-y ,p) ,y)
     (pv-run ,p pv-row-step *pv-row* ,rows)
     ,@body))

(defun pv-one-by-one (p rows n)
  "the triangle that was set up a pixel at a time, by ROWS words a row and N a pixel"
  (declare (type pv p) (type u32 rows n))
  (do-pv-rows (p rows y)
    (loop for x of-type u32 from (pv-first p) below (pv-past p) do
      (setf (pv-x p) x)
      (dotimes (k n)
        (pv-pixel-step p (wrap 8 (ash (aref *pv-pixel* k) -32)) (wrap 32 (aref *pv-pixel* k)))
        ;; WEIGH and ZTEST are among the first: most of what they throw away needs no more
        (when (and (<= k 2) (= (pv-keep p) 0)) (return)))))
  nil)

;;; a build that has the loops defines it again (line.lisp)
(declaim (notinline pv-pixels))
(defun pv-pixels (p rows n)
  "the pixels of the triangle that was set up"
  (declare (type pv p) (type u32 rows n))
  (pv-one-by-one p rows n)
  nil)

(defun pv-triangle (p)
  "the triangle that P holds is drawn"
  (declare (type pv p))
  (let ((n (pv-setup-program p))) (pv-run p pv-setup-step *pv-setup* n))
  (when (= (pv-some p) 1)
    (let ((rows (pv-row-program))) (pv-pixels p rows (pv-pixel-program p))))
  nil)

(defun pv-texel (p column row)
  "the texel in COLUMN and ROW of the texture that P holds, A R G B from the top"
  (declare (type pv p) (type u32 column row))
  (let ((n (with-program (pv-setup *pv-setup*)
             (stage size (pv-tsp p))
             (when (= (ldb (byte 2 25) (pv-tcw p)) 3) (stage strided (pv-text-control p)))
             (stage level (pv-tcw p)))))
    (pv-run p pv-setup-step *pv-setup* n))
  (setf (pv-tu p) column (pv-tv p) row)
  (let ((n (with-program (pv-pixel *pv-pixel*) (stage-texel p))))
    (pv-run p pv-pixel-step *pv-pixel* n))
  (logior (ash (aref (pv-te p) 3) 24) (ash (aref (pv-te p) 0) 16) (ash (aref (pv-te p) 1) 8) (aref (pv-te p) 2)))
