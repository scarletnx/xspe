;;;; sxfrag.lisp - a pixel's graph (sxgrv.lisp) as the fragment program of a host that has floats alone.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A compute shader's work item reads words of a buffer and stores a word. Here it is a fragment of a rectangle, what it
;;;; reads are texels and what it stores is its colour. Nothing says so by hand: the graph is the one that the machine's
;;;; rules made (pixelpicture.lisp), and with *SX-FRAGMENT* 1 the forms of sxgrv.lisp noted its leaves:
;;;;
;;;;   the work item's id       the floor of texture coordinate 0, which goes from 0 to the draw's size over the rectangle
;;;;   a word of the block      a constant of the program, written into it for each draw. All that depends on such words alone
;;;;                            is worked out by the processor and is one constant (SXF-CONSTANT)
;;;;   an element of the chunk  a texel. The upload chunk is one texture in rows, seen in three ways: a texel for a word of 32
;;;;                            bits, of 16 or of 8, whose channels are its bytes
;;;;
;;;;   a pixel apart            a texel of a picture that the same card drew before, at the pixel's own place (PIXEL-APART)
;;;;
;;;; Each whole number is held in a float that is it exactly (src/core/grvwhole.lisp), from the greatest that each leaf
;;;; is: the width that the machine's own description gives (DEFREGS), through pixelpicture.lisp. Nothing is rounded: a
;;;; number that no float holds refuses the program, by its reason (SXF-SAY-WHY); a word of more bits than that is there in
;;;; parts, a texel's bytes or a constant's halves, for the fields that are read of it (GRV-WHOLE-PARTS).
;;;;
;;;;   (sxf-fragment)          the graph noted since SX-BEGIN as a fragment program's, its colour output 0 -> 1, or 0
;;;;   (sxf-constant k read)   constant K of that program (cbank K of bank 1) as a number, READ a word of the block
;;;;
;;;; What the host is, it says before: *SXF-ROW-BYTES*, *SXF-ROWS* the chunk's texture, *SXF-CHANNEL* where a texel's bytes are.

(in-package :present)

(defconstant +sxf-constants+ 256 "the constants of one program: as many as a draw's block has words")
(defconstant +sxf-none+ #xFFFFFFFF "no node")
(defconstant +sxf-code+ 4096 "the words that say how they are worked out")
(defconstant +sxf-limit+ 16777216 "the whole numbers of a float of 32 bits, each exactly")

(defconstant +sxf-r-pixels+ 1 "it writes no pixel, or more than one")
(defconstant +sxf-r-memory+ 2 "it writes memory that stays on the card")
(defconstant +sxf-r-moved+ 3 "the pixel that it writes is not its own, moved by the same for all")
(defconstant +sxf-r-number+ 4 "a number that no float is: *SXF-WHY-KIND*, *SXF-WHY-VALUE* why (GRV-WHOLE-R-*)")
(defconstant +sxf-r-constants+ 5 "it has more constants than there is room for")
(defconstant +sxf-r-full+ 6 "the graph is full")
(defconstant +sxf-r-leaves+ 7 "it reads more words and texels than there is room for")
(defconstant +sxf-r-deep+ 8 "a constant of it has more numbers waiting for each other than SXF-CONSTANT keeps")
(defconstant +sxf-stack+ 16 "those that it keeps")

(declaim (type u32 *sxf-apart-w* *sxf-apart-h* *sxf-aparts*))
(defparameter *sxf-apart-w* 0 "the picture apart as a texture, unit 3: its width and its height, powers of two")
(defparameter *sxf-apart-h* 0)
(defparameter *sxf-aparts* 0 "the texels of it that the last program reads")
(declaim (type u32 *sxf-why* *sxf-why-kind* *sxf-why-value* *sxf-row-bytes* *sxf-rows* *sxf-nconstants* *sxf-ncode* *sxf-samples*)
         (type (simple-array u32 (12)) *sxf-channel*) (type (simple-array u32 (4)) *sxf-byte*)
         (type (simple-array u32 (257)) *sxf-code-at*) (type (simple-array u32 (4096)) *sxf-code*))
(defparameter *sxf-row-bytes* 4096 "the bytes of a row of the chunk's texture, a power of two")
(defparameter *sxf-rows* 1024 "its rows, a power of two")
(defvar *sxf-channel* (make-array 12 :element-type 'u32 :initial-contents '(0 1 2 3 0 1 0 0 0 0 0 0))
  "the channel (0 to 3: R G B A) of each byte of a texel, the lowest first: four of a 32-bit one, of a 16-bit one, of an 8-bit one")
(defparameter *sxf-why* 0)
(defparameter *sxf-why-kind* 0)
(defparameter *sxf-why-value* 0)
(defparameter *sxf-nconstants* 0)
(defparameter *sxf-ncode* 0)
(defparameter *sxf-samples* 0 "the texels that the last program reads")
(defvar *sxf-byte* (make-array 4 :element-type 'u32 :initial-element 0) "the bytes of the texel read last, as numbers")
(defvar *sxf-code-at* (make-array 257 :element-type 'u32 :initial-element 0) "where each constant's words begin, and after the last where they end")
(defvar *sxf-code* (make-array 4096 :element-type 'u32 :initial-element 0)
  "how each constant is worked out, a stack: 0 V the number V, 1 K the block's word K, 2 and more a word on the two on top")
(core::define-grv-tables u32 0
  (*sxf-live* :nodes "1: the pixel's colour or its place needs it")
  (*sxf-even* :nodes "1: it is the same for all of a draw's pixels, 2: not, 3: it is, and its constant is made")
  (*sxf-leaf-of* :nodes "the number of the leaf that it is, + 1"))

(defun sxf-refuse (why kind value)
  (declare (type u32 why kind value))
  (when (= *sxf-why* 0) (setq *sxf-why* why *sxf-why-kind* kind *sxf-why-value* value))
  0)

(defun sxf-f (x) (declare (type single-float x)) (sxg-node "const" :imm (f32-bits x)))
(defun sxf-arg (x i) (declare (type u32 x i)) (the u32 (isel::grv-arg-of x i)))

;;; ---- what is the same for a whole draw

(defmacro sxf-even-kinds (k &rest clauses)
  "the kinds whose words the processor works out, each with its number on the stack: (NUMBER A B) of CLAUSES sees them"
  (destructuring-bind ((number) body) clauses
    `(cond ,@(loop for name in '("add" "sub" "mul" "and" "or" "xor" "shl" "shr" "asr") for n from 2
                   collect `((= ,k (isel::grv-kind ,name)) (let ((,number ,n)) ,body)))
           (t 0))))

(defun sxf-even-p (x)
  "is X the same for all of a draw's pixels? The words it is made of are SXF-EVEN-KINDS's"
  (declare (type u32 x))
  (when (= (aref *sxf-even* x) 0)
    (let ((leaf (aref *sxf-leaf-of* x)) (k (aref isel::*grv-kind* x)))
      (declare (type u32 leaf k))
      (setf (aref *sxf-even* x)
            (if (cond ((/= leaf 0) (= (aref *sxf-what* (- leaf 1)) +sxf-word+))
                      ((= k (isel::grv-kind "const")) t)
                      (t (and (/= 0 (the u32 (sxf-even-kinds k (n) n))) (sxf-even-p (sxf-arg x 0)) (sxf-even-p (sxf-arg x 1)))))
                1 2))))
  (/= (logand (aref *sxf-even* x) 1) 0))

(defun sxf-put (a b)
  (declare (type u32 a b))
  (if (> (+ *sxf-ncode* 2) +sxf-code+)
      (sxf-refuse +sxf-r-constants+ 0 *sxf-ncode*)
      (setf (aref *sxf-code* *sxf-ncode*) a (aref *sxf-code* (+ *sxf-ncode* 1)) b *sxf-ncode* (+ *sxf-ncode* 2)))
  nil)

(defun sxf-put-even (x)
  "how X is worked out, after what is there"
  (declare (type u32 x))
  (let ((leaf (aref *sxf-leaf-of* x)) (k (aref isel::*grv-kind* x)))
    (declare (type u32 leaf k))
    (cond ((/= leaf 0) (sxf-put 1 (aref *sxf-of* (- leaf 1))))
          ((= k (isel::grv-kind "const")) (sxf-put 0 (wrap 32 (isel::grv-imm-of x))))
          (t (sxf-put-even (sxf-arg x 0)) (sxf-put-even (sxf-arg x 1)) (sxf-put (sxf-even-kinds k (n) n) 0))))
  nil)

(defun sxf-constant-end ()
  "what was put since the last constant is one more -> its number"
  (if (= *sxf-nconstants* +sxf-constants+)
      (sxf-refuse +sxf-r-constants+ 0 *sxf-nconstants*)
      (let ((n *sxf-nconstants*) (deep 0))
        (declare (type u32 n deep))
        (loop for i of-type u32 from (aref *sxf-code-at* n) below *sxf-ncode* by 2 do
          (setq deep (if (< (aref *sxf-code* i) 2) (+ deep 1) (- deep 1)))
          (when (> deep +sxf-stack+) (sxf-refuse +sxf-r-deep+ 0 deep)))
        (setq *sxf-nconstants* (+ n 1))
        (setf (aref *sxf-code-at* (+ n 1)) *sxf-ncode*)
        n)))

(defun sxf-put-moved (x place)
  "how far X is from component PLACE of the work item's id, put as a constant's words -> 1, or 0 when it is not that id moved"
  (declare (type u32 x place))
  (let ((leaf (aref *sxf-leaf-of* x)))
    (declare (type u32 leaf))
    (cond ((/= leaf 0)
           (if (and (= (aref *sxf-what* (- leaf 1)) +sxf-place+) (= (aref *sxf-of* (- leaf 1)) place)) (progn (sxf-put 0 0) 1) 0))
          ((/= (aref isel::*grv-kind* x) (isel::grv-kind "add")) 0)
          (t (let* ((a (sxf-arg x 0)) (b (sxf-arg x 1)) (even (cond ((sxf-even-p b) b) ((sxf-even-p a) a) (t isel::+grv-none+))))
               (declare (type u32 a b even))
               (if (or (= even isel::+grv-none+) (= (sxf-put-moved (if (= even b) a b) place) 0)) 0
                   (progn (sxf-put-even even) (sxf-put 2 0) 1)))))))

(defvar *sxf-stack* (make-array #.+sxf-stack+ :element-type 'u32 :initial-element 0))
(declaim (type (simple-array u32 (#.+sxf-stack+)) *sxf-stack*))
(defmacro sxf-constant (code from to read)
  "the number that the words FROM to TO of CODE work out, (READ k) the block's word K"
  `(let ((i ,from) (top 0))
     (declare (type u32 i top))
     (loop while (< i ,to) do
       (let ((op (aref ,code i)) (v (aref ,code (+ i 1))))
         (declare (type u32 op v))
         (if (< op 2)
             (setf (aref *sxf-stack* (logand top ,(1- +sxf-stack+))) (if (= op 0) v (,read v)) top (+ top 1))
             (let ((a (aref *sxf-stack* (logand (- top 2) ,(1- +sxf-stack+)))) (b (aref *sxf-stack* (logand (- top 1) ,(1- +sxf-stack+)))))
               (declare (type u32 a b))
               (setq top (- top 1))
               (setf (aref *sxf-stack* (logand (- top 1) ,(1- +sxf-stack+)))
                     (case op
                       (2 (wrap 32 (+ a b))) (3 (wrap 32 (- a b))) (4 (wrap 32 (* a b))) (5 (logand a b)) (6 (logior a b)) (7 (logxor a b))
                       (8 (if (< b 32) (wrap 32 (ash a b)) 0)) (9 (if (< b 32) (ash a (- b)) 0))
                       (t (wrap 32 (ash (sext 32 a) (- (min b 31))))))))))
       (setq i (+ i 2)))
     (aref *sxf-stack* 0)))

;;; ---- the leaves in floats

(defun sxf-texel-bytes (unit view column row)
  "the texel of the texture UNIT at COLUMN and ROW, from 0 to 1 each, an element of 32 >> VIEW bits: its bytes into *SXF-BYTE*"
  (declare (type u32 unit view column row))
  (let ((texel 0))
    (declare (type u32 texel))
    (isel::grv-stage 0 column) (isel::grv-stage 1 row) (isel::grv-stage 2 (sxf-f 0.0)) (isel::grv-stage 3 (sxf-f 1.0))
    (setq texel (isel::grv-sample unit (gfx-code shade-dim dim-2d) (gfx-code shade-lod implicit) 0 4))
    (incf *sxf-samples*)
    ;; a byte is a texel's number over 255
    (dotimes (b (ash 4 (- view)))
      (setf (aref *sxf-byte* b)
            (sxg-node "ffloor" (sxg-node "fadd" (sxg-node "fmul" (isel::grv-out texel (aref *sxf-channel* (+ (* 4 view) b)) isel::+grv-u32+) (sxf-f 255.0))
                                         (sxf-f 0.5)))))
    nil))

(defun sxf-texel (view at less)
  "the texel of the chunk's texture seen in the way VIEW (elements of 32 >> VIEW bits) that is element AT, a float's number,
   less LESS: its bytes into *SXF-BYTE*"
  (declare (type u32 view at less))
  (let* ((wide (ash *sxf-row-bytes* (- view 2)))
         ;; the middle of the texel in rows, which 23 bits and the half are: exact, as are its fraction and its floor
         (where (sxg-node "fmul" (sxg-node "fadd" at (sxf-f (- 0.5 (float less 1.0)))) (sxf-f (/ 1.0 (float wide 1.0)))))
         (column (sxg-node "ffract" where))
         (row (sxg-node "fmul" (sxg-node "fadd" (sxg-node "fsub" where column) (sxf-f 0.5)) (sxf-f (/ 1.0 (float *sxf-rows* 1.0))))))
    (declare (type u32 wide where column row))
    (sxf-texel-bytes view view column row)))

(defun sxf-bytes (from count)
  "the number of COUNT bytes of the texel from the byte FROM on, three at most"
  (declare (type u32 from count))
  (let ((sum (aref *sxf-byte* from)))
    (declare (type u32 sum))
    (loop for b of-type u32 from 1 below count do
      (setq sum (sxg-node "fadd" sum (sxg-node "fmul" (aref *sxf-byte* (logand (+ from b) 3)) (sxf-f (float (ash 1 (* 8 b)) 1.0))))))
    sum))

(defun sxf-given (x number low high)
  "X is NUMBER, a float: for GRV-WHOLE and for whoever has asked for its bounds"
  (declare (type u32 x number) (type s32 low high))
  (isel::grv-whole-given x number low high)
  nil)

(defun sxf-element-given (leaf view)
  "the node of the element LEAF, and the input that it masks, are the texel's bytes, and where a float holds it their number"
  (declare (type u32 leaf view))
  (let* ((wide (integer-length (aref *sxf-top* leaf))) (count (ash (+ wide 7) -3)) (all (- (ash 1 (min 24 (* 8 count))) 1)) (y +sxf-none+))
    (declare (type u32 wide count all y))
    (when (and (>= wide 1) (<= wide 24))
      (setq y (sxf-bytes 0 count))
      (unless (= wide (* 8 count)) (setq y (core::gw-bits y 0 (the s64 all) 0 (wrap 32 (- (ash 1 wide) 1)) 33))))
    (dotimes (k 2)
      (let ((x (if (= k 0) (aref *sxf-node* leaf) (aref *sxf-raw* leaf))))
        (declare (type u32 x))
        (when (or (= k 0) (/= x (aref *sxf-node* leaf)))
          (isel::grv-whole-parts x (min wide (ash 32 (- view))) 8 (aref *sxf-byte* 0) (aref *sxf-byte* 1) (aref *sxf-byte* 2) (aref *sxf-byte* 3))
          (when (/= y +sxf-none+) (sxf-given x y 0 (the s32 (- (ash 1 wide) 1))))))))
  nil)

(defun sxf-number (x)
  "the float that is the number X, or 0 with *SXF-WHY*"
  (declare (type u32 x))
  (let ((y (isel::grv-whole-number x)))
    (declare (type u32 y))
    (when (/= isel::*grv-whole-why* 0) (sxf-refuse +sxf-r-number+ isel::*grv-whole-why-kind* isel::*grv-whole-why*))
    y))

(defun sxf-element (i)
  "the number of the element that the leaf I is, a float: with the half of a texel it still has to be exact. The bound of a sum
   can say more than the chunk has; the element is in the chunk"
  (declare (type u32 i))
  (let* ((at (aref *sxf-at* i)) (y (sxf-number at)))
    (declare (type u32 at y))
    (when (and (= *sxf-why* 0) (>= (min core::*gw-h* (the s64 (- (ash *sx-chunk-words* (aref *sxf-of* i)) 1))) (ash +sxf-limit+ -1))) (sxf-refuse +sxf-r-number+ (aref isel::*grv-kind* at) core::+grv-whole-r-range+))
    y))

(defun sxf-mark (n)
  "the nodes below N that the pixel needs. A node's operands come before it"
  (declare (type u32 n))
  (dotimes (x n) (setf (aref *sxf-live* x) 0 (aref *sxf-even* x) 0 (aref *sxf-leaf-of* x) 0))
  (dotimes (i *sxf-n*) (setf (aref *sxf-leaf-of* (aref *sxf-raw* i)) (+ i 1) (aref *sxf-leaf-of* (aref *sxf-node* i)) (+ i 1)))
  (dotimes (i 3) (setf (aref *sxf-live* (aref *sxf-pixel* (+ i 2))) 1))
  (unless (= *sxf-where* +sxf-none+) (setf (aref *sxf-live* *sxf-where*) 1))
  (loop for x of-type s32 from (- (the s32 n) 1) downto 0 do
    (when (= (aref *sxf-live* x) 1)
      (let ((leaf (aref *sxf-leaf-of* x)))
        (declare (type u32 leaf))
        (cond ((= leaf 0) (dotimes (a (aref isel::*grv-nargs* x)) (setf (aref *sxf-live* (sxf-arg x a)) 1)))
              ((= (aref *sxf-what* (- leaf 1)) +sxf-element+) (setf (aref *sxf-live* (aref *sxf-at* (- leaf 1))) 1))
              ((= (aref *sxf-what* (- leaf 1)) +sxf-apart+)
               (setf (aref *sxf-live* (aref *sxf-at* (- leaf 1))) 1 (aref *sxf-live* (aref *sxf-less* (- leaf 1))) 1))))))
  nil)

(defun sxf-constants (n)
  "each live node below N that is the same for a draw and that another one, which is not, reads: a constant of the program"
  (declare (type u32 n))
  (flet ((wanted (x)
           (declare (type u32 x))
           (when (and (sxf-even-p x) (/= (aref isel::*grv-kind* x) (isel::grv-kind "const")) (/= (aref *sxf-even* x) 3))
             (flet ((constant () (sxg-node "cbank" (sxg-node "const" :imm (sxf-constant-end)) :imm 1)))
               (cond ((<= (isel::grv-p-umax x) +sxf-limit+)
                      (sxf-put-even x)
                      (sxf-given x (constant) (the s32 (isel::grv-p-umin x)) (the s32 (isel::grv-p-umax x))))
                     ;; the draw reads a constant's word with its sign
                     ((and (>= (isel::grv-p-smin x) (- +sxf-limit+)) (<= (isel::grv-p-smax x) +sxf-limit+))
                      (sxf-put-even x)
                      (sxf-given x (constant) (isel::grv-p-smin x) (isel::grv-p-smax x)))
                     ;; more than a float holds: its halves
                     (t (let ((low 0) (high 0))
                          (declare (type u32 low high))
                          (sxf-put-even x) (sxf-put 0 65535) (sxf-put (sxf-even-kinds (isel::grv-kind "and") (n) n) 0) (setq low (constant))
                          (sxf-put-even x) (sxf-put 0 16) (sxf-put (sxf-even-kinds (isel::grv-kind "shr") (n) n) 0) (setq high (constant))
                          (isel::grv-whole-parts x 32 16 low high 0 0)))))
             ;; made: not again
             (setf (aref *sxf-even* x) 3))))
    (dotimes (x n)
      (when (and (= (aref *sxf-live* x) 1) (= *sxf-why* 0))
        (let ((leaf (aref *sxf-leaf-of* x)))
          (declare (type u32 leaf))
          (cond ((/= leaf 0)
                 (let ((what (aref *sxf-what* (- leaf 1))))
                   (declare (type u32 what))
                   (when (or (= what +sxf-element+) (= what +sxf-apart+)) (wanted (aref *sxf-at* (- leaf 1))))
                   (when (= what +sxf-apart+) (wanted (aref *sxf-less* (- leaf 1))))))
                ((= (aref *sxf-even* x) 3) nil)
                ((not (sxf-even-p x)) (dotimes (a (aref isel::*grv-nargs* x)) (wanted (sxf-arg x a))))))))
    (dotimes (i 3) (wanted (aref *sxf-pixel* (+ i 2))))
    (unless (= *sxf-where* +sxf-none+) (wanted *sxf-where*)))
  nil)

(defun sxf-fragment ()
  (setq *sxf-why* 0 *sxf-why-kind* 0 *sxf-why-value* 0 *sxf-nconstants* 0 *sxf-ncode* 0 *sxf-samples* 0 *sxf-aparts* 0)
  (when (= *sx-wrote-mem* 1) (return-from sxf-fragment (sxf-refuse +sxf-r-memory+ 0 0)))
  (when (= *sxf-over* 1) (return-from sxf-fragment (sxf-refuse +sxf-r-leaves+ 0 +sxf-leaves+)))
  (when (/= *sxf-pixels* 1) (return-from sxf-fragment (sxf-refuse +sxf-r-pixels+ 0 *sxf-pixels*)))
  (let ((n isel::*grv-n*) (state 0))
    (declare (type u32 n state))
    (sxf-mark n)
    ;; the place of the rectangle in the picture: constants 0 and 1, which the draw reads and not the program
    (dotimes (k 2)
      (when (= (sxf-put-moved (aref *sxf-pixel* k) k) 0) (return-from sxf-fragment (sxf-refuse +sxf-r-moved+ k 0)))
      (sxf-constant-end))
    (dotimes (x n) (setf (aref isel::*grv-flags* x) (logior (aref isel::*grv-flags* x) isel::+grv-live+)))
    (isel::grv-p-bounds)
    (isel::grv-whole-begin +sxf-limit+)
    (sxf-constants n)
    (dotimes (i *sxf-n*)
      (let ((x (aref *sxf-node* i)) (raw (aref *sxf-raw* i)) (what (aref *sxf-what* i)))
        (declare (type u32 x raw what))
        (when (and (or (= (aref *sxf-live* x) 1) (= (aref *sxf-live* raw) 1)) (= *sxf-why* 0))
          (cond ((= what +sxf-place+)
                 (let ((y (sxg-node "ffloor" (sxg-node "input" :imm (+ 16 (aref *sxf-of* i))))))
                   (declare (type u32 y))
                   (sxf-given x y 0 (the s32 (aref *sxf-top* i)))
                   (when (/= raw x) (sxf-given raw y 0 (the s32 (aref *sxf-top* i))))))
                ((= what +sxf-element+)
                 (sxf-texel (aref *sxf-of* i) (sxf-element i) (aref *sxf-less* i))
                 (sxf-element-given i (aref *sxf-of* i)))
                ((= what +sxf-apart+)
                 (let ((column (sxf-number (aref *sxf-less* i))) (row (sxf-number (aref *sxf-at* i))))
                   (declare (type u32 column row))
                   (incf *sxf-aparts*)
                   (sxf-texel-bytes 3 0 (sxg-node "fmul" (sxg-node "fadd" column (sxf-f 0.5)) (sxf-f (/ 1.0 (float *sxf-apart-w* 1.0))))
                                    (sxg-node "fmul" (sxg-node "fadd" row (sxf-f 0.5)) (sxf-f (/ 1.0 (float *sxf-apart-h* 1.0)))))
                   (sxf-element-given i 0)))))))
    (when (/= *sxf-why* 0) (return-from sxf-fragment 0))
    (setq state (sxg-node "state0" :imm 0))
    (dotimes (c 3)
      (setq state (sxg-node "output" state (sxg-node "fmul" (sxf-number (aref *sxf-pixel* (+ c 2))) (sxf-f (/ 1.0 255.0))) :imm c)))
    (setq state (sxg-node "output" state (if (= *sxf-where* +sxf-none+) (sxf-f 1.0) (sxf-number *sxf-where*)) :imm 3))
    (when (/= *sxf-why* 0) (return-from sxf-fragment 0))
    (when (/= isel::*grv-full* 0) (return-from sxf-fragment (sxf-refuse +sxf-r-full+ 0 n)))
    (isel::grv-root state)
    (isel::grv-p-optimize)
    1))
