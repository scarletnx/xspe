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
;;;; Each whole number is held in a float that is it exactly (src/core/grvwhole.lisp), from the greatest that each leaf
;;;; is: the width that the machine's own description gives (DEFREGS), through pixelpicture.lisp. Nothing is rounded: a
;;;; number that no float holds refuses the program, by its reason (SXF-SAY-WHY).
;;;;
;;;;   (sxf-fragment)          the graph noted since SX-BEGIN as a fragment program's, its colour output 0 -> 1, or 0
;;;;   (sxf-constant k read)   constant K of that program (cbank K of bank 1) as a number, READ a word of the block
;;;;
;;;; What the host is, it says before: *SXF-ROW-BYTES*, *SXF-ROWS* the chunk's texture, *SXF-CHANNEL* where a texel's bytes are.

(in-package :present)

(defconstant +sxf-constants+ 32 "the constants of one program")
(defconstant +sxf-code+ 512 "the words that say how they are worked out")
(defconstant +sxf-limit+ 16777216 "the whole numbers of a float of 32 bits, each exactly")

(defconstant +sxf-r-pixels+ 1 "it writes no pixel, more than one, or has more leaves than there is room for")
(defconstant +sxf-r-memory+ 2 "it writes memory that stays on the card")
(defconstant +sxf-r-moved+ 3 "the pixel that it writes is not its own, moved by the same for all")
(defconstant +sxf-r-number+ 4 "a number that no float is: *SXF-WHY-KIND*, *SXF-WHY-VALUE* why (GRV-WHOLE-R-*)")
(defconstant +sxf-r-constants+ 5 "it has more constants than there is room for")
(defconstant +sxf-r-full+ 6 "the graph is full")

(declaim (type u32 *sxf-why* *sxf-why-kind* *sxf-why-value* *sxf-row-bytes* *sxf-rows* *sxf-nconstants* *sxf-ncode* *sxf-samples*)
         (type (simple-array u32 (12)) *sxf-channel*) (type (simple-array u32 (4)) *sxf-byte*)
         (type (simple-array u32 (33)) *sxf-code-at*) (type (simple-array u32 (512)) *sxf-code*))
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
(defvar *sxf-code-at* (make-array 33 :element-type 'u32 :initial-element 0) "where each constant's words begin, and after the last where they end")
(defvar *sxf-code* (make-array 512 :element-type 'u32 :initial-element 0)
  "how each constant is worked out, a stack: 0 V the number V, 1 K the block's word K, 2 and more a word on the two on top")
(core::define-grv-tables u32 0
  (*sxf-live* :nodes "1: the pixel's colour or its place needs it")
  (*sxf-even* :nodes "1: it is the same for all of a draw's pixels, 2: not")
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
    `(cond ,@(loop for name in '("add" "sub" "mul" "and" "or" "xor" "shl" "shr") for n from 2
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
  (= (aref *sxf-even* x) 1))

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
      (let ((n *sxf-nconstants*))
        (declare (type u32 n))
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

(defvar *sxf-stack* (make-array 16 :element-type 'u32 :initial-element 0))
(declaim (type (simple-array u32 (16)) *sxf-stack*))
(defmacro sxf-constant (code from to read)
  "the number that the words FROM to TO of CODE work out, (READ k) the block's word K"
  `(let ((i ,from) (top 0))
     (declare (type u32 i top))
     (loop while (< i ,to) do
       (let ((op (aref ,code i)) (v (aref ,code (+ i 1))))
         (declare (type u32 op v))
         (if (< op 2)
             (setf (aref *sxf-stack* (logand top 15)) (if (= op 0) v (,read v)) top (+ top 1))
             (let ((a (aref *sxf-stack* (logand (- top 2) 15))) (b (aref *sxf-stack* (logand (- top 1) 15))))
               (declare (type u32 a b))
               (setq top (- top 1))
               (setf (aref *sxf-stack* (logand (- top 1) 15))
                     (case op
                       (2 (wrap 32 (+ a b))) (3 (wrap 32 (- a b))) (4 (wrap 32 (* a b))) (5 (logand a b)) (6 (logior a b)) (7 (logxor a b))
                       (8 (if (< b 32) (wrap 32 (ash a b)) 0)) (t (if (< b 32) (ash a (- b)) 0)))))))
       (setq i (+ i 2)))
     (aref *sxf-stack* 0)))

;;; ---- the leaves in floats

(defun sxf-texel (view at less)
  "the texel of the chunk's texture seen in the way VIEW (elements of 32 >> VIEW bits) that is element AT, a float's number,
   less LESS: its bytes into *SXF-BYTE*"
  (declare (type u32 view at less))
  (let* ((wide (ash *sxf-row-bytes* (- view 2)))
         ;; the middle of the texel in rows, which 23 bits and the half are: exact, as are its fraction and its floor
         (where (sxg-node "fmul" (sxg-node "fadd" at (sxf-f (- 0.5 (float less 1.0)))) (sxf-f (/ 1.0 (float wide 1.0)))))
         (column (sxg-node "ffract" where))
         (row (sxg-node "fmul" (sxg-node "fadd" (sxg-node "fsub" where column) (sxf-f 0.5)) (sxf-f (/ 1.0 (float *sxf-rows* 1.0)))))
         (texel 0))
    (declare (type u32 wide where column row texel))
    (isel::grv-stage 0 column) (isel::grv-stage 1 row) (isel::grv-stage 2 (sxf-f 0.0)) (isel::grv-stage 3 (sxf-f 1.0))
    (setq texel (isel::grv-sample view (gfx-code shade-dim dim-2d) (gfx-code shade-lod implicit) 0 4))
    (incf *sxf-samples*)
    ;; a byte is a texel's number over 255
    (dotimes (b (ash 4 (- view)))
      (setf (aref *sxf-byte* b)
            (sxg-node "ffloor" (sxg-node "fadd" (sxg-node "fmul" (isel::grv-out texel (aref *sxf-channel* (+ (* 4 view) b)) isel::+grv-u32+) (sxf-f 255.0))
                                         (sxf-f 0.5)))))
    nil))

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

(defun sxf-field (leaf element x shift bits)
  "X is BITS bits of the texel's word from the bit SHIFT on: from the bytes that have them, where they are no more than a float holds"
  (declare (type u32 leaf element x shift bits) (ignorable leaf element))
  (let* ((from (ash shift -3)) (count (- (+ 1 (ash (+ shift bits -1) -3)) from)) (low (- shift (* 8 from))) (top (- (ash 1 bits) 1)))
    (declare (type u32 from count low top))
    (when (and (<= count 3) (<= bits 24))
      (let ((y (sxf-bytes from count)) (all (- (ash 1 (* 8 count)) 1)))
        (declare (type u32 y all))
        (unless (and (= low 0) (= bits (* 8 count)))
          (setq y (core::gw-down (core::gw-bits y 0 (the s64 all) (wrap 32 (lognot all)) (wrap 32 (ash top low)) 32) (the s32 low))))
        (sxf-given x y 0 (the s32 top)))))
  nil)

(defun sxf-fields (leaf element n)
  "each live node that is a run of bits of the word ELEMENT, a leaf's node: X, (shr X s), (and X m), (and (shr X s) m) with constants"
  (declare (type u32 leaf element n))
  (let ((wide (integer-length (aref *sxf-top* leaf))))
    (declare (type u32 wide))
    (when (<= wide 24) (sxf-field leaf element element 0 wide))
    (loop for x of-type u32 from (+ element 1) below n do
      (when (and (= (aref *sxf-live* x) 1) (= (aref *sxf-leaf-of* x) 0))
        (let ((k (aref isel::*grv-kind* x)) (shift 0) (bits wide) (y x))
          (declare (type u32 k shift bits y))
          (when (and (= k (isel::grv-kind "and")) (isel::grv-const-p (sxf-arg x 1)))
            (let ((m (wrap 32 (isel::grv-imm-of (sxf-arg x 1)))))
              (declare (type u32 m))
              (when (and (/= m 0) (= (logand m (+ m 1)) 0)) (setq bits (integer-length m) y (sxf-arg x 0)))))
          (when (and (/= y element) (= (aref isel::*grv-kind* y) (isel::grv-kind "shr")) (isel::grv-const-p (sxf-arg y 1)))
            (setq shift (logand (wrap 32 (isel::grv-imm-of (sxf-arg y 1))) 31) y (sxf-arg y 0)))
          (when (and (= y element) (/= x element) (< shift wide))
            ;; a run of bytes, or what is no float's number as a whole
            (let ((bits (min bits (- wide shift))))
              (declare (type u32 bits))
              (when (or (> wide 24) (= (logand (logior shift bits) 7) 0)) (sxf-field leaf element x shift bits))))))))
  nil)

(defun sxf-number (x)
  "the float that is the number X, or 0 with *SXF-WHY*"
  (declare (type u32 x))
  (let ((y (isel::grv-whole-number x)))
    (declare (type u32 y))
    (when (/= isel::*grv-whole-why* 0) (sxf-refuse +sxf-r-number+ isel::*grv-whole-why-kind* isel::*grv-whole-why*))
    y))

(defun sxf-element (i)
  "the number of the element that the leaf I is, a float: with the half of a texel it still has to be exact"
  (declare (type u32 i))
  (let* ((at (aref *sxf-at* i)) (y (sxf-number at)))
    (declare (type u32 at y))
    (when (and (= *sxf-why* 0) (> core::*gw-h* (ash +sxf-limit+ -1))) (sxf-refuse +sxf-r-number+ (aref isel::*grv-kind* at) core::+grv-whole-r-range+))
    y))

(defun sxf-mark (n)
  "the nodes below N that the pixel needs. A node's operands come before it"
  (declare (type u32 n))
  (dotimes (x n) (setf (aref *sxf-live* x) 0 (aref *sxf-even* x) 0 (aref *sxf-leaf-of* x) 0))
  (dotimes (i *sxf-n*) (setf (aref *sxf-leaf-of* (aref *sxf-node* i)) (+ i 1)))
  (dotimes (i 3) (setf (aref *sxf-live* (aref *sxf-pixel* (+ i 2))) 1))
  (loop for x of-type s32 from (- (the s32 n) 1) downto 0 do
    (when (= (aref *sxf-live* x) 1)
      (let ((leaf (aref *sxf-leaf-of* x)))
        (declare (type u32 leaf))
        (cond ((= leaf 0) (dotimes (a (aref isel::*grv-nargs* x)) (setf (aref *sxf-live* (sxf-arg x a)) 1)))
              ((= (aref *sxf-what* (- leaf 1)) +sxf-element+) (setf (aref *sxf-live* (aref *sxf-at* (- leaf 1))) 1))))))
  nil)

(defun sxf-constants (n)
  "each live node below N that is the same for a draw and that another one, which is not, reads: a constant of the program"
  (declare (type u32 n))
  (flet ((wanted (x)
           (declare (type u32 x))
           (when (and (sxf-even-p x) (/= (aref isel::*grv-kind* x) (isel::grv-kind "const")) (/= (aref *sxf-even* x) 3)
                      ;; one that can be more than a float holds stays a sum of its parts, which refuse it by name
                      (<= (isel::grv-p-umax x) +sxf-limit+))
             (sxf-put-even x)
             (sxf-given x (sxg-node "cbank" (sxg-node "const" :imm (sxf-constant-end)) :imm 1) (the s32 (isel::grv-p-umin x)) (the s32 (isel::grv-p-umax x)))
             ;; made: not again
             (setf (aref *sxf-even* x) 3))))
    (dotimes (x n)
      (when (and (= (aref *sxf-live* x) 1) (= *sxf-why* 0))
        (let ((leaf (aref *sxf-leaf-of* x)))
          (declare (type u32 leaf))
          (cond ((/= leaf 0) (when (= (aref *sxf-what* (- leaf 1)) +sxf-element+) (wanted (aref *sxf-at* (- leaf 1)))))
                ((= (aref *sxf-even* x) 3) nil)
                ((not (sxf-even-p x)) (dotimes (a (aref isel::*grv-nargs* x)) (wanted (sxf-arg x a))))))))
    (dotimes (i 3) (wanted (aref *sxf-pixel* (+ i 2)))))
  nil)

(defun sxf-fragment ()
  (setq *sxf-why* 0 *sxf-why-kind* 0 *sxf-why-value* 0 *sxf-nconstants* 0 *sxf-ncode* 0 *sxf-samples* 0)
  (when (= *sx-wrote-mem* 1) (return-from sxf-fragment (sxf-refuse +sxf-r-memory+ 0 0)))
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
      (let ((x (aref *sxf-node* i)) (what (aref *sxf-what* i)))
        (declare (type u32 x what))
        (when (and (= (aref *sxf-live* x) 1) (= *sxf-why* 0))
          (cond ((= what +sxf-place+)
                 (sxf-given x (sxg-node "ffloor" (sxg-node "input" :imm (+ 16 (aref *sxf-of* i)))) 0 (the s32 (aref *sxf-top* i))))
                ((= what +sxf-element+)
                 (sxf-texel (aref *sxf-of* i) (sxf-element i) (aref *sxf-less* i))
                 (sxf-fields i x n))))))
    (when (/= *sxf-why* 0) (return-from sxf-fragment 0))
    (setq state (sxg-node "state0" :imm 0))
    (dotimes (c 3)
      (setq state (sxg-node "output" state (sxg-node "fmul" (sxf-number (aref *sxf-pixel* (+ c 2))) (sxf-f (/ 1.0 255.0))) :imm c)))
    (setq state (sxg-node "output" state (sxf-f 1.0) :imm 3))
    (when (/= *sxf-why* 0) (return-from sxf-fragment 0))
    (when (/= isel::*grv-full* 0) (return-from sxf-fragment (sxf-refuse +sxf-r-full+ 0 n)))
    (isel::grv-root state)
    (isel::grv-p-optimize)
    1))
