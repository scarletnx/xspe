;;;; vdp1.lisp - the Saturn's VDP1: what it draws into the frame buffer, as instructions at three rates.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The erase, a polygon and a sprite are a rectangle of pixels each. Three programs draw one, each of an ISA of its own on
;;;; one state (VDP1):
;;;;
;;;;   VDP1-SETUP   once a rectangle: its first column and row, and the ones past its last (X0 to X1, Y0 to Y1)
;;;;   VDP1-ROW     once a row Y
;;;;   VDP1-PIXEL   once a pixel (X, Y): its colour, and whether it is stored
;;;;
;;;; What a slower rate writes, a faster one reads, by the registers' names. SETUP and ROW run on the processor; a graph is
;;;; made of VDP1-PIXEL alone. A word is a stage's number (8 bits) above 32 bits that the chip was given: a register, or
;;;; words of the command table, whose fields are the instruction's own.
;;;;
;;;; Its video memory and its frame buffer are the machine's, in the guest's flat memory. They are two memories: no texture lies
;;;; where a pixel is stored.
;;;;
;;;; What is not described, and what is drawn otherwise than by the chip: README.md.

(in-package :isa.satvdp)

(defconstant +vdp1-vram-at+ #x05C00000 "where the machine has the VDP1's video memory, 512 KiB")
(defconstant +vdp1-fb-at+ #x05C80000 "and its frame buffer: 256 rows of 512 words")

(deftype vdp1-words (n) `(simple-array (unsigned-byte 32) (,n)))
(defmacro vdp1-words (n) `(make-array ,n :element-type '(unsigned-byte 32) :initial-element 0))

(defstruct (vdp1 (:conc-name vdp1-))
  ;; the chip's own, as the command table left them
  (local-x 0 :type u32) (local-y 0 :type u32) (clip-x 319 :type u32) (clip-y 223 :type u32)
  ;; once a rectangle
  (cx (vdp1-words 4) :type (vdp1-words 4)) (cy (vdp1-words 4) :type (vdp1-words 4))
  (x0 0 :type u32) (x1 0 :type u32) (y0 0 :type u32) (y1 0 :type u32) (colour 0 :type u32) (base 0 :type u32) (wide 0 :type u32)
  ;; once a row, once a pixel
  (y 0 :type u32) (before 0 :type u32) (x 0 :type u32) (dot 0 :type u32) (raw 0 :type u32) (keep 0 :type u32))

(defregs vdp1
  (vram :count 262144 :width 16 :memory +vdp1-vram-at+ :order :be)
  (fb :count 131072 :width 16 :memory +vdp1-fb-at+ :order :be)
  (local-x :width 32 :doc "what is added to a vertex's place, in two's complement as these four are") (local-y :width 32)
  (clip-x :width 32 :doc "the last column and row that are drawn, 511 and 255 at most") (clip-y :width 32)
  (cx :count 4 :width 32 :doc "the vertices' place in the frame buffer") (cy :count 4 :width 32)
  (x0 :width 10 :storage 32) (x1 :width 10 :storage 32) (y0 :width 9 :storage 32) (y1 :width 9 :storage 32)
  (colour :width 16 :storage 32 :doc "a polygon's; of a sprite's dots what is added to their number")
  (base :width 18 :storage 32 :doc "the word of video memory that a sprite begins at") (wide :width 9 :storage 32 :doc "its dots a row")
  (y :width 8 :storage 32) (before :width 18 :storage 32 :doc "the sprite's dots before its column 0 is at the frame buffer's, less those left of it, in 18 bits")
  (x :width 9 :storage 32) (dot :width 18 :storage 32 :doc "the sprite's dot, from its first") (raw :width 16 :storage 32 :doc "the word that is stored") (keep :width 1 :storage 32))

(defisa vdp1-setup :width 40 :state vdp1 :doc "what a rectangle is, once for it")
(defisa vdp1-row :width 40 :state vdp1 :doc "its row")
(defisa vdp1-pixel :width 40 :state vdp1 :doc "its pixel")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +vdp1-no-word+ (if (boundp '+vdp1-no-word+) (symbol-value '+vdp1-no-word+) "--------------------------------")))
(defmacro defvdp1 (isa name stage word doc &body body)
  "the instruction NAME of ISA at the stage STAGE, ruled by 32 bits whose fields WORD names, or by none"
  `(definsn ,isa ,name ,(format nil "~8,'0B ~A" stage (or word +vdp1-no-word+)) (:doc ,doc) ,@body))
(defmacro signed (&rest place) "a register in two's complement" `(sext 32 (reg ,@place)))

;;; ---- once a rectangle -------------------------------------------------------------------------------------

(defvdp1 vdp1-setup all 0 "wide:16 high:16" "the erase: the picture's columns and rows from the first on, those that the frame buffer has"
  (set-registers (x0 0) (x1 (min 512 wide)) (y0 0) (y1 (min 256 high))))

(defvdp1 vdp1-setup corner0 1 "px:16 py:16" "CMDXA, CMDYA" (set-registers ((cx 0) (wrap 32 (+ (reg local-x) (sext 16 px)))) ((cy 0) (wrap 32 (+ (reg local-y) (sext 16 py))))))
(defvdp1 vdp1-setup corner1 2 "px:16 py:16" "CMDXB, CMDYB" (set-registers ((cx 1) (wrap 32 (+ (reg local-x) (sext 16 px)))) ((cy 1) (wrap 32 (+ (reg local-y) (sext 16 py))))))
(defvdp1 vdp1-setup corner2 3 "px:16 py:16" "CMDXC, CMDYC" (set-registers ((cx 2) (wrap 32 (+ (reg local-x) (sext 16 px)))) ((cy 2) (wrap 32 (+ (reg local-y) (sext 16 py))))))
(defvdp1 vdp1-setup corner3 4 "px:16 py:16" "CMDXD, CMDYD" (set-registers ((cx 3) (wrap 32 (+ (reg local-x) (sext 16 px)))) ((cy 3) (wrap 32 (+ (reg local-y) (sext 16 py))))))

(defmacro set-box (left right top low)
  "the pixels from column LEFT to RIGHT and row TOP to LOW, both among them, that the clip rectangle leaves"
  `(let ((left ,left) (right ,right) (top ,top) (low ,low))
     (declare (type (signed-byte 32) left right top low))
     (set-registers (x0 (max 0 (min 512 left))) (x1 (max 0 (min 512 (+ 1 (min right (signed clip-x))))))
                    (y0 (max 0 (min 256 top))) (y1 (max 0 (min 256 (+ 1 (min low (signed clip-y)))))))))

(defvdp1 vdp1-setup hull 5 nil "a polygon: all from its first column and row to its last"
  (set-box (min (signed cx 0) (signed cx 1) (signed cx 2) (signed cx 3)) (max (signed cx 0) (signed cx 1) (signed cx 2) (signed cx 3))
           (min (signed cy 0) (signed cy 1) (signed cy 2) (signed cy 3)) (max (signed cy 0) (signed cy 1) (signed cy 2) (signed cy 3))))

(defvdp1 vdp1-setup size 6 "------------------ eights:6 high:8" "CMDSIZE: a sprite's dots across and down, from vertex A on"
  (set-reg wide (* 8 eights))
  (set-box (signed cx 0) (+ (signed cx 0) (* 8 eights) -1) (signed cy 0) (+ (signed cy 0) high -1)))

(defvdp1 vdp1-setup source 7 "---------------- srca:16" "CMDSRCA: where its dots begin, in 8 bytes" (set-reg base (* 4 srca)))
(defvdp1 vdp1-setup paint 8 "---------------- colr:16" "EWDR, CMDCOLR: the erase's, a polygon's or a sprite's colour" (set-reg colour colr))

;;; ---- once a row -------------------------------------------------------------------------------------------

(defvdp1 vdp1-row line 0 nil "the sprite's dots before the row, as if it began in column 0"
  (set-reg before (wrap 18 (- (* (- (reg y) (signed cy 0)) (reg wide)) (signed cx 0)))))

;;; ---- once a pixel -----------------------------------------------------------------------------------------

(defvdp1 vdp1-pixel plain 0 nil "one colour" (set-registers (raw (reg colour)) (keep 1)))
(defvdp1 vdp1-pixel dot 1 nil "which dot of the sprite it is" (set-reg dot (wrap 18 (+ (reg before) (reg x)))))
(defvdp1 vdp1-pixel words 2 nil "32768 colours: a word a dot; 0 is none"
  (let ((v (reg vram (wrap 18 (+ (reg base) (reg dot))))))
    (declare (type (unsigned-byte 16) v))
    (set-registers (raw v) (keep (if (= v 0) 0 1)))))
(defvdp1 vdp1-pixel bytes 3 nil "any other: a byte a dot, a number that is added to the colour; 0 is none"
  (let* ((pair (reg vram (wrap 18 (+ (reg base) (ash (reg dot) -1))))) (n (if (= (logand (reg dot) 1) 0) (ash pair -8) (logand pair 255))))
    (declare (type (unsigned-byte 16) pair) (type (unsigned-byte 8) n))
    (set-registers (raw (logior #x8000 (logand (+ (reg colour) n) #x7FFF))) (keep (if (= n 0) 0 1)))))
(defvdp1 vdp1-pixel store 4 nil "into the frame buffer, a row of it 512 words"
  (let ((at (logior (ash (reg y) 9) (reg x))) (v (reg raw)))
    (declare (type (unsigned-byte 17) at) (type (unsigned-byte 16) v))
    (when (= (reg keep) 1) (set-reg fb at v))))

(defun vdp1-unassigned (p stage value)
  "a stage of no instruction, which none of the programs below has"
  (declare (type vdp1 p) (type u8 stage) (type u32 value) (ignore p))
  (host-write-string "vdp1: no stage is ") (host-write-hex stage 2) (host-write-string ", its word ") (host-write-hex value 8) (host-newline)
  nil)
(define-executor vdp1-setup-step vdp1-setup :illegal vdp1-unassigned :parts ((stage 8) (value 32)))
(define-executor vdp1-row-step vdp1-row :illegal vdp1-unassigned :parts ((stage 8) (value 32)))
(define-executor vdp1-pixel-step vdp1-pixel :illegal vdp1-unassigned :parts ((stage 8) (value 32)))

;;; ---- the drawing -------------------------------------------------------------------------------------------

(deftype vdp1-program () '(simple-array (unsigned-byte 64) (8)))
(declaim (type vdp1-program *vdp1-setup* *vdp1-row* *vdp1-pixel*) (type u32 *vdp1-setup-n* *vdp1-row-n* *vdp1-pixel-n*))
(defvar *vdp1-setup* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0) "the words of a set-up; 8 is more than any program has")
(defvar *vdp1-row* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0) "a row's")
(defvar *vdp1-pixel* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0) "a pixel's")
(defvar *vdp1-setup-n* 0) (defvar *vdp1-row-n* 0) (defvar *vdp1-pixel-n* 0)     ; how many words each has

(defmacro vdp1-run (p step program n)
  "the first N words of PROGRAM through the executor STEP"
  `(dotimes (k ,n) (,step ,p (wrap 8 (ash (aref ,program k) -32)) (wrap 32 (aref ,program k)))))

(defmacro do-vdp1-rows ((p y) &body body)
  "BODY for each row Y of the rectangle that was set up"
  `(loop for ,y of-type u32 from (vdp1-y0 ,p) below (vdp1-y1 ,p) do
     (setf (vdp1-y ,p) ,y)
     (vdp1-run ,p vdp1-row-step *vdp1-row* *vdp1-row-n*)
     ,@body))

(defun vdp1-one-by-one (p)
  "the pixels of the rectangle that was set up, each for itself"
  (declare (type vdp1 p))
  (do-vdp1-rows (p y)
    (loop for x of-type u32 from (vdp1-x0 p) below (vdp1-x1 p) do
      (setf (vdp1-x p) x)
      (vdp1-run p vdp1-pixel-step *vdp1-pixel* *vdp1-pixel-n*)))
  nil)

;;; a build that has the loops defines it again (line.lisp)
(declaim (notinline vdp1-pixels))
(defun vdp1-pixels (p)
  "the pixels of the rectangle that was set up"
  (declare (type vdp1 p))
  (vdp1-one-by-one p)
  nil)

(defun vdp1-draw (p)
  "the rectangle that the three programs say"
  (declare (type vdp1 p))
  (vdp1-run p vdp1-setup-step *vdp1-setup* *vdp1-setup-n*)
  (vdp1-pixels p)
  nil)

(defmacro define-vdp1-drawing (name (&rest arguments) doc &body body)
  "(NAME p argument ...) draws what BODY says, and (NAME-PROGRAMS argument ...) only makes its three programs: BODY calls (once name word),
   (row name) and (pixel name). An argument is (NAME TYPE)"
  (let ((programs (intern (format nil "~A-PROGRAMS" name))) (names (mapcar #'first arguments)) (types (loop for (n type) in arguments collect `(type ,type ,n))))
    `(progn
       (defun ,programs ,names
         ,doc
         (declare ,@types)
         (setq *vdp1-setup-n* 0 *vdp1-row-n* 0 *vdp1-pixel-n* 0)
         (macrolet ((put (isa program n name word) `(setf (aref ,program ,n) (logior ,(insn-match (find-insn isa name)) (the u32 ,word)) ,n (+ ,n 1)))
                    (once (name word) `(put vdp1-setup *vdp1-setup* *vdp1-setup-n* ,name ,word))
                    (row (name) `(put vdp1-row *vdp1-row* *vdp1-row-n* ,name 0))
                    (pixel (name) `(put vdp1-pixel *vdp1-pixel* *vdp1-pixel-n* ,name 0)))
           ,@body)
         nil)
       (defun ,name (p ,@names)
         ,doc
         (declare (type vdp1 p) ,@types)
         (,programs ,@names)
         (vdp1-draw p)
         nil))))

(define-vdp1-drawing vdp1-erase ((wide u16) (high u16) (value u16))
    "the picture's WIDE x HIGH pixels of the frame buffer are VALUE (EWDR)"
  (once all (logior (ash wide 16) high)) (once paint value) (pixel plain) (pixel store))

(defmacro command-word (at) "the 16 bits at byte AT of the command" `(mem-read 16 (+ command ,at)))
(defmacro command-pair (at) "the 32 bits there" `(mem-read 32 (+ command ,at)))

(define-vdp1-drawing vdp1-polygon ((command u32))
    "the polygon whose command lies at the address COMMAND"
  (once corner0 (command-pair #x0C)) (once corner1 (command-pair #x10)) (once corner2 (command-pair #x14)) (once corner3 (command-pair #x18))
  (once hull 0) (once paint (command-word #x06))
  (pixel plain) (pixel store))

(define-vdp1-drawing vdp1-sprite ((command u32))
    "the sprite whose command lies at the address COMMAND: the colour mode, CMDPMOD's bits 3 to 5, says what a dot is"
  (once corner0 (command-pair #x0C)) (once size (command-word #x0A)) (once source (command-word #x08)) (once paint (command-word #x06))
  (row line)
  (pixel dot)
  (if (= (ldb (byte 3 3) (command-word #x04)) 5) (pixel words) (pixel bytes))
  (pixel store))
