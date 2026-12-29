;; SPU code that is loaded again and again (src/rec/lcode.lisp): images of one shape and other constants
;; take turns at the same addresses, as a job loader's do. After each write, whole, in pieces, from outside,
;; by the SPU's own DMA, getllar or store while it runs, recompiled and interpreted states are compared.
;; Then what a load costs: the blocks that were looked up by their words after it.
(in-package :rec)

(defun lv2-syscall (cpu) (declare (type ppu cpu) (ignore cpu)) nil)
(defun hle-trap (cpu index) (declare (type ppu cpu) (ignore cpu index)) nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sublis-spu (x)
    (cond ((and x (symbolp x) (not (keywordp x))) (intern (symbol-name x) :isa.spu))
          ((consp x) (cons (sublis-spu (car x)) (sublis-spu (cdr x))))
          (t x))))

(defmacro defprogram (name origin &rest program)
  (let ((w (isa.spu:spu-assemble (sublis-spu program) :origin origin)))
    `(progn (declaim (type (simple-array u32 (,(length w))) ,name))
            (defparameter ,name (make-array ,(length w) :element-type '(unsigned-byte 32) :initial-contents ',w)))))

;; page 0: the image called once, then a store into the local store (r20 at r21, when r16 is not 0), a call of
;; code that stores into the quadword it runs from (when r22 is not 0) and a command of the MFC (r10 to r15,
;; when r15 is not 0), then the image three times
(defprogram *driver* 0
  (il 3 3) (il 4 0) (il 5 1)
  (brsl 0 #x3000)
  (brz 16 nostore)
  (stqd 20 0 21)
  nostore
  (brz 22 noself)
  (brsl 0 #x400)
  noself
  (brz 15 nocommand)
  (wrch 16 10) (wrch 17 12) (wrch 18 11) (wrch 19 13) (wrch 20 14) (wrch 21 15)
  nocommand
  lap
  (brsl 0 #x3000)
  (ai 3 3 -1)
  (brnz 3 lap)
  (stop #x20))

;; it stores r23 over itself: the same code with other data behind it, or the other of the two after the store
(defprogram *self-a* #x400 (stqd 23 0 24) (bi 0))
(defprogram *self-b* #x400 (stqd 23 0 24) (br #x420))
(defprogram *self-end* #x420 (ai 4 4 3) (bi 0))

;; the image's shape: blocks on page 3, one that crosses into page 4, one that gives the MFC a command and
;; goes on in code which that command may change. Each AI's constant is the image's own
(defprogram *shape* #x3000
  (ai 4 4 0) (br #x3040)
  (:align 64)
  (a 4 4 5) (ai 5 5 0) (brsl 1 #x3FF8)
  (ai 4 4 0) (brz 17 #x3060)
  (wrch 16 10) (wrch 17 12) (wrch 18 11) (wrch 19 13) (wrch 20 14) (wrch 21 17)
  (ai 4 4 0) (ai 5 5 0) (bi 0))
(defprogram *shape-tail* #x3060 (ai 4 4 0) (bi 0))
(defprogram *shape-cross* #x3FF8 (ai 4 4 0) (ai 5 5 0) (ai 4 4 0) (a 5 5 4) (bi 1))

(defconstant +image-at+ #x3000 "the images' address in the local store")
(defconstant +image-bytes+ #x2000 "two code pages")
(defconstant +images+ 6)
(defconstant +image-ea+ #x20000 "image K is at this address + K * +image-bytes+ of main memory")

(declaim (type isa.spu:spu *ref* *rec* *zero*))
(defparameter *ref* (isa.spu:make-spu))
(defparameter *rec* (isa.spu:make-spu))
(defparameter *zero* (isa.spu:make-spu))

(declaim (type u32 *seed* *ok* *bad*))
(defparameter *seed* 12345)
(defparameter *ok* 0)
(defparameter *bad* 0)
(defun rnd (n)
  (declare (type u32 n))
  (setq *seed* (wrap 32 (+ (* *seed* 1103515245) 12345)))
  (mod (ash *seed* -8) n))

(defun image-word (w k i)
  "word I of the shape, W, in image K: an AI (opcode #x1C) with its own constant"
  (declare (type u32 w k i))
  (if (= (ash w -24) #x1C) (logior w (ash (+ 1 (logand (+ (* k 37) (* i 5)) 255)) 14)) w))

(defmacro put-image-part (k words at)
  `(dotimes (i (length ,words))
     (mem-write 32 (+ +image-ea+ (* ,k +image-bytes+) (- ,at +image-at+) (* 4 i)) (image-word (aref ,words i) ,k i))))

(defmacro put-both (words at)
  "WORDS into both local stores at AT"
  `(dotimes (i (length ,words))
     (isa.spu:spu-ls-store *ref* (+ ,at (* 4 i)) 4 (aref ,words i))
     (isa.spu:spu-ls-store *rec* (+ ,at (* 4 i)) 4 (aref ,words i))))

(defun make-images ()
  (dotimes (k +images+)
    (dotimes (i (floor +image-bytes+ 4))      ; data between the code, the image's own too
      (mem-write 32 (+ +image-ea+ (* k +image-bytes+) (* 4 i)) (logior #x40000000 (* k 4096) i)))
    (put-image-part k *shape* #x3000)
    (put-image-part k *shape-tail* #x3060)
    (put-image-part k *shape-cross* #x3FF8))
  nil)

(defun load-part (k off n)
  "N bytes at OFF of image K come into both local stores from outside, and the table is told once"
  (declare (type u32 k off n))
  (dotimes (i (floor n 4))
    (let ((w (mem-read 32 (+ +image-ea+ (* k +image-bytes+) off (* 4 i)))))
      (declare (type u32 w))
      (isa.spu:spu-ls-store *ref* (+ +image-at+ off (* 4 i)) 4 w)
      (isa.spu:spu-ls-store *rec* (+ +image-at+ off (* 4 i)) 4 w)))
  (lcode-wrote 0 (+ +image-at+ off) n)
  nil)

(defun set-r (n v)
  "the word slot of register N of both"
  (declare (type u32 n v))
  (setf (aref (isa.spu:spu-gpr *ref*) n) (ash v 96) (aref (isa.spu:spu-gpr *rec*) n) (ash v 96))
  nil)

(defun command (store cmd cmd-inside k off n)
  "what the next run does itself: a store into the image's code (STORE 1), a command of the driver, one inside the
   image, each of N bytes at OFF of image K"
  (declare (type u32 store cmd cmd-inside k off n))
  (set-r 10 (+ +image-at+ off)) (set-r 11 (+ +image-ea+ (* k +image-bytes+) off))
  (set-r 12 0) (set-r 13 n) (set-r 14 0) (set-r 15 cmd) (set-r 16 store) (set-r 17 cmd-inside) (set-r 22 0)
  (let ((at (logand off #x1FF0)) (v 0))
    (declare (type u32 at) (type u128 v))
    (dotimes (i 4) (setq v (logior (wrap 128 (ash v 32)) (mem-read 32 (+ +image-ea+ (* k +image-bytes+) at (* 4 i))))))
    (set-r 21 (+ +image-at+ at))
    (setf (aref (isa.spu:spu-gpr *ref*) 20) v (aref (isa.spu:spu-gpr *rec*) 20) v))
  nil)

(defun quad (n a b c d)
  "register N of both holds the words A, B, C, D"
  (declare (type u32 n a b c d))
  (let ((v (logior (ash a 96) (ash b 64) (ash c 32) d)))
    (declare (type u128 v))
    (setf (aref (isa.spu:spu-gpr *ref*) n) v (aref (isa.spu:spu-gpr *rec*) n) v))
  nil)

(defun beside (x)
  "the next run stores other data (of X) into the last two words of a quadword whose first two are the image's code"
  (declare (type u32 x))
  (set-r 16 1) (set-r 21 #x3060)
  (quad 20 (isa.spu:spu-ls-load *ref* #x3060 4) (isa.spu:spu-ls-load *ref* #x3064 4) x (logxor x #xFFFF))
  nil)

(defun self (which x)
  "the next run calls the code that stores over itself: its second word is *self-b*'s for WHICH 1, its data of X"
  (declare (type u32 which x))
  (set-r 22 1) (set-r 24 #x400)
  (quad 23 (aref *self-a* 0) (if (= which 1) (aref *self-b* 1) (aref *self-a* 1)) x (+ (logand x #xFFFF) 1))
  nil)

(defun run ()
  "the driver in both; are they the same after it?"
  (isa.spu:spu-start *ref* 0)
  (isa.spu:spu-start *rec* 0)
  (let* ((a (isa.spu:spu-run *ref* 1000)) (b (spu-rec-run *rec* 0 1000)))
    (if (and (= a b) (spu-mirror-same *rec* *ref*))
        (setq *ok* (+ *ok* 1))
        (progn (setq *bad* (+ *bad* 1)) (spu-mirror-copy *rec* *ref*) (lcode-wrote 0 0 #x40000))))
  nil)

(defun code-offset ()
  "an offset where the image has code, a quadword's"
  (case (rnd 5) (0 0) (1 #x40) (2 #x50) (3 #x60) (t (if (= (rnd 2) 0) #xFF0 #x1000))))

(defun random-round ()
  (let ((k (rnd +images+)) (what (rnd 12)))
    (declare (type u32 k what))
    (command 0 0 0 0 0 0)
    (case what
      (0 (load-part k 0 +image-bytes+))                                       ; a whole image, perhaps the same again
      (1 (load-part k 0 #x1000) (load-part k #x1000 #x1000))                  ; in two pieces, a page each
      (2 (load-part k (* #x800 (rnd 4)) #x800))                               ; half a page: two images mixed
      (3 (load-part k (code-offset) 4))                                       ; one word of another image
      (4 (load-part k (+ #x200 (* 64 (rnd 32))) 64))                          ; data beside the code
      (5 (command 0 #x40 0 k 0 #x2000))                                       ; the SPU's own get of all of it, while it runs
      (6 (command 0 #x40 (if (= (rnd 2) 0) 0 #x40) k (code-offset) 16))       ; of a quadword, perhaps from inside the image
      (7 (command 0 #xD0 0 k (logand (code-offset) #x1F80) 128))              ; a getllar of a line of code
      (8 (command 1 0 0 k (code-offset) 16))                                  ; its own store
      (9 (beside (rnd 4)))                                                    ; into a quadword's data, beside the code in it
      (10 (self 0 (rnd 4)))                                                   ; into the quadword that it runs from, data
      (t (self (rnd 2) (rnd 4))))                                             ; and the instruction after the store
    (run)
    (when (= (rnd 3) 0) (command 0 0 0 0 0 0) (run)))
  nil)

(defun say-load (label k)
  "image K loaded whole and run: the blocks looked up by their words for it, the pages whose image came back"
  (declare (type u32 k))
  (let ((f (lcode-found)) (e (lcode-entered)) (b *lcode-blocks*) (p (lcode-back)))
    (declare (type u64 f e b p))
    (command 0 0 0 0 0 0)
    (load-part k 0 +image-bytes+)
    (run)
    (host-write-string label) (host-write-string ": found by content ") (host-write-udec (- (lcode-found) f))
    (host-write-string ", entered ") (host-write-udec (- (lcode-entered) e))
    (host-write-string ", translated ") (host-write-udec (- *lcode-blocks* b))
    (host-write-string ", pages back ") (host-write-udec (- (lcode-back) p))
    (host-newline))
  nil)

(defun say-store (label)
  "what the run of the store that was set up does to the table"
  (let ((f (lcode-found)) (e (lcode-bumps)))
    (declare (type u64 f e))
    (run)
    (host-write-string label) (host-write-string ": found by content ") (host-write-udec (- (lcode-found) f))
    (host-write-string ", new epochs ") (host-write-udec (- (lcode-bumps) e))
    (host-newline))
  nil)

(define-entry main "main" ()
  (spu-mirror-copy *ref* *zero*)
  (spu-mirror-copy *rec* *zero*)
  (make-images)
  (put-both *driver* 0)
  (put-both *self-a* #x400)
  (put-both *self-end* #x420)
  (lcode-wrote 0 0 #x40000)
  (dotimes (i 3) (say-load "image 0" 0))
  (dotimes (i 3) (say-load "image 1" 1) (say-load "image 0" 0))
  (dotimes (i 2) (dotimes (k 4) (say-load "of four" k)))
  (command 0 0 0 0 0 0)
  (dotimes (i 3) (beside i) (say-store "data stored beside code"))
  (command 0 0 0 0 0 0)
  (dotimes (i 3) (self 0 i) (say-store "code that stores beside itself"))
  (dotimes (i 4) (self (logxor (logand i 1) 1) 0) (say-store "code that stores over the instruction after it"))
  (dotimes (i 6000) (random-round))
  (host-write-string "runs the same ") (host-write-udec *ok*) (host-write-string ", other ") (host-write-udec *bad*)
  (host-newline))

#-ctil (main)
